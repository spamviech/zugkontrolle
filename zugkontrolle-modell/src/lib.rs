//! Besitz und Ausführung der Hardware über einen eigenen Modell-Thread.
//!
//! Der Modell-Thread besitzt die registrierten Geräte, führt Befehle als Geräte-Tasks aus und
//! meldet Status- und Ausführungsereignisse an die GUI. Die GUI sendet [`Befehl`]e über
//! [`ModellHandle`] und hält eine davon unabhängige Statuskopie.

use std::{
    collections::HashMap,
    fmt::{self, Debug, Formatter},
    future::Future,
    pin::Pin,
    rc::Rc,
    sync::Arc,
    thread::{self, JoinHandle},
    time::Duration,
};

use parking_lot::RwLock;
use smol::channel::Sender;
use smol::{LocalExecutor, Timer, channel};
use zugkontrolle_anschluss::level::Level;
use zugkontrolle_anschluss::{
    Lager,
    de_serialisieren::{Anschlüsse, Ergebnis, Reserviere, Serialisiere},
    polarität::Fließend,
};
use zugkontrolle_gleis::{
    id::{AnyId, AnyIdSteuerungSerialisiert},
    steuerung::{
        geschwindigkeit::{
            Fahrtrichtung, Geschwindigkeit, GeschwindigkeitSerialisiert,
            Name as GeschwindigkeitName,
        },
        kontakt::{Kontakt, KontaktSerialisiert},
        plan::{
            AktionEnum, AktionGeschwindigkeit, AktionMitIds, AktionSchalten,
            AktionStreckenabschnitt, AktionWarten, AnyAktionSchalten, DreiwegeWeiche,
            Einstellungen, GeradeWeiche, GeradeWeicheId, KontaktId, KurvenWeiche, LaufzeitIds,
            PlanEnum, PlanIds, PlanMitIds,
        },
        status::WeichenStatusRichtung,
        streckenabschnitt::{
            Name as StreckenabschnittName, Streckenabschnitt, StreckenabschnittSerialisiert,
        },
        weiche::Name as WeicheName,
        weiche::{MitRichtung, Steuerung as WeichenSteuerung, Weiche, WeicheSerialisiert},
    },
    weiche::{
        dreiwege::Richtung as DreiwegeWeichenRichtung, gerade::Richtung as GeradeWeichenRichtung,
        kurve::Richtung as KurvenWeichenRichtung,
    },
    zugtyp::Zugtyp,
};

use crate::{
    geräte::{
        starte_geschwindigkeit_task, starte_kontakt_task, starte_streckenabschnitt_task,
        starte_weiche_task,
    },
    lebenszyklus::modell_schleife,
    zustand::Änderung,
};

pub mod aktionen;
#[path = "geräte.rs"]
pub mod geräte;
pub mod lebenszyklus;
pub mod zustand;

#[cfg(test)]
mod test;

/// Antwort auf einen [`Befehl`] oder Geräte-Befehl.
pub struct Antwort<T> {
    /// Kanal zum Empfänger der Antwort.
    sender: Sender<T>,
}

impl<T> Antwort<T> {
    /// Erzeuge eine neue Antwort.
    #[must_use]
    pub fn neu() -> (channel::Receiver<T>, Self) {
        let (sender, receiver) = channel::bounded(1);
        (receiver, Self { sender })
    }

    /// Sende die Antwort.
    ///
    /// # Errors
    /// Gibt den Wert zurück, wenn der Empfänger keine Antwort mehr annehmen kann.
    pub fn beantworten(self, wert: T) -> Result<(), T> {
        self.sender.try_send(wert).map_err(channel::TrySendError::into_inner)
    }

    /// Prüfe, ob der Empfänger der Antwort noch wartet.
    #[must_use]
    pub fn ist_geschlossen(&self) -> bool {
        self.sender.is_closed()
    }
}

impl<T> Debug for Antwort<T> {
    fn fmt(&self, formatter: &mut Formatter<'_>) -> fmt::Result {
        formatter.debug_struct("Antwort").finish_non_exhaustive()
    }
}

/// Eindeutige Id einer laufenden Aktion oder eines laufenden Plans.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct AusführungsId(pub u64);

/// Fehler beim Ausführen einer Geräte-Aktion.
#[derive(Debug, Clone, PartialEq, Eq)]
enum AktionsFehler {
    /// Die benannte Steuerung ist nicht registriert.
    NameUnbekannt,
    /// Die Gleis- oder Kontaktsteuerung ist nicht registriert.
    GleisNichtGefunden,
    /// Der Geräte-Task hat einen Fehler gemeldet oder ist nicht erreichbar.
    Gerät(String),
}

/// Fehler beim Ausführen einer Aktion oder eines Plans.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum AusführungsFehler {
    /// Eine Geschwindigkeits- oder Streckenabschnittssteuerung fehlt.
    NameUnbekannt,
    /// Eine Gleis- oder Kontaktsteuerung fehlt.
    GleisNichtGefunden,
    /// Eine Aktion wurde abgebrochen.
    Abgebrochen,
    /// Eine Plan-Aktion ist fehlgeschlagen.
    Aktion {
        /// Index der fehlgeschlagenen Aktion im Plan.
        index: usize,
        /// Fehlermeldung des Geräts.
        fehler: String,
    },
}

/// Kopierter Anzeigestatus eines Geräts.
#[derive(Debug, Clone, PartialEq)]
pub enum Status {
    /// Aktuelle Geschwindigkeit und Fahrtrichtung.
    Geschwindigkeit {
        /// Name der Geschwindigkeitssteuerung.
        name: GeschwindigkeitName,
        /// Eingestellter Geschwindigkeitswert.
        wert: u8,
        /// Eingestellte Fahrtrichtung, sofern bekannt.
        fahrtrichtung: Option<Fahrtrichtung>,
    },
    /// Aktueller Stromzustand eines Streckenabschnitts.
    Streckenabschnitt {
        /// Name des Streckenabschnitts.
        name: StreckenabschnittName,
        /// Ob der Strom eingeschaltet ist.
        fließend: bool,
    },
    /// Aktuelle Richtung einer Weiche.
    Weiche {
        /// Name der Weiche.
        name: WeicheName,
        /// Aktuelle Richtung, sofern bekannt.
        richtung: Option<WeichenStatusRichtung>,
    },
    /// Aktuelles Level eines Kontakts.
    Kontakt {
        /// Name des Kontakts.
        name: String,
        /// Zuletzt gemeldetes elektrisches Level.
        level: Level,
    },
}

/// Vom Modell an die GUI gesendetes Ereignis.
#[derive(Debug, Clone)]
pub enum Ereignis {
    /// Eine Änderung am Anlagenzustand wurde im Modell angewendet.
    Geändert(Änderung),
    /// Eine angeforderte Änderung konnte nicht ausgeführt werden.
    Fehler {
        /// Titel für die Fehlermeldung.
        titel: String,
        /// Beschreibung des Fehlers.
        nachricht: String,
    },
    /// Eine Gerätestatus-Kopie hat sich geändert.
    Status(Status),
    /// Eine laufende Aktion oder ein laufender Plan ist beendet.
    AusführungBeendet {
        /// Kennung der beendeten Ausführung.
        id: AusführungsId,
        /// Ergebnis oder Abbruch der Ausführung.
        ergebnis: Result<(), AusführungsFehler>,
    },
}

/// Hardware-Steuerungen, die beim Laden eines gespeicherten Zustands reserviert werden.
#[derive(Debug, Default)]
pub struct LadenDaten {
    /// Geschwindigkeiten anhand ihres Namens.
    pub geschwindigkeiten: Vec<(GeschwindigkeitName, GeschwindigkeitSerialisiert)>,
    /// Streckenabschnitte mit optionaler zugeordneter Geschwindigkeit.
    pub streckenabschnitte:
        Vec<(StreckenabschnittName, StreckenabschnittSerialisiert, Option<GeschwindigkeitName>)>,
    /// Steuerungen der Gleise anhand ihrer Laufzeit-Id.
    pub gleis_steuerungen: Vec<AnyIdSteuerungSerialisiert>,
}

/// Ergebnis des Reservierens aller Hardware-Steuerungen beim Laden.
#[derive(Debug, Default)]
pub struct LadenErgebnis {
    /// Erfolgreich reservierte Steuerungen und deren initiale Anzeigestatus.
    pub status: Vec<Status>,
    /// Fehler beim Reservieren einzelner Steuerungen.
    pub fehler: Vec<LadenFehlschlag>,
}

/// Eine Steuerung, die beim Laden nicht reserviert werden konnte.
#[derive(Debug)]
pub struct LadenFehlschlag {
    /// Die betroffene Steuerung.
    pub steuerung: LadenSteuerung,
    /// Beschreibung des Fehlers.
    pub meldung: String,
}

/// Identifiziert eine beim Laden verwendete Steuerung.
#[derive(Debug)]
pub enum LadenSteuerung {
    /// Eine Geschwindigkeit.
    Geschwindigkeit(GeschwindigkeitName),
    /// Ein Streckenabschnitt.
    Streckenabschnitt(StreckenabschnittName),
    /// Die Steuerung eines Gleises.
    Gleis(AnyId),
}

/// Befehle an den Modell-Thread.
pub enum Befehl {
    /// Eine neue Geschwindigkeit hinzufügen.
    GeschwindigkeitHinzufügen {
        /// Name der Geschwindigkeitssteuerung.
        name: GeschwindigkeitName,
        /// Zu reservierende Steuerung.
        serialisiert: GeschwindigkeitSerialisiert,
        /// Initial-Status oder Reservierungs-Fehler.
        antwort: Antwort<Result<Status, String>>,
    },
    /// Eine Geschwindigkeit entfernen.
    GeschwindigkeitEntfernen {
        /// Name der zu entfernenden Steuerung.
        name: GeschwindigkeitName,
        /// Ergebnis des Entfernens.
        antwort: Antwort<Result<(), String>>,
    },
    /// Einen neuen Streckenabschnitt hinzufügen.
    StreckenabschnittHinzufügen {
        /// Name des Streckenabschnitts.
        name: StreckenabschnittName,
        /// Zu reservierende Steuerung.
        serialisiert: StreckenabschnittSerialisiert,
        /// Optionale Zuordnung zu einer Geschwindigkeitssteuerung.
        geschwindigkeit: Option<GeschwindigkeitName>,
        /// Initial-Status oder Reservierungs-Fehler.
        antwort: Antwort<Result<Status, String>>,
    },
    /// Einen Streckenabschnitt entfernen.
    StreckenabschnittEntfernen {
        /// Name des zu entfernenden Streckenabschnitts.
        name: StreckenabschnittName,
        /// Ergebnis des Entfernens.
        antwort: Antwort<Result<(), String>>,
    },
    /// Die Steuerung eines Gleises anpassen oder entfernen.
    GleisSteuerung {
        /// Gleis-Id und neue Steuerung beziehungsweise Anforderung zum Entfernen.
        gleis: AnyIdSteuerungSerialisiert,
        /// Initial-Status, sofern eine Steuerung vorhanden ist, oder ein Fehler.
        antwort: Antwort<Result<Option<Status>, String>>,
    },
    /// Ersetze sämtliche registrierten Steuerungen durch den geladenen Zustand.
    Laden {
        /// Hardware-Beschreibungen des bereits im GUI deserialisierten Zustands.
        daten: LadenDaten,
        /// Initial-Status und Reservierungs-Fehler der geladenen Steuerungen.
        antwort: Antwort<LadenErgebnis>,
    },
    /// Eine einzelne Id-basierte Aktion ausführen.
    AktionAusführen {
        /// Kennung für Abschlussmeldung oder Abbruch.
        id: AusführungsId,
        /// Auszuführende Aktion.
        aktion: AktionMitIds,
        /// Einstellungen für die Ausführung.
        einstellungen: Einstellungen,
    },
    /// Einen Id-basierten Plan ausführen.
    PlanAusführen {
        /// Kennung für Abschlussmeldung oder Abbruch.
        id: AusführungsId,
        /// Auszuführender Plan.
        plan: PlanMitIds,
        /// Einstellungen für die Ausführung.
        einstellungen: Einstellungen,
    },
    /// Eine laufende Aktion oder einen laufenden Plan abbrechen.
    Abbrechen(AusführungsId),
}

impl Debug for Befehl {
    fn fmt(&self, formatter: &mut Formatter<'_>) -> fmt::Result {
        match self {
            Befehl::Abbrechen(id) => formatter.debug_tuple("Abbrechen").field(id).finish(),
            Befehl::GeschwindigkeitHinzufügen { name: _, serialisiert: _, antwort: _ }
            | Befehl::GeschwindigkeitEntfernen { name: _, antwort: _ }
            | Befehl::StreckenabschnittHinzufügen {
                name: _,
                serialisiert: _,
                geschwindigkeit: _,
                antwort: _,
            }
            | Befehl::StreckenabschnittEntfernen { name: _, antwort: _ }
            | Befehl::GleisSteuerung { gleis: _, antwort: _ }
            | Befehl::Laden { daten: _, antwort: _ }
            | Befehl::AktionAusführen { id: _, aktion: _, einstellungen: _ }
            | Befehl::PlanAusführen { id: _, plan: _, einstellungen: _ } => {
                formatter.write_str("Befehl(..)")
            },
        }
    }
}

/// Befehle an einen Geräte-Task einer Geschwindigkeit.
#[derive(Debug)]
pub enum GeschwindigkeitBefehl {
    /// Geschwindigkeit einstellen.
    Setzen {
        /// Gewünschter Geschwindigkeitswert.
        wert: u8,
        /// Einstellungen für die Geschwindigkeitssteuerung.
        einstellungen: Einstellungen,
        /// Ergebnis des Einstellens.
        antwort: Antwort<Result<(), String>>,
    },
    /// Fahrtrichtung umdrehen.
    Umdrehen {
        /// Einstellungen und Wartezeiten für den Richtungswechsel.
        einstellungen: Einstellungen,
        /// Ergebnis des Richtungswechsels.
        antwort: Antwort<Result<(), String>>,
    },
    /// Fahrtrichtung einstellen.
    Fahrtrichtung {
        /// Gewünschte Fahrtrichtung.
        neu: Fahrtrichtung,
        /// Einstellungen und Wartezeiten für den Richtungswechsel.
        einstellungen: Einstellungen,
        /// Ergebnis des Einstellens.
        antwort: Antwort<Result<(), String>>,
    },
    /// Gerät aus der Queue entnehmen.
    Entnehmen {
        /// Antwortkanal für das entnommene Gerät.
        antwort: Antwort<Geschwindigkeit>,
    },
}

/// Befehle an einen Geräte-Task eines Streckenabschnitts.
#[derive(Debug)]
pub enum StreckenabschnittBefehl {
    /// Stromzustand einstellen.
    Strom {
        /// Ob der Strom eingeschaltet werden soll.
        fließend: bool,
        /// Ergebnis des Schaltvorgangs.
        antwort: Antwort<Result<(), String>>,
    },
    /// Gerät aus der Queue entnehmen.
    Entnehmen {
        /// Antwortkanal für das entnommene Gerät.
        antwort: Antwort<Streckenabschnitt>,
    },
}

/// Befehle an einen Geräte-Task einer Weiche.
#[derive(Debug)]
pub enum WeicheBefehl<R, W> {
    /// Richtung schalten.
    Schalten {
        /// Gewünschte Richtung.
        richtung: R,
        /// Dauer der Aktivierung des Schaltanschlusses.
        schalten_zeit: Duration,
        /// Ergebnis des Schaltvorgangs.
        antwort: Antwort<Result<(), String>>,
    },
    /// Gerät aus der Queue entnehmen.
    Entnehmen {
        /// Antwortkanal für das entnommene Gerät.
        antwort: Antwort<W>,
    },
}

/// Befehle an einen Geräte-Task eines Kontakts.
#[derive(Debug)]
pub enum KontaktBefehl {
    /// Auf einen passenden Trigger warten.
    Warten {
        /// Antwortkanal für das auslösende Level.
        antwort: Antwort<Level>,
    },
    /// Interrupt hat ein neues Level gemeldet.
    Ausgelöst(Level),
    /// Kontakt aus der Queue entnehmen.
    Entnehmen {
        /// Antwortkanal für den entnommenen Kontakt.
        antwort: Antwort<Kontakt>,
    },
}

/// Registry für Geräte-Sender. Die Einträge besitzen keine Geräte-Handles.
#[derive(Debug)]
enum WeicheSender {
    /// Sender für eine gerade [`Weiche`].
    Gerade(Sender<WeicheBefehl<GeradeWeichenRichtung, GeradeWeiche>>),
    /// Sender für eine [`KurvenWeiche`].
    Kurve(Sender<WeicheBefehl<KurvenWeichenRichtung, KurvenWeiche>>),
    /// Sender für eine [`DreiwegeWeiche`].
    Dreiwege(Sender<WeicheBefehl<DreiwegeWeichenRichtung, DreiwegeWeiche>>),
}

/// Vom Modell-Thread verwaltete Befehls-Sender der Geräte.
#[derive(Debug, Default)]
struct Registry {
    /// Geschwindigkeiten anhand ihres Namens.
    geschwindigkeiten: HashMap<GeschwindigkeitName, Sender<GeschwindigkeitBefehl>>,
    /// Streckenabschnitte anhand ihres Namens.
    streckenabschnitte: HashMap<StreckenabschnittName, Sender<StreckenabschnittBefehl>>,
    /// Weichen anhand ihrer Gleis-Id.
    weichen: HashMap<AnyId, WeicheSender>,
    /// Kontakte anhand ihrer Gleis-Id.
    kontakte: HashMap<AnyId, Sender<KontaktBefehl>>,
}

/// Eine synchrone Änderung oder Abfrage der ausschließlich von der Modell-Schleife
/// besessenen Registry.
pub(crate) type RegistryOperation = Box<dyn FnOnce(&mut Registry) + 'static>;

/// Nachricht an den Registry-Eigentümer.
pub(crate) struct RegistryRequest(RegistryOperation);

/// Asynchroner Zugriff auf die von der Modell-Schleife besessene Registry.
#[derive(Clone)]
pub(crate) struct RegistryHandle(Sender<RegistryRequest>);

impl RegistryHandle {
    /// Führe eine kurze synchrone Operation im Eigentümer-Thread aus.
    pub(crate) async fn with<T: 'static>(
        &self,
        operation: impl FnOnce(&mut Registry) -> T + 'static,
    ) -> Result<T, ()> {
        let (sender, receiver) = channel::bounded(1);
        self.0
            .send(RegistryRequest(Box::new(move |registry| {
                let _ = sender.try_send(operation(registry));
            })))
            .await
            .map_err(|_fehler| ())?;
        receiver.recv().await.map_err(|_fehler| ())
    }
}

/// Verbindung zur laufenden Modell-Thread-Schleife.
pub struct ModellHandle {
    /// Kanal für Befehle an den Modell-Thread.
    sender: Sender<Befehl>,
    /// Thread, der beim Freigeben des Handles beendet wird.
    thread: Option<JoinHandle<()>>,
}

impl Debug for ModellHandle {
    fn fmt(&self, formatter: &mut Formatter<'_>) -> fmt::Result {
        formatter
            .debug_struct("ModellHandle")
            .field("offen", &!self.sender.is_closed())
            .finish_non_exhaustive()
    }
}

impl ModellHandle {
    /// Sende einen Befehl, ohne auf den Empfänger zu warten.
    ///
    /// # Errors
    /// Gibt den Befehl zurück, wenn der Kanal voll oder geschlossen ist.
    pub fn try_send(&self, befehl: Befehl) -> Result<(), channel::TrySendError<Befehl>> {
        self.sender.try_send(befehl)
    }

    /// Teste, ob die Modell-Schleife erreichbar ist.
    #[must_use]
    pub fn ist_offen(&self) -> bool {
        !self.sender.is_closed()
    }
}

impl Drop for ModellHandle {
    fn drop(&mut self) {
        let _ = self.sender.close();
        if let Some(thread) = self.thread.take() {
            let _ = thread.join();
        }
    }
}

/// Modell-Thread-Fassade.
#[derive(Debug, Clone, Copy)]
pub struct Modell;

impl Modell {
    /// Starte den Modell-Thread und gib das Handle zurück.
    ///
    /// `zugtyp` bestimmt den initialen Zustand der Modellanlage.
    /// `gui_sender` sollte zu einem unbegrenzten Kanal gehören: Nachrichten werden
    /// nicht blockierend gesendet und bei einem vollen Kanal verworfen.
    ///
    /// ## Panics
    ///
    /// Panics, wenn der Modell-Thread nicht gestartet werden kann.
    pub fn starten<Nachricht>(
        lager: Arc<RwLock<Lager>>,
        zugtyp: Zugtyp,
        gui_sender: Sender<Nachricht>,
    ) -> ModellHandle
    where
        Nachricht: From<Ereignis> + Send + 'static,
    {
        let (sender, receiver) = channel::unbounded::<Befehl>();
        let mut handle = ModellHandle { sender: sender.clone(), thread: None };

        let thread = thread::Builder::new()
            .name("modell-thread".to_owned())
            .spawn(move || {
                let executor = Rc::new(LocalExecutor::new());
                smol::block_on(executor.run(modell_schleife(
                    receiver,
                    lager,
                    zugtyp,
                    gui_sender,
                    Rc::clone(&executor),
                )));
            })
            .expect("Modell-Thread konnte nicht gestartet werden");

        handle.thread = Some(thread);
        handle
    }
}
