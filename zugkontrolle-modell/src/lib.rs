//! Besitz und Ausführung der Hardware über einen eigenen Modell-Thread.
//!
//! Der Modell-Thread besitzt die registrierten Geräte, führt Befehle als Geräte-Tasks aus und
//! meldet Status- und Ausführungsereignisse an die GUI. Die GUI sendet [`Befehl`]e über
//! [`ModellHandle`] und hält eine davon unabhängige Statuskopie.

use std::{
    collections::HashMap,
    fmt::{Debug, Formatter},
    future::Future,
    pin::Pin,
    sync::Arc,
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
};

#[path = "modell/aktionen.rs"]
pub mod aktionen;
#[path = "modell/lebenszyklus.rs"]
pub mod lebenszyklus;

#[cfg(test)]
#[path = "modell/test.rs"]
mod test;

use lebenszyklus::modell_schleife;
#[path = "modell/geräte.rs"]
mod geräte;
use geräte::{
    starte_geschwindigkeit_task, starte_kontakt_task, starte_streckenabschnitt_task,
    starte_weiche_task,
};

/// Antwort auf einen [`Befehl`] oder Geräte-Befehl.
pub struct Antwort<T> {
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
    fn fmt(&self, formatter: &mut Formatter<'_>) -> std::fmt::Result {
        formatter.debug_struct("Antwort").finish_non_exhaustive()
    }
}

/// Eindeutige Id einer laufenden Aktion oder eines laufenden Plans.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct AusführungsId(pub u64);

/// Fehler beim Ausführen einer Geräte-Aktion.
#[derive(Debug, Clone, PartialEq, Eq)]
enum AktionsFehler {
    NameUnbekannt,
    GleisNichtGefunden,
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
    Aktion { index: usize, fehler: String },
}

/// Kopierter Anzeigestatus eines Geräts.
#[derive(Debug, Clone, PartialEq)]
pub enum Status {
    /// Aktuelle Geschwindigkeit und Fahrtrichtung.
    Geschwindigkeit { name: GeschwindigkeitName, wert: u8, fahrtrichtung: Option<Fahrtrichtung> },
    /// Aktueller Stromzustand eines Streckenabschnitts.
    Streckenabschnitt { name: StreckenabschnittName, fließend: bool },
    /// Aktuelle Richtung einer Weiche.
    Weiche { name: WeicheName, richtung: Option<WeichenStatusRichtung> },
    /// Aktuelles Level eines Kontakts.
    Kontakt { name: String, level: Level },
}

/// Vom Modell an die GUI gesendetes Ereignis.
#[derive(Debug, Clone)]
pub enum Ereignis {
    /// Eine Gerätestatus-Kopie hat sich geändert.
    Status(Status),
    /// Eine laufende Aktion oder ein laufender Plan ist beendet.
    AusführungBeendet { id: AusführungsId, ergebnis: Result<(), AusführungsFehler> },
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
    pub fehler: Vec<String>,
}

/// Befehle an den Modell-Thread.
pub enum Befehl {
    /// Eine neue Geschwindigkeit hinzufügen.
    GeschwindigkeitHinzufügen {
        name: GeschwindigkeitName,
        serialisiert: GeschwindigkeitSerialisiert,
        antwort: Antwort<Result<Status, String>>,
    },
    /// Eine Geschwindigkeit entfernen.
    GeschwindigkeitEntfernen { name: GeschwindigkeitName, antwort: Antwort<Result<(), String>> },
    /// Einen neuen Streckenabschnitt hinzufügen.
    StreckenabschnittHinzufügen {
        name: StreckenabschnittName,
        serialisiert: StreckenabschnittSerialisiert,
        geschwindigkeit: Option<GeschwindigkeitName>,
        antwort: Antwort<Result<Status, String>>,
    },
    /// Einen Streckenabschnitt entfernen.
    StreckenabschnittEntfernen { name: StreckenabschnittName, antwort: Antwort<Result<(), String>> },
    /// Die Steuerung eines Gleises anpassen oder entfernen.
    GleisSteuerung {
        gleis: AnyIdSteuerungSerialisiert,
        antwort: Antwort<Result<Option<Status>, String>>,
    },
    /// Ersetze sämtliche registrierten Steuerungen durch den geladenen Zustand.
    Laden {
        /// Hardware-Beschreibungen des bereits im GUI deserialisierten Zustands.
        daten: LadenDaten,
        /// Initialstatus und Reservierungsfehler der geladenen Steuerungen.
        antwort: Antwort<LadenErgebnis>,
    },
    /// Eine einzelne Id-basierte Aktion ausführen.
    AktionAusführen { id: AusführungsId, aktion: AktionMitIds, einstellungen: Einstellungen },
    /// Einen Id-basierten Plan ausführen.
    PlanAusführen { id: AusführungsId, plan: PlanMitIds, einstellungen: Einstellungen },
    /// Eine laufende Aktion oder einen laufenden Plan abbrechen.
    Abbrechen(AusführungsId),
}

impl Debug for Befehl {
    fn fmt(&self, formatter: &mut Formatter<'_>) -> std::fmt::Result {
        match self {
            Befehl::Abbrechen(id) => formatter.debug_tuple("Abbrechen").field(id).finish(),
            _ => formatter.write_str("Befehl(..)"),
        }
    }
}

/// Befehle an einen Geräte-Task einer Geschwindigkeit.
pub enum GeschwindigkeitBefehl {
    /// Geschwindigkeit einstellen.
    Setzen { wert: u8, einstellungen: Einstellungen, antwort: Antwort<Result<(), String>> },
    /// Fahrtrichtung umdrehen.
    Umdrehen { einstellungen: Einstellungen, antwort: Antwort<Result<(), String>> },
    /// Fahrtrichtung einstellen.
    Fahrtrichtung {
        neu: Fahrtrichtung,
        einstellungen: Einstellungen,
        antwort: Antwort<Result<(), String>>,
    },
    /// Gerät aus der Queue entnehmen.
    Entnehmen { antwort: Antwort<Geschwindigkeit> },
}

/// Befehle an einen Geräte-Task eines Streckenabschnitts.
pub enum StreckenabschnittBefehl {
    /// Stromzustand einstellen.
    Strom { fließend: bool, antwort: Antwort<Result<(), String>> },
    /// Gerät aus der Queue entnehmen.
    Entnehmen { antwort: Antwort<Streckenabschnitt> },
}

/// Befehle an einen Geräte-Task einer Weiche.
pub enum WeicheBefehl<R, W> {
    /// Richtung schalten.
    Schalten {
        richtung: R,
        schalten_zeit: std::time::Duration,
        antwort: Antwort<Result<(), String>>,
    },
    /// Gerät aus der Queue entnehmen.
    Entnehmen { antwort: Antwort<W> },
}

/// Befehle an einen Geräte-Task eines Kontakts.
pub enum KontaktBefehl {
    /// Auf einen passenden Trigger warten.
    Warten { antwort: Antwort<Level> },
    /// Interrupt hat ein neues Level gemeldet.
    Ausgelöst(Level),
    /// Kontakt aus der Queue entnehmen.
    Entnehmen { antwort: Antwort<Kontakt> },
}

/// Registry für Geräte-Sender. Die Einträge besitzen keine Gerätehandles.
#[derive(Debug)]
enum WeicheSender {
    Gerade(Sender<WeicheBefehl<zugkontrolle_gleis::weiche::gerade::Richtung, GeradeWeiche>>),
    Kurve(Sender<WeicheBefehl<zugkontrolle_gleis::weiche::kurve::Richtung, KurvenWeiche>>),
    Dreiwege(Sender<WeicheBefehl<zugkontrolle_gleis::weiche::dreiwege::Richtung, DreiwegeWeiche>>),
}

#[derive(Debug, Default)]
struct Registry {
    geschwindigkeiten: HashMap<GeschwindigkeitName, Sender<GeschwindigkeitBefehl>>,
    streckenabschnitte: HashMap<StreckenabschnittName, Sender<StreckenabschnittBefehl>>,
    weichen: HashMap<AnyId, WeicheSender>,
    kontakte: HashMap<AnyId, Sender<KontaktBefehl>>,
}

/// Eine synchrone Änderung oder Abfrage der ausschließlich von der Modell-Schleife
/// besessenen Registry.
pub(crate) type RegistryOperation = Box<dyn FnOnce(&mut Registry) + 'static>;

/// Nachricht an den Registry-Eigentümer.
pub(crate) struct RegistryRequest(pub(crate) RegistryOperation);

/// Asynchroner Zugriff auf die von der Modell-Schleife besessene Registry.
#[derive(Clone)]
pub(crate) struct RegistryHandle(pub(crate) Sender<RegistryRequest>);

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
            .map_err(|_| ())?;
        receiver.recv().await.map_err(|_| ())
    }
}

/// Verbindung zur laufenden Modell-Thread-Schleife.
pub struct ModellHandle {
    sender: Sender<Befehl>,
    thread: Option<std::thread::JoinHandle<()>>,
}

impl Debug for ModellHandle {
    fn fmt(&self, formatter: &mut Formatter<'_>) -> std::fmt::Result {
        formatter.debug_struct("ModellHandle").field("offen", &!self.sender.is_closed()).finish()
    }
}

impl ModellHandle {
    /// Sende einen Befehl, ohne auf den Empfänger zu warten.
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
#[derive(Debug)]
pub struct Modell;

impl Modell {
    /// Starte den Modell-Thread und gib das Handle zurück.
    ///
    /// `gui_sender` sollte zu einem unbegrenzten Kanal gehören: Nachrichten werden
    /// nicht blockierend gesendet und bei einem vollen Kanal verworfen.
    pub fn starten<Nachricht: Send + 'static>(
        lager: Arc<RwLock<Lager>>,
        gui_sender: Sender<Nachricht>,
    ) -> ModellHandle
    where
        Nachricht: From<Ereignis>,
    {
        let (sender, receiver) = channel::unbounded::<Befehl>();
        let mut handle = ModellHandle { sender: sender.clone(), thread: None };

        let thread = std::thread::Builder::new()
            .name("modell-thread".to_owned())
            .spawn(move || {
                let executor = Arc::new(LocalExecutor::new());
                smol::block_on(executor.run(modell_schleife(
                    receiver,
                    lager,
                    gui_sender,
                    executor.clone(),
                )));
            })
            .expect("Modell-Thread konnte nicht gestartet werden");

        handle.thread = Some(thread);
        handle
    }
}
