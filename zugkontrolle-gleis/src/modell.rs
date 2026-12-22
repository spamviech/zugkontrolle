//! Besitz und Ausführung der Hardware über einen eigenen Modell-Thread.

use std::{
    collections::HashMap,
    fmt::{Debug, Formatter},
    rc::Rc,
    cell::RefCell,
    sync::{Arc, mpsc::Sender},
};

use parking_lot::RwLock;
use smol::{channel, LocalExecutor};
use zugkontrolle_anschluss::{Lager, OutputAnschluss};
use zugkontrolle_anschluss::level::Level;

use crate::{
    id::AnyIdSteuerungSerialisiert,
    steuerung::{
        geschwindigkeit::{
            Fahrtrichtung, Geschwindigkeit, GeschwindigkeitSerialisiert,
            Name as GeschwindigkeitName,
        },
        plan::{Einstellungen, PlanMitIds, AktionMitIds},
        streckenabschnitt::{Name as StreckenabschnittName, Streckenabschnitt, StreckenabschnittSerialisiert},
        weiche::Name as WeicheName,
    },
};

/// Antwort auf einen [`Befehl`] oder Geräte-Befehl.
pub struct Antwort<T> {
    sender: channel::Sender<T>,
}

impl<T> Antwort<T> {
    /// Erzeuge eine neue Antwort.
    pub fn neu() -> (channel::Receiver<T>, Self) {
        let (sender, receiver) = channel::bounded(1);
        (receiver, Self { sender })
    }

    /// Sende die Antwort.
    pub fn beantworten(self, wert: T) -> Result<(), T> {
        self.sender.try_send(wert).map_err(|fehler| fehler.into_inner())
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

/// Fehler beim Ausführen einer Aktion oder eines Plans.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum AusführungsFehler {
    /// Die angegebene Aktion oder Steuerung wurde nicht gefunden.
    NichtGefunden,
    /// Eine Aktion wurde abgebrochen.
    Abgebrochen,
}

/// Kopierter Anzeigestatus eines Geräts.
#[derive(Debug, Clone, PartialEq)]
pub enum Status {
    /// Aktuelle Geschwindigkeit und Fahrtrichtung.
    Geschwindigkeit {
        name: GeschwindigkeitName,
        wert: u8,
        fahrtrichtung: Option<Fahrtrichtung>,
    },
    /// Aktueller Stromzustand eines Streckenabschnitts.
    Streckenabschnitt { name: StreckenabschnittName, fließend: bool },
    /// Aktuelle Richtung einer Weiche.
    Weiche { name: WeicheName, richtung: String },
    /// Aktuelles Level eines Kontakts.
    Kontakt { name: String, level: Level },
}

/// Vom Modell an die GUI gesendetes Ereignis.
#[derive(Debug, Clone)]
pub enum Ereignis {
    /// Eine Gerätestatus-Kopie hat sich geändert.
    Status(Status),
    /// Eine laufende Aktion oder ein laufender Plan ist beendet.
    AusführungBeendet {
        id: AusführungsId,
        ergebnis: Result<(), AusführungsFehler>,
    },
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
    StreckenabschnittEntfernen {
        name: StreckenabschnittName,
        antwort: Antwort<Result<(), String>>,
    },
    /// Die Steuerung eines Gleises anpassen oder entfernen.
    GleisSteuerung {
        gleis: AnyIdSteuerungSerialisiert,
        antwort: Antwort<Result<Status, String>>,
    },
    /// Eine einzelne Id-basierte Aktion ausführen.
    AktionAusführen {
        id: AusführungsId,
        aktion: AktionMitIds,
        einstellungen: Einstellungen,
    },
    /// Einen Id-basierten Plan ausführen.
    PlanAusführen {
        id: AusführungsId,
        plan: PlanMitIds,
        einstellungen: Einstellungen,
    },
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
    Fahrtrichtung { neu: Fahrtrichtung, einstellungen: Einstellungen, antwort: Antwort<Result<(), String>> },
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
pub enum WeicheBefehl<R> {
    /// Richtung schalten.
    Schalten { richtung: R, schalten_zeit: std::time::Duration, antwort: Antwort<Result<(), String>> },
    /// Gerät aus der Queue entnehmen.
    Entnehmen { antwort: channel::Receiver<R> },
}

/// Befehle an einen Geräte-Task eines Kontakts.
pub enum KontaktBefehl {
    /// Auf einen passenden Trigger warten.
    Warten { antwort: Antwort<Level> },
    /// Interrupt hat ein neues Level gemeldet.
    Ausgelöst(Level),
    /// Anschluss aus der Queue entnehmen.
    Entnehmen { antwort: Antwort<OutputAnschluss> },
}

/// Registry für Geräte-Sender. Die Einträge besitzen keine Gerätehandles.
#[derive(Debug, Default)]
struct Registry {
    geschwindigkeiten: HashMap<GeschwindigkeitName, channel::Sender<GeschwindigkeitBefehl>>,
    streckenabschnitte: HashMap<StreckenabschnittName, channel::Sender<StreckenabschnittBefehl>>,
}

/// Verbindung zur laufenden Modell-Thread-Schleife.
pub struct ModellHandle {
    sender: channel::Sender<Befehl>,
    thread: Option<std::thread::JoinHandle<()>>,
}

impl Debug for ModellHandle {
    fn fmt(&self, formatter: &mut Formatter<'_>) -> std::fmt::Result {
        formatter
            .debug_struct("ModellHandle")
            .field("offen", &!self.sender.is_closed())
            .finish()
    }
}

impl ModellHandle {
    /// Sende einen Befehl, ohne auf den Empfänger zu warten.
    pub fn try_send(&self, befehl: Befehl) -> Result<(), channel::TrySendError<Befehl>> {
        self.sender.try_send(befehl)
    }

    /// Teste, ob die Modell-Schleife erreichbar ist.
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
                let _lager = lager;
                let _gui_sender = gui_sender;
                let executor = Rc::new(LocalExecutor::new());
                let registry = Rc::new(RefCell::new(Registry::default()));
                let tasks: Rc<RefCell<HashMap<AusführungsId, smol::Task<()>>>> =
                    Rc::new(RefCell::new(HashMap::new()));
                let executor_run = executor.clone();
                smol::block_on(executor_run.run(async move {
                    let _registry = registry.clone();
                    let tasks = tasks.clone();
                    while let Ok(befehl) = receiver.recv().await {
                        match befehl {
                            Befehl::Abbrechen(id) => {
                                if let Some(task) = tasks.borrow_mut().remove(&id) {
                                    drop(task);
                                }
                            },
                            Befehl::AktionAusführen { id, .. }
                            | Befehl::PlanAusführen { id, .. } => {
                                let task = executor.spawn(async move {
                                    let _ = id;
                                });
                                let _ = tasks.borrow_mut().insert(id, task);
                            },
                            _ => {},
                        }
                    }
                }));
            })
            .expect("Modell-Thread konnte nicht gestartet werden");

        handle.thread = Some(thread);
        handle
    }
}
