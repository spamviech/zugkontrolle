//! Besitz und Ausführung der Hardware über einen eigenen Modell-Thread.

use std::{
    cell::RefCell,
    collections::HashMap,
    fmt::{Debug, Formatter},
    future::Future,
    pin::Pin,
    rc::Rc,
    sync::{Arc, mpsc::Sender},
};

use parking_lot::RwLock;
use smol::{LocalExecutor, Timer, channel};
use zugkontrolle_anschluss::level::Level;
use zugkontrolle_anschluss::{
    Lager,
    de_serialisieren::{Anschlüsse, Ergebnis, Reserviere, Serialisiere},
    polarität::Fließend,
};

use crate::{
    id::{AnyId, AnyIdSteuerungSerialisiert},
    steuerung::{
        geschwindigkeit::{
            Fahrtrichtung, Geschwindigkeit, GeschwindigkeitSerialisiert,
            Name as GeschwindigkeitName,
        },
        kontakt::{Kontakt, MitKontakt},
        plan::{
            AktionEnum, AktionGeschwindigkeit, AktionMitIds, AktionSchalten,
            AktionStreckenabschnitt, AktionWarten, AnyAktionSchalten, DreiwegeWeiche,
            Einstellungen, GeradeWeiche, GeradeWeicheId, KontaktId, KurvenWeiche, PlanEnum,
            PlanMitIds,
        },
        streckenabschnitt::{
            Name as StreckenabschnittName, Streckenabschnitt, StreckenabschnittSerialisiert,
        },
        weiche::Name as WeicheName,
        weiche::{Steuerung as WeichenSteuerung, Weiche},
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
    AusführungBeendet { id: AusführungsId, ergebnis: Result<(), AusführungsFehler> },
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
    GleisSteuerung { gleis: AnyIdSteuerungSerialisiert, antwort: Antwort<Result<Status, String>> },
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
    Gerade(channel::Sender<WeicheBefehl<crate::weiche::gerade::Richtung, GeradeWeiche>>),
    Kurve(channel::Sender<WeicheBefehl<crate::weiche::kurve::Richtung, KurvenWeiche>>),
    Dreiwege(channel::Sender<WeicheBefehl<crate::weiche::dreiwege::Richtung, DreiwegeWeiche>>),
}

#[derive(Debug, Default)]
struct Registry {
    geschwindigkeiten: HashMap<GeschwindigkeitName, channel::Sender<GeschwindigkeitBefehl>>,
    streckenabschnitte: HashMap<StreckenabschnittName, channel::Sender<StreckenabschnittBefehl>>,
    weichen: HashMap<AnyId, WeicheSender>,
    kontakte: HashMap<AnyId, channel::Sender<KontaktBefehl>>,
}

/// Sende ein Gerätestatus-Ereignis an die GUI.
fn status_senden<Nachricht: From<Ereignis>>(sender: &Sender<Nachricht>, status: Status) {
    if let Err(fehler) = sender.send(Ereignis::Status(status).into()) {
        log::debug!("Kein GUI-Empfänger für Modellstatus: {fehler}");
    }
}

/// Aktueller Anzeigestatus einer Geschwindigkeit.
fn geschwindigkeit_status(name: &GeschwindigkeitName, gerät: &Geschwindigkeit) -> Status {
    Status::Geschwindigkeit {
        name: name.clone(),
        wert: gerät.aktuelle_geschwindigkeit(),
        fahrtrichtung: gerät.aktuelle_fahrtrichtung(),
    }
}

/// Führe einen mehrstufigen Geschwindigkeits-Richtungswechsel im Geräte-Task aus.
async fn geschwindigkeit_richtung_ändern<Nachricht: From<Ereignis>>(
    name: &GeschwindigkeitName,
    gerät: &mut Geschwindigkeit,
    ziel: Option<Fahrtrichtung>,
    einstellungen: &Einstellungen,
    gui_sender: &Sender<Nachricht>,
) -> Result<(), String> {
    gerät
        .geschwindigkeit(
            0,
            einstellungen.pwm_frequenz,
            einstellungen.verhältnis_fahrspannung_überspannung,
        )
        .map_err(|fehler| format!("{fehler:?}"))?;
    status_senden(gui_sender, geschwindigkeit_status(name, gerät));
    Timer::after(einstellungen.stopp_zeit).await;

    let mittelleiter =
        matches!(&gerät.leiter, crate::steuerung::geschwindigkeit::Leiter::Mittelleiter(_));
    match &mut gerät.leiter {
        crate::steuerung::geschwindigkeit::Leiter::Mittelleiter(gerät) => gerät
            .umdrehen_aktivieren(
                einstellungen.pwm_frequenz,
                einstellungen.verhältnis_fahrspannung_überspannung,
            )
            .map_err(|fehler| format!("{fehler:?}"))?,
        crate::steuerung::geschwindigkeit::Leiter::Zweileiter(gerät) => {
            if let Some(fahrtrichtung) = ziel {
                gerät.fahrtrichtung_einstellen(fahrtrichtung)
            } else {
                gerät.fahrtrichtung_umschalten()
            }
            .map_err(|fehler| format!("{fehler:?}"))?;
        },
    }
    status_senden(gui_sender, geschwindigkeit_status(name, gerät));
    if mittelleiter {
        Timer::after(einstellungen.umdrehen_zeit).await;
        if let crate::steuerung::geschwindigkeit::Leiter::Mittelleiter(gerät) = &mut gerät.leiter
        {
            gerät.umdrehen_deaktivieren().map_err(|fehler| format!("{fehler:?}"))?;
        }
        status_senden(gui_sender, geschwindigkeit_status(name, gerät));
    }
    Ok(())
}

/// Geräte-Task für eine Geschwindigkeit.
async fn geschwindigkeit_task<Nachricht: From<Ereignis>>(
    name: GeschwindigkeitName,
    mut gerät: Geschwindigkeit,
    empfänger: channel::Receiver<GeschwindigkeitBefehl>,
    gui_sender: Sender<Nachricht>,
) {
    while let Ok(befehl) = empfänger.recv().await {
        match befehl {
            GeschwindigkeitBefehl::Setzen { wert, einstellungen, antwort } => {
                if antwort.ist_geschlossen() {
                    continue;
                }
                let ergebnis = gerät
                    .geschwindigkeit(
                        wert,
                        einstellungen.pwm_frequenz,
                        einstellungen.verhältnis_fahrspannung_überspannung,
                    )
                    .map_err(|fehler| format!("{fehler:?}"));
                if ergebnis.is_ok() {
                    status_senden(&gui_sender, geschwindigkeit_status(&name, &gerät));
                }
                let _ = antwort.beantworten(ergebnis);
            },
            GeschwindigkeitBefehl::Umdrehen { einstellungen, antwort } => {
                if antwort.ist_geschlossen() {
                    continue;
                }
                let ergebnis = geschwindigkeit_richtung_ändern(
                    &name,
                    &mut gerät,
                    None,
                    &einstellungen,
                    &gui_sender,
                )
                .await;
                let _ = antwort.beantworten(ergebnis);
            },
            GeschwindigkeitBefehl::Fahrtrichtung { neu, einstellungen, antwort } => {
                if antwort.ist_geschlossen() {
                    continue;
                }
                let ergebnis = geschwindigkeit_richtung_ändern(
                    &name,
                    &mut gerät,
                    Some(neu),
                    &einstellungen,
                    &gui_sender,
                )
                .await;
                let _ = antwort.beantworten(ergebnis);
            },
            GeschwindigkeitBefehl::Entnehmen { antwort } => {
                let _ = antwort.beantworten(gerät);
                break;
            },
        }
    }
}

/// Geräte-Task für einen Streckenabschnitt.
async fn streckenabschnitt_task<Nachricht: From<Ereignis>>(
    name: StreckenabschnittName,
    mut gerät: Streckenabschnitt,
    empfänger: channel::Receiver<StreckenabschnittBefehl>,
    gui_sender: Sender<Nachricht>,
) {
    while let Ok(befehl) = empfänger.recv().await {
        match befehl {
            StreckenabschnittBefehl::Strom { fließend, antwort } => {
                if antwort.ist_geschlossen() {
                    continue;
                }
                let ergebnis = gerät
                    .strom(if fließend { Fließend::Fließend } else { Fließend::Gesperrt })
                    .map_err(|fehler| format!("{fehler:?}"));
                if ergebnis.is_ok() {
                    status_senden(
                        &gui_sender,
                        Status::Streckenabschnitt { name: name.clone(), fließend },
                    );
                }
                let _ = antwort.beantworten(ergebnis);
            },
            StreckenabschnittBefehl::Entnehmen { antwort } => {
                let _ = antwort.beantworten(gerät);
                break;
            },
        }
    }
}

/// Geräte-Task für eine Weiche. Mehrstufiges Schalten wird vom Actor abgeschlossen,
/// auch wenn der Plan, der den Befehl gesendet hat, währenddessen abgebrochen wird.
async fn weiche_task<Nachricht, T, R, A>(
    name: WeicheName,
    mut gerät: Weiche<T, A>,
    empfänger: channel::Receiver<WeicheBefehl<R, Weiche<T, A>>>,
    gui_sender: Sender<Nachricht>,
) where
    Nachricht: From<Ereignis>,
    T: WeichenSteuerung<R> + Clone + Debug,
    R: Clone + Debug,
    A: zugkontrolle_typen::nachschlagen::Nachschlagen<R, zugkontrolle_anschluss::OutputAnschluss>,
{
    while let Ok(befehl) = empfänger.recv().await {
        match befehl {
            WeicheBefehl::Schalten { richtung, schalten_zeit, antwort } => {
                if antwort.ist_geschlossen() {
                    continue;
                }
                let zurücksetzen = match gerät.schalten_start(richtung.clone()) {
                    Ok(zurücksetzen) => zurücksetzen,
                    Err(fehler) => {
                        let _ = antwort.beantworten(Err(format!("{fehler:?}")));
                        continue;
                    },
                };
                status_senden(
                    &gui_sender,
                    Status::Weiche { name: name.clone(), richtung: format!("{richtung:?}") },
                );
                Timer::after(schalten_zeit).await;
                let ergebnis = gerät
                    .schalten_ende(&richtung, zurücksetzen)
                    .map_err(|fehler| format!("{fehler:?}"));
                if ergebnis.is_err() {
                    status_senden(
                        &gui_sender,
                        Status::Weiche {
                            name: name.clone(),
                            richtung: format!("{:?}", gerät.richtung()),
                        },
                    );
                }
                let _ = antwort.beantworten(ergebnis);
            },
            WeicheBefehl::Entnehmen { antwort } => {
                let _ = antwort.beantworten(gerät);
                break;
            },
        }
    }
}

/// Geräte-Task für einen Kontakt; Interrupt-Callbacks legen nur Nachrichten in die Queue.
async fn kontakt_task<Nachricht: From<Ereignis>>(
    mut gerät: Kontakt,
    empfänger: channel::Receiver<KontaktBefehl>,
    gui_sender: Sender<Nachricht>,
) {
    let (_, trigger) = gerät
        .aktuelles_level_und_trigger()
        .unwrap_or((None, zugkontrolle_anschluss::trigger::Trigger::Disabled));
    let mut waiter: Vec<Antwort<Level>> = Vec::new();
    while let Ok(befehl) = empfänger.recv().await {
        match befehl {
            KontaktBefehl::Warten { antwort } => {
                if !antwort.ist_geschlossen() {
                    waiter.push(antwort);
                }
            },
            KontaktBefehl::Ausgelöst(level) => {
                let name = gerät.name().0.clone();
                gerät.setze_level(Some(level));
                status_senden(&gui_sender, Status::Kontakt { name, level });
                let passend = match trigger {
                    zugkontrolle_anschluss::trigger::Trigger::Disabled => false,
                    zugkontrolle_anschluss::trigger::Trigger::RisingEdge => level == Level::High,
                    zugkontrolle_anschluss::trigger::Trigger::FallingEdge => level == Level::Low,
                    zugkontrolle_anschluss::trigger::Trigger::Both => true,
                };
                if passend {
                    for antwort in waiter.drain(..) {
                        if !antwort.ist_geschlossen() {
                            let _ = antwort.beantworten(level);
                        }
                    }
                }
            },
            KontaktBefehl::Entnehmen { antwort } => {
                let _ = antwort.beantworten(gerät);
                break;
            },
        }
    }
}

/// Starte einen Geschwindigkeits-Actor und erhalte seine Befehls-Queue.
fn starte_geschwindigkeit_task<Nachricht: From<Ereignis> + 'static>(
    executor: &LocalExecutor<'_>,
    name: GeschwindigkeitName,
    gerät: Geschwindigkeit,
    gui_sender: Sender<Nachricht>,
) -> channel::Sender<GeschwindigkeitBefehl> {
    let (sender, empfänger) = channel::unbounded();
    executor.spawn(geschwindigkeit_task(name, gerät, empfänger, gui_sender)).detach();
    sender
}

/// Starte einen Streckenabschnitt-Actor und erhalte seine Befehls-Queue.
fn starte_streckenabschnitt_task<Nachricht: From<Ereignis> + 'static>(
    executor: &LocalExecutor<'_>,
    name: StreckenabschnittName,
    gerät: Streckenabschnitt,
    gui_sender: Sender<Nachricht>,
) -> channel::Sender<StreckenabschnittBefehl> {
    let (sender, empfänger) = channel::unbounded();
    executor.spawn(streckenabschnitt_task(name, gerät, empfänger, gui_sender)).detach();
    sender
}

/// Starte einen Weichen-Actor und erhalte seine Befehls-Queue.
fn starte_weiche_task<Nachricht, T, R, A>(
    executor: &LocalExecutor<'_>,
    name: WeicheName,
    gerät: Weiche<T, A>,
    gui_sender: Sender<Nachricht>,
) -> channel::Sender<WeicheBefehl<R, Weiche<T, A>>>
where
    Nachricht: From<Ereignis> + 'static,
    T: WeichenSteuerung<R> + Clone + Debug + 'static,
    R: Clone + Debug + 'static,
    A: zugkontrolle_typen::nachschlagen::Nachschlagen<R, zugkontrolle_anschluss::OutputAnschluss>
        + 'static,
{
    let (sender, empfänger) = channel::unbounded();
    executor.spawn(weiche_task(name, gerät, empfänger, gui_sender)).detach();
    sender
}

/// Starte einen Kontakt-Actor und erhalte seine Befehls-Queue.
fn starte_kontakt_task<Nachricht: From<Ereignis> + 'static>(
    executor: &LocalExecutor<'_>,
    gerät: Kontakt,
    gui_sender: Sender<Nachricht>,
) -> channel::Sender<KontaktBefehl> {
    let (sender, empfänger) = channel::unbounded();
    executor.spawn(kontakt_task(gerät, empfänger, gui_sender)).detach();
    sender
}

/// Sende einen Geräte-Befehl und warte auf seine Antwort.
async fn befehl_senden<T>(
    sender: &channel::Sender<T>,
    erzeuge_befehl: impl FnOnce(Antwort<Result<(), String>>) -> T,
) -> Result<(), String> {
    let (empfänger, antwort) = Antwort::neu();
    sender
        .send(erzeuge_befehl(antwort))
        .await
        .map_err(|_| "Geräte-Task wurde beendet".to_owned())?;
    empfänger.recv().await.map_err(|_| "Geräte-Task hat nicht geantwortet".to_owned())?
}

/// Führe eine Aktion über die registrierten Geräte-Queues aus.
async fn aktion_ausführen(
    aktion: AktionMitIds,
    einstellungen: Einstellungen,
    registry: Rc<RefCell<Registry>>,
) -> Result<(), String> {
    match aktion {
        AktionEnum::Geschwindigkeit(aktion) => match aktion {
            AktionGeschwindigkeit::Geschwindigkeit { geschwindigkeit, wert } => {
                let sender = registry
                    .borrow()
                    .geschwindigkeiten
                    .get(&geschwindigkeit)
                    .cloned()
                    .ok_or_else(|| "NameUnbekannt".to_owned())?;
                befehl_senden(&sender, |antwort| GeschwindigkeitBefehl::Setzen {
                    wert,
                    einstellungen,
                    antwort,
                })
                .await
            },
            AktionGeschwindigkeit::Umdrehen { geschwindigkeit } => {
                let sender = registry
                    .borrow()
                    .geschwindigkeiten
                    .get(&geschwindigkeit)
                    .cloned()
                    .ok_or_else(|| "NameUnbekannt".to_owned())?;
                befehl_senden(&sender, |antwort| GeschwindigkeitBefehl::Umdrehen {
                    einstellungen,
                    antwort,
                })
                .await
            },
            AktionGeschwindigkeit::Fahrtrichtung { geschwindigkeit, fahrtrichtung } => {
                let sender = registry
                    .borrow()
                    .geschwindigkeiten
                    .get(&geschwindigkeit)
                    .cloned()
                    .ok_or_else(|| "NameUnbekannt".to_owned())?;
                befehl_senden(&sender, |antwort| GeschwindigkeitBefehl::Fahrtrichtung {
                    neu: fahrtrichtung,
                    einstellungen,
                    antwort,
                })
                .await
            },
        },
        AktionEnum::Streckenabschnitt(aktion) => {
            let AktionStreckenabschnitt::Strom { streckenabschnitt, fließend } = aktion;
            let sender = registry
                .borrow()
                .streckenabschnitte
                .get(&streckenabschnitt)
                .cloned()
                .ok_or_else(|| "NameUnbekannt".to_owned())?;
            befehl_senden(&sender, |antwort| StreckenabschnittBefehl::Strom {
                fließend: fließend == Fließend::Fließend,
                antwort,
            })
            .await
        },
        AktionEnum::Schalten(aktion) => match aktion {
            AnyAktionSchalten::SchalteGerade(AktionSchalten { weiche, richtung }) => {
                let id = match weiche {
                    GeradeWeicheId::Weiche(id) => AnyId::from(id),
                    GeradeWeicheId::SKurvenWeiche(id) => AnyId::from(id),
                    GeradeWeicheId::Kreuzung(id) => AnyId::from(id),
                };
                let registry = registry.borrow();
                let Some(WeicheSender::Gerade(sender)) = registry.weichen.get(&id) else {
                    return Err("GleisNichtGefunden".to_owned());
                };
                let sender = sender.clone();
                drop(registry);
                befehl_senden(&sender, |antwort| WeicheBefehl::Schalten {
                    richtung,
                    schalten_zeit: einstellungen.schalten_zeit,
                    antwort,
                })
                .await
            },
            AnyAktionSchalten::SchalteKurve(AktionSchalten { weiche, richtung }) => {
                let id = AnyId::from(weiche);
                let registry = registry.borrow();
                let Some(WeicheSender::Kurve(sender)) = registry.weichen.get(&id) else {
                    return Err("GleisNichtGefunden".to_owned());
                };
                let sender = sender.clone();
                drop(registry);
                befehl_senden(&sender, |antwort| WeicheBefehl::Schalten {
                    richtung,
                    schalten_zeit: einstellungen.schalten_zeit,
                    antwort,
                })
                .await
            },
            AnyAktionSchalten::SchalteDreiwege(AktionSchalten { weiche, richtung }) => {
                let id = AnyId::from(weiche);
                let registry = registry.borrow();
                let Some(WeicheSender::Dreiwege(sender)) = registry.weichen.get(&id) else {
                    return Err("GleisNichtGefunden".to_owned());
                };
                let sender = sender.clone();
                drop(registry);
                befehl_senden(&sender, |antwort| WeicheBefehl::Schalten {
                    richtung,
                    schalten_zeit: einstellungen.schalten_zeit,
                    antwort,
                })
                .await
            },
        },
        AktionEnum::Warten(aktion) => match aktion {
            AktionWarten::WartenAuf { kontakt } => {
                let id = match kontakt {
                    KontaktId::Gerade(id) => AnyId::from(id),
                    KontaktId::Kurve(id) => AnyId::from(id),
                };
                let sender = registry
                    .borrow()
                    .kontakte
                    .get(&id)
                    .cloned()
                    .ok_or_else(|| "GleisNichtGefunden".to_owned())?;
                let (empfänger, antwort) = Antwort::neu();
                sender
                    .send(KontaktBefehl::Warten { antwort })
                    .await
                    .map_err(|_| "Kontakt-Task wurde beendet".to_owned())?;
                empfänger
                    .recv()
                    .await
                    .map(|_| ())
                    .map_err(|_| "Kontakt-Task hat nicht geantwortet".to_owned())
            },
            AktionWarten::WartenFür { zeit } => {
                Timer::after(zeit).await;
                Ok(())
            },
        },
        AktionEnum::Ausführen(plan) => plan_ausführen(plan, einstellungen, registry)
            .await
            .map_err(|(index, fehler)| format!("Aktion {index}: {fehler}")),
    }
}

/// Führe einen Plan sequentiell aus, optional in einer Endlosschleife.
fn plan_ausführen(
    plan: PlanEnum<AktionMitIds>,
    einstellungen: Einstellungen,
    registry: Rc<RefCell<Registry>>,
) -> Pin<Box<dyn Future<Output = Result<(), (usize, String)>>>> {
    Box::pin(async move {
        let PlanEnum { aktionen, endlosschleife } = plan;
        let mut erste_runde = true;
        while erste_runde || endlosschleife {
            erste_runde = false;
            for (index, aktion) in aktionen.iter().cloned().enumerate() {
                aktion_ausführen(aktion, einstellungen.clone(), registry.clone())
                    .await
                    .map_err(|fehler| (index, fehler))?;
            }
        }
        Ok(())
    })
}

/// Verbindung zur laufenden Modell-Thread-Schleife.
pub struct ModellHandle {
    sender: channel::Sender<Befehl>,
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

#[cfg(test)]
#[path = "modell/test.rs"]
mod test;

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
                let lager = lager;
                let executor = Rc::new(LocalExecutor::new());
                let registry = Rc::new(RefCell::new(Registry::default()));
                let tasks: Rc<RefCell<HashMap<AusführungsId, smol::Task<()>>>> =
                    Rc::new(RefCell::new(HashMap::new()));
                let (fertig_sender, fertig_empfänger) = channel::unbounded::<AusführungsId>();
                let executor_run = executor.clone();
                let executor_spawn = executor.clone();
                let registry = registry.clone();
                let tasks = tasks.clone();
                smol::block_on(executor_run.run(async move {
                    let _fertig_sender = fertig_sender;
                    loop {
                        let eingabe = smol::future::race(
                            async { either::Either::Left(receiver.recv().await) },
                            async { either::Either::Right(fertig_empfänger.recv().await) },
                        )
                        .await;
                        let befehl = match eingabe {
                            either::Either::Left(Ok(befehl)) => befehl,
                            either::Either::Left(Err(_)) => break,
                            either::Either::Right(Ok(id)) => {
                                let _ = tasks.borrow_mut().remove(&id);
                                continue;
                            },
                            either::Either::Right(Err(_)) => break,
                        };
                        match befehl {
                            Befehl::GeschwindigkeitHinzufügen { name, serialisiert, antwort } => {
                                let registry = registry.clone();
                                let lager = lager.clone();
                                let gui_sender = gui_sender.clone();
                                let task_executor = executor_spawn.clone();
                                let _task = executor_spawn.spawn(async move {
                                    let alt =
                                        registry.borrow().geschwindigkeiten.get(&name).cloned();
                                    let anschlüsse = if let Some(sender) = alt {
                                        let (empfänger, entnehmen) = Antwort::neu();
                                        if sender
                                            .send(GeschwindigkeitBefehl::Entnehmen {
                                                antwort: entnehmen,
                                            })
                                            .await
                                            .is_ok()
                                            && let Ok(gerät) = empfänger.recv().await
                                        {
                                            gerät.anschlüsse()
                                        } else {
                                            Anschlüsse::default()
                                        }
                                    } else {
                                        Anschlüsse::default()
                                    };
                                    let reserviert = serialisiert.reserviere(
                                        &mut *lager.write(),
                                        anschlüsse,
                                        (),
                                        &(),
                                        &mut (),
                                    );
                                    let ergebnis = match reserviert {
                                        Ergebnis::Wert { anschluss, anschlüsse: _ } => {
                                            let wert = anschluss.aktuelle_geschwindigkeit();
                                            let fahrtrichtung = anschluss.aktuelle_fahrtrichtung();
                                            let sender = starte_geschwindigkeit_task(
                                                task_executor.as_ref(),
                                                name.clone(),
                                                anschluss,
                                                gui_sender,
                                            );
                                            let _ = registry
                                                .borrow_mut()
                                                .geschwindigkeiten
                                                .insert(name.clone(), sender);
                                            Ok::<Status, String>(Status::Geschwindigkeit {
                                                name,
                                                wert,
                                                fahrtrichtung,
                                            })
                                        },
                                        Ergebnis::WertMitWarnungen {
                                            anschluss,
                                            fehler: _,
                                            anschlüsse: _,
                                        } => {
                                            let wert = anschluss.aktuelle_geschwindigkeit();
                                            let fahrtrichtung = anschluss.aktuelle_fahrtrichtung();
                                            let sender = starte_geschwindigkeit_task(
                                                task_executor.as_ref(),
                                                name.clone(),
                                                anschluss,
                                                gui_sender,
                                            );
                                            let _ = registry
                                                .borrow_mut()
                                                .geschwindigkeiten
                                                .insert(name.clone(), sender);
                                            Ok::<Status, String>(Status::Geschwindigkeit {
                                                name,
                                                wert,
                                                fahrtrichtung,
                                            })
                                        },
                                        Ergebnis::Fehler { fehler, anschlüsse: _ } => {
                                            Err(format!("{fehler:?}"))
                                        },
                                    };
                                    let _ = antwort.beantworten(ergebnis);
                                });
                            },
                            Befehl::GeschwindigkeitEntfernen { name, antwort } => {
                                let registry = registry.clone();
                                let _task = executor_spawn.spawn(async move {
                                    let sender =
                                        registry.borrow_mut().geschwindigkeiten.remove(&name);
                                    if let Some(sender) = sender {
                                        let (empfänger, entnehmen) = Antwort::neu();
                                        let _ = sender
                                            .send(GeschwindigkeitBefehl::Entnehmen {
                                                antwort: entnehmen,
                                            })
                                            .await;
                                        let _ = empfänger.recv().await;
                                    }
                                    let _ = antwort.beantworten(Ok(()));
                                });
                            },
                            Befehl::StreckenabschnittHinzufügen {
                                name,
                                serialisiert,
                                geschwindigkeit: _,
                                antwort,
                            } => {
                                let registry = registry.clone();
                                let lager = lager.clone();
                                let gui_sender = gui_sender.clone();
                                let task_executor = executor_spawn.clone();
                                let _task = executor_spawn.spawn(async move {
                                    let alt =
                                        registry.borrow().streckenabschnitte.get(&name).cloned();
                                    let anschlüsse = if let Some(sender) = alt {
                                        let (empfänger, entnehmen) = Antwort::neu();
                                        if sender
                                            .send(StreckenabschnittBefehl::Entnehmen {
                                                antwort: entnehmen,
                                            })
                                            .await
                                            .is_ok()
                                            && let Ok(gerät) = empfänger.recv().await
                                        {
                                            gerät.anschlüsse()
                                        } else {
                                            Anschlüsse::default()
                                        }
                                    } else {
                                        Anschlüsse::default()
                                    };
                                    let reserviert = serialisiert.reserviere(
                                        &mut *lager.write(),
                                        anschlüsse,
                                        (),
                                        &(),
                                        &mut (),
                                    );
                                    let ergebnis = match reserviert {
                                        Ergebnis::Wert { anschluss, anschlüsse: _ } => {
                                            let fließend =
                                                anschluss.fließend() == Fließend::Fließend;
                                            let sender = starte_streckenabschnitt_task(
                                                task_executor.as_ref(),
                                                name.clone(),
                                                anschluss,
                                                gui_sender,
                                            );
                                            let _ = registry
                                                .borrow_mut()
                                                .streckenabschnitte
                                                .insert(name.clone(), sender);
                                            Ok::<Status, String>(Status::Streckenabschnitt {
                                                name,
                                                fließend,
                                            })
                                        },
                                        Ergebnis::WertMitWarnungen {
                                            anschluss,
                                            fehler: _,
                                            anschlüsse: _,
                                        } => {
                                            let fließend =
                                                anschluss.fließend() == Fließend::Fließend;
                                            let sender = starte_streckenabschnitt_task(
                                                task_executor.as_ref(),
                                                name.clone(),
                                                anschluss,
                                                gui_sender,
                                            );
                                            let _ = registry
                                                .borrow_mut()
                                                .streckenabschnitte
                                                .insert(name.clone(), sender);
                                            Ok::<Status, String>(Status::Streckenabschnitt {
                                                name,
                                                fließend,
                                            })
                                        },
                                        Ergebnis::Fehler { fehler, anschlüsse: _ } => {
                                            Err(format!("{fehler:?}"))
                                        },
                                    };
                                    let _ = antwort.beantworten(ergebnis);
                                });
                            },
                            Befehl::StreckenabschnittEntfernen { name, antwort } => {
                                let registry = registry.clone();
                                let _task = executor_spawn.spawn(async move {
                                    let sender =
                                        registry.borrow_mut().streckenabschnitte.remove(&name);
                                    if let Some(sender) = sender {
                                        let (empfänger, entnehmen) = Antwort::neu();
                                        let _ = sender
                                            .send(StreckenabschnittBefehl::Entnehmen {
                                                antwort: entnehmen,
                                            })
                                            .await;
                                        let _ = empfänger.recv().await;
                                    }
                                    let _ = antwort.beantworten(Ok(()));
                                });
                            },
                            Befehl::GleisSteuerung { gleis, antwort } => {
                                let registry = registry.clone();
                                let gleis_id = gleis.id();
                                if let Some(sender) =
                                    registry.borrow_mut().kontakte.remove(&gleis_id)
                                {
                                    let (empfänger, entnehmen) = Antwort::neu();
                                    let _ = sender
                                        .send(KontaktBefehl::Entnehmen { antwort: entnehmen })
                                        .await;
                                    let _ = empfänger.recv().await;
                                }
                                let weiche = registry.borrow_mut().weichen.remove(&gleis_id);
                                match weiche {
                                    Some(WeicheSender::Gerade(sender)) => {
                                        let (empfänger, entnehmen) = Antwort::neu();
                                        if sender
                                            .send(WeicheBefehl::Entnehmen { antwort: entnehmen })
                                            .await
                                            .is_ok()
                                        {
                                            let _ = empfänger.recv().await;
                                        }
                                    },
                                    Some(WeicheSender::Kurve(sender)) => {
                                        let (empfänger, entnehmen) = Antwort::neu();
                                        if sender
                                            .send(WeicheBefehl::Entnehmen { antwort: entnehmen })
                                            .await
                                            .is_ok()
                                        {
                                            let _ = empfänger.recv().await;
                                        }
                                    },
                                    Some(WeicheSender::Dreiwege(sender)) => {
                                        let (empfänger, entnehmen) = Antwort::neu();
                                        if sender
                                            .send(WeicheBefehl::Entnehmen { antwort: entnehmen })
                                            .await
                                            .is_ok()
                                        {
                                            let _ = empfänger.recv().await;
                                        }
                                    },
                                    None => {},
                                }
                                let _ = antwort.beantworten(Ok(Status::Kontakt {
                                    name: "".to_owned(),
                                    level: Level::Low,
                                }));
                            },
                            Befehl::Abbrechen(id) => {
                                if let Some(task) = tasks.borrow_mut().remove(&id) {
                                    drop(task);
                                    let _ = gui_sender.send(
                                        Ereignis::AusführungBeendet {
                                            id,
                                            ergebnis: Err(AusführungsFehler::Abgebrochen),
                                        }
                                        .into(),
                                    );
                                }
                            },
                            Befehl::AktionAusführen { id, aktion, einstellungen } => {
                                let registry = registry.clone();
                                let gui_sender = gui_sender.clone();
                                let fertig_sender = _fertig_sender.clone();
                                let task = executor_spawn.spawn(async move {
                                    let ergebnis =
                                        aktion_ausführen(aktion, einstellungen, registry)
                                            .await
                                            .map_err(|fehler| match fehler.as_str() {
                                                "NameUnbekannt" => {
                                                    AusführungsFehler::NameUnbekannt
                                                },
                                                "GleisNichtGefunden" => {
                                                    AusführungsFehler::GleisNichtGefunden
                                                },
                                                _ => {
                                                    AusführungsFehler::Aktion { index: 0, fehler }
                                                },
                                            });
                                    let _ = gui_sender
                                        .send(Ereignis::AusführungBeendet { id, ergebnis }.into());
                                    let _ = fertig_sender.send(id).await;
                                });
                                let _ = tasks.borrow_mut().insert(id, task);
                            },
                            Befehl::PlanAusführen { id, plan, einstellungen } => {
                                let registry = registry.clone();
                                let gui_sender = gui_sender.clone();
                                let fertig_sender = _fertig_sender.clone();
                                let task = executor_spawn.spawn(async move {
                                    let ergebnis = plan_ausführen(plan, einstellungen, registry)
                                        .await
                                        .map_err(|(index, fehler)| match fehler.as_str() {
                                            "NameUnbekannt" => AusführungsFehler::NameUnbekannt,
                                            "GleisNichtGefunden" => {
                                                AusführungsFehler::GleisNichtGefunden
                                            },
                                            _ => AusführungsFehler::Aktion { index, fehler },
                                        });
                                    let _ = gui_sender
                                        .send(Ereignis::AusführungBeendet { id, ergebnis }.into());
                                    let _ = fertig_sender.send(id).await;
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
