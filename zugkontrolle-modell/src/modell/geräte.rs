//! Hardware actor task loops and their startup helpers.

use super::{
    Antwort, Debug, Einstellungen, Ereignis, Fahrtrichtung, Fließend, Geschwindigkeit,
    GeschwindigkeitBefehl, GeschwindigkeitName, Kontakt, KontaktBefehl, Level, LocalExecutor,
    MitRichtung as _, Sender, Status, Streckenabschnitt, StreckenabschnittBefehl,
    StreckenabschnittName, Timer, Weiche, WeicheBefehl, WeicheName, WeichenStatusRichtung,
    WeichenSteuerung, channel,
};
use zugkontrolle_gleis::steuerung::kontakt::MitKontakt as _;

/// Sende ein Gerätestatus-Ereignis an die GUI.
fn status_senden<Nachricht: From<Ereignis>>(sender: &Sender<Nachricht>, status: Status) {
    if let Err(fehler) = sender.try_send(Ereignis::Status(status).into()) {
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

    let mittelleiter = matches!(
        &gerät.leiter,
        zugkontrolle_gleis::steuerung::geschwindigkeit::Leiter::Mittelleiter(_)
    );
    match &mut gerät.leiter {
        zugkontrolle_gleis::steuerung::geschwindigkeit::Leiter::Mittelleiter(gerät) => gerät
            .umdrehen_aktivieren(
                einstellungen.pwm_frequenz,
                einstellungen.verhältnis_fahrspannung_überspannung,
            )
            .map_err(|fehler| format!("{fehler:?}"))?,
        zugkontrolle_gleis::steuerung::geschwindigkeit::Leiter::Zweileiter(gerät) => {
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
        if let zugkontrolle_gleis::steuerung::geschwindigkeit::Leiter::Mittelleiter(gerät) =
            &mut gerät.leiter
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
    R: Clone + Debug + Into<WeichenStatusRichtung>,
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
                    Status::Weiche { name: name.clone(), richtung: Some(richtung.clone().into()) },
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
                            richtung: gerät.richtung().aktuelle_richtung().map(Into::into),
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
pub(super) async fn kontakt_task<Nachricht: From<Ereignis>>(
    mut gerät: Kontakt,
    empfänger: channel::Receiver<KontaktBefehl>,
    level_empfänger: channel::Receiver<Level>,
    gui_sender: Sender<Nachricht>,
) {
    let (_, trigger) = gerät
        .aktuelles_level_und_trigger()
        .unwrap_or((None, zugkontrolle_anschluss::trigger::Trigger::Disabled));
    let mut waiter: Vec<Antwort<Level>> = Vec::new();
    let mut level_offen = true;
    loop {
        let eingabe = if level_offen {
            smol::future::race(async { either::Either::Left(empfänger.recv().await) }, async {
                either::Either::Right(level_empfänger.recv().await)
            })
            .await
        } else {
            either::Either::Left(empfänger.recv().await)
        };
        match eingabe {
            either::Either::Left(Ok(KontaktBefehl::Warten { antwort })) => {
                if !antwort.ist_geschlossen() {
                    waiter.push(antwort);
                }
            },
            either::Either::Left(Ok(KontaktBefehl::Ausgelöst(level)))
            | either::Either::Right(Ok(level)) => {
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
            either::Either::Left(Ok(KontaktBefehl::Entnehmen { antwort })) => {
                let _ = antwort.beantworten(gerät);
                break;
            },
            either::Either::Left(Err(_)) => break,
            either::Either::Right(Err(_)) => {
                level_offen = false;
            },
        }
    }
}

/// Starte einen Geschwindigkeits-Actor und erhalte seine Befehls-Queue.
pub(super) fn starte_geschwindigkeit_task<Nachricht: From<Ereignis> + 'static>(
    executor: &LocalExecutor<'_>,
    name: GeschwindigkeitName,
    gerät: Geschwindigkeit,
    gui_sender: Sender<Nachricht>,
) -> Sender<GeschwindigkeitBefehl> {
    let (sender, empfänger) = channel::unbounded();
    executor.spawn(geschwindigkeit_task(name, gerät, empfänger, gui_sender)).detach();
    sender
}

/// Starte einen Streckenabschnitt-Actor und erhalte seine Befehls-Queue.
pub(super) fn starte_streckenabschnitt_task<Nachricht: From<Ereignis> + 'static>(
    executor: &LocalExecutor<'_>,
    name: StreckenabschnittName,
    gerät: Streckenabschnitt,
    gui_sender: Sender<Nachricht>,
) -> Sender<StreckenabschnittBefehl> {
    let (sender, empfänger) = channel::unbounded();
    executor.spawn(streckenabschnitt_task(name, gerät, empfänger, gui_sender)).detach();
    sender
}

/// Starte einen Weichen-Actor und erhalte seine Befehls-Queue.
pub(super) fn starte_weiche_task<Nachricht, T, R, A>(
    executor: &LocalExecutor<'_>,
    name: WeicheName,
    gerät: Weiche<T, A>,
    gui_sender: Sender<Nachricht>,
) -> Sender<WeicheBefehl<R, Weiche<T, A>>>
where
    Nachricht: From<Ereignis> + 'static,
    T: WeichenSteuerung<R> + Clone + Debug + 'static,
    R: Clone + Debug + Into<WeichenStatusRichtung> + 'static,
    A: zugkontrolle_typen::nachschlagen::Nachschlagen<R, zugkontrolle_anschluss::OutputAnschluss>
        + 'static,
{
    let (sender, empfänger) = channel::unbounded();
    executor.spawn(weiche_task(name, gerät, empfänger, gui_sender)).detach();
    sender
}

/// Starte einen Kontakt-Actor und erhalte seine Befehls-Queue.
pub(super) fn starte_kontakt_task<Nachricht: From<Ereignis> + 'static>(
    executor: &LocalExecutor<'_>,
    gerät: Kontakt,
    empfänger: channel::Receiver<KontaktBefehl>,
    level_empfänger: channel::Receiver<Level>,
    gui_sender: Sender<Nachricht>,
) {
    executor.spawn(kontakt_task(gerät, empfänger, level_empfänger, gui_sender)).detach();
}

#[cfg(test)]
#[path = "geräte/test.rs"]
mod test;
