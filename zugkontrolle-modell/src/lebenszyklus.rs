//! Lebenszyklus von Geräten und die Befehls-Dispatcher-Schleife.

use std::{fmt::Write as _, mem};

use smol::future::race;
use zugkontrolle_anschluss::OutputAnschluss;
use zugkontrolle_gleis::steuerung::{
    kontakt::MitKontakt as _,
    status::{GeschwindigkeitStatus, StreckenabschnittStatus},
};
use zugkontrolle_typen::nachschlagen::Nachschlagen;

use super::aktionen::{aktion_ausführen, plan_ausführen};
#[cfg(test)]
use super::geräte::kontakt_task;
use super::{
    AktionMitIds, AktionsFehler, Anschlüsse, Antwort, AnyId, AnyIdSteuerungSerialisiert, Arc,
    AusführungsFehler, AusführungsId, Befehl, Debug, Einstellungen, Ereignis, Ergebnis, Fließend,
    Future, GeschwindigkeitBefehl, GeschwindigkeitName, GeschwindigkeitSerialisiert, HashMap,
    Kontakt, KontaktBefehl, KontaktSerialisiert, LadenDaten, LadenErgebnis, LadenFehlschlag,
    LadenSteuerung, Lager, Level, LocalExecutor, MitRichtung, Pin, PlanMitIds, Rc, Registry,
    RegistryHandle, RegistryRequest, Reserviere, RwLock, Sender, Serialisiere, Status,
    StreckenabschnittBefehl, StreckenabschnittName, StreckenabschnittSerialisiert, Weiche,
    WeicheBefehl, WeicheSender, WeicheSerialisiert, WeichenStatusRichtung, WeichenSteuerung,
    Zugtyp, channel, starte_geschwindigkeit_task, starte_kontakt_task,
    starte_streckenabschnitt_task, starte_weiche_task,
};
use crate::zustand::{Anlage, Änderung};

#[cfg(test)]
mod test;

/// Wandle einen Aktionsfehler für die Meldung an die GUI um.
fn ausführung_fehler(fehler: AktionsFehler, index: usize) -> AusführungsFehler {
    match fehler {
        AktionsFehler::NameUnbekannt => AusführungsFehler::NameUnbekannt,
        AktionsFehler::GleisNichtGefunden => AusführungsFehler::GleisNichtGefunden,
        AktionsFehler::Gerät(fehler) => AusführungsFehler::Aktion { index, fehler },
    }
}

/// Ergänze die Fehler einer fehlgeschlagenen Wiederherstellung.
#[expect(
    clippy::use_debug,
    reason = "Die Liste der Reservierungsfehler hat keine Display-Implementierung."
)]
fn wiederherstellungsfehler_anhängen(meldung: &mut String, fehler: &impl Debug) {
    let _ = write!(meldung, "; Wiederherstellen fehlgeschlagen: {fehler:?}");
}

/// Führe eine einzelne Aktion aus und wandle ihren Fehler für die GUI um.
async fn einzelaktion_ausführen(
    aktion: AktionMitIds,
    einstellungen: Einstellungen,
    registry: RegistryHandle,
) -> Result<(), AusführungsFehler> {
    aktion_ausführen(aktion, einstellungen, registry)
        .await
        .map_err(|fehler| ausführung_fehler(fehler, 0))
}

/// Führe einen Plan aus und wandle seinen Fehler für die GUI um.
async fn plan_ausführung(
    plan: PlanMitIds,
    einstellungen: Einstellungen,
    registry: RegistryHandle,
) -> Result<(), AusführungsFehler> {
    plan_ausführen(plan, einstellungen, registry)
        .await
        .map_err(|(index, fehler)| ausführung_fehler(fehler, index))
}

/// Starte eine Aktion oder einen Plan und melde das Ergebnis nach Abschluss.
fn starte_ausführung<Nachricht, Z>(
    executor: &LocalExecutor<'_>,
    tasks: &mut HashMap<AusführungsId, smol::Task<()>>,
    id: AusführungsId,
    gui_sender: Sender<Nachricht>,
    fertig_sender: Sender<AusführungsId>,
    ausführung: Z,
) where
    Nachricht: From<Ereignis> + 'static,
    Z: Future<Output = Result<(), AusführungsFehler>> + 'static,
{
    let task = executor.spawn(async move {
        let ergebnis = ausführung.await;
        let _ = gui_sender.try_send(Ereignis::AusführungBeendet { id, ergebnis }.into());
        let _ = fertig_sender.send(id).await;
    });
    let _ = tasks.insert(id, task);
}

/// Reserviere eine Geschwindigkeit und ersetze bei Erfolg die vorhandene Steuerung.
async fn geschwindigkeit_hinzufügen<Nachricht: From<Ereignis> + 'static>(
    name: GeschwindigkeitName,
    serialisiert: GeschwindigkeitSerialisiert,
    antwort: Antwort<Result<Status, String>>,
    registry: RegistryHandle,
    lager: Arc<RwLock<Lager>>,
    executor: Rc<LocalExecutor<'static>>,
    gui_sender: Sender<Nachricht>,
) {
    let alt = registry
        .with({
            let key = name.clone();
            move |einträge| einträge.geschwindigkeiten.remove(&key)
        })
        .await
        .unwrap_or_default();
    let mut alt_serialisiert = None;
    let alte_anschlüsse = if let Some(sender) = alt {
        let (empfänger, entnehmen) = Antwort::neu();
        if sender.send(GeschwindigkeitBefehl::Entnehmen { antwort: entnehmen }).await.is_ok()
            && let Ok(gerät) = empfänger.recv().await
        {
            alt_serialisiert = Some(gerät.serialisiere());
            gerät.anschlüsse()
        } else {
            Anschlüsse::default()
        }
    } else {
        Anschlüsse::default()
    };
    let serialisiert_kopie = serialisiert.clone();
    let reserviert = serialisiert.reserviere(&mut lager.write(), alte_anschlüsse, (), &(), &mut ());
    let ergebnis = match reserviert {
        Ergebnis::Wert { anschluss, anschlüsse: _ }
        | Ergebnis::WertMitWarnungen { anschluss, fehler: _, anschlüsse: _ } => {
            let wert = anschluss.aktuelle_geschwindigkeit();
            let fahrtrichtung = anschluss.aktuelle_fahrtrichtung();
            let status = Status::Geschwindigkeit { name: name.clone(), wert, fahrtrichtung };
            let sender = starte_geschwindigkeit_task(
                executor.as_ref(),
                name.clone(),
                anschluss,
                gui_sender.clone(),
            );
            let _ = registry
                .with({
                    let key = name.clone();
                    move |einträge| einträge.geschwindigkeiten.insert(key, sender)
                })
                .await
                .unwrap_or_default();
            let status_kopie = GeschwindigkeitStatus::neu(serialisiert_kopie, wert, fahrtrichtung);
            let _ = gui_sender.try_send(
                Ereignis::Geändert(Änderung::GeschwindigkeitHinzugefügt {
                    name: name.clone(),
                    status: status_kopie,
                })
                .into(),
            );
            Ok(status)
        },
        Ergebnis::Fehler { fehler, anschlüsse } => {
            let mut meldung = format!("{fehler:?}");
            if let Some(alt_serialisiert) = alt_serialisiert {
                let wiederhergestellt =
                    alt_serialisiert.reserviere(&mut lager.write(), anschlüsse, (), &(), &mut ());
                match wiederhergestellt {
                    Ergebnis::Wert { anschluss, anschlüsse: _ }
                    | Ergebnis::WertMitWarnungen { anschluss, fehler: _, anschlüsse: _ } => {
                        let sender = starte_geschwindigkeit_task(
                            executor.as_ref(),
                            name.clone(),
                            anschluss,
                            gui_sender.clone(),
                        );
                        let _ = registry
                            .with({
                                let key = name.clone();
                                move |einträge| einträge.geschwindigkeiten.insert(key, sender)
                            })
                            .await
                            .unwrap_or_default();
                    },
                    Ergebnis::Fehler { fehler: wiederherstellungsfehler, anschlüsse: _ } => {
                        wiederherstellungsfehler_anhängen(&mut meldung, &wiederherstellungsfehler);
                    },
                }
            }
            Err(meldung)
        },
    };
    let _ = antwort.beantworten(ergebnis);
}

/// Entferne eine Geschwindigkeit und gib ihre Anschlüsse frei.
async fn geschwindigkeit_entfernen<Nachricht: From<Ereignis> + 'static>(
    registry: RegistryHandle,
    name: GeschwindigkeitName,
    antwort: Antwort<Result<(), String>>,
    gui_sender: Sender<Nachricht>,
) {
    let sender = registry
        .with({
            let key = name.clone();
            move |einträge| einträge.geschwindigkeiten.remove(&key)
        })
        .await
        .unwrap_or_default();
    if let Some(sender) = sender {
        let (empfänger, entnehmen) = Antwort::neu();
        let _ = sender.send(GeschwindigkeitBefehl::Entnehmen { antwort: entnehmen }).await;
        let _ = empfänger.recv().await;
        let _ = gui_sender
            .try_send(Ereignis::Geändert(Änderung::GeschwindigkeitEntfernt { name }).into());
    }
    let _ = antwort.beantworten(Ok(()));
}

/// Reserviere einen Streckenabschnitt und ersetze bei Erfolg die vorhandene Steuerung.
async fn streckenabschnitt_hinzufügen<Nachricht: From<Ereignis> + 'static>(
    name: StreckenabschnittName,
    (serialisiert, geschwindigkeit): (StreckenabschnittSerialisiert, Option<GeschwindigkeitName>),
    antwort: Antwort<Result<Status, String>>,
    registry: RegistryHandle,
    lager: Arc<RwLock<Lager>>,
    executor: Rc<LocalExecutor<'static>>,
    gui_sender: Sender<Nachricht>,
) {
    let alt = registry
        .with({
            let key = name.clone();
            move |einträge| einträge.streckenabschnitte.remove(&key)
        })
        .await
        .unwrap_or_default();
    let mut alt_serialisiert = None;
    let alte_anschlüsse = if let Some(sender) = alt {
        let (empfänger, entnehmen) = Antwort::neu();
        if sender.send(StreckenabschnittBefehl::Entnehmen { antwort: entnehmen }).await.is_ok()
            && let Ok(gerät) = empfänger.recv().await
        {
            alt_serialisiert = Some(gerät.serialisiere());
            gerät.anschlüsse()
        } else {
            Anschlüsse::default()
        }
    } else {
        Anschlüsse::default()
    };
    let serialisiert_kopie = serialisiert.clone();
    let reserviert = serialisiert.reserviere(&mut lager.write(), alte_anschlüsse, (), &(), &mut ());
    let ergebnis = match reserviert {
        Ergebnis::Wert { anschluss, anschlüsse: _ }
        | Ergebnis::WertMitWarnungen { anschluss, fehler: _, anschlüsse: _ } => {
            let fließend = anschluss.fließend();
            let status = Status::Streckenabschnitt {
                name: name.clone(),
                fließend: fließend == Fließend::Fließend,
            };
            let sender = starte_streckenabschnitt_task(
                executor.as_ref(),
                name.clone(),
                anschluss,
                gui_sender.clone(),
            );
            let _ = registry
                .with({
                    let key = name.clone();
                    move |einträge| einträge.streckenabschnitte.insert(key, sender)
                })
                .await
                .unwrap_or_default();
            let status_kopie = StreckenabschnittStatus::neu(serialisiert_kopie, fließend);
            let _ = gui_sender.try_send(
                Ereignis::Geändert(Änderung::StreckenabschnittHinzugefügt {
                    name: name.clone(),
                    status: status_kopie,
                    geschwindigkeit: geschwindigkeit.clone(),
                })
                .into(),
            );
            Ok(status)
        },
        Ergebnis::Fehler { fehler, anschlüsse } => {
            let mut meldung = format!("{fehler:?}");
            if let Some(alt_serialisiert) = alt_serialisiert {
                let wiederhergestellt =
                    alt_serialisiert.reserviere(&mut lager.write(), anschlüsse, (), &(), &mut ());
                match wiederhergestellt {
                    Ergebnis::Wert { anschluss, anschlüsse: _ }
                    | Ergebnis::WertMitWarnungen { anschluss, fehler: _, anschlüsse: _ } => {
                        let sender = starte_streckenabschnitt_task(
                            executor.as_ref(),
                            name.clone(),
                            anschluss,
                            gui_sender.clone(),
                        );
                        let _ = registry
                            .with({
                                let key = name.clone();
                                move |einträge| einträge.streckenabschnitte.insert(key, sender)
                            })
                            .await
                            .unwrap_or_default();
                    },
                    Ergebnis::Fehler { fehler: wiederherstellungsfehler, anschlüsse: _ } => {
                        wiederherstellungsfehler_anhängen(&mut meldung, &wiederherstellungsfehler);
                    },
                }
            }
            Err(meldung)
        },
    };
    let _ = antwort.beantworten(ergebnis);
}

/// Entferne einen Streckenabschnitt und gib seine Anschlüsse frei.
async fn streckenabschnitt_entfernen<Nachricht: From<Ereignis> + 'static>(
    registry: RegistryHandle,
    name: StreckenabschnittName,
    antwort: Antwort<Result<(), String>>,
    gui_sender: Sender<Nachricht>,
) {
    let sender = registry
        .with({
            let key = name.clone();
            move |einträge| einträge.streckenabschnitte.remove(&key)
        })
        .await
        .unwrap_or_default();
    if let Some(sender) = sender {
        let (empfänger, entnehmen) = Antwort::neu();
        let _ = sender.send(StreckenabschnittBefehl::Entnehmen { antwort: entnehmen }).await;
        let _ = empfänger.recv().await;
        let _ = gui_sender
            .try_send(Ereignis::Geändert(Änderung::StreckenabschnittEntfernt { name }).into());
    }
    let _ = antwort.beantworten(Ok(()));
}

/// Ersetze oder entferne eine Kontaktsteuerung und stelle sie bei Fehlern wieder her.
async fn kontakt_steuerung_aktualisieren<Nachricht: From<Ereignis> + 'static>(
    id: AnyId,
    serialisiert: Option<KontaktSerialisiert>,
    registry: RegistryHandle,
    lager: Arc<RwLock<Lager>>,
    executor: Rc<LocalExecutor<'static>>,
    gui_sender: Sender<Nachricht>,
) -> Result<Option<Status>, String> {
    let alt = registry
        .with({
            let key = id.clone();
            move |einträge| einträge.kontakte.remove(&key)
        })
        .await
        .unwrap_or_default();
    let mut alt_serialisiert = None;
    let alte_anschlüsse = if let Some(sender) = alt {
        let (empfänger, entnehmen) = Antwort::neu();
        sender
            .send(KontaktBefehl::Entnehmen { antwort: entnehmen })
            .await
            .map_err(|_fehler| "Kontakt-Task wurde beendet".to_owned())?;
        let gerät = empfänger
            .recv()
            .await
            .map_err(|_fehler| "Kontakt-Task hat nicht geantwortet".to_owned())?;
        alt_serialisiert = Some(gerät.serialisiere());
        gerät.anschlüsse()
    } else {
        Anschlüsse::default()
    };

    let Some(serialisiert) = serialisiert else {
        return Ok(None);
    };
    let name = serialisiert.name.0.clone();
    let (kontakt_sender, kontakt_empfänger) = channel::unbounded();
    let (level_sender, level_empfänger) = channel::unbounded();
    let reserviert: Ergebnis<Kontakt> =
        serialisiert.reserviere(&mut lager.write(), alte_anschlüsse, level_sender, &(), &mut ());
    match reserviert {
        Ergebnis::Wert { anschluss, anschlüsse: _ }
        | Ergebnis::WertMitWarnungen { anschluss, fehler: _, anschlüsse: _ } => {
            let level = anschluss
                .aktuelles_level_und_trigger()
                .and_then(|(level, _trigger)| level)
                .unwrap_or(Level::Low);
            starte_kontakt_task(
                executor.as_ref(),
                anschluss,
                kontakt_empfänger,
                level_empfänger,
                gui_sender,
            );
            let _ = registry
                .with({
                    let key = id.clone();
                    move |einträge| einträge.kontakte.insert(key, kontakt_sender)
                })
                .await
                .unwrap_or_default();
            Ok(Some(Status::Kontakt { name, level }))
        },
        Ergebnis::Fehler { fehler, anschlüsse } => {
            let mut meldung = format!("{fehler:?}");
            if let Some(alt_serialisiert) = alt_serialisiert {
                let (alt_kontakt_sender, alt_kontakt_empfänger) = channel::unbounded();
                let (alt_level_sender, alt_level_empfänger) = channel::unbounded();
                let wiederhergestellt = alt_serialisiert.reserviere(
                    &mut lager.write(),
                    anschlüsse,
                    alt_level_sender,
                    &(),
                    &mut (),
                );
                match wiederhergestellt {
                    Ergebnis::Wert { anschluss, anschlüsse: _ }
                    | Ergebnis::WertMitWarnungen { anschluss, fehler: _, anschlüsse: _ } => {
                        starte_kontakt_task(
                            executor.as_ref(),
                            anschluss,
                            alt_kontakt_empfänger,
                            alt_level_empfänger,
                            gui_sender,
                        );
                        let key = id.clone();
                        let _ = registry
                            .with(move |einträge| einträge.kontakte.insert(key, alt_kontakt_sender))
                            .await
                            .unwrap_or_default();
                    },
                    Ergebnis::Fehler { fehler: wiederherstellungsfehler, anschlüsse: _ } => {
                        wiederherstellungsfehler_anhängen(&mut meldung, &wiederherstellungsfehler);
                    },
                }
            }
            Err(meldung)
        },
    }
}

/// Ersetze oder entferne eine Weichensteuerung und stelle sie bei Fehlern wieder her.
async fn weiche_steuerung_aktualisieren<Nachricht, T, R, A, Serialisiert>(
    serialisiert: Option<WeicheSerialisiert<T, Serialisiert>>,
    alt: Option<Sender<WeicheBefehl<R, Weiche<T, A>>>>,
    lager: Arc<RwLock<Lager>>,
    executor: Rc<LocalExecutor<'static>>,
    gui_sender: Sender<Nachricht>,
) -> Result<
    Option<(Status, Sender<WeicheBefehl<R, Weiche<T, A>>>)>,
    (String, Option<Sender<WeicheBefehl<R, Weiche<T, A>>>>),
>
where
    Nachricht: From<Ereignis> + 'static,
    T: WeichenSteuerung<R> + MitRichtung<R> + Clone + Debug + 'static,
    R: Clone + Debug + Into<WeichenStatusRichtung> + 'static,
    A: Nachschlagen<R, OutputAnschluss> + Serialisiere<Serialisiert> + 'static,
    Serialisiert: Clone + Reserviere<A, MoveArg = (), RefArg = (), MutRefArg = ()>,
{
    let mut alt_serialisiert = None;
    let alte_anschlüsse = if let Some(sender) = alt {
        let (empfänger, entnehmen) = Antwort::neu();
        sender
            .send(WeicheBefehl::Entnehmen { antwort: entnehmen })
            .await
            .map_err(|_fehler| ("Weichen-Task wurde beendet".to_owned(), None))?;
        let gerät = empfänger
            .recv()
            .await
            .map_err(|_fehler| ("Weichen-Task hat nicht geantwortet".to_owned(), None))?;
        alt_serialisiert = Some(gerät.serialisiere());
        gerät.anschlüsse()
    } else {
        Anschlüsse::default()
    };

    let Some(serialisiert) = serialisiert else {
        return Ok(None);
    };
    let name = serialisiert.name.clone();
    let status_richtung = serialisiert.richtung.aktuelle_richtung().map(Into::into);
    let reserviert = serialisiert.reserviere(&mut lager.write(), alte_anschlüsse, (), &(), &mut ());
    match reserviert {
        Ergebnis::Wert { anschluss, anschlüsse: _ }
        | Ergebnis::WertMitWarnungen { anschluss, fehler: _, anschlüsse: _ } => {
            let sender = starte_weiche_task(executor.as_ref(), name.clone(), anschluss, gui_sender);
            Ok(Some((Status::Weiche { name, richtung: status_richtung }, sender)))
        },
        Ergebnis::Fehler { fehler, anschlüsse } => {
            let mut meldung = format!("{fehler:?}");
            if let Some(alt_serialisiert) = alt_serialisiert {
                let alt_name = alt_serialisiert.name.clone();
                match alt_serialisiert.reserviere(&mut lager.write(), anschlüsse, (), &(), &mut ())
                {
                    Ergebnis::Wert { anschluss, anschlüsse: _ }
                    | Ergebnis::WertMitWarnungen { anschluss, fehler: _, anschlüsse: _ } => {
                        let sender = starte_weiche_task(
                            executor.as_ref(),
                            alt_name,
                            anschluss,
                            gui_sender.clone(),
                        );
                        return Err((meldung, Some(sender)));
                    },
                    Ergebnis::Fehler { fehler: wiederherstellungsfehler, anschlüsse: _ } => {
                        wiederherstellungsfehler_anhängen(&mut meldung, &wiederherstellungsfehler);
                    },
                }
            }
            Err((meldung, None))
        },
    }
}

/// Entnehme alle registrierten Geräte und gib ihre Hardware frei.
async fn hardware_entnehmen(registry: &RegistryHandle) {
    let (geschwindigkeiten, streckenabschnitte, weichen, kontakte) = {
        registry
            .with(|registry| {
                (
                    mem::take(&mut registry.geschwindigkeiten),
                    mem::take(&mut registry.streckenabschnitte),
                    mem::take(&mut registry.weichen),
                    mem::take(&mut registry.kontakte),
                )
            })
            .await
            .unwrap_or_default()
    };

    for (_name, sender) in geschwindigkeiten {
        let (empfänger, antwort) = Antwort::neu();
        if sender.send(GeschwindigkeitBefehl::Entnehmen { antwort }).await.is_ok() {
            let _ = empfänger.recv().await;
        }
    }
    for (_name, sender) in streckenabschnitte {
        let (empfänger, antwort) = Antwort::neu();
        if sender.send(StreckenabschnittBefehl::Entnehmen { antwort }).await.is_ok() {
            let _ = empfänger.recv().await;
        }
    }
    for (_id, sender) in weichen {
        match sender {
            WeicheSender::Gerade(sender) => {
                let (empfänger, antwort) = Antwort::neu();
                if sender.send(WeicheBefehl::Entnehmen { antwort }).await.is_ok() {
                    let _ = empfänger.recv().await;
                }
            },
            WeicheSender::Kurve(sender) => {
                let (empfänger, antwort) = Antwort::neu();
                if sender.send(WeicheBefehl::Entnehmen { antwort }).await.is_ok() {
                    let _ = empfänger.recv().await;
                }
            },
            WeicheSender::Dreiwege(sender) => {
                let (empfänger, antwort) = Antwort::neu();
                if sender.send(WeicheBefehl::Entnehmen { antwort }).await.is_ok() {
                    let _ = empfänger.recv().await;
                }
            },
        }
    }
    for (_id, sender) in kontakte {
        let (empfänger, antwort) = Antwort::neu();
        if sender.send(KontaktBefehl::Entnehmen { antwort }).await.is_ok() {
            let _ = empfänger.recv().await;
        }
    }
}

/// Ersetze die registrierte Hardware durch einen geladenen Zustand.
async fn laden<Nachricht: From<Ereignis> + 'static>(
    daten: LadenDaten,
    antwort: Antwort<LadenErgebnis>,
    registry: RegistryHandle,
    lager: Arc<RwLock<Lager>>,
    executor: Rc<LocalExecutor<'static>>,
    gui_sender: Sender<Nachricht>,
) {
    hardware_entnehmen(&registry).await;
    let mut ergebnis = LadenErgebnis::default();

    for (name, serialisiert) in daten.geschwindigkeiten {
        let (empfänger, geräte_antwort) = Antwort::neu();
        let steuerung = LadenSteuerung::Geschwindigkeit(name.clone());
        geschwindigkeit_hinzufügen(
            name,
            serialisiert,
            geräte_antwort,
            registry.clone(),
            Arc::clone(&lager),
            Rc::clone(&executor),
            gui_sender.clone(),
        )
        .await;
        match empfänger.recv().await {
            Ok(Ok(status)) => ergebnis.status.push(status),
            Ok(Err(meldung)) => ergebnis.fehler.push(LadenFehlschlag { steuerung, meldung }),
            Err(fehler) => {
                let meldung = format!("Antwort fehlgeschlagen: {fehler}");
                ergebnis.fehler.push(LadenFehlschlag { steuerung, meldung });
            },
        }
    }
    for (name, serialisiert, geschwindigkeit) in daten.streckenabschnitte {
        let (empfänger, geräte_antwort) = Antwort::neu();
        let steuerung = LadenSteuerung::Streckenabschnitt(name.clone());
        streckenabschnitt_hinzufügen(
            name,
            (serialisiert, geschwindigkeit),
            geräte_antwort,
            registry.clone(),
            Arc::clone(&lager),
            Rc::clone(&executor),
            gui_sender.clone(),
        )
        .await;
        match empfänger.recv().await {
            Ok(Ok(status)) => ergebnis.status.push(status),
            Ok(Err(meldung)) => ergebnis.fehler.push(LadenFehlschlag { steuerung, meldung }),
            Err(fehler) => {
                let meldung = format!("Antwort fehlgeschlagen: {fehler}");
                ergebnis.fehler.push(LadenFehlschlag { steuerung, meldung });
            },
        }
    }
    for gleis in daten.gleis_steuerungen {
        let (empfänger, geräte_antwort) = Antwort::neu();
        let steuerung = LadenSteuerung::Gleis(gleis.id());
        gleis_steuerung_verarbeiten(
            gleis,
            geräte_antwort,
            registry.clone(),
            Arc::clone(&lager),
            Rc::clone(&executor),
            gui_sender.clone(),
        )
        .await;
        match empfänger.recv().await {
            Ok(Ok(Some(status))) => ergebnis.status.push(status),
            Ok(Ok(None)) => {},
            Ok(Err(meldung)) => ergebnis.fehler.push(LadenFehlschlag { steuerung, meldung }),
            Err(fehler) => {
                let meldung = format!("Antwort fehlgeschlagen: {fehler}");
                ergebnis.fehler.push(LadenFehlschlag { steuerung, meldung });
            },
        }
    }
    let _ = antwort.beantworten(ergebnis);
}

/// Aktualisiere eine Weiche und verwalte ihren typisierten Sender in der Registry.
macro_rules! weiche_steuerung_verarbeiten {
    (
        $id:expr,
        $serialisiert:expr,
        $typ:ident,
        $registry:ident,
        $lager:ident,
        $executor:ident,
        $gui_sender:ident
    ) => {{
        let gleis_id = AnyId::from($id);
        let alt = match $registry
            .with({
                let key = gleis_id.clone();
                move |registry| registry.weichen.remove(&key)
            })
            .await
            .unwrap_or_default()
        {
            Some(WeicheSender::$typ(sender)) => Ok(Some(sender)),
            None => Ok(None),
            Some(anderer) => {
                let key = gleis_id.clone();
                let _ = $registry
                    .with(move |registry| registry.weichen.insert(key, anderer))
                    .await
                    .unwrap_or_default();
                Err("Unerwarteter Weichen-Typ in Registry".to_owned())
            },
        };
        match alt {
            Err(fehler) => Err(fehler),
            Ok(alt) => match weiche_steuerung_aktualisieren(
                $serialisiert,
                alt,
                Arc::clone(&$lager),
                Rc::clone(&$executor),
                $gui_sender.clone(),
            )
            .await
            {
                Ok(Some((status, sender))) => {
                    let key = gleis_id.clone();
                    let _ = $registry
                        .with(move |registry| {
                            registry.weichen.insert(key, WeicheSender::$typ(sender))
                        })
                        .await
                        .unwrap_or_default();
                    Ok(Some(status))
                },
                Ok(None) => Ok(None),
                Err((fehler, wiederhergestellt)) => {
                    if let Some(sender) = wiederhergestellt {
                        let key = gleis_id.clone();
                        let _ = $registry
                            .with(move |registry| {
                                registry.weichen.insert(key, WeicheSender::$typ(sender))
                            })
                            .await
                            .unwrap_or_default();
                    }
                    Err(fehler)
                },
            },
        }
    }};
}

/// Aktualisiere die zu einem Gleis gehörende Kontakt- oder Weichensteuerung.
async fn gleis_steuerung_verarbeiten<Nachricht: From<Ereignis> + 'static>(
    gleis: AnyIdSteuerungSerialisiert,
    antwort: Antwort<Result<Option<Status>, String>>,
    registry: RegistryHandle,
    lager: Arc<RwLock<Lager>>,
    executor: Rc<LocalExecutor<'static>>,
    gui_sender: Sender<Nachricht>,
) {
    let ergebnis = match gleis {
        AnyIdSteuerungSerialisiert::Gerade(id, serialisiert) => {
            kontakt_steuerung_aktualisieren(
                AnyId::from(id),
                serialisiert,
                registry,
                lager,
                executor,
                gui_sender,
            )
            .await
        },
        AnyIdSteuerungSerialisiert::Kurve(id, serialisiert) => {
            kontakt_steuerung_aktualisieren(
                AnyId::from(id),
                serialisiert,
                registry,
                lager,
                executor,
                gui_sender,
            )
            .await
        },
        AnyIdSteuerungSerialisiert::Weiche(id, serialisiert) => {
            weiche_steuerung_verarbeiten!(
                id,
                serialisiert,
                Gerade,
                registry,
                lager,
                executor,
                gui_sender
            )
        },
        AnyIdSteuerungSerialisiert::SKurvenWeiche(id, serialisiert) => {
            weiche_steuerung_verarbeiten!(
                id,
                serialisiert,
                Gerade,
                registry,
                lager,
                executor,
                gui_sender
            )
        },
        AnyIdSteuerungSerialisiert::Kreuzung(id, serialisiert) => {
            weiche_steuerung_verarbeiten!(
                id,
                serialisiert,
                Gerade,
                registry,
                lager,
                executor,
                gui_sender
            )
        },
        AnyIdSteuerungSerialisiert::KurvenWeiche(id, serialisiert) => {
            weiche_steuerung_verarbeiten!(
                id,
                serialisiert,
                Kurve,
                registry,
                lager,
                executor,
                gui_sender
            )
        },
        AnyIdSteuerungSerialisiert::DreiwegeWeiche(id, serialisiert) => {
            weiche_steuerung_verarbeiten!(
                id,
                serialisiert,
                Dreiwege,
                registry,
                lager,
                executor,
                gui_sender
            )
        },
    };
    let _ = antwort.beantworten(ergebnis);
}

/// Verarbeite Registry-Anfragen und Abschlüsse bis zum nächsten Modellbefehl.
async fn nächsten_befehl_empfangen(
    receiver: &channel::Receiver<Befehl>,
    fertig_empfänger: &channel::Receiver<AusführungsId>,
    registry_receiver: &channel::Receiver<RegistryRequest>,
    registry: &mut Registry,
    tasks: &mut HashMap<AusführungsId, smol::Task<()>>,
) -> Option<Befehl> {
    loop {
        let eingabe = race(async { either::Either::Left(receiver.recv().await) }, async {
            either::Either::Right(
                race(async { either::Either::Left(fertig_empfänger.recv().await) }, async {
                    either::Either::Right(registry_receiver.recv().await)
                })
                .await,
            )
        })
        .await;
        match eingabe {
            either::Either::Left(Ok(befehl)) => return Some(befehl),
            either::Either::Left(Err(_))
            | either::Either::Right(either::Either::Left(Err(_)) | either::Either::Right(Err(_))) =>
            {
                return None;
            },
            either::Either::Right(either::Either::Left(Ok(id))) => {
                let _ = tasks.remove(&id);
            },
            either::Either::Right(either::Either::Right(Ok(request))) => {
                (request.0)(registry);
            },
        }
    }
}

/// Brich eine laufende Ausführung ab und benachrichtige die GUI.
fn ausführung_abbrechen<Nachricht: From<Ereignis>>(
    id: AusführungsId,
    tasks: &mut HashMap<AusführungsId, smol::Task<()>>,
    gui_sender: &Sender<Nachricht>,
) {
    if let Some(task) = tasks.remove(&id) {
        drop(task);
        let _ = gui_sender.try_send(
            Ereignis::AusführungBeendet { id, ergebnis: Err(AusführungsFehler::Abgebrochen) }
                .into(),
        );
    }
}

/// Eine asynchrone Lebenszyklusänderung für die serielle Verarbeitung.
type LebenszyklusÄnderung = Pin<Box<dyn Future<Output = ()>>>;

/// Sende eine Lebenszyklusänderung an den FIFO-Task.
fn änderung_senden(
    sender: &Sender<LebenszyklusÄnderung>,
    änderung: impl Future<Output = ()> + 'static,
) {
    if let Err(fehler) = sender.try_send(Box::pin(änderung)) {
        log::debug!(
            "Lebenszyklus-Änderung konnte nicht an den FIFO-Task gesendet werden: {fehler}"
        );
    }
}

/// Starte die FIFO-Verarbeitung von Lebenszyklusbefehlen.
fn starte_änderungs_task(executor: &LocalExecutor<'_>) -> Sender<LebenszyklusÄnderung> {
    let (sender, empfänger) = channel::unbounded::<LebenszyklusÄnderung>();
    executor
        .spawn(async move {
            while let Ok(änderung) = empfänger.recv().await {
                änderung.await;
            }
        })
        .detach();
    sender
}

/// Aktualisiere die Modellanlage, bevor Ereignisse an die GUI weitergeleitet werden.
async fn modell_ereignisse_weiterleiten<Nachricht: From<Ereignis>>(
    anlage: &mut Anlage,
    empfänger: channel::Receiver<Ereignis>,
    gui_sender: Sender<Nachricht>,
) {
    while let Ok(ereignis) = empfänger.recv().await {
        match &ereignis {
            Ereignis::Geändert(änderung) => {
                if let Err(fehler) = anlage.anwenden(änderung.clone()) {
                    let _ = gui_sender.try_send(
                        Ereignis::Fehler {
                            titel: "Anlagenzustand ändern".to_owned(),
                            nachricht: fehler.to_string(),
                        }
                        .into(),
                    );
                    continue;
                }
            },
            Ereignis::Status(_)
            | Ereignis::Fehler { titel: _, nachricht: _ }
            | Ereignis::AusführungBeendet { id: _, ergebnis: _ } => {
                anlage.modell_status(&ereignis);
            },
        }
        let _ = gui_sender.try_send(ereignis.into());
    }
}

/// Starte den Ereignis-Task als Eigentümer der initialen Anlage.
fn starte_modell_ereignisse<Nachricht: From<Ereignis> + 'static>(
    zugtyp: Zugtyp,
    gui_sender: Sender<Nachricht>,
    executor: &LocalExecutor<'_>,
) -> Sender<Ereignis> {
    let (ereignis_sender, ereignis_empfänger) = channel::unbounded();
    executor
        .spawn(async move {
            let mut anlage = Anlage::neu(zugtyp);
            modell_ereignisse_weiterleiten(&mut anlage, ereignis_empfänger, gui_sender).await;
        })
        .detach();
    ereignis_sender
}

/// Verarbeite Modellbefehle, Registry-Anfragen und abgeschlossene Ausführungen.
#[expect(
    clippy::too_many_lines,
    reason = "Die Dispatcher-Schleife hält die zentrale Befehl-zu-Task-Zuordnung zusammen."
)]
pub(super) async fn modell_schleife<Nachricht>(
    receiver: channel::Receiver<Befehl>,
    lager: Arc<RwLock<Lager>>,
    zugtyp: Zugtyp,
    gui_sender: Sender<Nachricht>,
    executor: Rc<LocalExecutor<'static>>,
) where
    Nachricht: From<Ereignis> + Send + 'static,
{
    let ereignis_sender = starte_modell_ereignisse(zugtyp, gui_sender, &executor);
    let mut registry = Registry::default();
    let mut tasks: HashMap<AusführungsId, smol::Task<()>> = HashMap::new();
    let (registry_sender, registry_receiver) = channel::unbounded();
    let registry_handle = RegistryHandle(registry_sender);
    let (fertig_sender, fertig_empfänger) = channel::unbounded::<AusführungsId>();
    let änderung_sender = starte_änderungs_task(&executor);
    let executor_spawn = executor;
    while let Some(befehl) = nächsten_befehl_empfangen(
        &receiver,
        &fertig_empfänger,
        &registry_receiver,
        &mut registry,
        &mut tasks,
    )
    .await
    {
        match befehl {
            Befehl::GeschwindigkeitHinzufügen { name, serialisiert, antwort } => {
                änderung_senden(
                    &änderung_sender,
                    geschwindigkeit_hinzufügen(
                        name,
                        serialisiert,
                        antwort,
                        registry_handle.clone(),
                        Arc::clone(&lager),
                        Rc::clone(&executor_spawn),
                        ereignis_sender.clone(),
                    ),
                );
            },
            Befehl::GeschwindigkeitEntfernen { name, antwort } => {
                änderung_senden(
                    &änderung_sender,
                    geschwindigkeit_entfernen(
                        registry_handle.clone(),
                        name,
                        antwort,
                        ereignis_sender.clone(),
                    ),
                );
            },
            Befehl::StreckenabschnittHinzufügen {
                name,
                serialisiert,
                geschwindigkeit,
                antwort,
            } => {
                änderung_senden(
                    &änderung_sender,
                    streckenabschnitt_hinzufügen(
                        name,
                        (serialisiert, geschwindigkeit),
                        antwort,
                        registry_handle.clone(),
                        Arc::clone(&lager),
                        Rc::clone(&executor_spawn),
                        ereignis_sender.clone(),
                    ),
                );
            },
            Befehl::StreckenabschnittEntfernen { name, antwort } => {
                änderung_senden(
                    &änderung_sender,
                    streckenabschnitt_entfernen(
                        registry_handle.clone(),
                        name,
                        antwort,
                        ereignis_sender.clone(),
                    ),
                );
            },
            Befehl::GleisSteuerung { gleis, antwort } => {
                änderung_senden(
                    &änderung_sender,
                    gleis_steuerung_verarbeiten(
                        gleis,
                        antwort,
                        registry_handle.clone(),
                        Arc::clone(&lager),
                        Rc::clone(&executor_spawn),
                        ereignis_sender.clone(),
                    ),
                );
            },
            Befehl::Laden { daten, antwort } => {
                änderung_senden(
                    &änderung_sender,
                    laden(
                        daten,
                        antwort,
                        registry_handle.clone(),
                        Arc::clone(&lager),
                        Rc::clone(&executor_spawn),
                        ereignis_sender.clone(),
                    ),
                );
            },
            Befehl::Abbrechen(id) => ausführung_abbrechen(id, &mut tasks, &ereignis_sender),
            Befehl::AktionAusführen { id, aktion, einstellungen } => starte_ausführung(
                executor_spawn.as_ref(),
                &mut tasks,
                id,
                ereignis_sender.clone(),
                fertig_sender.clone(),
                einzelaktion_ausführen(aktion, einstellungen, registry_handle.clone()),
            ),
            Befehl::PlanAusführen { id, plan, einstellungen } => starte_ausführung(
                executor_spawn.as_ref(),
                &mut tasks,
                id,
                ereignis_sender.clone(),
                fertig_sender.clone(),
                plan_ausführung(plan, einstellungen, registry_handle.clone()),
            ),
        }
    }
}
