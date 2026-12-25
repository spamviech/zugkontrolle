//! Lebenszyklus von Geräten und die Befehls-Dispatcher-Schleife.

use super::aktionen::{aktion_ausführen, plan_ausführen};
#[cfg(test)]
use super::geräte::kontakt_task;
use super::{
    AktionsFehler, Anschlüsse, Antwort, AnyId, AnyIdSteuerungSerialisiert, Arc, AusführungsFehler,
    AusführungsId, Befehl, Debug, Ereignis, Ergebnis, Fließend, Future, GeschwindigkeitBefehl,
    GeschwindigkeitName, GeschwindigkeitSerialisiert, HashMap, Kontakt, KontaktBefehl,
    KontaktSerialisiert, LadenDaten, LadenErgebnis, Lager, Level, LocalExecutor, MitRichtung,
    Registry, RegistryHandle, Reserviere, RwLock, Sender, Serialisiere, Status,
    StreckenabschnittBefehl, StreckenabschnittName, StreckenabschnittSerialisiert, Weiche,
    WeicheBefehl, WeicheSender, WeicheSerialisiert, WeichenStatusRichtung, WeichenSteuerung,
    channel, starte_geschwindigkeit_task, starte_kontakt_task, starte_streckenabschnitt_task,
    starte_weiche_task,
};
use zugkontrolle_gleis::steuerung::kontakt::MitKontakt as _;

fn ausführung_fehler(fehler: AktionsFehler, index: usize) -> AusführungsFehler {
    match fehler {
        AktionsFehler::NameUnbekannt => AusführungsFehler::NameUnbekannt,
        AktionsFehler::GleisNichtGefunden => AusführungsFehler::GleisNichtGefunden,
        AktionsFehler::Gerät(fehler) => AusführungsFehler::Aktion { index, fehler },
    }
}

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

async fn geschwindigkeit_hinzufügen<Nachricht: From<Ereignis> + 'static>(
    name: GeschwindigkeitName,
    serialisiert: GeschwindigkeitSerialisiert,
    antwort: Antwort<Result<Status, String>>,
    registry: RegistryHandle,
    lager: Arc<RwLock<Lager>>,
    executor: Arc<LocalExecutor<'static>>,
    gui_sender: Sender<Nachricht>,
) {
    let alt = registry
        .with({
            let key = name.clone();
            move |registry| registry.geschwindigkeiten.remove(&key)
        })
        .await
        .unwrap_or_default();
    let mut alt_serialisiert = None;
    let anschlüsse = if let Some(sender) = alt {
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
    let reserviert = serialisiert.reserviere(&mut lager.write(), anschlüsse, (), &(), &mut ());
    let ergebnis = match reserviert {
        Ergebnis::Wert { anschluss, anschlüsse: _ }
        | Ergebnis::WertMitWarnungen { anschluss, fehler: _, anschlüsse: _ } => {
            let status = Status::Geschwindigkeit {
                name: name.clone(),
                wert: anschluss.aktuelle_geschwindigkeit(),
                fahrtrichtung: anschluss.aktuelle_fahrtrichtung(),
            };
            let sender =
                starte_geschwindigkeit_task(executor.as_ref(), name.clone(), anschluss, gui_sender);
            let _ = registry
                .with({
                    let key = name.clone();
                    move |registry| registry.geschwindigkeiten.insert(key, sender)
                })
                .await
                .unwrap_or_default();
            Ok(status)
        },
        Ergebnis::Fehler { fehler, anschlüsse } => {
            let mut meldung = format!("{fehler:?}");
            if let Some(alt_serialisiert) = alt_serialisiert {
                match alt_serialisiert.reserviere(&mut lager.write(), anschlüsse, (), &(), &mut ())
                {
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
                                move |registry| registry.geschwindigkeiten.insert(key, sender)
                            })
                            .await
                            .unwrap_or_default();
                    },
                    Ergebnis::Fehler { fehler, anschlüsse: _ } => {
                        meldung.push_str(&format!("; Wiederherstellen fehlgeschlagen: {fehler:?}"));
                    },
                }
            }
            Err(meldung)
        },
    };
    let _ = antwort.beantworten(ergebnis);
}

async fn geschwindigkeit_entfernen(
    registry: RegistryHandle,
    name: GeschwindigkeitName,
    antwort: Antwort<Result<(), String>>,
) {
    let sender = registry
        .with({
            let key = name.clone();
            move |registry| registry.geschwindigkeiten.remove(&key)
        })
        .await
        .unwrap_or_default();
    if let Some(sender) = sender {
        let (empfänger, entnehmen) = Antwort::neu();
        let _ = sender.send(GeschwindigkeitBefehl::Entnehmen { antwort: entnehmen }).await;
        let _ = empfänger.recv().await;
    }
    let _ = antwort.beantworten(Ok(()));
}

async fn streckenabschnitt_hinzufügen<Nachricht: From<Ereignis> + 'static>(
    name: StreckenabschnittName,
    serialisiert: StreckenabschnittSerialisiert,
    antwort: Antwort<Result<Status, String>>,
    registry: RegistryHandle,
    lager: Arc<RwLock<Lager>>,
    executor: Arc<LocalExecutor<'static>>,
    gui_sender: Sender<Nachricht>,
) {
    let alt = registry
        .with({
            let key = name.clone();
            move |registry| registry.streckenabschnitte.remove(&key)
        })
        .await
        .unwrap_or_default();
    let mut alt_serialisiert = None;
    let anschlüsse = if let Some(sender) = alt {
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
    let reserviert = serialisiert.reserviere(&mut lager.write(), anschlüsse, (), &(), &mut ());
    let ergebnis = match reserviert {
        Ergebnis::Wert { anschluss, anschlüsse: _ }
        | Ergebnis::WertMitWarnungen { anschluss, fehler: _, anschlüsse: _ } => {
            let status = Status::Streckenabschnitt {
                name: name.clone(),
                fließend: anschluss.fließend() == Fließend::Fließend,
            };
            let sender = starte_streckenabschnitt_task(
                executor.as_ref(),
                name.clone(),
                anschluss,
                gui_sender,
            );
            let _ = registry
                .with({
                    let key = name.clone();
                    move |registry| registry.streckenabschnitte.insert(key, sender)
                })
                .await
                .unwrap_or_default();
            Ok(status)
        },
        Ergebnis::Fehler { fehler, anschlüsse } => {
            let mut meldung = format!("{fehler:?}");
            if let Some(alt_serialisiert) = alt_serialisiert {
                match alt_serialisiert.reserviere(&mut lager.write(), anschlüsse, (), &(), &mut ())
                {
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
                                move |registry| registry.streckenabschnitte.insert(key, sender)
                            })
                            .await
                            .unwrap_or_default();
                    },
                    Ergebnis::Fehler { fehler, anschlüsse: _ } => {
                        meldung.push_str(&format!("; Wiederherstellen fehlgeschlagen: {fehler:?}"));
                    },
                }
            }
            Err(meldung)
        },
    };
    let _ = antwort.beantworten(ergebnis);
}

async fn streckenabschnitt_entfernen(
    registry: RegistryHandle,
    name: StreckenabschnittName,
    antwort: Antwort<Result<(), String>>,
) {
    let sender = registry
        .with({
            let key = name.clone();
            move |registry| registry.streckenabschnitte.remove(&key)
        })
        .await
        .unwrap_or_default();
    if let Some(sender) = sender {
        let (empfänger, entnehmen) = Antwort::neu();
        let _ = sender.send(StreckenabschnittBefehl::Entnehmen { antwort: entnehmen }).await;
        let _ = empfänger.recv().await;
    }
    let _ = antwort.beantworten(Ok(()));
}

async fn kontakt_steuerung_aktualisieren<Nachricht: From<Ereignis> + 'static>(
    id: AnyId,
    serialisiert: Option<KontaktSerialisiert>,
    registry: RegistryHandle,
    lager: Arc<RwLock<Lager>>,
    executor: Arc<LocalExecutor<'static>>,
    gui_sender: Sender<Nachricht>,
) -> Result<Option<Status>, String> {
    let alt = registry
        .with({
            let key = id.clone();
            move |registry| registry.kontakte.remove(&key)
        })
        .await
        .unwrap_or_default();
    let mut alt_serialisiert = None;
    let anschlüsse = if let Some(sender) = alt {
        let (empfänger, entnehmen) = Antwort::neu();
        sender
            .send(KontaktBefehl::Entnehmen { antwort: entnehmen })
            .await
            .map_err(|_| "Kontakt-Task wurde beendet".to_owned())?;
        let gerät =
            empfänger.recv().await.map_err(|_| "Kontakt-Task hat nicht geantwortet".to_owned())?;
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
        serialisiert.reserviere(&mut lager.write(), anschlüsse, level_sender, &(), &mut ());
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
                    move |registry| registry.kontakte.insert(key, kontakt_sender)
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
                match alt_serialisiert.reserviere(
                    &mut lager.write(),
                    anschlüsse,
                    alt_level_sender,
                    &(),
                    &mut (),
                ) {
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
                            .with(move |registry| registry.kontakte.insert(key, alt_kontakt_sender))
                            .await
                            .unwrap_or_default();
                    },
                    Ergebnis::Fehler { fehler, anschlüsse: _ } => {
                        meldung.push_str(&format!("; Wiederherstellen fehlgeschlagen: {fehler:?}"));
                    },
                }
            }
            Err(meldung)
        },
    }
}

async fn weiche_steuerung_aktualisieren<Nachricht, T, R, A, Serialisiert>(
    serialisiert: Option<WeicheSerialisiert<T, Serialisiert>>,
    alt: Option<Sender<WeicheBefehl<R, Weiche<T, A>>>>,
    lager: Arc<RwLock<Lager>>,
    executor: Arc<LocalExecutor<'static>>,
    gui_sender: Sender<Nachricht>,
) -> Result<
    Option<(Status, Sender<WeicheBefehl<R, Weiche<T, A>>>)>,
    (String, Option<Sender<WeicheBefehl<R, Weiche<T, A>>>>),
>
where
    Nachricht: From<Ereignis> + 'static,
    T: WeichenSteuerung<R> + MitRichtung<R> + Clone + Debug + 'static,
    R: Clone + Debug + Into<WeichenStatusRichtung> + 'static,
    A: zugkontrolle_typen::nachschlagen::Nachschlagen<R, zugkontrolle_anschluss::OutputAnschluss>
        + Serialisiere<Serialisiert>
        + 'static,
    Serialisiert: Clone + Reserviere<A, MoveArg = (), RefArg = (), MutRefArg = ()>,
{
    let mut alt_serialisiert = None;
    let anschlüsse = if let Some(sender) = alt {
        let (empfänger, entnehmen) = Antwort::neu();
        sender
            .send(WeicheBefehl::Entnehmen { antwort: entnehmen })
            .await
            .map_err(|_| ("Weichen-Task wurde beendet".to_owned(), None))?;
        let gerät = empfänger
            .recv()
            .await
            .map_err(|_| ("Weichen-Task hat nicht geantwortet".to_owned(), None))?;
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
    let reserviert = serialisiert.reserviere(&mut lager.write(), anschlüsse, (), &(), &mut ());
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
                    Ergebnis::Fehler { fehler, anschlüsse: _ } => {
                        meldung.push_str(&format!("; Wiederherstellen fehlgeschlagen: {fehler:?}"));
                    },
                }
            }
            Err((meldung, None))
        },
    }
}

async fn hardware_entnehmen(registry: &RegistryHandle) {
    let (geschwindigkeiten, streckenabschnitte, weichen, kontakte) = {
        registry
            .with(|registry| {
                (
                    std::mem::take(&mut registry.geschwindigkeiten),
                    std::mem::take(&mut registry.streckenabschnitte),
                    std::mem::take(&mut registry.weichen),
                    std::mem::take(&mut registry.kontakte),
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

async fn laden<Nachricht: From<Ereignis> + 'static>(
    daten: LadenDaten,
    antwort: Antwort<LadenErgebnis>,
    registry: RegistryHandle,
    lager: Arc<RwLock<Lager>>,
    executor: Arc<LocalExecutor<'static>>,
    gui_sender: Sender<Nachricht>,
) {
    hardware_entnehmen(&registry).await;
    let mut ergebnis = LadenErgebnis::default();

    for (name, serialisiert) in daten.geschwindigkeiten {
        let (empfänger, antwort) = Antwort::neu();
        geschwindigkeit_hinzufügen(
            name,
            serialisiert,
            antwort,
            registry.clone(),
            lager.clone(),
            executor.clone(),
            gui_sender.clone(),
        )
        .await;
        match empfänger.recv().await {
            Ok(Ok(status)) => ergebnis.status.push(status),
            Ok(Err(fehler)) => ergebnis.fehler.push(fehler),
            Err(fehler) => ergebnis.fehler.push(format!("Antwort fehlgeschlagen: {fehler}")),
        }
    }
    for (name, serialisiert, geschwindigkeit) in daten.streckenabschnitte {
        let (empfänger, antwort) = Antwort::neu();
        streckenabschnitt_hinzufügen(
            name,
            serialisiert,
            antwort,
            registry.clone(),
            lager.clone(),
            executor.clone(),
            gui_sender.clone(),
        )
        .await;
        // Die Zuordnung zur Geschwindigkeit wird von der GUI-Kopie verwaltet.
        let _ = geschwindigkeit;
        match empfänger.recv().await {
            Ok(Ok(status)) => ergebnis.status.push(status),
            Ok(Err(fehler)) => ergebnis.fehler.push(fehler),
            Err(fehler) => ergebnis.fehler.push(format!("Antwort fehlgeschlagen: {fehler}")),
        }
    }
    for gleis in daten.gleis_steuerungen {
        let (empfänger, antwort) = Antwort::neu();
        gleis_steuerung_verarbeiten(
            gleis,
            antwort,
            registry.clone(),
            lager.clone(),
            executor.clone(),
            gui_sender.clone(),
        )
        .await;
        match empfänger.recv().await {
            Ok(Ok(Some(status))) => ergebnis.status.push(status),
            Ok(Ok(None)) => {},
            Ok(Err(fehler)) => ergebnis.fehler.push(fehler),
            Err(fehler) => ergebnis.fehler.push(format!("Antwort fehlgeschlagen: {fehler}")),
        }
    }
    let _ = antwort.beantworten(ergebnis);
}

async fn gleis_steuerung_verarbeiten<Nachricht: From<Ereignis> + 'static>(
    gleis: AnyIdSteuerungSerialisiert,
    antwort: Antwort<Result<Option<Status>, String>>,
    registry: RegistryHandle,
    lager: Arc<RwLock<Lager>>,
    executor: Arc<LocalExecutor<'static>>,
    gui_sender: Sender<Nachricht>,
) {
    macro_rules! weiche_steuerung_verarbeiten {
        ($id:expr, $serialisiert:expr, $typ:ident) => {{
            let gleis_id = AnyId::from($id);
            let alt = match registry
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
                    let _ = registry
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
                    lager.clone(),
                    executor.clone(),
                    gui_sender.clone(),
                )
                .await
                {
                    Ok(Some((status, sender))) => {
                        let key = gleis_id.clone();
                        let _ = registry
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
                            let _ = registry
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
            weiche_steuerung_verarbeiten!(id, serialisiert, Gerade)
        },
        AnyIdSteuerungSerialisiert::SKurvenWeiche(id, serialisiert) => {
            weiche_steuerung_verarbeiten!(id, serialisiert, Gerade)
        },
        AnyIdSteuerungSerialisiert::Kreuzung(id, serialisiert) => {
            weiche_steuerung_verarbeiten!(id, serialisiert, Gerade)
        },
        AnyIdSteuerungSerialisiert::KurvenWeiche(id, serialisiert) => {
            weiche_steuerung_verarbeiten!(id, serialisiert, Kurve)
        },
        AnyIdSteuerungSerialisiert::DreiwegeWeiche(id, serialisiert) => {
            weiche_steuerung_verarbeiten!(id, serialisiert, Dreiwege)
        },
    };
    let _ = antwort.beantworten(ergebnis);
}

pub(super) async fn modell_schleife<Nachricht: Send + 'static>(
    receiver: channel::Receiver<Befehl>,
    lager: Arc<RwLock<Lager>>,
    gui_sender: Sender<Nachricht>,
    executor: Arc<LocalExecutor<'static>>,
) where
    Nachricht: From<Ereignis>,
{
    let mut registry = Registry::default();
    let mut tasks: HashMap<AusführungsId, smol::Task<()>> = HashMap::new();
    let (registry_sender, registry_receiver) = channel::unbounded();
    let registry_handle = RegistryHandle(registry_sender);
    let (fertig_sender, fertig_empfänger) = channel::unbounded::<AusführungsId>();
    let executor_spawn = executor;
    let _fertig_sender = fertig_sender;
    loop {
        let eingabe =
            smol::future::race(async { either::Either::Left(receiver.recv().await) }, async {
                either::Either::Right(
                    smol::future::race(
                        async { either::Either::Left(fertig_empfänger.recv().await) },
                        async { either::Either::Right(registry_receiver.recv().await) },
                    )
                    .await,
                )
            })
            .await;
        let befehl = match eingabe {
            either::Either::Left(Ok(befehl)) => befehl,
            either::Either::Left(Err(_)) => break,
            either::Either::Right(either::Either::Left(Ok(id))) => {
                let _ = tasks.remove(&id);
                continue;
            },
            either::Either::Right(either::Either::Left(Err(_))) => break,
            either::Either::Right(either::Either::Right(Ok(request))) => {
                (request.0)(&mut registry);
                continue;
            },
            either::Either::Right(either::Either::Right(Err(_))) => break,
        };
        match befehl {
            Befehl::GeschwindigkeitHinzufügen { name, serialisiert, antwort } => {
                executor_spawn
                    .spawn(geschwindigkeit_hinzufügen(
                        name,
                        serialisiert,
                        antwort,
                        registry_handle.clone(),
                        lager.clone(),
                        executor_spawn.clone(),
                        gui_sender.clone(),
                    ))
                    .detach();
            },
            Befehl::GeschwindigkeitEntfernen { name, antwort } => {
                executor_spawn
                    .spawn(geschwindigkeit_entfernen(registry_handle.clone(), name, antwort))
                    .detach();
            },
            Befehl::StreckenabschnittHinzufügen {
                name,
                serialisiert,
                geschwindigkeit: _,
                antwort,
            } => {
                executor_spawn
                    .spawn(streckenabschnitt_hinzufügen(
                        name,
                        serialisiert,
                        antwort,
                        registry_handle.clone(),
                        lager.clone(),
                        executor_spawn.clone(),
                        gui_sender.clone(),
                    ))
                    .detach();
            },
            Befehl::StreckenabschnittEntfernen { name, antwort } => {
                executor_spawn
                    .spawn(streckenabschnitt_entfernen(registry_handle.clone(), name, antwort))
                    .detach();
            },
            Befehl::GleisSteuerung { gleis, antwort } => {
                executor_spawn
                    .spawn(gleis_steuerung_verarbeiten(
                        gleis,
                        antwort,
                        registry_handle.clone(),
                        lager.clone(),
                        executor_spawn.clone(),
                        gui_sender.clone(),
                    ))
                    .detach();
            },
            Befehl::Laden { daten, antwort } => {
                executor_spawn
                    .spawn(laden(
                        daten,
                        antwort,
                        registry_handle.clone(),
                        lager.clone(),
                        executor_spawn.clone(),
                        gui_sender.clone(),
                    ))
                    .detach();
            },
            Befehl::Abbrechen(id) => {
                if let Some(task) = tasks.remove(&id) {
                    drop(task);
                    let _ = gui_sender.try_send(
                        Ereignis::AusführungBeendet {
                            id,
                            ergebnis: Err(AusführungsFehler::Abgebrochen),
                        }
                        .into(),
                    );
                }
            },
            Befehl::AktionAusführen { id, aktion, einstellungen } => {
                let registry = registry_handle.clone();
                starte_ausführung(
                    executor_spawn.as_ref(),
                    &mut tasks,
                    id,
                    gui_sender.clone(),
                    _fertig_sender.clone(),
                    async move {
                        aktion_ausführen(aktion, einstellungen, registry)
                            .await
                            .map_err(|fehler| ausführung_fehler(fehler, 0))
                    },
                );
            },
            Befehl::PlanAusführen { id, plan, einstellungen } => {
                let registry = registry_handle.clone();
                starte_ausführung(
                    executor_spawn.as_ref(),
                    &mut tasks,
                    id,
                    gui_sender.clone(),
                    _fertig_sender.clone(),
                    async move {
                        plan_ausführen(plan, einstellungen, registry)
                            .await
                            .map_err(|(index, fehler)| ausführung_fehler(fehler, index))
                    },
                );
            },
        }
    }
}

#[cfg(test)]
#[path = "lebenszyklus/test.rs"]
mod test;
