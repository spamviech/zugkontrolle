//! Tests für lebenszyklus im Modell-Thread.

use std::{iter::from_fn, time::Duration};

use zugkontrolle_anschluss::{OutputSerialisiert, polarität::Polarität, trigger::Trigger};
use zugkontrolle_gleis::{
    gerade::Gerade,
    steuerung::{
        geschwindigkeit::{LeiterSerialisiert, MittelleiterSerialisiert},
        kontakt::Name as KontaktName,
        streckenabschnitt::StreckenabschnittSerialisiert,
    },
    weiche::gerade as gerade_weiche,
};
use zugkontrolle_id::GleisId;
use zugkontrolle_typen::farbe::Farbe;

use super::super::test::*;
use super::*;
use crate::*;
use crate::{LadenDaten, LadenErgebnis};

#[test]
fn registry_anfrage_wird_vor_dem_nächsten_befehl_verarbeitet() {
    use smol::future::{or, zip};

    let (befehl_sender, befehl_empfänger) = channel::unbounded();
    let (_fertig_sender, fertig_empfänger) = channel::unbounded();
    let (registry_sender, registry_empfänger) = channel::unbounded();
    let (bearbeitet_sender, bearbeitet_empfänger) = channel::bounded(1);
    let mut registry = Registry::default();
    let mut tasks = HashMap::new();
    let test = async {
        registry_sender
            .send(RegistryRequest(Box::new(move |_registry| {
                let _ = bearbeitet_sender.try_send(());
            })))
            .await
            .map_err(|_fehler| ())
            .expect("Registry-Anfrage gesendet");
        bearbeitet_empfänger.recv().await.expect("Registry-Anfrage verarbeitet");
        befehl_sender
            .send(Befehl::Abbrechen(AusführungsId(42)))
            .await
            .expect("Modellbefehl gesendet");
    };
    let befehl = nächsten_befehl_empfangen(
        &befehl_empfänger,
        &fertig_empfänger,
        &registry_empfänger,
        &mut registry,
        &mut tasks,
    );
    let ergebnis = smol::block_on(or(async { Some(zip(befehl, test).await.0) }, async {
        let _ = Timer::after(Duration::from_secs(1)).await;
        None
    }))
    .expect("Registry-Anfrage und Befehl müssen verarbeitet werden");
    assert!(matches!(ergebnis, Some(Befehl::Abbrechen(AusführungsId(42)))));
}

#[test]
fn gerätestatus_wird_vor_weiterleitung_in_anlage_übernommen() {
    use smol::future::zip;
    use zugkontrolle_gleis::steuerung::status::StreckenabschnittStatus;

    let mut anlage = Anlage::neu(Zugtyp::lego().clone());
    let name = StreckenabschnittName("Abschnitt".to_owned());
    let serialisiert = StreckenabschnittSerialisiert::neu_serialisiert(
        Farbe::default(),
        OutputSerialisiert::Pin { pin: 7, polarität: Polarität::Normal },
    );
    let _ = anlage.streckenabschnitt_hinzufügen(
        name.clone(),
        StreckenabschnittStatus::neu(serialisiert, Fließend::Gesperrt),
        None,
    );
    let executor = LocalExecutor::new();
    let (eingang, empfänger) = channel::unbounded();
    let (gui_sender, gui_empfänger) = channel::unbounded::<Ereignis>();
    smol::block_on(executor.run(async {
        let ((), ()) = zip(
            modell_ereignisse_weiterleiten(&mut anlage, empfänger, gui_sender),
            async {
                let status = Status::Streckenabschnitt { name: name.clone(), fließend: true };
                eingang.send(Ereignis::Status(status.clone())).await.expect("Status senden");
                assert!(matches!(gui_empfänger.recv().await, Ok(Ereignis::Status(gemeldet)) if gemeldet == status));
                drop(eingang);
            },
        )
        .await;
    }));
    assert_eq!(
        anlage.streckenabschnitt_status(&name).expect("Abschnitt").fließend,
        Fließend::Fließend
    );
}

#[test]
fn status_erreicht_gui_vor_aktionsabschluss() {
    use smol::future::or;

    let _sperre = sperre_pins();
    let (gui_sender, gui_empfänger) = channel::unbounded::<Ereignis>();
    let modell =
        Modell::starten(Arc::new(RwLock::new(lager())), Zugtyp::lego().clone(), gui_sender);
    let name = StreckenabschnittName("Reihenfolge".to_owned());
    let (empfänger, antwort) = Antwort::neu();
    modell
        .try_send(Befehl::StreckenabschnittHinzufügen {
            name: name.clone(),
            serialisiert: StreckenabschnittSerialisiert::neu_serialisiert(
                Farbe::default(),
                OutputSerialisiert::Pin { pin: 7, polarität: Polarität::Normal },
            ),
            geschwindigkeit: None,
            antwort,
        })
        .expect("Streckenabschnitt hinzufügen");
    let _ = smol::block_on(empfänger.recv()).expect("Antwort").expect("Reservierung");
    let id = AusführungsId(123);
    modell
        .try_send(Befehl::AktionAusführen {
            id,
            aktion: AktionEnum::Streckenabschnitt(AktionStreckenabschnitt::Strom {
                streckenabschnitt: name.clone(),
                fließend: Fließend::Fließend,
            }),
            einstellungen: einstellungen(),
        })
        .expect("Aktion senden");
    let (erstes, zweites, drittes) = smol::block_on(or(
        async {
            Some((
                gui_empfänger.recv().await,
                gui_empfänger.recv().await,
                gui_empfänger.recv().await,
            ))
        },
        async {
            let _ = Timer::after(Duration::from_secs(2)).await;
            None
        },
    ))
    .expect("Ereignisse rechtzeitig empfangen");
    assert!(matches!(
        erstes,
        Ok(Ereignis::Geändert(Änderung::StreckenabschnittHinzugefügt {
            name: gemeldet,
            status: _,
            geschwindigkeit: _,
        }))
            if gemeldet == name
    ));
    assert!(matches!(zweites, Ok(Ereignis::Status(Status::Streckenabschnitt {
        name: gemeldet, fließend: true,
    })) if gemeldet == name));
    assert!(matches!(drittes, Ok(Ereignis::AusführungBeendet {
        id: beendet, ergebnis: Ok(()),
    }) if beendet == id));
}

#[test]
fn wiederherstellungsfehler_wird_an_meldung_angehängt() {
    let mut meldung = "Reservierung fehlgeschlagen".to_owned();
    wiederherstellungsfehler_anhängen(&mut meldung, &["Pin belegt"]);
    assert_eq!(
        meldung,
        "Reservierung fehlgeschlagen; Wiederherstellen fehlgeschlagen: [\"Pin belegt\"]"
    );
}

#[test]
fn geschwindigkeit_und_streckenabschnitt_hinzufügen_und_entfernen() {
    let _sperre = sperre_pins();
    let lager = Arc::new(RwLock::new(lager()));
    let (gui_sender, _gui_empfänger) = channel::unbounded::<Ereignis>();
    let modell = Modell::starten(Arc::clone(&lager), Zugtyp::lego().clone(), gui_sender);

    let geschwindigkeit_name = GeschwindigkeitName("Modell-Geschwindigkeit".to_owned());
    let geschwindigkeit = GeschwindigkeitSerialisiert {
        leiter: LeiterSerialisiert::Mittelleiter(MittelleiterSerialisiert::default()),
    };
    let (empfänger, antwort) = Antwort::neu();
    modell
        .try_send(Befehl::GeschwindigkeitHinzufügen {
            name: geschwindigkeit_name.clone(),
            serialisiert: geschwindigkeit,
            antwort,
        })
        .expect("Geschwindigkeit-Hinzufügen gesendet");
    assert!(matches!(
        smol::block_on(empfänger.recv()).expect("Geschwindigkeit-Hinzufügen Antwort"),
        Ok(Status::Geschwindigkeit { name, wert: 0, fahrtrichtung: _ }) if name == geschwindigkeit_name
    ));

    let streckenabschnitt_name = StreckenabschnittName("Modell-Streckenabschnitt".to_owned());
    let serialisiert = StreckenabschnittSerialisiert::neu_serialisiert(
        Farbe::default(),
        OutputSerialisiert::Pin { pin: 7, polarität: Polarität::Normal },
    );
    let (abschnitt_empfänger, abschnitt_antwort) = Antwort::neu();
    modell
        .try_send(Befehl::StreckenabschnittHinzufügen {
            name: streckenabschnitt_name.clone(),
            serialisiert,
            geschwindigkeit: Some(geschwindigkeit_name.clone()),
            antwort: abschnitt_antwort,
        })
        .expect("Streckenabschnitt-Hinzufügen gesendet");
    assert!(matches!(
        smol::block_on(abschnitt_empfänger.recv()).expect("Streckenabschnitt-Hinzufügen Antwort"),
        Ok(Status::Streckenabschnitt { name, fließend: false }) if name == streckenabschnitt_name
    ));

    let (abschnitt_entfernt, abschnitt_entfernen) = Antwort::neu();
    modell
        .try_send(Befehl::StreckenabschnittEntfernen {
            name: streckenabschnitt_name,
            antwort: abschnitt_entfernen,
        })
        .expect("Streckenabschnitt-Entfernen gesendet");
    smol::block_on(abschnitt_entfernt.recv())
        .expect("Streckenabschnitt-Entfernen Antwort")
        .expect("Streckenabschnitt entfernt");

    let (geschwindigkeit_entfernt, geschwindigkeit_entfernen) = Antwort::neu();
    modell
        .try_send(Befehl::GeschwindigkeitEntfernen {
            name: geschwindigkeit_name,
            antwort: geschwindigkeit_entfernen,
        })
        .expect("Geschwindigkeit-Entfernen gesendet");
    smol::block_on(geschwindigkeit_entfernt.recv())
        .expect("Geschwindigkeit-Entfernen Antwort")
        .expect("Geschwindigkeit entfernt");
    let _pin_wieder_frei =
        lager.write().reserviere_pin(7).expect("Streckenabschnitt-Pin freigegeben");
}

#[test]
fn lebenszyklusbefehle_werden_in_reihenfolge_ausgeführt() {
    let _sperre = sperre_pins();
    let lager = Arc::new(RwLock::new(lager()));
    let (gui_sender, _gui_empfänger) = channel::unbounded::<Ereignis>();
    let modell = Modell::starten(Arc::clone(&lager), Zugtyp::lego().clone(), gui_sender);
    let name = StreckenabschnittName("FIFO".to_owned());
    let serialisiert = |pin| {
        StreckenabschnittSerialisiert::neu_serialisiert(
            Farbe::default(),
            OutputSerialisiert::Pin { pin, polarität: Polarität::Normal },
        )
    };
    let (erste, erste_antwort) = Antwort::neu();
    let (zweite, zweite_antwort) = Antwort::neu();
    let (entfernt, entfernen_antwort) = Antwort::neu();
    let (letzte, letzte_antwort) = Antwort::neu();
    for (pin, antwort) in [(7, erste_antwort), (8, zweite_antwort)] {
        modell
            .try_send(Befehl::StreckenabschnittHinzufügen {
                name: name.clone(),
                serialisiert: serialisiert(pin),
                geschwindigkeit: None,
                antwort,
            })
            .expect("Hinzufügen gesendet");
    }
    modell
        .try_send(Befehl::StreckenabschnittEntfernen {
            name: name.clone(),
            antwort: entfernen_antwort,
        })
        .expect("Entfernen gesendet");
    modell
        .try_send(Befehl::StreckenabschnittHinzufügen {
            name,
            serialisiert: serialisiert(9),
            geschwindigkeit: None,
            antwort: letzte_antwort,
        })
        .expect("Erneutes Hinzufügen gesendet");
    for empfänger in [erste, zweite, letzte] {
        let _status =
            smol::block_on(empfänger.recv()).expect("Antwort").expect("Reservierung erfolgreich");
    }
    smol::block_on(entfernt.recv()).expect("Antwort").expect("Entfernen erfolgreich");
    let mut lager = lager.write();
    let _pin_7 = lager.reserviere_pin(7).expect("Erster Pin freigegeben");
    let _pin_8 = lager.reserviere_pin(8).expect("Zweiter Pin freigegeben");
    let _ = lager.reserviere_pin(9).expect_err("Letzter Pin noch reserviert");
}

#[test]
fn wiederherstellung_gibt_lager_vor_registry_await_frei() {
    let _sperre = sperre_pins();
    let lager = Arc::new(RwLock::new(lager()));
    let _belegt = lager.write().reserviere_pin(8).expect("Pin für Fehlversuch reserviert");
    let executor = Rc::new(LocalExecutor::new());
    let (registry_sender, registry_empfänger) = channel::unbounded();
    let registry_handle = RegistryHandle(registry_sender);
    let (gui_sender, _gui_empfänger) = channel::unbounded::<Ereignis>();
    let name = StreckenabschnittName("Wiederherstellung".to_owned());
    let serialisiert = |pin| {
        StreckenabschnittSerialisiert::neu_serialisiert(
            Farbe::default(),
            OutputSerialisiert::Pin { pin, polarität: Polarität::Normal },
        )
    };

    smol::block_on(executor.run(async {
        let mut registry = Registry::default();
        for (pin, erwartet_fehler) in [(7, false), (8, true)] {
            let (empfänger, antwort) = Antwort::neu();
            let task = executor.spawn(streckenabschnitt_hinzufügen(
                name.clone(),
                (serialisiert(pin), None),
                antwort,
                registry_handle.clone(),
                Arc::clone(&lager),
                Rc::clone(&executor),
                gui_sender.clone(),
            ));
            let entfernen = registry_empfänger.recv().await.expect("Registry-Entfernen");
            (entfernen.0)(&mut registry);
            let einfügen = registry_empfänger.recv().await.expect("Registry-Einfügen");
            assert!(lager.try_write().is_some(), "Lager beim Registry-Await noch gesperrt");
            (einfügen.0)(&mut registry);
            assert_eq!(empfänger.recv().await.expect("Antwort").is_err(), erwartet_fehler);
            task.await;
        }
        assert!(registry.streckenabschnitte.contains_key(&name));
    }));
}

#[test]
fn laden_ersetzt_hardware_und_gibt_alte_anschlüsse_frei() {
    let _sperre = sperre_pins();
    let lager = Arc::new(RwLock::new(lager()));
    let (gui_sender, _gui_empfänger) = channel::unbounded::<Ereignis>();
    let modell = Modell::starten(Arc::clone(&lager), Zugtyp::lego().clone(), gui_sender);
    let daten = LadenDaten {
        streckenabschnitte: vec![(
            StreckenabschnittName("Geladen".to_owned()),
            StreckenabschnittSerialisiert::neu_serialisiert(
                Farbe::default(),
                OutputSerialisiert::Pin { pin: 8, polarität: Polarität::Normal },
            ),
            None,
        )],
        ..LadenDaten::default()
    };
    let (empfänger, antwort) = Antwort::<LadenErgebnis>::neu();
    modell.try_send(Befehl::Laden { daten, antwort }).expect("Laden gesendet");
    let geladen = smol::block_on(empfänger.recv()).expect("Laden Antwort");
    assert!(geladen.fehler.is_empty(), "{:?}", geladen.fehler);
    assert!(matches!(
        geladen.status.as_slice(),
        [Status::Streckenabschnitt { name, fließend: false }] if name.0 == "Geladen"
    ));

    let (leeren_empfänger, leeren_antwort) = Antwort::neu();
    modell
        .try_send(Befehl::Laden { daten: LadenDaten::default(), antwort: leeren_antwort })
        .expect("Leeren Zustand laden");
    let geleert = smol::block_on(leeren_empfänger.recv()).expect("Leeren Antwort");
    assert!(geleert.fehler.is_empty(), "{:?}", geleert.fehler);
    assert_eq!(geleert.status, Vec::<Status>::new());
    let _pin_frei = lager.write().reserviere_pin(8).expect("Alter Anschluss wurde freigegeben");
}

#[test]
fn gleis_weichen_steuerung_hinzufügen_und_entfernen() {
    let _sperre = sperre_pins();
    let lager = Arc::new(RwLock::new(lager()));
    let (gui_sender, _gui_empfänger) = channel::unbounded::<Ereignis>();
    let modell = Modell::starten(Arc::clone(&lager), Zugtyp::lego().clone(), gui_sender);
    let id = GleisId::<gerade_weiche::Weiche>::neu().expect("GleisId verfügbar");
    let serialisiert = WeicheSerialisiert::neu(
        WeicheName("Weiche-Lifecycle".to_owned()),
        gerade_weiche::Richtung::Gerade,
        gerade_weiche::RichtungAnschlüsseSerialisiert {
            gerade: OutputSerialisiert::Pin { pin: 9, polarität: Polarität::Normal },
            kurve: OutputSerialisiert::Pin { pin: 10, polarität: Polarität::Normal },
        },
    );
    let (empfänger, antwort) = Antwort::neu();
    modell
        .try_send(Befehl::GleisSteuerung {
            gleis: AnyIdSteuerungSerialisiert::Weiche(id.clone(), Some(serialisiert)),
            antwort,
        })
        .expect("Weichen-Hinzufügen gesendet");
    assert!(matches!(
        smol::block_on(empfänger.recv()).expect("Weichen-Hinzufügen Antwort"),
        Ok(Some(Status::Weiche { name, richtung }))
            if name.0 == "Weiche-Lifecycle"
                && richtung == Some(WeichenStatusRichtung::Gerade(
                    gerade_weiche::Richtung::Gerade
                ))
    ));

    let (entfernen_empfänger, entfernen_antwort) = Antwort::neu();
    modell
        .try_send(Befehl::GleisSteuerung {
            gleis: AnyIdSteuerungSerialisiert::Weiche(id, None),
            antwort: entfernen_antwort,
        })
        .expect("Weichen-Entfernen gesendet");
    assert!(matches!(
        smol::block_on(entfernen_empfänger.recv()).expect("Weichen-Entfernen Antwort"),
        Ok(None)
    ));
    let mut lager = lager.write();
    let _gerade_pin_frei = lager.reserviere_pin(9).expect("Weichen-Pin freigegeben");
    let _kurven_pin_frei = lager.reserviere_pin(10).expect("Weichen-Pin freigegeben");
}

#[test]
fn weichensteuerung_wird_bei_reservierungsfehler_wiederhergestellt() {
    let _sperre = sperre_pins();
    let lager = Arc::new(RwLock::new(lager()));
    let belegt = lager.write().reserviere_pin(11).expect("Pin für Fehlversuch reserviert");
    let id = GleisId::<gerade_weiche::Weiche>::neu().expect("GleisId verfügbar");
    let (gui_sender, _gui_empfänger) = channel::unbounded::<Ereignis>();
    let modell = Modell::starten(Arc::clone(&lager), Zugtyp::lego().clone(), gui_sender);
    let serialisiert = |name: &str, gerade, kurve| {
        WeicheSerialisiert::neu(
            WeicheName(name.to_owned()),
            gerade_weiche::Richtung::Gerade,
            gerade_weiche::RichtungAnschlüsseSerialisiert {
                gerade: OutputSerialisiert::Pin { pin: gerade, polarität: Polarität::Normal },
                kurve: OutputSerialisiert::Pin { pin: kurve, polarität: Polarität::Normal },
            },
        )
    };

    let (empfänger, antwort) = Antwort::neu();
    modell
        .try_send(Befehl::GleisSteuerung {
            gleis: AnyIdSteuerungSerialisiert::Weiche(
                id.clone(),
                Some(serialisiert("Ursprüngliche Weiche", 9, 10)),
            ),
            antwort,
        })
        .expect("Erste Weichensteuerung gesendet");
    let _ = smol::block_on(empfänger.recv())
        .expect("Erste Weichensteuerung: Antwort")
        .expect("Erste Weichensteuerung reserviert");

    let (fehler_empfänger, fehler_antwort) = Antwort::neu();
    modell
        .try_send(Befehl::GleisSteuerung {
            gleis: AnyIdSteuerungSerialisiert::Weiche(
                id.clone(),
                Some(serialisiert("Fehlgeschlagene Weiche", 11, 12)),
            ),
            antwort: fehler_antwort,
        })
        .expect("Fehlerhafte Anpassung gesendet");
    let _ = smol::block_on(fehler_empfänger.recv())
        .expect("Fehlerhafte Anpassung: Antwort")
        .expect_err("Reservierung mit belegtem Pin muss fehlschlagen");

    let (entfernen_empfänger, entfernen_antwort) = Antwort::neu();
    modell
        .try_send(Befehl::GleisSteuerung {
            gleis: AnyIdSteuerungSerialisiert::Weiche(id, None),
            antwort: entfernen_antwort,
        })
        .expect("Wiederhergestellte Steuerung entfernen");
    assert!(matches!(smol::block_on(entfernen_empfänger.recv()).expect("Antwort"), Ok(None)));
    let mut lager = lager.write();
    let _gerade_wieder_frei = lager.reserviere_pin(9).expect("Alter Pin wurde wiederhergestellt");
    let _kurve_wieder_frei = lager.reserviere_pin(10).expect("Alter Pin wurde wiederhergestellt");
    drop(belegt);
}

#[test]
fn warten_auf_kontakt_trigger() {
    let _sperre = sperre_pins();
    let mut lager = lager();
    let (anschluss, _warnung) = lager.reserviere_pin(4).expect("Input-Pin reserviert").als_input();
    let (sender, empfänger) = channel::unbounded();
    let (level_sender, level_empfänger) = channel::unbounded();
    let gerät = Kontakt::neu(
        KontaktName("Kontakt".to_owned()),
        anschluss,
        Trigger::RisingEdge,
        Some(Level::Low),
        level_sender,
    )
    .expect("Kontakt erstellt");
    let executor = LocalExecutor::new();
    let (gui_sender, gui_empfänger) = channel::unbounded();
    executor.spawn(kontakt_task(gerät, empfänger, level_empfänger, gui_sender)).detach();

    smol::block_on(executor.run(async move {
        let (antwort_empfänger, antwort) = Antwort::neu();
        sender.send(KontaktBefehl::Warten { antwort }).await.expect("Kontakt-Warten gesendet");
        sender.send(KontaktBefehl::Ausgelöst(Level::Low)).await.expect("Low-Level gesendet");
        let _ = Timer::after(Duration::from_millis(2)).await;
        assert!(matches!(antwort_empfänger.try_recv(), Err(channel::TryRecvError::Empty)));
        sender.send(KontaktBefehl::Ausgelöst(Level::High)).await.expect("High-Level gesendet");
        assert_eq!(antwort_empfänger.recv().await.expect("Trigger-Antwort"), Level::High);
        let (entnommen, entnehmen_antwort) = Antwort::neu();
        sender
            .send(KontaktBefehl::Entnehmen { antwort: entnehmen_antwort })
            .await
            .expect("Kontakt-Entnehmen gesendet");
        let _ = entnommen.recv().await.expect("Kontakt entnommen");
    }));

    let levels = from_fn(|| gui_empfänger.try_recv().ok())
        .filter_map(|ereignis| match ereignis {
            Ereignis::Status(Status::Kontakt { level, name: _ }) => Some(level),
            Ereignis::Status(_)
            | Ereignis::Geändert(_)
            | Ereignis::Fehler { titel: _, nachricht: _ }
            | Ereignis::AusführungBeendet { id: _, ergebnis: _ } => None,
        })
        .collect::<Vec<_>>();
    assert_eq!(levels, [Level::Low, Level::High]);
}

#[test]
fn gleis_kontakt_steuerung_hinzufügen_und_entfernen() {
    let _sperre = sperre_pins();
    let mut lager = lager();
    let pin = 4;
    let (anschluss, _warnung) =
        lager.reserviere_pin(pin).expect("Input-Pin reserviert").als_input();
    let serialisiert = KontaktSerialisiert::neu(
        KontaktName("Kontakt-Lifecycle".to_owned()),
        anschluss.serialisiere(),
        Trigger::Both,
    );
    let _ = anschluss.anschlüsse();

    let lager = Arc::new(RwLock::new(lager));
    let (gui_sender, _gui_empfänger) = channel::unbounded::<Ereignis>();
    let modell = Modell::starten(Arc::clone(&lager), Zugtyp::lego().clone(), gui_sender);
    let id = GleisId::<Gerade>::neu().expect("GleisId verfügbar");
    let (empfänger, antwort) = Antwort::neu();
    modell
        .try_send(Befehl::GleisSteuerung {
            gleis: AnyIdSteuerungSerialisiert::Gerade(id.clone(), Some(serialisiert)),
            antwort,
        })
        .expect("Kontakt-Hinzufügen gesendet");
    assert!(matches!(
        smol::block_on(empfänger.recv()).expect("Kontakt-Hinzufügen Antwort"),
        Ok(Some(Status::Kontakt { name, level: _ })) if name == "Kontakt-Lifecycle"
    ));

    let (entfernen_empfänger, entfernen_antwort) = Antwort::neu();
    modell
        .try_send(Befehl::GleisSteuerung {
            gleis: AnyIdSteuerungSerialisiert::Gerade(id, None),
            antwort: entfernen_antwort,
        })
        .expect("Kontakt-Entfernen gesendet");
    let status = smol::block_on(entfernen_empfänger.recv())
        .expect("Kontakt-Entfernen Antwort")
        .expect("Kontakt entfernt");
    assert!(status.is_none());
    let _pin_wieder_frei = lager.write().reserviere_pin(pin).expect("Kontakt-Pin freigegeben");
}
