//! Tests für lebenszyklus im Modell-Thread.

use std::time::Duration;

use crate::*;

use zugkontrolle_anschluss::trigger::Trigger;
use zugkontrolle_gleis::steuerung::{
    geschwindigkeit::{LeiterSerialisiert, MittelleiterSerialisiert},
    kontakt::Name as KontaktName,
    streckenabschnitt::StreckenabschnittSerialisiert,
};
use zugkontrolle_id::GleisId;

use super::super::test::*;
use super::*;
use crate::{LadenDaten, LadenErgebnis};

#[test]
fn geschwindigkeit_und_streckenabschnitt_hinzufügen_und_entfernen() {
    let _sperre = sperre_pins();
    let lager = Arc::new(RwLock::new(lager()));
    let (gui_sender, _gui_empfänger) = channel::unbounded::<Ereignis>();
    let modell = Modell::starten(Arc::clone(&lager), gui_sender);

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
        zugkontrolle_typen::farbe::Farbe::default(),
        zugkontrolle_anschluss::OutputSerialisiert::Pin {
            pin: 7,
            polarität: zugkontrolle_anschluss::polarität::Polarität::Normal,
        },
    );
    let (empfänger, antwort) = Antwort::neu();
    modell
        .try_send(Befehl::StreckenabschnittHinzufügen {
            name: streckenabschnitt_name.clone(),
            serialisiert,
            geschwindigkeit: Some(geschwindigkeit_name.clone()),
            antwort,
        })
        .expect("Streckenabschnitt-Hinzufügen gesendet");
    assert!(matches!(
        smol::block_on(empfänger.recv()).expect("Streckenabschnitt-Hinzufügen Antwort"),
        Ok(Status::Streckenabschnitt { name, fließend: false }) if name == streckenabschnitt_name
    ));

    let (empfänger, antwort) = Antwort::neu();
    modell
        .try_send(Befehl::StreckenabschnittEntfernen { name: streckenabschnitt_name, antwort })
        .expect("Streckenabschnitt-Entfernen gesendet");
    smol::block_on(empfänger.recv()).expect("Streckenabschnitt-Entfernen Antwort").unwrap();

    let (empfänger, antwort) = Antwort::neu();
    modell
        .try_send(Befehl::GeschwindigkeitEntfernen { name: geschwindigkeit_name, antwort })
        .expect("Geschwindigkeit-Entfernen gesendet");
    smol::block_on(empfänger.recv()).expect("Geschwindigkeit-Entfernen Antwort").unwrap();
    let _pin_wieder_frei =
        lager.write().reserviere_pin(7).expect("Streckenabschnitt-Pin freigegeben");
}

#[test]
fn wiederherstellung_gibt_lager_vor_registry_await_frei() {
    use zugkontrolle_anschluss::{OutputSerialisiert, polarität::Polarität};
    use zugkontrolle_typen::farbe::Farbe;

    let _sperre = sperre_pins();
    let lager = Arc::new(RwLock::new(lager()));
    let _belegt = lager.write().reserviere_pin(8).expect("Pin für Fehlversuch reserviert");
    #[expect(
        clippy::arc_with_non_send_sync,
        reason = "Der Geräte-Lebenszyklus erwartet Arc<LocalExecutor>."
    )]
    let executor = Arc::new(LocalExecutor::new());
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
                serialisiert(pin),
                antwort,
                registry_handle.clone(),
                Arc::clone(&lager),
                Arc::clone(&executor),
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
    let modell = Modell::starten(Arc::clone(&lager), gui_sender);
    let daten = LadenDaten {
        streckenabschnitte: vec![(
            StreckenabschnittName("Geladen".to_owned()),
            StreckenabschnittSerialisiert::neu_serialisiert(
                zugkontrolle_typen::farbe::Farbe::default(),
                zugkontrolle_anschluss::OutputSerialisiert::Pin {
                    pin: 8,
                    polarität: zugkontrolle_anschluss::polarität::Polarität::Normal,
                },
            ),
            None,
        )],
        ..LadenDaten::default()
    };
    let (empfänger, antwort) = Antwort::<LadenErgebnis>::neu();
    modell.try_send(Befehl::Laden { daten, antwort }).expect("Laden gesendet");
    let geladen = smol::block_on(empfänger.recv()).expect("Laden Antwort");
    assert!(geladen.fehler.is_empty());
    assert!(matches!(
        geladen.status.as_slice(),
        [Status::Streckenabschnitt { name, fließend: false }] if name.0 == "Geladen"
    ));

    let (empfänger, antwort) = Antwort::neu();
    modell
        .try_send(Befehl::Laden { daten: LadenDaten::default(), antwort })
        .expect("Leeren Zustand laden");
    let geleert = smol::block_on(empfänger.recv()).expect("Leeren Antwort");
    assert!(geleert.fehler.is_empty());
    assert!(geleert.status.is_empty());
    let _pin_frei = lager.write().reserviere_pin(8).expect("Alter Anschluss wurde freigegeben");
}

#[test]
fn gleis_weichen_steuerung_hinzufügen_und_entfernen() {
    let _sperre = sperre_pins();
    let lager = Arc::new(RwLock::new(lager()));
    let (gui_sender, _gui_empfänger) = channel::unbounded::<Ereignis>();
    let modell = Modell::starten(Arc::clone(&lager), gui_sender);
    let id =
        GleisId::<zugkontrolle_gleis::weiche::gerade::Weiche>::neu().expect("GleisId verfügbar");
    let serialisiert = WeicheSerialisiert::neu(
        WeicheName("Weiche-Lifecycle".to_owned()),
        zugkontrolle_gleis::weiche::gerade::Richtung::Gerade,
        zugkontrolle_gleis::weiche::gerade::RichtungAnschlüsseSerialisiert {
            gerade: zugkontrolle_anschluss::OutputSerialisiert::Pin {
                pin: 9,
                polarität: zugkontrolle_anschluss::polarität::Polarität::Normal,
            },
            kurve: zugkontrolle_anschluss::OutputSerialisiert::Pin {
                pin: 10,
                polarität: zugkontrolle_anschluss::polarität::Polarität::Normal,
            },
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
                    zugkontrolle_gleis::weiche::gerade::Richtung::Gerade
                ))
    ));

    let (empfänger, antwort) = Antwort::neu();
    modell
        .try_send(Befehl::GleisSteuerung {
            gleis: AnyIdSteuerungSerialisiert::Weiche(id, None),
            antwort,
        })
        .expect("Weichen-Entfernen gesendet");
    assert!(matches!(
        smol::block_on(empfänger.recv()).expect("Weichen-Entfernen Antwort"),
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
    let id =
        GleisId::<zugkontrolle_gleis::weiche::gerade::Weiche>::neu().expect("GleisId verfügbar");
    let (gui_sender, _gui_empfänger) = channel::unbounded::<Ereignis>();
    let modell = Modell::starten(Arc::clone(&lager), gui_sender);
    let serialisiert = |name: &str, gerade, kurve| {
        WeicheSerialisiert::neu(
            WeicheName(name.to_owned()),
            zugkontrolle_gleis::weiche::gerade::Richtung::Gerade,
            zugkontrolle_gleis::weiche::gerade::RichtungAnschlüsseSerialisiert {
                gerade: zugkontrolle_anschluss::OutputSerialisiert::Pin {
                    pin: gerade,
                    polarität: zugkontrolle_anschluss::polarität::Polarität::Normal,
                },
                kurve: zugkontrolle_anschluss::OutputSerialisiert::Pin {
                    pin: kurve,
                    polarität: zugkontrolle_anschluss::polarität::Polarität::Normal,
                },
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
    smol::block_on(empfänger.recv()).expect("Antwort").unwrap();

    let (empfänger, antwort) = Antwort::neu();
    modell
        .try_send(Befehl::GleisSteuerung {
            gleis: AnyIdSteuerungSerialisiert::Weiche(
                id.clone(),
                Some(serialisiert("Fehlgeschlagene Weiche", 11, 12)),
            ),
            antwort,
        })
        .expect("Fehlerhafte Anpassung gesendet");
    smol::block_on(empfänger.recv()).expect("Antwort").unwrap_err();

    let (empfänger, antwort) = Antwort::neu();
    modell
        .try_send(Befehl::GleisSteuerung {
            gleis: AnyIdSteuerungSerialisiert::Weiche(id, None),
            antwort,
        })
        .expect("Wiederhergestellte Steuerung entfernen");
    assert!(matches!(smol::block_on(empfänger.recv()).expect("Antwort"), Ok(None)));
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
        sender.send(KontaktBefehl::Warten { antwort }).await.unwrap();
        sender.send(KontaktBefehl::Ausgelöst(Level::Low)).await.unwrap();
        Timer::after(Duration::from_millis(2)).await;
        assert!(matches!(antwort_empfänger.try_recv(), Err(channel::TryRecvError::Empty)));
        sender.send(KontaktBefehl::Ausgelöst(Level::High)).await.unwrap();
        assert_eq!(antwort_empfänger.recv().await.expect("Trigger-Antwort"), Level::High);
        let (empfänger, antwort) = Antwort::neu();
        sender.send(KontaktBefehl::Entnehmen { antwort }).await.unwrap();
        let _ = empfänger.recv().await.expect("Kontakt entnommen");
    }));

    let levels = std::iter::from_fn(|| gui_empfänger.try_recv().ok())
        .filter_map(|ereignis| match ereignis {
            Ereignis::Status(Status::Kontakt { level, name: _ }) => Some(level),
            _ => None,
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
    let modell = Modell::starten(Arc::clone(&lager), gui_sender);
    let id = GleisId::<zugkontrolle_gleis::gerade::Gerade>::neu().expect("GleisId verfügbar");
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

    let (empfänger, antwort) = Antwort::neu();
    modell
        .try_send(Befehl::GleisSteuerung {
            gleis: AnyIdSteuerungSerialisiert::Gerade(id, None),
            antwort,
        })
        .expect("Kontakt-Entfernen gesendet");
    let _status = smol::block_on(empfänger.recv())
        .expect("Kontakt-Entfernen Antwort")
        .expect("Kontakt entfernt");
    assert!(_status.is_none());
    let _pin_wieder_frei = lager.write().reserviere_pin(pin).expect("Kontakt-Pin freigegeben");
}
