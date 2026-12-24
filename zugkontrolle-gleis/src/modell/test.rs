//! Tests für den Modell-Thread und dessen Geräte-Tasks.

use std::{
    cell::RefCell,
    collections::HashMap,
    rc::Rc,
    sync::{Arc, mpsc},
    time::{Duration, Instant},
};

use nonempty::NonEmpty;
use parking_lot::RwLock;
use smol::channel;
use zugkontrolle_anschluss::{
    Lager,
    level::Level,
    polarität::{Fließend, Polarität},
    trigger::Trigger,
};
use zugkontrolle_argumente::I2cSettings;
use zugkontrolle_id::GleisId;
use zugkontrolle_util::eingeschränkt::{NichtNegativ, NullBisEins};

use super::{
    Antwort, AusführungsFehler, AusführungsId, Befehl, Einstellungen, Ereignis, Fahrtrichtung,
    GeschwindigkeitBefehl, KontaktBefehl, LocalExecutor, Modell, Registry, Status,
    StreckenabschnittBefehl, Timer, WeicheBefehl, aktion_ausführen, kontakt_task, plan_ausführen,
    starte_geschwindigkeit_task, starte_streckenabschnitt_task, starte_weiche_task,
};
use crate::steuerung::{
    plan::{
        AktionEnum, AktionSchalten, AktionStreckenabschnitt, AktionWarten, AnyAktionSchalten,
        GeradeWeicheId, PlanEnum,
    },
    streckenabschnitt,
};
use crate::{
    steuerung::{
        geschwindigkeit::{Geschwindigkeit, Leiter, Mittelleiter, Name as GeschwindigkeitName},
        kontakt::{Kontakt, Name as KontaktName},
        streckenabschnitt::{Name as StreckenabschnittName, Streckenabschnitt},
        weiche::Weiche,
    },
    weiche::{gerade::Richtung as WeichenRichtung, gerade::RichtungAnschlüsse},
};

fn einstellungen() -> Einstellungen {
    Einstellungen {
        pwm_frequenz: NichtNegativ::neu_unchecked(50.0),
        verhältnis_fahrspannung_überspannung: NullBisEins::MAX,
        stopp_zeit: Duration::ZERO,
        umdrehen_zeit: Duration::ZERO,
        schalten_zeit: Duration::ZERO,
    }
}

static PIN_SPERRE: parking_lot::Mutex<()> = parking_lot::Mutex::new(());

fn sperre_pins() -> parking_lot::MutexGuard<'static, ()> {
    PIN_SPERRE.lock()
}

fn lager() -> Lager {
    Lager::neu(I2cSettings { i2c0_1: false, i2c3: false, i2c4: false, i2c5: false, i2c6: false })
        .expect("Lager initialisiert")
}

fn output(lager: &mut Lager, pin: u8) -> zugkontrolle_anschluss::OutputAnschluss {
    lager.reserviere_pin(pin).expect("Pin reserviert").als_output(Polarität::Normal).0
}

#[test]
fn umdrehen_mittelleiter_reihenfolge_und_status() {
    let _sperre = sperre_pins();
    let mut lager = lager();
    let gerät = Geschwindigkeit::neu(Leiter::Mittelleiter(Mittelleiter::KonstanteSpannung {
        geschwindigkeit: NonEmpty::from((
            output(&mut lager, 2),
            vec![
                output(&mut lager, 3),
                output(&mut lager, 4),
                output(&mut lager, 5),
                output(&mut lager, 6),
                output(&mut lager, 7),
            ],
        )),
        letzter_wert: 0,
        umdrehen: output(&mut lager, 8),
    }));
    let einstellungen = Einstellungen {
        stopp_zeit: Duration::from_millis(10),
        umdrehen_zeit: Duration::from_millis(10),
        ..einstellungen()
    };
    let executor = LocalExecutor::new();
    let (gui_sender, gui_empfänger) = mpsc::channel();
    let sender = starte_geschwindigkeit_task(
        &executor,
        crate::steuerung::geschwindigkeit::Name("Geschwindigkeit".to_owned()),
        gerät,
        gui_sender,
    );
    let (gerät, dauer) = smol::block_on(executor.run(async move {
        let (empfänger, antwort) = Antwort::neu();
        assert!(
            sender
                .send(GeschwindigkeitBefehl::Setzen {
                    wert: 5,
                    einstellungen: einstellungen.clone(),
                    antwort,
                })
                .await
                .is_ok()
        );
        empfänger.recv().await.expect("Set-Antwort").expect("Setzen erfolgreich");

        let start = Instant::now();
        let (empfänger, antwort) = Antwort::neu();
        assert!(
            sender.send(GeschwindigkeitBefehl::Umdrehen { einstellungen, antwort }).await.is_ok()
        );
        empfänger.recv().await.expect("Umdreh-Antwort").expect("Umdrehen erfolgreich");
        let dauer = start.elapsed();

        let (empfänger, antwort) = Antwort::neu();
        assert!(sender.send(GeschwindigkeitBefehl::Entnehmen { antwort }).await.is_ok());
        (empfänger.recv().await.expect("Geschwindigkeit entnommen"), dauer)
    }));

    assert!(dauer >= Duration::from_millis(20), "Wartefolge zu kurz: {dauer:?}");
    let werte = gui_empfänger
        .try_iter()
        .filter_map(|ereignis| match ereignis {
            Ereignis::Status(Status::Geschwindigkeit { wert, .. }) => Some(wert),
            _ => None,
        })
        .collect::<Vec<_>>();
    assert_eq!(werte, [5, 0, 0, 0]);
    assert_eq!(gerät.aktuelle_geschwindigkeit(), 0);
    let Leiter::Mittelleiter(Mittelleiter::KonstanteSpannung { umdrehen, .. }) = gerät.leiter
    else {
        panic!("Mittelleiter erwartet");
    };
    assert_eq!(umdrehen.fließend(), Fließend::Gesperrt);
}

#[test]
fn gerät_fifo_queue() {
    let _sperre = sperre_pins();
    let mut lager = lager();
    let gerät = Geschwindigkeit::neu(Leiter::Mittelleiter(Mittelleiter::KonstanteSpannung {
        geschwindigkeit: NonEmpty::from((
            output(&mut lager, 17),
            vec![output(&mut lager, 18), output(&mut lager, 19), output(&mut lager, 20)],
        )),
        letzter_wert: 0,
        umdrehen: output(&mut lager, 21),
    }));
    let executor = LocalExecutor::new();
    let (gui_sender, gui_empfänger) = mpsc::channel();
    let sender = starte_geschwindigkeit_task(
        &executor,
        GeschwindigkeitName("FIFO".to_owned()),
        gerät,
        gui_sender,
    );
    let gerät = smol::block_on(executor.run(async move {
        let (geschlossen, antwort) = Antwort::neu();
        drop(geschlossen);
        assert!(
            sender
                .send(GeschwindigkeitBefehl::Setzen {
                    wert: 1,
                    einstellungen: einstellungen(),
                    antwort,
                })
                .await
                .is_ok()
        );

        let (zweite_antwort, zweite) = Antwort::neu();
        let (dritte_antwort, dritte) = Antwort::neu();
        for (wert, antwort) in [(2, zweite), (3, dritte)] {
            assert!(
                sender
                    .send(GeschwindigkeitBefehl::Setzen {
                        wert,
                        einstellungen: einstellungen(),
                        antwort,
                    })
                    .await
                    .is_ok()
            );
        }
        let (entnommen, entnehmen_antwort) = Antwort::neu();
        assert!(
            sender
                .send(GeschwindigkeitBefehl::Entnehmen { antwort: entnehmen_antwort })
                .await
                .is_ok()
        );
        zweite_antwort.recv().await.expect("Zweite Aktion").expect("Setzen erfolgreich");
        dritte_antwort.recv().await.expect("Dritte Aktion").expect("Setzen erfolgreich");
        entnommen.recv().await.expect("Geschwindigkeit entnommen")
    }));

    assert_eq!(gerät.aktuelle_geschwindigkeit(), 3);
    let werte = gui_empfänger
        .try_iter()
        .filter_map(|ereignis| match ereignis {
            Ereignis::Status(Status::Geschwindigkeit { wert, .. }) => Some(wert),
            _ => None,
        })
        .collect::<Vec<_>>();
    assert_eq!(werte, [2, 3]);
}

#[test]
fn entnehmen_wartet_auf_laufende_aktion() {
    let _sperre = sperre_pins();
    let mut lager = lager();
    let gerät = Geschwindigkeit::neu(Leiter::Mittelleiter(Mittelleiter::KonstanteSpannung {
        geschwindigkeit: NonEmpty::singleton(output(&mut lager, 14)),
        letzter_wert: 0,
        umdrehen: output(&mut lager, 15),
    }));
    let executor = LocalExecutor::new();
    let (gui_sender, _gui_empfänger) = mpsc::channel::<Ereignis>();
    let sender = starte_geschwindigkeit_task(
        &executor,
        GeschwindigkeitName("Entnehmen".to_owned()),
        gerät,
        gui_sender,
    );
    let (gerät, dauer) = smol::block_on(executor.run(async move {
        let einstellungen = Einstellungen {
            stopp_zeit: Duration::from_millis(10),
            umdrehen_zeit: Duration::from_millis(10),
            ..einstellungen()
        };
        let (aktion_empfänger, antwort) = Antwort::neu();
        let start = Instant::now();
        assert!(
            sender.send(GeschwindigkeitBefehl::Umdrehen { einstellungen, antwort }).await.is_ok()
        );
        let (entnehmen_empfänger, entnehmen_antwort) = Antwort::neu();
        assert!(
            sender
                .send(GeschwindigkeitBefehl::Entnehmen { antwort: entnehmen_antwort })
                .await
                .is_ok()
        );
        let gerät = entnehmen_empfänger.recv().await.expect("Gerät entnommen");
        let dauer = start.elapsed();
        aktion_empfänger.recv().await.expect("Aktion beendet").expect("Umdrehen erfolgreich");
        (gerät, dauer)
    }));
    assert!(dauer >= Duration::from_millis(20), "Entnehmen hat laufenden Befehl umgangen");
    assert_eq!(gerät.aktuelle_geschwindigkeit(), 0);
}

#[test]
fn verschiedene_geraete_laufen_verschachtelt() {
    let _sperre = sperre_pins();
    let mut lager = lager();
    let speed_device =
        Geschwindigkeit::neu(Leiter::Mittelleiter(Mittelleiter::KonstanteSpannung {
            geschwindigkeit: NonEmpty::singleton(output(&mut lager, 23)),
            letzter_wert: 0,
            umdrehen: output(&mut lager, 24),
        }));
    let track_device = Streckenabschnitt::neu(
        zugkontrolle_typen::farbe::Farbe { rot: 0.3, grün: 0.2, blau: 0.1 },
        output(&mut lager, 25),
    );
    let executor = LocalExecutor::new();
    let (gui_sender, _gui_empfänger) = mpsc::channel::<Ereignis>();
    let speed_sender = starte_geschwindigkeit_task(
        &executor,
        GeschwindigkeitName("Zug".to_owned()),
        speed_device,
        gui_sender.clone(),
    );
    let track_sender = starte_streckenabschnitt_task(
        &executor,
        StreckenabschnittName("Abschnitt".to_owned()),
        track_device,
        gui_sender,
    );

    smol::block_on(executor.run(async move {
        let einstellungen =
            Einstellungen { stopp_zeit: Duration::from_millis(500), ..einstellungen() };
        let (speed_antwort, speed_reply) = Antwort::neu();
        assert!(
            speed_sender
                .send(GeschwindigkeitBefehl::Umdrehen { einstellungen, antwort: speed_reply })
                .await
                .is_ok()
        );

        let (track_antwort, track_reply) = Antwort::neu();
        assert!(
            track_sender
                .send(StreckenabschnittBefehl::Strom { fließend: true, antwort: track_reply })
                .await
                .is_ok()
        );
        track_antwort.recv().await.expect("Strom-Antwort").expect("Strom eingeschaltet");
        assert!(matches!(speed_antwort.try_recv(), Err(channel::TryRecvError::Empty)));
        speed_antwort.recv().await.expect("Umdreh-Antwort").expect("Umdrehen erfolgreich");

        let (track_done, track_return) = Antwort::neu();
        let (speed_done, speed_return) = Antwort::neu();
        assert!(
            track_sender
                .send(StreckenabschnittBefehl::Entnehmen { antwort: track_return })
                .await
                .is_ok()
        );
        assert!(
            speed_sender
                .send(GeschwindigkeitBefehl::Entnehmen { antwort: speed_return })
                .await
                .is_ok()
        );
        let _ = track_done.recv().await.expect("Abschnitt entnommen");
        let _ = speed_done.recv().await.expect("Geschwindigkeit entnommen");
    }));
}

#[test]
fn abgebrochene_befehle_werden_übersprungen() {
    let _sperre = sperre_pins();
    let mut lager = lager();
    let gerät = Geschwindigkeit::neu(Leiter::Mittelleiter(Mittelleiter::KonstanteSpannung {
        geschwindigkeit: NonEmpty::singleton(output(&mut lager, 26)),
        letzter_wert: 0,
        umdrehen: output(&mut lager, 27),
    }));
    let executor = LocalExecutor::new();
    let (gui_sender, gui_empfänger) = mpsc::channel::<Ereignis>();
    let sender = starte_geschwindigkeit_task(
        &executor,
        GeschwindigkeitName("Abgebrochen".to_owned()),
        gerät,
        gui_sender,
    );
    let gerät = smol::block_on(executor.run(async move {
        let (geschlossen, antwort) = Antwort::neu();
        drop(geschlossen);
        assert!(
            sender
                .send(GeschwindigkeitBefehl::Setzen {
                    wert: 7,
                    einstellungen: einstellungen(),
                    antwort,
                })
                .await
                .is_ok()
        );
        let (empfänger, antwort) = Antwort::neu();
        assert!(sender.send(GeschwindigkeitBefehl::Entnehmen { antwort }).await.is_ok());
        empfänger.recv().await.expect("Geschwindigkeit entnommen")
    }));

    assert_eq!(gerät.aktuelle_geschwindigkeit(), 0);
    assert!(gui_empfänger.try_recv().is_err());
}

#[test]
fn weiche_fehler_setzt_richtung_zurück() {
    let _sperre = sperre_pins();
    let mut gerät = Weiche::neu(
        crate::steuerung::weiche::Name("Weiche".to_owned()),
        WeichenRichtung::Gerade,
        (),
    );
    let fehler = gerät.schalten_start_mit(WeichenRichtung::Kurve, |_, _| Err("Schaltfehler"));
    assert!(matches!(fehler, Err("Schaltfehler")));
    assert_eq!(gerät.richtung(), WeichenRichtung::Gerade);

    let zurücksetzen = gerät
        .schalten_start_mit(WeichenRichtung::Kurve, |_, _| Ok::<(), &str>(()))
        .expect("Schaltvorgang startet");
    assert!(
        gerät
            .schalten_ende_mit(&WeichenRichtung::Kurve, zurücksetzen, |_, _| Err("Schaltfehler"))
            .is_err()
    );
    assert_eq!(gerät.richtung(), WeichenRichtung::Gerade);
}

#[test]
fn weiche_schalten_start_sleep_ende() {
    let _sperre = sperre_pins();
    let mut lager = lager();
    let gerät = Weiche::neu(
        crate::steuerung::weiche::Name("Weiche".to_owned()),
        WeichenRichtung::Gerade,
        RichtungAnschlüsse { gerade: output(&mut lager, 19), kurve: output(&mut lager, 20) },
    );
    let executor = LocalExecutor::new();
    let (gui_sender, gui_empfänger) = mpsc::channel();
    let sender = starte_weiche_task(
        &executor,
        crate::steuerung::weiche::Name("Weiche".to_owned()),
        gerät,
        gui_sender,
    );
    let (gerät, dauer) = smol::block_on(executor.run(async move {
        let (empfänger, antwort) = Antwort::neu();
        let start = Instant::now();
        assert!(
            sender
                .send(WeicheBefehl::Schalten {
                    richtung: WeichenRichtung::Kurve,
                    schalten_zeit: Duration::from_millis(10),
                    antwort,
                })
                .await
                .is_ok()
        );
        empfänger.recv().await.expect("Schalt-Antwort").expect("Weiche geschaltet");
        let dauer = start.elapsed();
        let (empfänger, antwort) = Antwort::neu();
        assert!(sender.send(WeicheBefehl::Entnehmen { antwort }).await.is_ok());
        (empfänger.recv().await.expect("Weiche entnommen"), dauer)
    }));

    assert!(dauer >= Duration::from_millis(10), "Schaltzeit unterschritten: {dauer:?}");
    assert_eq!(gerät.richtung(), WeichenRichtung::Kurve);
    assert_eq!(gerät.anschluss_fließend(&WeichenRichtung::Kurve), Fließend::Gesperrt);
    assert!(matches!(
        gui_empfänger.try_recv(),
        Ok(Ereignis::Status(Status::Weiche { richtung, .. })) if richtung == "Kurve"
    ));
}

#[test]
fn fahrtrichtung_zweileiter() {
    let _sperre = sperre_pins();
    let mut lager = lager();
    let mut richtung = output(&mut lager, 11);
    richtung.einstellen(Fließend::Fließend).expect("Richtung wird gesetzt");
    let gerät = Geschwindigkeit::neu(Leiter::Zweileiter(
        crate::steuerung::geschwindigkeit::Zweileiter::KonstanteSpannung {
            geschwindigkeit: NonEmpty::singleton(output(&mut lager, 12)),
            letzter_wert: 0,
            fahrtrichtung: richtung,
        },
    ));
    let executor = LocalExecutor::new();
    let (gui_sender, gui_empfänger) = mpsc::channel();
    let sender = starte_geschwindigkeit_task(
        &executor,
        GeschwindigkeitName("Zweileiter".to_owned()),
        gerät,
        gui_sender,
    );
    let gerät = smol::block_on(executor.run(async move {
        let (empfänger, antwort) = Antwort::neu();
        assert!(
            sender
                .send(GeschwindigkeitBefehl::Fahrtrichtung {
                    neu: Fahrtrichtung::Rückwärts,
                    einstellungen: einstellungen(),
                    antwort,
                })
                .await
                .is_ok()
        );
        empfänger.recv().await.expect("Fahrtrichtungs-Antwort").expect("Fahrtrichtung gesetzt");
        let (empfänger, antwort) = Antwort::neu();
        assert!(sender.send(GeschwindigkeitBefehl::Entnehmen { antwort }).await.is_ok());
        empfänger.recv().await.expect("Geschwindigkeit entnommen")
    }));

    assert_eq!(gerät.aktuelle_fahrtrichtung(), Some(Fahrtrichtung::Rückwärts));
    assert!(gui_empfänger.try_iter().any(|ereignis| matches!(
        ereignis,
        Ereignis::Status(Status::Geschwindigkeit {
            fahrtrichtung: Some(Fahrtrichtung::Rückwärts),
            ..
        })
    )));
}

#[test]
fn strom_status() {
    let _sperre = sperre_pins();
    let mut lager = lager();
    let gerät = Streckenabschnitt::neu(
        zugkontrolle_typen::farbe::Farbe { rot: 0.1, grün: 0.2, blau: 0.3 },
        output(&mut lager, 8),
    );
    let executor = LocalExecutor::new();
    let (gui_sender, gui_empfänger) = mpsc::channel();
    let sender = starte_streckenabschnitt_task(
        &executor,
        StreckenabschnittName("Strecke".to_owned()),
        gerät,
        gui_sender,
    );

    smol::block_on(executor.run(async move {
        let (empfänger, antwort) = Antwort::neu();
        assert!(
            sender.send(StreckenabschnittBefehl::Strom { fließend: true, antwort }).await.is_ok()
        );
        empfänger.recv().await.expect("Strom-Antwort").expect("Strom eingeschaltet");
        let (empfänger, antwort) = Antwort::neu();
        assert!(sender.send(StreckenabschnittBefehl::Entnehmen { antwort }).await.is_ok());
        let _ = empfänger.recv().await.expect("Abschnitt entnommen");
    }));

    assert!(matches!(
        gui_empfänger.try_recv(),
        Ok(Ereignis::Status(Status::Streckenabschnitt { fließend: true, .. }))
    ));
}

#[test]
fn abbrechen_während_weiche_schalten_gibt_pin_frei() {
    let _sperre = sperre_pins();
    let mut lager = lager();
    let gerät = Weiche::neu(
        crate::steuerung::weiche::Name("Weiche".to_owned()),
        WeichenRichtung::Gerade,
        RichtungAnschlüsse { gerade: output(&mut lager, 21), kurve: output(&mut lager, 22) },
    );
    let executor = LocalExecutor::new();
    let (gui_sender, gui_empfänger) = mpsc::channel();
    let sender = starte_weiche_task(
        &executor,
        crate::steuerung::weiche::Name("Weiche".to_owned()),
        gerät,
        gui_sender,
    );
    let gerät = smol::block_on(executor.run(async move {
        let (antwort_empfänger, antwort) = Antwort::neu();
        assert!(
            sender
                .send(WeicheBefehl::Schalten {
                    richtung: WeichenRichtung::Kurve,
                    schalten_zeit: Duration::from_millis(10),
                    antwort,
                })
                .await
                .is_ok()
        );
        loop {
            if matches!(
                gui_empfänger.try_recv(),
                Ok(Ereignis::Status(Status::Weiche { richtung, .. })) if richtung == "Kurve"
            ) {
                break;
            }
            Timer::after(Duration::from_millis(1)).await;
        }
        drop(antwort_empfänger);
        let (empfänger, antwort) = Antwort::neu();
        assert!(sender.send(WeicheBefehl::Entnehmen { antwort }).await.is_ok());
        empfänger.recv().await.expect("Weiche nach Schalten entnommen")
    }));

    assert_eq!(gerät.richtung(), WeichenRichtung::Kurve);
    assert_eq!(gerät.anschluss_fließend(&WeichenRichtung::Kurve), Fließend::Gesperrt);
}

#[test]
fn warten_auf_kontakt_trigger() {
    let _sperre = sperre_pins();
    let mut lager = lager();
    let (anschluss, _warnung) = lager.reserviere_pin(4).expect("Input-Pin reserviert").als_input();
    let (sender, empfänger) = channel::unbounded();
    let gerät = Kontakt::neu(
        KontaktName("Kontakt".to_owned()),
        anschluss,
        Trigger::RisingEdge,
        Some(Level::Low),
        sender.clone(),
    )
    .expect("Kontakt erstellt");
    let executor = LocalExecutor::new();
    let (gui_sender, gui_empfänger) = mpsc::channel();
    executor.spawn(kontakt_task(gerät, empfänger, gui_sender)).detach();

    smol::block_on(executor.run(async move {
        let (antwort_empfänger, antwort) = Antwort::neu();
        assert!(sender.send(KontaktBefehl::Warten { antwort }).await.is_ok());
        assert!(sender.send(KontaktBefehl::Ausgelöst(Level::Low)).await.is_ok());
        Timer::after(Duration::from_millis(2)).await;
        assert!(matches!(antwort_empfänger.try_recv(), Err(channel::TryRecvError::Empty)));
        assert!(sender.send(KontaktBefehl::Ausgelöst(Level::High)).await.is_ok());
        assert_eq!(antwort_empfänger.recv().await.expect("Trigger-Antwort"), Level::High);
        let (empfänger, antwort) = Antwort::neu();
        assert!(sender.send(KontaktBefehl::Entnehmen { antwort }).await.is_ok());
        let _ = empfänger.recv().await.expect("Kontakt entnommen");
    }));

    let levels = gui_empfänger
        .try_iter()
        .filter_map(|ereignis| match ereignis {
            Ereignis::Status(Status::Kontakt { level, .. }) => Some(level),
            _ => None,
        })
        .collect::<Vec<_>>();
    assert_eq!(levels, [Level::Low, Level::High]);
}

#[test]
fn plan_ausführung_meldet_ende() {
    let _sperre = sperre_pins();
    let (gui_sender, gui_empfänger) = mpsc::channel();
    let modell = Modell::starten(Arc::new(RwLock::new(lager())), gui_sender);
    let id = AusführungsId(100);
    let plan = PlanEnum {
        aktionen: vec![AktionEnum::Warten(AktionWarten::WartenFür { zeit: Duration::ZERO })],
        endlosschleife: false,
    };
    modell
        .try_send(Befehl::PlanAusführen { id, plan, einstellungen: einstellungen() })
        .expect("Plan-Befehl gesendet");
    assert!(matches!(
        gui_empfänger.recv_timeout(Duration::from_secs(1)),
        Ok(Ereignis::AusführungBeendet { id: beendet, ergebnis: Ok(()) }) if beendet == id
    ));
}

#[test]
fn plan_abbrechen_meldet_abbruch() {
    let _sperre = sperre_pins();
    let (gui_sender, gui_empfänger) = mpsc::channel();
    let modell = Modell::starten(Arc::new(RwLock::new(lager())), gui_sender);
    let id = AusführungsId(101);
    let plan = PlanEnum {
        aktionen: vec![AktionEnum::Warten(AktionWarten::WartenFür {
            zeit: Duration::from_secs(1),
        })],
        endlosschleife: true,
    };
    modell
        .try_send(Befehl::PlanAusführen { id, plan, einstellungen: einstellungen() })
        .expect("Plan-Befehl gesendet");
    modell.try_send(Befehl::Abbrechen(id)).expect("Abbrechen-Befehl gesendet");
    assert!(matches!(
        gui_empfänger.recv_timeout(Duration::from_secs(1)),
        Ok(Ereignis::AusführungBeendet {
            id: beendet,
            ergebnis: Err(AusführungsFehler::Abgebrochen),
        }) if beendet == id
    ));
}

#[test]
fn gleis_entfernt_fehler() {
    let _sperre = sperre_pins();
    let id = GleisId::<crate::weiche::gerade::Weiche>::neu().expect("Weichen-Id");
    let aktion = AktionEnum::Schalten(AnyAktionSchalten::SchalteGerade(AktionSchalten {
        weiche: GeradeWeicheId::Weiche(id),
        richtung: WeichenRichtung::Kurve,
    }));
    assert_eq!(
        smol::block_on(aktion_ausführen(
            aktion,
            einstellungen(),
            Rc::new(RefCell::new(Registry::default())),
        )),
        Err("GleisNichtGefunden".to_owned())
    );
}

#[test]
fn beenden_gibt_hardware_frei() {
    let _sperre = sperre_pins();
    let (gui_sender, _gui_empfänger) = mpsc::channel::<Ereignis>();
    drop(Modell::starten(Arc::new(RwLock::new(lager())), gui_sender));
}

#[test]
fn plan_verschachtelt() {
    let _sperre = sperre_pins();
    let innerer = PlanEnum {
        aktionen: vec![AktionEnum::Warten(AktionWarten::WartenFür { zeit: Duration::ZERO })],
        endlosschleife: false,
    };
    let plan = PlanEnum { aktionen: vec![AktionEnum::Ausführen(innerer)], endlosschleife: false };
    let registry = Rc::new(RefCell::new(Registry::default()));

    smol::block_on(plan_ausführen(plan, einstellungen(), registry))
        .expect("Verschachtelter Timer-Plan läuft durch");
}

#[test]
fn plan_endlosschleife_abbrechen() {
    let _sperre = sperre_pins();
    let executor = Rc::new(LocalExecutor::new());
    let task_executor = Rc::clone(&executor);
    smol::block_on(executor.run(async move {
        let plan = PlanEnum {
            aktionen: vec![AktionEnum::Warten(AktionWarten::WartenFür {
                zeit: Duration::from_millis(1),
            })],
            endlosschleife: true,
        };
        let task = task_executor.spawn(plan_ausführen(
            plan,
            einstellungen(),
            Rc::new(RefCell::new(Registry::default())),
        ));
        Timer::after(Duration::from_millis(5)).await;
        drop(task);
    }));
}

#[test]
fn plan_abbruch_bei_fehler_mit_index() {
    let _sperre = sperre_pins();
    let plan = PlanEnum {
        aktionen: vec![
            AktionEnum::Warten(AktionWarten::WartenFür { zeit: Duration::ZERO }),
            AktionEnum::Streckenabschnitt(AktionStreckenabschnitt::Strom {
                streckenabschnitt: streckenabschnitt::Name("fehlt".to_owned()),
                fließend: Fließend::Fließend,
            }),
        ],
        endlosschleife: false,
    };
    let registry = Rc::new(RefCell::new(Registry {
        streckenabschnitte: HashMap::new(),
        ..Registry::default()
    }));

    assert!(matches!(
        smol::block_on(plan_ausführen(plan, einstellungen(), registry)),
        Err((1, fehler)) if fehler == "NameUnbekannt"
    ));
}
