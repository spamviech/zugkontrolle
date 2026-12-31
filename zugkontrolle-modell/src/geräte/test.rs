//! Tests für geräte im Modell-Thread.

use std::{
    iter::from_fn,
    time::{Duration, Instant},
};

use nonempty::NonEmpty;
use zugkontrolle_gleis::{
    steuerung::geschwindigkeit::{Leiter, Mittelleiter, Zweileiter},
    weiche::gerade::{Richtung as WeichenRichtung, RichtungAnschlüsse},
};
use zugkontrolle_typen::farbe::Farbe;

use super::super::test::{einstellungen, lager, output, sperre_pins};
use super::*;
use crate::*;

#[test]
fn umdrehen_mittelleiter_reihenfolge_und_status() {
    let _sperre = sperre_pins();
    let mut lager = lager();
    let neues_gerät = Geschwindigkeit::neu(Leiter::Mittelleiter(Mittelleiter::KonstanteSpannung {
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
    let (gui_sender, gui_empfänger) = channel::unbounded();
    let sender = starte_geschwindigkeit_task(
        &executor,
        GeschwindigkeitName("Geschwindigkeit".to_owned()),
        neues_gerät,
        gui_sender,
    );
    let (gerät, dauer) = smol::block_on(executor.run(async move {
        let (empfänger, antwort) = Antwort::neu();
        sender
            .send(GeschwindigkeitBefehl::Setzen {
                wert: 5,
                einstellungen: einstellungen.clone(),
                antwort,
            })
            .await
            .expect("Setzen-Befehl gesendet");
        empfänger.recv().await.expect("Set-Antwort").expect("Setzen erfolgreich");

        let start = Instant::now();
        let (umdrehen_empfänger, umdrehen_antwort) = Antwort::neu();
        sender
            .send(GeschwindigkeitBefehl::Umdrehen { einstellungen, antwort: umdrehen_antwort })
            .await
            .expect("Umdrehen-Befehl gesendet");
        umdrehen_empfänger.recv().await.expect("Umdreh-Antwort").expect("Umdrehen erfolgreich");
        let dauer = start.elapsed();

        let (entnehmen_empfänger, entnehmen_antwort) = Antwort::neu();
        sender
            .send(GeschwindigkeitBefehl::Entnehmen { antwort: entnehmen_antwort })
            .await
            .expect("Geschwindigkeit-Entnehmen gesendet");
        (entnehmen_empfänger.recv().await.expect("Geschwindigkeit entnommen"), dauer)
    }));

    assert!(dauer >= Duration::from_millis(20), "Wartefolge zu kurz: {dauer:?}");
    let werte = from_fn(|| gui_empfänger.try_recv().ok())
        .filter_map(|ereignis| match ereignis {
            Ereignis::Status(Status::Geschwindigkeit { wert, name: _, fahrtrichtung: _ }) => {
                Some(wert)
            },
            Ereignis::Status(_)
            | Ereignis::Geändert(_)
            | Ereignis::Fehler { titel: _, nachricht: _ }
            | Ereignis::AusführungBeendet { id: _, ergebnis: _ } => None,
        })
        .collect::<Vec<_>>();
    assert_eq!(werte, [5, 0, 0, 0]);
    assert_eq!(gerät.aktuelle_geschwindigkeit(), 0);
    assert!(matches!(
        gerät.leiter,
        Leiter::Mittelleiter(Mittelleiter::KonstanteSpannung {
            umdrehen,
            geschwindigkeit: _,
            letzter_wert: _,
        }) if umdrehen.fließend() == Fließend::Gesperrt
    ));
}

#[test]
fn gerät_fifo_queue() {
    let _sperre = sperre_pins();
    let mut lager = lager();
    let neues_gerät = Geschwindigkeit::neu(Leiter::Mittelleiter(Mittelleiter::KonstanteSpannung {
        geschwindigkeit: NonEmpty::from((
            output(&mut lager, 17),
            vec![output(&mut lager, 18), output(&mut lager, 19), output(&mut lager, 20)],
        )),
        letzter_wert: 0,
        umdrehen: output(&mut lager, 21),
    }));
    let executor = LocalExecutor::new();
    let (gui_sender, gui_empfänger) = channel::unbounded();
    let sender = starte_geschwindigkeit_task(
        &executor,
        GeschwindigkeitName("FIFO".to_owned()),
        neues_gerät,
        gui_sender,
    );
    let gerät = smol::block_on(executor.run(async move {
        let (geschlossen, verworfene_antwort) = Antwort::neu();
        drop(geschlossen);
        sender
            .send(GeschwindigkeitBefehl::Setzen {
                wert: 1,
                einstellungen: einstellungen(),
                antwort: verworfene_antwort,
            })
            .await
            .expect("Verworfenen Setzen-Befehl gesendet");

        let (zweite_antwort, zweite) = Antwort::neu();
        let (dritte_antwort, dritte) = Antwort::neu();
        for (wert, antwort) in [(2, zweite), (3, dritte)] {
            sender
                .send(GeschwindigkeitBefehl::Setzen {
                    wert,
                    einstellungen: einstellungen(),
                    antwort,
                })
                .await
                .expect("Setzen-Befehl für FIFO-Test gesendet");
        }
        let (entnommen, entnehmen_antwort) = Antwort::neu();
        sender
            .send(GeschwindigkeitBefehl::Entnehmen { antwort: entnehmen_antwort })
            .await
            .expect("Geschwindigkeit-Entnehmen gesendet");
        zweite_antwort.recv().await.expect("Zweite Aktion").expect("Setzen erfolgreich");
        dritte_antwort.recv().await.expect("Dritte Aktion").expect("Setzen erfolgreich");
        entnommen.recv().await.expect("Geschwindigkeit entnommen")
    }));

    assert_eq!(gerät.aktuelle_geschwindigkeit(), 3);
    let werte = from_fn(|| gui_empfänger.try_recv().ok())
        .filter_map(|ereignis| match ereignis {
            Ereignis::Status(Status::Geschwindigkeit { wert, name: _, fahrtrichtung: _ }) => {
                Some(wert)
            },
            Ereignis::Status(_)
            | Ereignis::Geändert(_)
            | Ereignis::Fehler { titel: _, nachricht: _ }
            | Ereignis::AusführungBeendet { id: _, ergebnis: _ } => None,
        })
        .collect::<Vec<_>>();
    assert_eq!(werte, [2, 3]);
}

#[test]
fn entnehmen_wartet_auf_laufende_aktion() {
    let _sperre = sperre_pins();
    let mut lager = lager();
    let neues_gerät = Geschwindigkeit::neu(Leiter::Mittelleiter(Mittelleiter::KonstanteSpannung {
        geschwindigkeit: NonEmpty::singleton(output(&mut lager, 14)),
        letzter_wert: 0,
        umdrehen: output(&mut lager, 15),
    }));
    let executor = LocalExecutor::new();
    let (gui_sender, _gui_empfänger) = channel::unbounded::<Ereignis>();
    let sender = starte_geschwindigkeit_task(
        &executor,
        GeschwindigkeitName("Entnehmen".to_owned()),
        neues_gerät,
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
        sender
            .send(GeschwindigkeitBefehl::Umdrehen { einstellungen, antwort })
            .await
            .expect("Umdrehen-Befehl gesendet");
        let (entnehmen_empfänger, entnehmen_antwort) = Antwort::neu();
        sender
            .send(GeschwindigkeitBefehl::Entnehmen { antwort: entnehmen_antwort })
            .await
            .expect("Geschwindigkeit-Entnehmen gesendet");
        let entnommenes_gerät = entnehmen_empfänger.recv().await.expect("Gerät entnommen");
        let dauer = start.elapsed();
        aktion_empfänger.recv().await.expect("Aktion beendet").expect("Umdrehen erfolgreich");
        (entnommenes_gerät, dauer)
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
    let track_device =
        Streckenabschnitt::neu(Farbe { rot: 0.3, grün: 0.2, blau: 0.1 }, output(&mut lager, 25));
    let executor = LocalExecutor::new();
    let (gui_sender, _gui_empfänger) = channel::unbounded::<Ereignis>();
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
        speed_sender
            .send(GeschwindigkeitBefehl::Umdrehen { einstellungen, antwort: speed_reply })
            .await
            .expect("Umdrehen-Befehl gesendet");

        let (track_antwort, track_reply) = Antwort::neu();
        track_sender
            .send(StreckenabschnittBefehl::Strom { fließend: true, antwort: track_reply })
            .await
            .expect("Strom-Befehl gesendet");
        track_antwort.recv().await.expect("Strom-Antwort").expect("Strom eingeschaltet");
        assert!(matches!(speed_antwort.try_recv(), Err(channel::TryRecvError::Empty)));
        speed_antwort.recv().await.expect("Umdreh-Antwort").expect("Umdrehen erfolgreich");

        let (track_done, track_return) = Antwort::neu();
        let (speed_done, speed_return) = Antwort::neu();
        track_sender
            .send(StreckenabschnittBefehl::Entnehmen { antwort: track_return })
            .await
            .expect("Streckenabschnitt-Entnehmen gesendet");
        speed_sender
            .send(GeschwindigkeitBefehl::Entnehmen { antwort: speed_return })
            .await
            .expect("Geschwindigkeit-Entnehmen gesendet");
        let _ = track_done.recv().await.expect("Abschnitt entnommen");
        let _ = speed_done.recv().await.expect("Geschwindigkeit entnommen");
    }));
}

#[test]
fn abgebrochene_befehle_werden_übersprungen() {
    let _sperre = sperre_pins();
    let mut lager = lager();
    let neues_gerät = Geschwindigkeit::neu(Leiter::Mittelleiter(Mittelleiter::KonstanteSpannung {
        geschwindigkeit: NonEmpty::singleton(output(&mut lager, 26)),
        letzter_wert: 0,
        umdrehen: output(&mut lager, 27),
    }));
    let executor = LocalExecutor::new();
    let (gui_sender, gui_empfänger) = channel::unbounded::<Ereignis>();
    let sender = starte_geschwindigkeit_task(
        &executor,
        GeschwindigkeitName("Abgebrochen".to_owned()),
        neues_gerät,
        gui_sender,
    );
    let gerät = smol::block_on(executor.run(async move {
        let (geschlossen, verworfene_antwort) = Antwort::neu();
        drop(geschlossen);
        sender
            .send(GeschwindigkeitBefehl::Setzen {
                wert: 7,
                einstellungen: einstellungen(),
                antwort: verworfene_antwort,
            })
            .await
            .expect("Verworfenen Setzen-Befehl gesendet");
        let (empfänger, antwort) = Antwort::neu();
        sender
            .send(GeschwindigkeitBefehl::Entnehmen { antwort })
            .await
            .expect("Geschwindigkeit-Entnehmen gesendet");
        empfänger.recv().await.expect("Geschwindigkeit entnommen")
    }));

    assert_eq!(gerät.aktuelle_geschwindigkeit(), 0);
    let _ = gui_empfänger.try_recv().expect_err("Kein Status für abgebrochenen Befehl erwartet");
}

#[test]
fn weiche_fehler_setzt_richtung_zurück() {
    let _sperre = sperre_pins();
    let mut gerät = Weiche::neu(WeicheName("Weiche".to_owned()), WeichenRichtung::Gerade, ());
    let fehler = gerät.schalten_start_mit(WeichenRichtung::Kurve, |(), _| Err("Schaltfehler"));
    assert!(matches!(fehler, Err("Schaltfehler")));
    assert_eq!(gerät.richtung(), WeichenRichtung::Gerade);

    let zurücksetzen = gerät
        .schalten_start_mit(WeichenRichtung::Kurve, |(), _| Ok::<(), &str>(()))
        .expect("Schaltvorgang startet");
    assert!(
        gerät
            .schalten_ende_mit(&WeichenRichtung::Kurve, zurücksetzen, |(), _| Err("Schaltfehler"))
            .is_err()
    );
    assert_eq!(gerät.richtung(), WeichenRichtung::Gerade);
}

#[test]
fn weiche_schalten_start_sleep_ende() {
    let _sperre = sperre_pins();
    let mut lager = lager();
    let neues_gerät = Weiche::neu(
        WeicheName("Weiche".to_owned()),
        WeichenRichtung::Gerade,
        RichtungAnschlüsse { gerade: output(&mut lager, 19), kurve: output(&mut lager, 20) },
    );
    let executor = LocalExecutor::new();
    let (gui_sender, gui_empfänger) = channel::unbounded();
    let sender =
        starte_weiche_task(&executor, WeicheName("Weiche".to_owned()), neues_gerät, gui_sender);
    let (gerät, dauer) = smol::block_on(executor.run(async move {
        let (empfänger, antwort) = Antwort::neu();
        let start = Instant::now();
        sender
            .send(WeicheBefehl::Schalten {
                richtung: WeichenRichtung::Kurve,
                schalten_zeit: Duration::from_millis(10),
                antwort,
            })
            .await
            .expect("Schalten-Befehl gesendet");
        empfänger.recv().await.expect("Schalt-Antwort").expect("Weiche geschaltet");
        let dauer = start.elapsed();
        let (entnommen, entnehmen_antwort) = Antwort::neu();
        sender
            .send(WeicheBefehl::Entnehmen { antwort: entnehmen_antwort })
            .await
            .expect("Weiche-Entnehmen gesendet");
        (entnommen.recv().await.expect("Weiche entnommen"), dauer)
    }));

    assert!(dauer >= Duration::from_millis(10), "Schaltzeit unterschritten: {dauer:?}");
    assert_eq!(gerät.richtung(), WeichenRichtung::Kurve);
    assert_eq!(gerät.anschluss_fließend(&WeichenRichtung::Kurve), Fließend::Gesperrt);
    assert!(matches!(
        gui_empfänger.try_recv(),
        Ok(Ereignis::Status(Status::Weiche { richtung, name: _ }))
            if richtung == Some(WeichenStatusRichtung::Gerade(WeichenRichtung::Kurve))
    ));
}

#[test]
fn fahrtrichtung_zweileiter() {
    let _sperre = sperre_pins();
    let mut lager = lager();
    let mut richtung = output(&mut lager, 11);
    richtung.einstellen(Fließend::Fließend).expect("Richtung wird gesetzt");
    let neues_gerät = Geschwindigkeit::neu(Leiter::Zweileiter(Zweileiter::KonstanteSpannung {
        geschwindigkeit: NonEmpty::singleton(output(&mut lager, 12)),
        letzter_wert: 0,
        fahrtrichtung: richtung,
    }));
    let executor = LocalExecutor::new();
    let (gui_sender, gui_empfänger) = channel::unbounded();
    let sender = starte_geschwindigkeit_task(
        &executor,
        GeschwindigkeitName("Zweileiter".to_owned()),
        neues_gerät,
        gui_sender,
    );
    let gerät = smol::block_on(executor.run(async move {
        let (empfänger, antwort) = Antwort::neu();
        sender
            .send(GeschwindigkeitBefehl::Fahrtrichtung {
                neu: Fahrtrichtung::Rückwärts,
                einstellungen: einstellungen(),
                antwort,
            })
            .await
            .expect("Fahrtrichtung-Befehl gesendet");
        empfänger.recv().await.expect("Fahrtrichtungs-Antwort").expect("Fahrtrichtung gesetzt");
        let (entnommen, entnehmen_antwort) = Antwort::neu();
        sender
            .send(GeschwindigkeitBefehl::Entnehmen { antwort: entnehmen_antwort })
            .await
            .expect("Geschwindigkeit-Entnehmen gesendet");
        entnommen.recv().await.expect("Geschwindigkeit entnommen")
    }));

    assert_eq!(gerät.aktuelle_fahrtrichtung(), Some(Fahrtrichtung::Rückwärts));
    assert!(from_fn(|| gui_empfänger.try_recv().ok()).any(|ereignis| matches!(
        ereignis,
        Ereignis::Status(Status::Geschwindigkeit {
            fahrtrichtung: Some(Fahrtrichtung::Rückwärts),
            name: _,
            wert: _
        })
    )));
}

#[test]
fn strom_status() {
    let _sperre = sperre_pins();
    let mut lager = lager();
    let gerät =
        Streckenabschnitt::neu(Farbe { rot: 0.1, grün: 0.2, blau: 0.3 }, output(&mut lager, 8));
    let executor = LocalExecutor::new();
    let (gui_sender, gui_empfänger) = channel::unbounded();
    let sender = starte_streckenabschnitt_task(
        &executor,
        StreckenabschnittName("Strecke".to_owned()),
        gerät,
        gui_sender,
    );

    smol::block_on(executor.run(async move {
        let (empfänger, antwort) = Antwort::neu();
        sender
            .send(StreckenabschnittBefehl::Strom { fließend: true, antwort })
            .await
            .expect("Strom-Befehl gesendet");
        empfänger.recv().await.expect("Strom-Antwort").expect("Strom eingeschaltet");
        let (entnommen, entnehmen_antwort) = Antwort::neu();
        sender
            .send(StreckenabschnittBefehl::Entnehmen { antwort: entnehmen_antwort })
            .await
            .expect("Streckenabschnitt-Entnehmen gesendet");
        let _ = entnommen.recv().await.expect("Abschnitt entnommen");
    }));

    assert!(matches!(
        gui_empfänger.try_recv(),
        Ok(Ereignis::Status(Status::Streckenabschnitt { fließend: true, name: _ }))
    ));
}

#[test]
fn abbrechen_während_weiche_schalten_gibt_pin_frei() {
    let _sperre = sperre_pins();
    let mut lager = lager();
    let neues_gerät = Weiche::neu(
        WeicheName("Weiche".to_owned()),
        WeichenRichtung::Gerade,
        RichtungAnschlüsse { gerade: output(&mut lager, 21), kurve: output(&mut lager, 22) },
    );
    let executor = LocalExecutor::new();
    let (gui_sender, gui_empfänger) = channel::unbounded();
    let sender =
        starte_weiche_task(&executor, WeicheName("Weiche".to_owned()), neues_gerät, gui_sender);
    let gerät = smol::block_on(executor.run(async move {
        let (antwort_empfänger, antwort) = Antwort::neu();
        sender
            .send(WeicheBefehl::Schalten {
                richtung: WeichenRichtung::Kurve,
                schalten_zeit: Duration::from_millis(10),
                antwort,
            })
            .await
            .expect("Schalten-Befehl gesendet");
        loop {
            if matches!(
                gui_empfänger.try_recv(),
                Ok(Ereignis::Status(Status::Weiche { richtung, name: _ }))
                    if richtung == Some(WeichenStatusRichtung::Gerade(WeichenRichtung::Kurve))
            ) {
                break;
            }
            let _ = Timer::after(Duration::from_millis(1)).await;
        }
        drop(antwort_empfänger);
        let (empfänger, entnehmen_antwort) = Antwort::neu();
        sender
            .send(WeicheBefehl::Entnehmen { antwort: entnehmen_antwort })
            .await
            .expect("Weiche-Entnehmen gesendet");
        empfänger.recv().await.expect("Weiche nach Schalten entnommen")
    }));

    assert_eq!(gerät.richtung(), WeichenRichtung::Kurve);
    assert_eq!(gerät.anschluss_fließend(&WeichenRichtung::Kurve), Fließend::Gesperrt);
}
