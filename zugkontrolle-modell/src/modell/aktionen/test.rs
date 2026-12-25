//! Tests für aktionen im Modell-Thread.

use super::super::test::*;
use super::*;
use std::time::Duration;
use zugkontrolle_gleis::{
    steuerung::streckenabschnitt, weiche::gerade::Richtung as WeichenRichtung,
};
use zugkontrolle_id::GleisId;

#[test]
fn plan_ausführung_meldet_ende() {
    let _sperre = sperre_pins();
    let (gui_sender, gui_empfänger) = channel::unbounded();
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
        smol::block_on(async {
            smol::future::or(async { Some(gui_empfänger.recv().await) }, async {
                smol::Timer::after(Duration::from_secs(1)).await;
                None
            }).await.expect("Zeitüberschreitung")
        }),
        Ok(Ereignis::AusführungBeendet { id: beendet, ergebnis: Ok(()) }) if beendet == id
    ));
}

#[test]
fn plan_abbrechen_meldet_abbruch() {
    let _sperre = sperre_pins();
    let (gui_sender, gui_empfänger) = channel::unbounded();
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
        smol::block_on(async {
            smol::future::or(async { Some(gui_empfänger.recv().await) }, async {
                smol::Timer::after(Duration::from_secs(1)).await;
                None
            }).await.expect("Zeitüberschreitung")
        }),
        Ok(Ereignis::AusführungBeendet {
            id: beendet,
            ergebnis: Err(AusführungsFehler::Abgebrochen),
        }) if beendet == id
    ));
}

#[test]
fn gleis_entfernt_fehler() {
    let _sperre = sperre_pins();
    let id = GleisId::<zugkontrolle_gleis::weiche::gerade::Weiche>::neu().expect("Weichen-Id");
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
        Err(AktionsFehler::GleisNichtGefunden)
    );
}

#[test]
fn beenden_gibt_hardware_frei() {
    let _sperre = sperre_pins();
    let (gui_sender, _gui_empfänger) = channel::unbounded::<Ereignis>();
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
        Err((1, fehler)) if fehler == AktionsFehler::NameUnbekannt
    ));
}
