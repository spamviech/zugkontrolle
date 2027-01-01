//! Tests für aktionen im Modell-Thread.

use std::{future::Future, rc::Rc, time::Duration};

use crate::*;

use smol::future::or;
use zugkontrolle_gleis::{
    steuerung::streckenabschnitt,
    weiche::gerade::{Richtung as WeichenRichtung, Weiche as GeradeWeicheGleis},
};
use zugkontrolle_id::GleisId;

use super::super::test::*;
use super::*;

fn mit_registry<F, Fut, R>(registry: Registry, aufrufen: F) -> R
where
    F: FnOnce(RegistryHandle) -> Fut,
    Fut: Future<Output = R> + 'static,
    R: 'static,
{
    let executor = Rc::new(LocalExecutor::new());
    let (sender, receiver) = channel::unbounded();
    let registry_handle = RegistryHandle(sender);
    executor
        .spawn(async move {
            let mut registry = registry;
            while let Ok(request) = receiver.recv().await {
                (request.0)(&mut registry);
            }
        })
        .detach();
    smol::block_on(executor.run(aufrufen(registry_handle)))
}

#[test]
fn plan_ausführung_meldet_ende() {
    let _sperre = sperre_pins();
    let (gui_sender, gui_empfänger) = channel::unbounded();
    let modell =
        Modell::starten(Arc::new(RwLock::new(lager())), Zugtyp::lego().clone(), gui_sender);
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
            or(async { Some(gui_empfänger.recv().await) }, async {
                let _ = Timer::after(Duration::from_secs(1)).await;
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
    let modell =
        Modell::starten(Arc::new(RwLock::new(lager())), Zugtyp::lego().clone(), gui_sender);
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
            or(async { Some(gui_empfänger.recv().await) }, async {
                let _ = Timer::after(Duration::from_secs(1)).await;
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
    let id = GleisId::<GeradeWeicheGleis>::neu().expect("Weichen-Id");
    let aktion = AktionEnum::Schalten(AnyAktionSchalten::SchalteGerade(AktionSchalten {
        weiche: GeradeWeicheId::Weiche(id),
        richtung: WeichenRichtung::Kurve,
    }));
    assert_eq!(
        mit_registry(Registry::default(), |registry| {
            aktion_ausführen(aktion, einstellungen(), registry)
        }),
        Err(AktionsFehler::GleisNichtGefunden)
    );
}

#[test]
fn beenden_gibt_hardware_frei() {
    let _sperre = sperre_pins();
    let (gui_sender, _gui_empfänger) = channel::unbounded::<Ereignis>();
    drop(Modell::starten(Arc::new(RwLock::new(lager())), Zugtyp::lego().clone(), gui_sender));
}

#[test]
fn plan_verschachtelt() {
    let _sperre = sperre_pins();
    let innerer = PlanEnum {
        aktionen: vec![AktionEnum::Warten(AktionWarten::WartenFür { zeit: Duration::ZERO })],
        endlosschleife: false,
    };
    let plan = PlanEnum { aktionen: vec![AktionEnum::Ausführen(innerer)], endlosschleife: false };
    mit_registry(Registry::default(), |registry| async move {
        plan_ausführen(plan, einstellungen(), registry).await
    })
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
        let (registry_sender, registry_receiver) = channel::unbounded();
        let registry_handle = RegistryHandle(registry_sender);
        task_executor
            .spawn(async move {
                let mut registry = Registry::default();
                while let Ok(request) = registry_receiver.recv().await {
                    (request.0)(&mut registry);
                }
            })
            .detach();
        let task = task_executor.spawn(plan_ausführen(plan, einstellungen(), registry_handle));
        let _ = Timer::after(Duration::from_millis(5)).await;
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
    assert!(matches!(
        mit_registry(Registry::default(), |registry| async move {
            plan_ausführen(plan, einstellungen(), registry).await
        }),
        Err((1, fehler)) if fehler == AktionsFehler::NameUnbekannt
    ));
}
