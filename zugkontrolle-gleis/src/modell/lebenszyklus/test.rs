//! Tests für lebenszyklus im Modell-Thread.

use super::super::test::*;
use super::*;
use crate::steuerung::kontakt::Name as KontaktName;
use std::{sync::mpsc, time::Duration};
use zugkontrolle_anschluss::trigger::Trigger;
use zugkontrolle_id::GleisId;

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
    let (gui_sender, _gui_empfänger) = mpsc::channel::<Ereignis>();
    let modell = Modell::starten(Arc::clone(&lager), gui_sender);
    let id = GleisId::<crate::gerade::Gerade>::neu().expect("GleisId verfügbar");
    let (empfänger, antwort) = Antwort::neu();
    modell
        .try_send(Befehl::GleisSteuerung {
            gleis: AnyIdSteuerungSerialisiert::Gerade(id.clone(), Some(serialisiert)),
            antwort,
        })
        .expect("Kontakt-Hinzufügen gesendet");
    assert!(matches!(
        smol::block_on(empfänger.recv()).expect("Kontakt-Hinzufügen Antwort"),
        Ok(Status::Kontakt { name, .. }) if name == "Kontakt-Lifecycle"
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
    let _pin_wieder_frei = lager.write().reserviere_pin(pin).expect("Kontakt-Pin freigegeben");
}
