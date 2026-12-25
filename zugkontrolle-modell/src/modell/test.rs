//! Tests für den Modell-Thread und dessen Geräte-Tasks.

use std::{
    cell::RefCell,
    collections::HashMap,
    rc::Rc,
    sync::Arc,
    time::{Duration, Instant},
};

use nonempty::NonEmpty;
use parking_lot::RwLock;
use smol::channel;
use zugkontrolle_anschluss::{
    Lager,
    de_serialisieren::Serialisiere as _,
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
    StreckenabschnittBefehl, Timer, WeicheBefehl, geräte::kontakt_task,
    starte_geschwindigkeit_task, starte_streckenabschnitt_task, starte_weiche_task,
};
use zugkontrolle_gleis::steuerung::{
    plan::{
        AktionEnum, AktionSchalten, AktionStreckenabschnitt, AktionWarten, AnyAktionSchalten,
        GeradeWeicheId, PlanEnum,
    },
    streckenabschnitt,
};
use zugkontrolle_gleis::{
    id::AnyIdSteuerungSerialisiert,
    steuerung::{
        geschwindigkeit::{Geschwindigkeit, Leiter, Mittelleiter, Name as GeschwindigkeitName},
        kontakt::{Kontakt, KontaktSerialisiert, Name as KontaktName},
        streckenabschnitt::{Name as StreckenabschnittName, Streckenabschnitt},
        weiche::Weiche,
    },
    weiche::{gerade::Richtung as WeichenRichtung, gerade::RichtungAnschlüsse},
};

pub(super) fn einstellungen() -> Einstellungen {
    Einstellungen {
        pwm_frequenz: NichtNegativ::neu_unchecked(50.0),
        verhältnis_fahrspannung_überspannung: NullBisEins::MAX,
        stopp_zeit: Duration::ZERO,
        umdrehen_zeit: Duration::ZERO,
        schalten_zeit: Duration::ZERO,
    }
}

static PIN_SPERRE: parking_lot::Mutex<()> = parking_lot::Mutex::new(());

pub(super) fn sperre_pins() -> parking_lot::MutexGuard<'static, ()> {
    PIN_SPERRE.lock()
}

pub(super) fn lager() -> Lager {
    Lager::neu(I2cSettings { i2c0_1: false, i2c3: false, i2c4: false, i2c5: false, i2c6: false })
        .expect("Lager initialisiert")
}

pub(super) fn output(lager: &mut Lager, pin: u8) -> zugkontrolle_anschluss::OutputAnschluss {
    lager.reserviere_pin(pin).expect("Pin reserviert").als_output(Polarität::Normal).0
}
