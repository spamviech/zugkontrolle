//! Tests für den Modell-Thread und dessen Geräte-Tasks.

use std::time::Duration;

use zugkontrolle_anschluss::{Lager, polarität::Polarität};
use zugkontrolle_argumente::I2cSettings;
use zugkontrolle_util::eingeschränkt::{NichtNegativ, NullBisEins};

use super::Einstellungen;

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
