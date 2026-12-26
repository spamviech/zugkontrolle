//! Regressionstests für fehlgeschlagene Reservierungen.

use std::sync::Arc;

use parking_lot::RwLock;
use zugkontrolle_anschluss::{Lager, OutputSerialisiert, polarität::Polarität};
use zugkontrolle_argumente::{
    Argumente, I2cSettings, ModusArgument, ThemaArgument, ZugtypArgument,
};
use zugkontrolle_gleis::{
    steuerung::geschwindigkeit::{LeiterSerialisiert, MittelleiterSerialisiert},
    zugtyp::Zugtyp,
};
use zugkontrolle_typen::{farbe::Farbe, skalar::Skalar, winkel::Winkel};

use super::*;

fn anwendung() -> Zugkontrolle {
    let i2c_settings =
        I2cSettings { i2c0_1: false, i2c3: false, i2c4: false, i2c5: false, i2c6: false };
    let argumente = Argumente {
        zugtyp: ZugtypArgument::Märklin,
        pfad: None,
        modus: ModusArgument::Bauen,
        thema: ThemaArgument::Hell,
        zoom: Skalar(1.),
        x: Skalar(0.),
        y: Skalar(0.),
        winkel: Winkel(0.),
        i2c_settings,
        verbose: false,
        log_datei: false,
    };
    let lager = Arc::new(RwLock::new(Lager::neu(i2c_settings).expect("Lager")));
    Zugkontrolle::new(argumente, lager, Zugtyp::märklin().clone()).0
}

#[test]
fn fehlgeschlagener_streckenabschnitt_verändert_die_gui_nicht() {
    let mut app = anwendung();
    let name = streckenabschnitt::Name("Abschnitt".to_owned());
    let konfiguration = |pin| {
        Streckenabschnitt::neu_serialisiert(
            Farbe::default(),
            OutputSerialisiert::Pin { pin, polarität: Polarität::Normal },
        )
    };
    let alt = konfiguration(7);
    let neu = konfiguration(8);
    let ausstehend = streckenabschnitt::Name("Ausstehend".to_owned());
    let _task = app.streckenabschnitt_hinzufügen(
        None,
        &ausstehend,
        Farbe::default(),
        OutputSerialisiert::Pin { pin: 9, polarität: Polarität::Normal },
    );
    let _ = app.gleise.streckenabschnitt(&ausstehend).expect_err("noch nicht hinzugefügt");
    app.streckenabschnitt_hinzufügen_abgeschlossen(
        name.clone(),
        alt.clone(),
        None,
        Ok(zugkontrolle_modell::Status::Streckenabschnitt { name: name.clone(), fließend: false }),
    );
    let auswahl = app.auswahl_zustand.clone();
    app.streckenabschnitt_hinzufügen_abgeschlossen(
        name.clone(),
        neu.clone(),
        None,
        Err("Pin belegt".to_owned()),
    );
    assert_eq!(app.auswahl_zustand, auswahl);
    assert_eq!(app.gleise.streckenabschnitt(&name).expect("alter Abschnitt").serialisiert, alt);
    assert!(app.message_box.is_some());

    let neuer_name = streckenabschnitt::Name("Neu".to_owned());
    app.streckenabschnitt_hinzufügen_abgeschlossen(
        neuer_name.clone(),
        neu,
        None,
        Err("Pin belegt".to_owned()),
    );
    let _ = app.gleise.streckenabschnitt(&neuer_name).expect_err("nicht hinzugefügt");
    assert_eq!(app.streckenabschnitt_aktuell.as_ref().map(|(aktuell, _)| aktuell), Some(&name));
}

#[test]
fn fehlgeschlagene_geschwindigkeit_verändert_die_gui_nicht() {
    let mut app = anwendung();
    let name = geschwindigkeit::Name("Geschwindigkeit".to_owned());
    let alt = GeschwindigkeitSerialisiert {
        leiter: LeiterSerialisiert::Mittelleiter(MittelleiterSerialisiert::default()),
    };
    let ausstehend = geschwindigkeit::Name("Ausstehend".to_owned());
    let _task = app.geschwindigkeit_hinzufügen(ausstehend.clone(), alt.clone());
    let _ = app.gleise.geschwindigkeit(&ausstehend).expect_err("noch nicht hinzugefügt");
    app.geschwindigkeit_hinzufügen_abgeschlossen(
        name.clone(),
        alt.clone(),
        Ok(zugkontrolle_modell::Status::Geschwindigkeit {
            name: name.clone(),
            wert: 0,
            fahrtrichtung: None,
        }),
    );
    let auswahl = app.auswahl_zustand.clone();
    app.geschwindigkeit_hinzufügen_abgeschlossen(
        name.clone(),
        alt.clone(),
        Err("Pin belegt".to_owned()),
    );
    assert_eq!(app.auswahl_zustand, auswahl);
    assert_eq!(app.gleise.geschwindigkeit(&name).expect("alte Geschwindigkeit").serialisiert, alt);
    assert!(app.message_box.is_some());

    let neuer_name = geschwindigkeit::Name("Neu".to_owned());
    app.geschwindigkeit_hinzufügen_abgeschlossen(
        neuer_name.clone(),
        alt,
        Err("Pin belegt".to_owned()),
    );
    let _ = app.gleise.geschwindigkeit(&neuer_name).expect_err("nicht hinzugefügt");
}
