//! Regressionstests für fehlgeschlagene Reservierungen.

use std::{env, fs, process, sync::Arc};

use parking_lot::RwLock;
use zugkontrolle_anschluss::{
    InputSerialisiert, Lager, OutputSerialisiert, pin::pwm, polarität::Polarität, trigger::Trigger,
};
use zugkontrolle_argumente::{
    Argumente, I2cSettings, ModusArgument, ThemaArgument, ZugtypArgument,
};
use zugkontrolle_gleis::{
    steuerung::{
        geschwindigkeit::{LeiterSerialisiert, MittelleiterSerialisiert},
        kontakt::{self, KontaktSerialisiert},
        weiche::{self, WeicheSerialisiert},
    },
    weiche::gerade as gerade_weiche,
    zugtyp::Zugtyp,
};
use zugkontrolle_typen::{canvas::Position, farbe::Farbe, skalar::Skalar, winkel::Winkel};

use super::*;
use crate::zugtyp_wechsel::ZugtypNachricht;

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
fn modellereignisse_übernehmen_änderung_und_zeigen_fehler() {
    use zugkontrolle_modell::{Ereignis, zustand::Änderung};

    let mut app = anwendung();
    let name = geschwindigkeit::Name("Fahrt".to_owned());
    let serialisiert = GeschwindigkeitSerialisiert {
        leiter: LeiterSerialisiert::Mittelleiter(MittelleiterSerialisiert::default()),
    };
    let status = GeschwindigkeitStatus::neu(serialisiert.clone(), 42, None);
    drop(app.update(Nachricht::Modell(Ereignis::Geändert(
        Änderung::GeschwindigkeitHinzugefügt { name: name.clone(), status },
    ))));
    let kopie = app.gleise.geschwindigkeit(&name).expect("Geschwindigkeit übernommen");
    assert_eq!(kopie.serialisiert, serialisiert);
    assert_eq!(kopie.wert, 42);

    drop(app.update(Nachricht::Modell(Ereignis::Fehler {
        titel: "Reservierung".to_owned(),
        nachricht: "Pin belegt".to_owned(),
    })));
    assert_eq!(
        app.message_box,
        Some(MessageBox { titel: "Reservierung".to_owned(), nachricht: "Pin belegt".to_owned() })
    );
    assert_eq!(app.gleise.geschwindigkeit(&name).expect("Kopie unverändert").wert, 42);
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

#[test]
fn erfolgreicher_streckenabschnitt_zeigt_nur_beim_ersetzen_eine_meldung() {
    let mut app = anwendung();
    let name = streckenabschnitt::Name("Abschnitt".to_owned());
    let serialisiert = |pin| {
        Streckenabschnitt::neu_serialisiert(
            Farbe::default(),
            OutputSerialisiert::Pin { pin, polarität: Polarität::Normal },
        )
    };
    let status =
        || zugkontrolle_modell::Status::Streckenabschnitt { name: name.clone(), fließend: true };
    app.streckenabschnitt_hinzufügen_abgeschlossen(
        name.clone(),
        serialisiert(7),
        None,
        Ok(status()),
    );
    assert!(app.message_box.is_none());

    app.streckenabschnitt_hinzufügen_abgeschlossen(
        name.clone(),
        serialisiert(8),
        None,
        Ok(status()),
    );
    assert_eq!(
        app.message_box,
        Some(MessageBox {
            titel: "Streckenabschnitt Abschnitt anpassen".to_owned(),
            nachricht: "Streckenabschnitt Abschnitt angepasst.".to_owned(),
        })
    );
    let gespeichert = app.gleise.streckenabschnitt(&name).expect("Abschnitt vorhanden");
    assert_eq!(gespeichert.serialisiert, serialisiert(8));
    assert_eq!(gespeichert.fließend, Fließend::Fließend);

    app.streckenabschnitt_hinzufügen_abgeschlossen(
        name,
        serialisiert(9),
        None,
        Err("Pin belegt".to_owned()),
    );
    assert_eq!(app.message_box.expect("Fehlermeldung").nachricht, "Pin belegt");
}

#[test]
fn erfolgreiche_geschwindigkeit_zeigt_nur_beim_ersetzen_eine_meldung() {
    let mut app = anwendung();
    let name = geschwindigkeit::Name("Geschwindigkeit".to_owned());
    let serialisiert = |polarität| GeschwindigkeitSerialisiert {
        leiter: LeiterSerialisiert::Mittelleiter(MittelleiterSerialisiert::Pwm {
            pin: pwm::Serialisiert::default(),
            polarität,
        }),
    };
    let status = || zugkontrolle_modell::Status::Geschwindigkeit {
        name: name.clone(),
        wert: 42,
        fahrtrichtung: None,
    };
    let alt = serialisiert(Polarität::Normal);
    let neu = serialisiert(Polarität::Invertiert);
    app.geschwindigkeit_hinzufügen_abgeschlossen(name.clone(), alt.clone(), Ok(status()));
    assert!(app.message_box.is_none());

    app.geschwindigkeit_hinzufügen_abgeschlossen(name.clone(), neu.clone(), Ok(status()));
    assert_eq!(
        app.message_box,
        Some(MessageBox {
            titel: "Geschwindigkeit Geschwindigkeit anpassen".to_owned(),
            nachricht: format!("Geschwindigkeit Geschwindigkeit angepasst: {alt}"),
        })
    );
    let gespeichert = app.gleise.geschwindigkeit(&name).expect("Geschwindigkeit vorhanden");
    assert_eq!(gespeichert.serialisiert, neu);
    assert_eq!(gespeichert.wert, 42);

    app.geschwindigkeit_hinzufügen_abgeschlossen(name, alt, Err("Pin belegt".to_owned()));
    assert_eq!(app.message_box.expect("Fehlermeldung").nachricht, "Pin belegt");
}

#[test]
#[expect(clippy::panic, reason = "Der Test erwartet eine Gerade.")]
fn kontakt_bestätigung_nur_nach_erfolgreichem_ersetzen() {
    let mut app = anwendung();
    let definition = app.gleise.zugtyp().geraden.keys().next().expect("Gerade").clone();
    let position = Position { punkt: Vektor::null_vektor(), winkel: Winkel(0.) };
    let AnyId::Gerade(id) = app
        .gleise
        .hinzufügen(AnyDefinitionIdSteuerung::Gerade(definition, None), position, None, false)
        .expect("Gerade hinzugefügt")
    else {
        panic!("Gerade erwartet")
    };
    let kontakt = |pin| {
        AnyIdSteuerungSerialisiert::Gerade(
            id.clone(),
            Some(KontaktSerialisiert::neu(
                kontakt::Name("K1".to_owned()),
                InputSerialisiert::Pin { pin },
                Trigger::RisingEdge,
            )),
        )
    };
    app.gleis_steuerung_abgeschlossen(kontakt(7), Ok(None));
    assert!(app.message_box.is_none());

    app.gleis_steuerung_abgeschlossen(kontakt(8), Ok(None));
    assert_eq!(
        app.message_box,
        Some(MessageBox {
            titel: "Kontakt K1 anpassen".to_owned(),
            nachricht: "Kontakt K1 angepasst.".to_owned(),
        })
    );
    app.gleis_steuerung_abgeschlossen(kontakt(9), Err("Pin belegt".to_owned()));
    assert_eq!(app.message_box.as_ref().expect("Fehlermeldung").nachricht, "Pin belegt");
    assert!(app.gleise.hat_steuerung(AnyId::Gerade(id.clone())).expect("Gerade vorhanden"));

    app.aktualisiere_message_box(None);
    app.gleis_steuerung_abgeschlossen(
        AnyIdSteuerungSerialisiert::Gerade(id.clone(), None),
        Ok(None),
    );
    assert!(app.message_box.is_none());
    assert!(!app.gleise.hat_steuerung(AnyId::Gerade(id)).expect("Gerade vorhanden"));
}

#[test]
#[expect(clippy::panic, reason = "Der Test erwartet eine Weiche.")]
fn weichen_bestätigung_nur_nach_erfolgreichem_ersetzen() {
    let mut app = anwendung();
    let definition = app.gleise.zugtyp().weichen.keys().next().expect("Weiche").clone();
    let position = Position { punkt: Vektor::null_vektor(), winkel: Winkel(0.) };
    let AnyId::Weiche(id) = app
        .gleise
        .hinzufügen(AnyDefinitionIdSteuerung::Weiche(definition, None), position, None, false)
        .expect("Weiche hinzugefügt")
    else {
        panic!("Weiche erwartet")
    };
    let weiche = |pin| {
        AnyIdSteuerungSerialisiert::Weiche(
            id.clone(),
            Some(WeicheSerialisiert::neu(
                weiche::Name("W1".to_owned()),
                gerade_weiche::Richtung::Gerade,
                gerade_weiche::RichtungAnschlüsseSerialisiert {
                    gerade: OutputSerialisiert::Pin { pin, polarität: Polarität::Normal },
                    kurve: OutputSerialisiert::Pin { pin: 10, polarität: Polarität::Normal },
                },
            )),
        )
    };
    app.gleis_steuerung_abgeschlossen(weiche(7), Ok(None));
    assert!(app.message_box.is_none());

    app.gleis_steuerung_abgeschlossen(weiche(8), Ok(None));
    assert_eq!(
        app.message_box,
        Some(MessageBox {
            titel: "Weiche W1 anpassen".to_owned(),
            nachricht: "Weiche W1 angepasst.".to_owned(),
        })
    );
    app.gleis_steuerung_abgeschlossen(weiche(9), Err("Pin belegt".to_owned()));
    assert_eq!(app.message_box.as_ref().expect("Fehlermeldung").nachricht, "Pin belegt");
    assert!(app.gleise.hat_steuerung(AnyId::Weiche(id.clone())).expect("Weiche vorhanden"));

    app.aktualisiere_message_box(None);
    app.gleis_steuerung_abgeschlossen(
        AnyIdSteuerungSerialisiert::Weiche(id.clone(), None),
        Ok(None),
    );
    assert!(app.message_box.is_none());
    assert!(!app.gleise.hat_steuerung(AnyId::Weiche(id)).expect("Weiche vorhanden"));
}

/// Füge eine Gerade hinzu, damit die Anwendung nicht mehr leer ist.
fn gerade_hinzufügen(app: &mut Zugkontrolle) {
    let definition = app.gleise.zugtyp().geraden.keys().next().expect("Gerade").clone();
    let position = Position { punkt: Vektor::null_vektor(), winkel: Winkel(0.) };
    let _id = app
        .gleise
        .hinzufügen(AnyDefinitionIdSteuerung::Gerade(definition, None), position, None, false)
        .expect("Gerade hinzugefügt");
}

#[test]
fn zugtyp_wechsel_leer_ohne_bestätigung() {
    let mut app = anwendung();
    drop(app.zugtyp_nachricht(ZugtypNachricht::Wählen(ZugtypArgument::Lego)));
    assert_eq!(app.zugtyp_wechsel, None);
    assert_eq!(app.gleise.zugtyp().name, "Lego");
    assert_eq!(app.aktueller_pfad, "Lego.zug");
}

#[test]
fn zugtyp_wechsel_mit_bestätigung() {
    let mut app = anwendung();
    gerade_hinzufügen(&mut app);

    drop(app.zugtyp_nachricht(ZugtypNachricht::Wählen(ZugtypArgument::Märklin)));
    assert_eq!(app.zugtyp_wechsel, None, "Kein Wechsel bei gleichem Zugtyp.");

    drop(app.zugtyp_nachricht(ZugtypNachricht::Wählen(ZugtypArgument::Lego)));
    assert_eq!(app.zugtyp_wechsel, Some(ZugtypArgument::Lego));
    drop(app.zugtyp_nachricht(ZugtypNachricht::Abbrechen));
    assert_eq!(app.zugtyp_wechsel, None);
    assert_eq!(app.gleise.zugtyp().name, "Märklin");
    assert!(!app.gleise.ist_leer());

    drop(app.zugtyp_nachricht(ZugtypNachricht::Leeren(ZugtypArgument::Lego)));
    assert_eq!(app.gleise.zugtyp().name, "Lego");
    assert!(app.gleise.ist_leer());
}

#[test]
fn zugtyp_wechsel_nur_nach_erfolgreichem_speichern() {
    let mut app = anwendung();
    gerade_hinzufügen(&mut app);
    let verzeichnis = env::temp_dir();

    drop(app.zugtyp_nachricht(ZugtypNachricht::SpeichernAbgebrochen(ZugtypArgument::Lego)));
    assert_eq!(app.zugtyp_wechsel, Some(ZugtypArgument::Lego));
    assert_eq!(app.gleise.zugtyp().name, "Märklin");
    assert!(!app.gleise.ist_leer());
    app.zugtyp_wechsel = None;

    let ungültig = verzeichnis.to_str().expect("Pfad").to_owned();
    drop(app.zugtyp_nachricht(ZugtypNachricht::Gespeichert(ZugtypArgument::Lego, ungültig)));
    assert_eq!(app.gleise.zugtyp().name, "Märklin");
    assert!(!app.gleise.ist_leer());
    assert!(app.message_box.is_some());
    assert_eq!(app.zugtyp_wechsel, Some(ZugtypArgument::Lego));

    let datei = verzeichnis.join(format!("zugtyp_wechsel_{}.zug", process::id()));
    let pfad = datei.to_str().expect("Pfad").to_owned();
    drop(app.zugtyp_nachricht(ZugtypNachricht::Gespeichert(ZugtypArgument::Lego, pfad)));
    assert_eq!(app.gleise.zugtyp().name, "Lego");
    assert!(app.gleise.ist_leer());
    assert_eq!(app.zugtyp_wechsel, None);
    fs::remove_file(datei).expect("Datei gespeichert");
}

#[test]
fn laden_entfernt_nicht_reservierbare_steuerungen() {
    let mut app = anwendung();
    let name = streckenabschnitt::Name("Abschnitt".to_owned());
    let serialisiert = Streckenabschnitt::neu_serialisiert(
        Farbe::default(),
        OutputSerialisiert::Pin { pin: 7, polarität: Polarität::Normal },
    );
    let _bisher = app.gleise.streckenabschnitt_hinzufügen(
        name.clone(),
        StreckenabschnittStatus::neu(serialisiert, Fließend::Gesperrt),
        None,
    );

    app.laden_abgeschlossen(
        "test.zug",
        Ok(zugkontrolle_modell::LadenErgebnis {
            status: Vec::new(),
            fehler: vec![LadenFehlschlag {
                steuerung: LadenSteuerung::Streckenabschnitt(name.clone()),
                meldung: "Pin belegt".to_owned(),
            }],
        }),
    );

    let _ = app.gleise.streckenabschnitt(&name).expect_err("entfernt");
    let message_box = app.message_box.expect("Fehlermeldung");
    assert!(message_box.nachricht.contains("Pin belegt"));
}
