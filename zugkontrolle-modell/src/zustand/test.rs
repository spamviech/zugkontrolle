//! Tests für  Daten und geometrische Grundlagen des Anlagenzustands.

use std::collections::HashMap;

use bincode_next::{
    config::legacy,
    serde::{decode_from_slice, encode_to_vec},
};
use rstar::primitives::{GeomWithData, Rectangle};
use serde::Serialize;
use zugkontrolle_anschluss::{
    Fehler, Lager, OutputSerialisiert,
    de_serialisieren::{Anschlüsse, Ergebnis, Reserviere as _, Serialisiere as _},
    polarität::{Fließend, Polarität},
};
use zugkontrolle_argumente::I2cSettings;
use zugkontrolle_gleis::{
    gerade::Gerade,
    id::{AnyDefinitionIdSteuerung, AnyId},
    steuerung::{
        geschwindigkeit::{
            GeschwindigkeitSerialisiert, MittelleiterSerialisiert, Name as GeschwindigkeitsName,
        },
        kontakt::KontaktSerialisiert,
        status::{GeschwindigkeitStatus, StreckenabschnittStatus},
        streckenabschnitt,
    },
    zugtyp::Zugtyp,
};
use zugkontrolle_id::GleisId;
use zugkontrolle_typen::{
    Zeichnen as _, canvas::Position, farbe::Farbe, nachschlagen::Nachschlagen as _, skalar::Skalar,
    vektor::Vektor, winkel::Winkel,
};

use crate::zustand::{
    Anlage, GeschwindigkeitEntferntFehler, Gleis, GleisSerialisiert, RStern,
    StreckenabschnittEntferntFehler, einraste_position, Änderung, ÄnderungFehler,
    überlappende_verbindungen,
};

/// Vergleichsdarstellung mit der bisherigen Reihenfolge der gespeicherten Felder.
#[derive(Serialize)]
struct BisherigesGleis {
    /// Gespeicherte Definitions-Id.
    definition: zugkontrolle_id::Repräsentation,
    /// Gespeicherte Kontaktsteuerung.
    steuerung: Option<KontaktSerialisiert>,
    /// Gespeicherte Position.
    position: Position,
    /// Zugeordneter Streckenabschnitt.
    streckenabschnitt: Option<streckenabschnitt::Name>,
}

#[test]
fn gleis_serialisierung_behält_das_bisherige_format() {
    let position =
        Position { punkt: Vektor { x: Skalar(10.), y: Skalar(20.) }, winkel: Winkel(0.) };
    let streckenabschnitt = Some(streckenabschnitt::Name("Abschnitt".to_owned()));
    let neu = GleisSerialisiert::<Gerade> {
        definition: 17,
        steuerung: None,
        position: position.clone(),
        streckenabschnitt: streckenabschnitt.clone(),
    };
    let bisher = BisherigesGleis { definition: 17, steuerung: None, position, streckenabschnitt };
    let optionen = legacy().with_fixed_int_encoding();
    let bisher_bytes = encode_to_vec(&bisher, optionen).expect("Bisheriges Format serialisieren");
    let neu_bytes = encode_to_vec(&neu, optionen).expect("Gleis serialisieren");
    assert_eq!(neu_bytes, bisher_bytes);
    let (gelesen, länge): (GleisSerialisiert<Gerade>, usize) =
        decode_from_slice(&bisher_bytes, optionen).expect("Bisheriges Gleis lesen");
    assert_eq!(länge, bisher_bytes.len());
    assert_eq!(gelesen.definition, bisher.definition);
    assert_eq!(gelesen.position, bisher.position);
    assert_eq!(gelesen.streckenabschnitt, bisher.streckenabschnitt);
    assert!(gelesen.steuerung.is_none());
}

#[test]
fn gleis_reservieren_übersetzt_definition_und_meldet_unbekannte_id() {
    let einstellungen =
        I2cSettings { i2c0_1: false, i2c3: false, i2c4: false, i2c5: false, i2c6: false };
    let mut lager = Lager::neu(einstellungen).expect("Lager erstellen");
    let zugtyp = Zugtyp::lego();
    let definition = zugtyp.geraden.keys().next().expect("Lego-Gerade").clone();
    let position =
        Position { punkt: Vektor { x: Skalar(10.), y: Skalar(20.) }, winkel: Winkel(0.) };
    let original = Gleis::<Gerade> {
        definition: definition.clone(),
        steuerung: None,
        position: position.clone(),
        streckenabschnitt: Some(streckenabschnitt::Name("Abschnitt".to_owned())),
    };
    let serialisiert = original.serialisiere();
    let bekannte = [(serialisiert.definition, definition.clone())].into_iter().collect();
    let geladen =
        serialisiert.clone().reserviere(&mut lager, Anschlüsse::default(), (), &bekannte, &mut ());
    assert!(matches!(&geladen, Ergebnis::Wert { anschluss: _, anschlüsse: _ }));
    if let Ergebnis::Wert { anschluss, anschlüsse: _ } = geladen {
        assert_eq!(anschluss.definition, definition);
        assert_eq!(anschluss.position, position);
        assert_eq!(anschluss.streckenabschnitt, original.streckenabschnitt);
        assert!(anschluss.steuerung.is_none());
    }
    let unbekannt =
        serialisiert.reserviere(&mut lager, Anschlüsse::default(), (), &HashMap::new(), &mut ());
    assert!(matches!(
        unbekannt,
        Ergebnis::Fehler { fehler, anschlüsse: _ }
            if matches!(fehler.head, Fehler::UnbekannteGespeicherteDefinition {
                id: _, type_id: _, type_name: _,
            })
    ));
}

#[test]
fn verbindungen_berücksichtigen_eigene_und_gehaltene_gleise() {
    let zugtyp = Zugtyp::lego();
    let (definition_id, definition) = zugtyp.geraden.iter().next().expect("Lego-Gerade");
    let gleis_id = GleisId::neu().expect("Gleis-Id verfügbar");
    let position = Position { punkt: Vektor { x: Skalar(0.), y: Skalar(0.) }, winkel: Winkel(0.) };
    let rechteck =
        Rectangle::from(definition.rechteck_an_position(&(), zugtyp.spurweite, &position));
    let mut rstern = RStern::new();
    rstern.insert(GeomWithData::new(
        rechteck,
        ((gleis_id.clone(), definition_id.clone()).into(), position.clone()),
    ));
    let verbindungen = definition.verbindungen_an_position(&(), zugtyp.spurweite, position);
    let mut verbindung = None;
    verbindungen.für_alle(|_name, wert| {
        verbindung = Some(*wert);
    });
    let verbindung = verbindung.expect("Gerade hat Verbindungen");
    let id = AnyId::from(gleis_id);
    let (überlappend, gehalten) =
        überlappende_verbindungen(&rstern, zugtyp, &verbindung, None, |kandidat| kandidat == id);
    assert_eq!(überlappend.len(), 1);
    assert!(gehalten);
    let (ohne_eigene, eigene_gehalten) =
        überlappende_verbindungen(&rstern, zugtyp, &verbindung, Some(&id), |_kandidat| true);
    assert_eq!(ohne_eigene.len(), 0);
    assert!(!eigene_gehalten);
}

#[test]
fn änderegeschwindigkeit_wird_von_anlage_angewandt() {
    let mut anlage = Anlage::neu(Zugtyp::lego().clone());
    let name = GeschwindigkeitsName("Fahrt".to_owned());
    let status = GeschwindigkeitStatus::neu(
        GeschwindigkeitSerialisiert { leiter: MittelleiterSerialisiert::default().into() },
        0,
        None,
    );
    anlage
        .anwenden(Änderung::GeschwindigkeitHinzugefügt { name: name.clone(), status })
        .expect("Geschwindigkeit hinzufügen");
    assert_eq!(anlage.geschwindigkeit_status(&name).map(|kopie| kopie.wert), Ok(0));
    anlage
        .anwenden(Änderung::GeschwindigkeitEntfernt { name: name.clone() })
        .expect("Geschwindigkeit entfernen");
    assert!(matches!(anlage.geschwindigkeit_status(&name), Err(GeschwindigkeitEntferntFehler(_))));
}

#[test]
fn entfernungs_deltas_lösen_zuordnungen_in_beiden_kopien() {
    let zugtyp = Zugtyp::lego();
    let definition = zugtyp.geraden.keys().next().expect("Lego-Gerade").clone();
    let mut anlagen = [Anlage::neu(zugtyp.clone()), Anlage::neu(zugtyp.clone())];
    let geschwindigkeit = GeschwindigkeitsName("Fahrt".to_owned());
    let andere_geschwindigkeit = GeschwindigkeitsName("Andere Fahrt".to_owned());
    let abschnitt = streckenabschnitt::Name("Abschnitt".to_owned());
    let anderer_abschnitt = streckenabschnitt::Name("Anderer Abschnitt".to_owned());
    let geschwindigkeit_status = GeschwindigkeitStatus::neu(
        GeschwindigkeitSerialisiert { leiter: MittelleiterSerialisiert::default().into() },
        0,
        None,
    );
    let abschnitt_status = StreckenabschnittStatus::neu(
        streckenabschnitt::StreckenabschnittSerialisiert::neu_serialisiert(
            Farbe::default(),
            OutputSerialisiert::Pin { pin: 7, polarität: Polarität::Normal },
        ),
        Fließend::Gesperrt,
    );
    let änderungen = [
        Änderung::GeschwindigkeitHinzugefügt {
            name: geschwindigkeit.clone(),
            status: geschwindigkeit_status.clone(),
        },
        Änderung::GeschwindigkeitHinzugefügt {
            name: andere_geschwindigkeit.clone(),
            status: geschwindigkeit_status,
        },
        Änderung::StreckenabschnittHinzugefügt {
            name: abschnitt.clone(),
            status: abschnitt_status.clone(),
            geschwindigkeit: Some(geschwindigkeit.clone()),
        },
        Änderung::StreckenabschnittHinzugefügt {
            name: anderer_abschnitt.clone(),
            status: abschnitt_status,
            geschwindigkeit: Some(andere_geschwindigkeit.clone()),
        },
    ];
    for anlage in &mut anlagen {
        for änderung in &änderungen {
            anlage.anwenden(änderung.clone()).expect("Anfangszustand");
        }
        for name in [&abschnitt, &anderer_abschnitt] {
            let _ = anlage
                .hinzufügen(
                    AnyDefinitionIdSteuerung::Gerade(definition.clone(), None),
                    Position { punkt: Vektor::null_vektor(), winkel: Winkel(0.) },
                    Some(name.clone()),
                    false,
                )
                .expect("Gleis hinzufügen");
        }
    }
    for anlage in &mut anlagen {
        anlage
            .anwenden(Änderung::GeschwindigkeitEntfernt { name: geschwindigkeit.clone() })
            .expect("Geschwindigkeit entfernen");
        assert_eq!(anlage.streckenabschnitt_status_map()[&abschnitt].1, None);
        assert_eq!(
            anlage.streckenabschnitt_status_map()[&anderer_abschnitt].1,
            Some(andere_geschwindigkeit.clone())
        );
        anlage
            .anwenden(Änderung::StreckenabschnittEntfernt { name: abschnitt.clone() })
            .expect("Streckenabschnitt entfernen");
        assert!(!anlage.streckenabschnitt_status_map().contains_key(&abschnitt));
        let gleise = &anlage.gleise().geraden;
        assert_eq!(
            gleise.values().filter(|(gleis, _)| gleis.streckenabschnitt.is_none()).count(),
            1
        );
        assert_eq!(
            gleise
                .values()
                .filter(|(gleis, _)| gleis.streckenabschnitt.as_ref() == Some(&anderer_abschnitt))
                .count(),
            1
        );
    }
    assert_eq!(anlagen[0].geschwindigkeits_status(), anlagen[1].geschwindigkeits_status());
    assert_eq!(
        anlagen[0].streckenabschnitt_status_map(),
        anlagen[1].streckenabschnitt_status_map()
    );
}

#[test]
fn fehlgeschlagene_entfernungs_deltas_lassen_verweise_unverändert() {
    let zugtyp = Zugtyp::lego();
    let definition = zugtyp.geraden.keys().next().expect("Lego-Gerade").clone();
    let mut anlage = Anlage::neu(zugtyp.clone());
    let unbekannte_geschwindigkeit = GeschwindigkeitsName("Fehlt".to_owned());
    let bekannter_abschnitt = streckenabschnitt::Name("Abschnitt".to_owned());
    let unbekannter_abschnitt = streckenabschnitt::Name("Fehlt".to_owned());
    let status = StreckenabschnittStatus::neu(
        streckenabschnitt::StreckenabschnittSerialisiert::neu_serialisiert(
            Farbe::default(),
            OutputSerialisiert::Pin { pin: 7, polarität: Polarität::Normal },
        ),
        Fließend::Gesperrt,
    );
    let _ = anlage.streckenabschnitt_hinzufügen(
        bekannter_abschnitt.clone(),
        status,
        Some(unbekannte_geschwindigkeit.clone()),
    );
    let _ = anlage
        .hinzufügen(
            AnyDefinitionIdSteuerung::Gerade(definition, None),
            Position { punkt: Vektor::null_vektor(), winkel: Winkel(0.) },
            Some(unbekannter_abschnitt.clone()),
            false,
        )
        .expect("Gleis hinzufügen");

    let _ = anlage
        .anwenden(Änderung::GeschwindigkeitEntfernt { name: unbekannte_geschwindigkeit.clone() })
        .expect_err("Geschwindigkeit fehlt");
    assert_eq!(
        anlage.streckenabschnitt_status_map()[&bekannter_abschnitt].1,
        Some(unbekannte_geschwindigkeit)
    );
    let _ = anlage
        .anwenden(Änderung::StreckenabschnittEntfernt { name: unbekannter_abschnitt.clone() })
        .expect_err("Streckenabschnitt fehlt");
    assert!(
        anlage
            .gleise()
            .geraden
            .values()
            .any(|(gleis, _)| gleis.streckenabschnitt.as_ref() == Some(&unbekannter_abschnitt))
    );
}

#[test]
fn unbekannte_entfernung_wird_von_anlage_gemeldet() {
    let mut anlage = Anlage::neu(Zugtyp::lego().clone());
    let geschwindigkeit = GeschwindigkeitsName("Unbekannt".to_owned());
    let fehler = anlage
        .anwenden(Änderung::GeschwindigkeitEntfernt { name: geschwindigkeit.clone() })
        .expect_err("Unbekannte Geschwindigkeit darf nicht entfernt werden");
    assert_eq!(
        fehler,
        ÄnderungFehler::Geschwindigkeit(GeschwindigkeitEntferntFehler(geschwindigkeit))
    );

    let streckenabschnitt = streckenabschnitt::Name("Unbekannt".to_owned());
    let strecken_fehler = anlage
        .anwenden(Änderung::StreckenabschnittEntfernt { name: streckenabschnitt.clone() })
        .expect_err("Unbekannter Streckenabschnitt darf nicht entfernt werden");
    assert_eq!(
        strecken_fehler,
        ÄnderungFehler::Streckenabschnitt(StreckenabschnittEntferntFehler(streckenabschnitt))
    );
}

#[test]
fn einrasten_ohne_nachbarn_ändert_position_nicht() {
    let zugtyp = Zugtyp::lego();
    let definition = zugtyp.geraden.values().next().expect("Lego-Gerade");
    let position =
        Position { punkt: Vektor { x: Skalar(10.), y: Skalar(20.) }, winkel: Winkel(0.) };
    let ergebnis =
        einraste_position(&RStern::new(), zugtyp, definition, None, &(), position.clone());
    assert_eq!(ergebnis, position);
}
