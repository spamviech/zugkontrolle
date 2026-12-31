//! Serialisierte Strukturen von Version 3.

pub mod gerade;
pub mod konvertieren;
pub mod kreuzung;
pub mod kurve;
pub mod weiche;
pub mod zugtyp;

#[cfg(test)]
mod test {
    use bincode_next::{
        config::legacy,
        serde::{decode_from_slice, encode_to_vec},
    };
    use serde::Serialize;
    use zugkontrolle_anschluss::{
        InputSerialisiert, OutputSerialisiert, polarität::Polarität, trigger::Trigger,
    };
    use zugkontrolle_gleis::{
        gerade::GeradeUnit as AktuelleGerade,
        kreuzung::{KreuzungUnit as AktuelleKreuzung, Variante as AktuelleVariante},
        kurve::KurveUnit as AktuelleKurve,
        steuerung::{
            kontakt::{KontaktSerialisiert, Name},
            weiche::WeicheSerialisiert as AktuelleSteuerung,
        },
        weiche::gerade as aktuelle_weiche,
    };
    use zugkontrolle_typen::{skalar::Skalar, winkel::Winkel};

    use crate::zustand::{
        v2::{kreuzung::Variante, weiche::orientierung::Orientierung},
        v3::{
            gerade::GeradeSerialisiert,
            kreuzung::KreuzungSerialisiert,
            kurve::KurveSerialisiert,
            weiche::gerade::{self, WeicheSerialisiert},
        },
    };

    /// Bisherige serialisierte Darstellung einer Geraden.
    #[derive(Serialize)]
    struct BisherigeGerade {
        /// Länge der Geraden.
        länge: Skalar,
        /// Beschreibung der Geraden.
        beschreibung: Option<String>,
        /// Zugeordneter Kontakt.
        kontakt: Option<KontaktSerialisiert>,
    }

    /// Bisherige serialisierte Darstellung einer Kurve.
    #[derive(Serialize)]
    struct BisherigeKurve {
        /// Radius der Kurve.
        radius: Skalar,
        /// Winkel der Kurve.
        winkel: Winkel,
        /// Beschreibung der Kurve.
        beschreibung: Option<String>,
        /// Zugeordneter Kontakt.
        kontakt: Option<KontaktSerialisiert>,
    }

    /// Bisherige serialisierte Weichensteuerung.
    #[derive(Serialize)]
    struct BisherigeWeichensteuerung {
        /// Name der Weiche.
        name: String,
        /// Geschaltete Richtung.
        richtung: gerade::Richtung,
        /// Anschlüsse der Weiche.
        anschlüsse: gerade::RichtungAnschlüsseSerialisiert,
    }

    /// Bisherige serialisierte Darstellung einer geraden Weiche.
    #[derive(Serialize)]
    struct BisherigeWeiche {
        /// Länge der Geraden.
        länge: Skalar,
        /// Radius der Kurve.
        radius: Skalar,
        /// Winkel der Kurve.
        winkel: Winkel,
        /// Orientierung der Kurve.
        orientierung: Orientierung,
        /// Beschreibung der Weiche.
        beschreibung: Option<String>,
        /// Optionale Weichensteuerung.
        steuerung: Option<BisherigeWeichensteuerung>,
    }

    /// Bisherige serialisierte Darstellung einer Kreuzung.
    #[derive(Serialize)]
    struct BisherigeKreuzung {
        /// Länge der Geraden.
        länge: Skalar,
        /// Radius der Kurven.
        radius: Skalar,
        /// Variante der Kreuzung.
        variante: Variante,
        /// Beschreibung der Kreuzung.
        beschreibung: Option<String>,
        /// Optionale Steuerung der Kreuzung.
        steuerung: Option<BisherigeWeichensteuerung>,
    }

    #[test]
    fn v3_kreuzung_lädt_varianten_und_steuerung() {
        let optionen = legacy().with_fixed_int_encoding();
        for (variante, aktuell) in [
            (Variante::MitKurve, AktuelleVariante::MitKurve),
            (Variante::OhneKurve, AktuelleVariante::OhneKurve),
        ] {
            for vorhanden in [false, true] {
                let bisher = BisherigeKreuzung {
                    länge: Skalar(100.),
                    radius: Skalar(200.),
                    variante,
                    beschreibung: Some("Kreuzung".to_owned()),
                    steuerung: vorhanden.then_some(BisherigeWeichensteuerung {
                        name: "Antrieb".to_owned(),
                        richtung: gerade::Richtung::Kurve,
                        anschlüsse: gerade::RichtungAnschlüsseSerialisiert {
                            gerade: OutputSerialisiert::Pin {
                                pin: 5,
                                polarität: Polarität::default(),
                            },
                            kurve: OutputSerialisiert::Pin {
                                pin: 6,
                                polarität: Polarität::default(),
                            },
                        },
                    }),
                };
                let bytes = encode_to_vec(&bisher, optionen).expect("Kreuzung speichern");
                let (gelesen, länge): (KreuzungSerialisiert, usize) =
                    decode_from_slice(&bytes, optionen).expect("Kreuzung laden");
                assert_eq!(länge, bytes.len());
                assert_eq!(gelesen.variante, variante);
                assert_eq!(gelesen.steuerung.is_some(), vorhanden);
                let definition: AktuelleKreuzung = gelesen.into();
                assert_eq!(definition.variante, aktuell);
                assert_eq!(definition.länge, bisher.länge);
                assert_eq!(definition.radius, bisher.radius);
                assert_eq!(definition.beschreibung, bisher.beschreibung);
            }
        }
    }

    #[test]
    fn v3_weiche_lädt_mit_und_ohne_steuerung() {
        let optionen = legacy().with_fixed_int_encoding();
        for vorhanden in [false, true] {
            let anschlüsse = gerade::RichtungAnschlüsseSerialisiert {
                gerade: OutputSerialisiert::Pin { pin: 5, polarität: Polarität::default() },
                kurve: OutputSerialisiert::Pin { pin: 6, polarität: Polarität::default() },
            };
            let bisher = BisherigeWeiche {
                länge: Skalar(100.),
                radius: Skalar(200.),
                winkel: Winkel(0.5),
                orientierung: Orientierung::Links,
                beschreibung: Some("Weiche".to_owned()),
                steuerung: vorhanden.then_some(BisherigeWeichensteuerung {
                    name: "Antrieb".to_owned(),
                    richtung: gerade::Richtung::Kurve,
                    anschlüsse,
                }),
            };
            let bytes = encode_to_vec(&bisher, optionen).expect("Weiche speichern");
            let (gelesen, länge): (WeicheSerialisiert, usize) =
                decode_from_slice(&bytes, optionen).expect("Weiche laden");
            assert_eq!(länge, bytes.len());
            assert_eq!(gelesen.orientierung, bisher.orientierung);
            assert_eq!(gelesen.beschreibung, bisher.beschreibung);
            assert_eq!(gelesen.steuerung.is_some(), vorhanden);
            if let Some(steuerung) = gelesen.steuerung {
                let aktuell: AktuelleSteuerung<
                    aktuelle_weiche::Richtung,
                    aktuelle_weiche::RichtungAnschlüsseSerialisiert,
                > = steuerung.into();
                assert_eq!(aktuell.name.0, "Antrieb");
                assert_eq!(aktuell.richtung, aktuelle_weiche::Richtung::Kurve);
                assert_eq!(
                    aktuell.anschlüsse.gerade,
                    OutputSerialisiert::Pin { pin: 5, polarität: Polarität::default() }
                );
                assert_eq!(
                    aktuell.anschlüsse.kurve,
                    OutputSerialisiert::Pin { pin: 6, polarität: Polarität::default() }
                );
            }
        }
    }

    #[test]
    fn v3_gleise_behalten_format_und_definition() {
        let optionen = legacy().with_fixed_int_encoding();
        let beispiel_kontakt = KontaktSerialisiert::neu(
            Name("Kontakt".to_owned()),
            InputSerialisiert::Pin { pin: 7 },
            Trigger::RisingEdge,
        );
        for kontakt in [None, Some(beispiel_kontakt)] {
            let bisher_gerade = BisherigeGerade {
                länge: Skalar(100.),
                beschreibung: Some("Gerade".to_owned()),
                kontakt: kontakt.clone(),
            };
            let gerade = GeradeSerialisiert {
                länge: bisher_gerade.länge,
                beschreibung: bisher_gerade.beschreibung.clone(),
                kontakt: kontakt.clone(),
            };
            let bisher_kurve = BisherigeKurve {
                radius: Skalar(200.),
                winkel: Winkel(0.5),
                beschreibung: Some("Kurve".to_owned()),
                kontakt: kontakt.clone(),
            };
            let kurve = KurveSerialisiert {
                radius: bisher_kurve.radius,
                winkel: bisher_kurve.winkel,
                beschreibung: bisher_kurve.beschreibung.clone(),
                kontakt,
            };
            let bytes_gerade = encode_to_vec(&bisher_gerade, optionen).expect("Gerade speichern");
            let bytes_kurve = encode_to_vec(&bisher_kurve, optionen).expect("Kurve speichern");
            assert_eq!(encode_to_vec(&gerade, optionen).expect("Gerade speichern"), bytes_gerade);
            assert_eq!(encode_to_vec(&kurve, optionen).expect("Kurve speichern"), bytes_kurve);
            let (gelesene_gerade, länge_gerade): (GeradeSerialisiert, usize) =
                decode_from_slice(&bytes_gerade, optionen).expect("Gerade laden");
            let (gelesene_kurve, länge_kurve): (KurveSerialisiert, usize) =
                decode_from_slice(&bytes_kurve, optionen).expect("Kurve laden");
            assert_eq!(länge_gerade, bytes_gerade.len());
            assert_eq!(länge_kurve, bytes_kurve.len());
            assert_eq!(gelesene_gerade, gerade);
            assert_eq!(gelesene_kurve, kurve);
            let neue_gerade: AktuelleGerade = gelesene_gerade.into();
            let neue_kurve: AktuelleKurve = gelesene_kurve.into();
            assert_eq!(neue_gerade.länge, bisher_gerade.länge);
            assert_eq!(neue_gerade.beschreibung, bisher_gerade.beschreibung);
            assert_eq!(neue_kurve.radius, bisher_kurve.radius);
            assert_eq!(neue_kurve.winkel, bisher_kurve.winkel);
            assert_eq!(neue_kurve.beschreibung, bisher_kurve.beschreibung);
        }
    }
}
