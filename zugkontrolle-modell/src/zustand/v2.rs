//! Serialisierte Strukturen von Version 2.

pub mod anschluss;
pub mod gerade;
pub mod geschwindigkeit;
pub mod konvertieren;
pub mod kreuzung;
pub mod kurve;
pub mod streckenabschnitt;
pub mod weiche;

#[cfg(test)]
mod test {
    use bincode_next::{
        config::legacy,
        serde::{decode_from_slice, encode_to_vec},
    };
    use serde::Serialize;
    use zugkontrolle_anschluss::{OutputSerialisiert, polarität::Polarität};
    use zugkontrolle_gleis::steuerung::{streckenabschnitt, weiche};
    use zugkontrolle_typen::{farbe::Farbe, skalar::Skalar, winkel::Winkel};

    use crate::zustand::{
        v2::{
            streckenabschnitt::StreckenabschnittSerialisiert,
            weiche::dreiwege::DreiwegeWeicheSerialisiert,
        },
        v3::weiche::dreiwege::{self, DreiwegeWeicheSerialisiert as V3Dreiwege},
    };

    /// V2-Pin-Ausgang, erste Variante des gespeicherten Ausgangs-Enums.
    #[derive(Serialize)]
    enum BisherigerAusgang {
        /// Ein GPIO-Pin.
        Pin {
            /// GPIO-Nummer.
            pin: u8,
            /// Schaltpolarität.
            polarität: Polarität,
        },
    }

    /// V2-Ausgänge einer Dreiwegeweiche.
    #[derive(Serialize)]
    struct BisherigeAnschlüsse {
        /// Anschluss für die Gerade.
        gerade: BisherigerAusgang,
        /// Anschluss für links.
        links: BisherigerAusgang,
        /// Anschluss für rechts.
        rechts: BisherigerAusgang,
    }

    /// V2-Steuerung einer Dreiwegeweiche.
    #[derive(Serialize)]
    struct BisherigeSteuerung {
        /// Name der Weiche.
        name: weiche::Name,
        /// Aktuell geschaltete Richtung.
        aktuelle_richtung: dreiwege::Richtung,
        /// Vorher geschaltete Richtung.
        letzte_richtung: dreiwege::Richtung,
        /// Schaltanschlüsse.
        anschlüsse: BisherigeAnschlüsse,
    }

    /// V2-Darstellung einer Dreiwegeweiche.
    #[derive(Serialize)]
    struct BisherigeDreiwege {
        /// Länge der Geraden.
        länge: Skalar,
        /// Radius der Kurven.
        radius: Skalar,
        /// Winkel der Kurven.
        winkel: Winkel,
        /// Beschreibung der Weiche.
        beschreibung: Option<String>,
        /// Optionale Steuerung.
        steuerung: Option<BisherigeSteuerung>,
    }

    /// V2-Darstellung eines Streckenabschnitts.
    #[derive(Serialize)]
    struct BisherigerStreckenabschnitt {
        /// Farbe des Abschnitts.
        farbe: Farbe,
        /// Anschluss des Abschnitts.
        anschluss: BisherigerAusgang,
    }

    /// Erzeuge einen gespeicherten Pin-Ausgang.
    fn pin(pin: u8) -> BisherigerAusgang {
        BisherigerAusgang::Pin { pin, polarität: Polarität::default() }
    }

    #[test]
    fn v2_dreiwege_lädt_und_übernimmt_beide_richtungen() {
        let optionen = legacy().with_fixed_int_encoding();
        for vorhanden in [false, true] {
            let bisher = BisherigeDreiwege {
                länge: Skalar(100.),
                radius: Skalar(200.),
                winkel: Winkel(0.5),
                beschreibung: Some("Dreiwege".to_owned()),
                steuerung: vorhanden.then_some(BisherigeSteuerung {
                    name: weiche::Name("Antrieb".to_owned()),
                    aktuelle_richtung: dreiwege::Richtung::Links,
                    letzte_richtung: dreiwege::Richtung::Rechts,
                    anschlüsse: BisherigeAnschlüsse {
                        gerade: pin(5),
                        links: pin(6),
                        rechts: pin(7),
                    },
                }),
            };
            let bytes = encode_to_vec(&bisher, optionen).expect("V2-Dreiwege speichern");
            let (gelesen, länge): (DreiwegeWeicheSerialisiert, usize) =
                decode_from_slice(&bytes, optionen).expect("V2-Dreiwege laden");
            assert_eq!(länge, bytes.len());
            let v3 = V3Dreiwege::from(gelesen);
            assert_eq!(v3.länge, bisher.länge);
            assert_eq!(v3.radius, bisher.radius);
            assert_eq!(v3.winkel, bisher.winkel);
            assert_eq!(v3.beschreibung, bisher.beschreibung);
            assert_eq!(v3.steuerung.is_some(), vorhanden);
            if let Some(steuerung) = v3.steuerung {
                assert_eq!(steuerung.name.0, "Antrieb");
                assert_eq!(steuerung.richtung.aktuelle_richtung, dreiwege::Richtung::Links);
                assert_eq!(steuerung.richtung.letzte_richtung, dreiwege::Richtung::Rechts);
                assert_eq!(
                    steuerung.anschlüsse.gerade,
                    OutputSerialisiert::Pin { pin: 5, polarität: Polarität::default() }
                );
                assert_eq!(
                    steuerung.anschlüsse.links,
                    OutputSerialisiert::Pin { pin: 6, polarität: Polarität::default() }
                );
                assert_eq!(
                    steuerung.anschlüsse.rechts,
                    OutputSerialisiert::Pin { pin: 7, polarität: Polarität::default() }
                );
            }
        }
    }

    #[test]
    fn v2_streckenabschnitt_lädt_farbe_und_anschluss() {
        let optionen = legacy().with_fixed_int_encoding();
        let farbe = Farbe { rot: 1., grün: 0., blau: 0. };
        let bisher = BisherigerStreckenabschnitt { farbe, anschluss: pin(8) };
        let bytes = encode_to_vec(&bisher, optionen).expect("V2-Streckenabschnitt speichern");
        let (gelesen, länge): (StreckenabschnittSerialisiert, usize) =
            decode_from_slice(&bytes, optionen).expect("V2-Streckenabschnitt laden");
        assert_eq!(länge, bytes.len());
        let aktuell = streckenabschnitt::StreckenabschnittSerialisiert::from(gelesen);
        assert_eq!(aktuell.farbe(), farbe);
        assert_eq!(
            aktuell.anschluss_ref(),
            &OutputSerialisiert::Pin { pin: 8, polarität: Polarität::default() }
        );
    }
}
