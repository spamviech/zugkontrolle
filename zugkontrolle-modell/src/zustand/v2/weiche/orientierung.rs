//! Serialisierbare Darstellung der Orientierung einer [`Weiche`], in welche Richtung geht die
//! Kurve. in Version 3.

use serde::{Deserialize, Serialize};
use zugkontrolle_gleis::weiche::orientierung as v4;

/// Die Orientierung einer [`Weiche`], in welche Richtung geht die Kurve.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Serialize, Deserialize)]
pub enum Orientierung {
    /// Die Kurve geht nach links.
    Links,
    /// Die Kurve geht nach rechts.
    Rechts,
}

impl From<Orientierung> for v4::Orientierung {
    fn from(wert: Orientierung) -> Self {
        match wert {
            Orientierung::Links => v4::Orientierung::Links,
            Orientierung::Rechts => v4::Orientierung::Rechts,
        }
    }
}

impl From<v4::Orientierung> for Orientierung {
    fn from(wert: v4::Orientierung) -> Self {
        match wert {
            v4::Orientierung::Links => Orientierung::Links,
            v4::Orientierung::Rechts => Orientierung::Rechts,
        }
    }
}

#[cfg(test)]
mod test {
    use bincode_next::{
        config::legacy,
        serde::{decode_from_slice, encode_to_vec},
    };
    use zugkontrolle_gleis::weiche::orientierung::Orientierung as Aktuell;

    use crate::zustand::v2::weiche::orientierung::Orientierung;

    #[test]
    fn orientierung_behält_format_und_konvertierung() {
        let optionen = legacy().with_fixed_int_encoding();
        for (alt, aktuell, nummer) in [
            (Orientierung::Links, Aktuell::Links, 0u32),
            (Orientierung::Rechts, Aktuell::Rechts, 1u32),
        ] {
            let bytes = encode_to_vec(alt, optionen).expect("Orientierung speichern");
            assert_eq!(bytes, encode_to_vec(nummer, optionen).expect("Varianten-Nummer speichern"));
            let (gelesen, länge): (Orientierung, usize) =
                decode_from_slice(&bytes, optionen).expect("Orientierung laden");
            assert_eq!(länge, bytes.len());
            assert_eq!(gelesen, alt);
            assert_eq!(Aktuell::from(gelesen), aktuell);
            assert_eq!(Orientierung::from(aktuell), alt);
        }
    }
}
