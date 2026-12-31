//! Serialisierbare Darstellung einer [`Kreuzung`] in Version 2.

use serde::Deserialize;
use zugkontrolle_modell::zustand::{v2::kreuzung::Variante, v3};
use zugkontrolle_typen::skalar::Skalar;

use crate::daten::v2::weiche::steuerung::{
    WeicheAnschlüsseSerialisiert, WeicheSteuerungSerialisiert,
};

/// Serialisierbare Repräsentation einer [`Kreuzung`](kreuzung::Kreuzung).
#[derive(Deserialize)]
pub(in crate::daten::v2) struct KreuzungSerialisiert {
    /// Die Länge der Geraden der Kreuzung.
    länge: Skalar,
    /// Der Radius der Kurven der Kreuzung.
    radius: Skalar,
    /// Sind die Kurven Teil der Kreuzung.
    variante: Variante,
    /// Die Beschreibung der Kreuzung.
    beschreibung: Option<String>,
    /// Die Steuerung der Kreuzung.
    steuerung: Option<
        WeicheSteuerungSerialisiert<v3::weiche::gerade::Richtung, WeicheAnschlüsseSerialisiert>,
    >,
}

impl From<KreuzungSerialisiert> for v3::kreuzung::KreuzungSerialisiert {
    fn from(input: KreuzungSerialisiert) -> Self {
        let KreuzungSerialisiert { länge, radius, variante, beschreibung, steuerung } = input;
        v3::kreuzung::KreuzungSerialisiert {
            länge,
            radius,
            variante,
            beschreibung,
            steuerung: steuerung.map(WeicheSteuerungSerialisiert::konvertiere),
        }
    }
}
