//! Serialisierbare Darstellung einer [`Gerade`] in Version 2.

use serde::Deserialize;
use zugkontrolle_typen::skalar::Skalar;

use crate::zustand::{v2::anschluss::KontaktSerialisiert, v3::gerade as v3_gerade};

/// Serialisierbare Repräsentation einer [`Gerade`](gerade::Gerade).
#[derive(Debug, Deserialize)]
pub struct GeradeSerialisiert {
    /// Die Länge der Geraden.
    länge: Skalar,
    /// Die Beschreibung der Geraden.
    beschreibung: Option<String>,
    /// Der mit der Geraden assoziierte Kontakt.
    kontakt: Option<KontaktSerialisiert>,
}

impl From<GeradeSerialisiert> for v3_gerade::GeradeSerialisiert {
    fn from(input: GeradeSerialisiert) -> Self {
        let GeradeSerialisiert { länge, beschreibung, kontakt } = input;
        v3_gerade::GeradeSerialisiert { länge, beschreibung, kontakt: kontakt.map(Into::into) }
    }
}
