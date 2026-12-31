//! Serialisierte Kreuzungsvariante von Version 2.

use serde::{Deserialize, Serialize};
use zugkontrolle_gleis::kreuzung as v4;

/// Werden die Kurven gezeichnet, oder nur die Geraden.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Serialize, Deserialize)]
pub enum Variante {
    /// Zeichne die Kurven und die Geraden.
    MitKurve,
    /// Zeichne nur die Geraden.
    OhneKurve,
}

impl From<Variante> for v4::Variante {
    fn from(wert: Variante) -> Self {
        match wert {
            Variante::MitKurve => v4::Variante::MitKurve,
            Variante::OhneKurve => v4::Variante::OhneKurve,
        }
    }
}

impl From<v4::Variante> for Variante {
    fn from(wert: v4::Variante) -> Self {
        match wert {
            v4::Variante::MitKurve => Variante::MitKurve,
            v4::Variante::OhneKurve => Variante::OhneKurve,
        }
    }
}
