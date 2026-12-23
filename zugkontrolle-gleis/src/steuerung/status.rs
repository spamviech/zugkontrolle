//! Kopierte Anzeigestände für Steuerungen im GUI.

use zugkontrolle_anschluss::polarität::Fließend;

use super::{
    geschwindigkeit::{Fahrtrichtung, GeschwindigkeitSerialisiert},
    streckenabschnitt::StreckenabschnittSerialisiert,
};

/// GUI-Kopie einer Geschwindigkeit samt Laufzeitstatus.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct GeschwindigkeitStatus {
    /// Anschlusskonfiguration zum Anzeigen und Bearbeiten.
    pub serialisiert: GeschwindigkeitSerialisiert,
    /// Zuletzt vom Modell gemeldete Geschwindigkeit.
    pub wert: u8,
    /// Zuletzt vom Modell gemeldete Fahrtrichtung, sofern bekannt.
    pub fahrtrichtung: Option<Fahrtrichtung>,
}

impl GeschwindigkeitStatus {
    /// Erzeuge eine Anzeige-Kopie.
    #[must_use]
    pub fn neu(
        serialisiert: GeschwindigkeitSerialisiert,
        wert: u8,
        fahrtrichtung: Option<Fahrtrichtung>,
    ) -> Self {
        Self { serialisiert, wert, fahrtrichtung }
    }
}

/// GUI-Kopie eines Streckenabschnitts samt Laufzeitstatus.
#[derive(Debug, Clone, PartialEq)]
pub struct StreckenabschnittStatus {
    /// Anschlusskonfiguration und Farbe zum Anzeigen, Speichern und Bearbeiten.
    pub serialisiert: StreckenabschnittSerialisiert,
    /// Zuletzt vom Modell gemeldeter Stromzustand.
    pub fließend: Fließend,
}

impl StreckenabschnittStatus {
    /// Erzeuge eine Anzeige-Kopie.
    #[must_use]
    pub fn neu(serialisiert: StreckenabschnittSerialisiert, fließend: Fließend) -> Self {
        Self { serialisiert, fließend }
    }
}
