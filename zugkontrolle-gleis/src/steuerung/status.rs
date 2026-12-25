//! Kopierte Anzeigestände für Steuerungen im GUI.

use zugkontrolle_anschluss::polarität::Fließend;

use zugkontrolle_anschluss::level::Level;

use super::{
    geschwindigkeit::{
        Fahrtrichtung, GeschwindigkeitSerialisiert, LeiterSerialisiert, MittelleiterSerialisiert,
        ZweileiterSerialisiert,
    },
    kontakt::KontaktSerialisiert,
    streckenabschnitt::StreckenabschnittSerialisiert,
    weiche::Name as WeicheName,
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

    /// Wie viele Anschlüsse mit konstanter Spannung steuern diese Geschwindigkeit?
    #[must_use]
    pub fn ks_länge(&self) -> Option<usize> {
        match &self.serialisiert.leiter {
            LeiterSerialisiert::Mittelleiter(MittelleiterSerialisiert::KonstanteSpannung {
                geschwindigkeit,
                umdrehen: _,
            })
            | LeiterSerialisiert::Zweileiter(ZweileiterSerialisiert::KonstanteSpannung {
                geschwindigkeit,
                fahrtrichtung: _,
            }) => Some(geschwindigkeit.len()),
            LeiterSerialisiert::Mittelleiter(MittelleiterSerialisiert::Pwm { pin: _, polarität: _ })
            | LeiterSerialisiert::Zweileiter(ZweileiterSerialisiert::Pwm { geschwindigkeit: _, polarität: _, fahrtrichtung: _ }) => None,
        }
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

/// GUI-Kopie einer Weiche samt Laufzeitstatus.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct WeicheStatus {
    /// Name der Weiche.
    pub name: WeicheName,
    /// Aktuelle Richtung als Anzeigename.
    pub richtung: String, // TODO change this from a String to the correct enum
}

/// GUI-Kopie eines Kontakts samt Laufzeitstatus.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct KontaktStatus {
    /// Serialisierte Kontaktdaten.
    pub serialisiert: KontaktSerialisiert,
    /// Zuletzt gemeldeter Pegel.
    pub level: Option<Level>,
}

impl StreckenabschnittStatus {
    /// Erzeuge eine Anzeige-Kopie.
    #[must_use]
    pub fn neu(serialisiert: StreckenabschnittSerialisiert, fließend: Fließend) -> Self {
        Self { serialisiert, fließend }
    }
}
