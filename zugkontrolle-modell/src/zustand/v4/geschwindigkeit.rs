//! Serialisierbare Darstellung einer [`Geschwindigkeit`] in Version 4.X.

use std::{fmt::Debug, marker::PhantomData, time::Duration};

use serde::{Deserialize, Serialize};
use zugkontrolle_gleis::steuerung::geschwindigkeit::{
    self as v6, Fahrtrichtung, Mittelleiter, Zweileiter,
};
use zugkontrolle_util::{eingeschränkt::NullBisEins, void::Void};

/// Ein [`Leiter`] ermöglicht ein Einstellen der Geschwindigkeit und Umdrehen der Fahrtrichtung.
pub trait Leiter {
    /// Wie lange ist die Überspannung beim Umdrehen [`Fließend`](Fließend::Fließend).
    type UmdrehenZeit: Clone;

    /// Was ist das Verhältnis von Fahrspannung zur Überspannung zum Umdrehen.
    type VerhältnisFahrspannungÜberspannung: Clone;

    /// Einstellmöglichkeiten der aktuellen Fahrtrichtung.
    type Fahrtrichtung;
}

/// Ein unterstützter Leiter, mit bekannten Namen.
pub trait BekannterLeiter: Leiter + Sized {
    /// Der Name des Leiters.
    const NAME: &'static str;
}

impl Leiter for Mittelleiter {
    type Fahrtrichtung = Void;
    type UmdrehenZeit = Duration;
    type VerhältnisFahrspannungÜberspannung = NullBisEins;
}

impl BekannterLeiter for Mittelleiter {
    const NAME: &'static str = "Mittelleiter";
}

impl BekannterLeiter for Zweileiter {
    const NAME: &'static str = "Zweileiter";
}

impl Leiter for Zweileiter {
    type Fahrtrichtung = Fahrtrichtung;
    type UmdrehenZeit = PhantomData<Duration>;
    type VerhältnisFahrspannungÜberspannung = PhantomData<NullBisEins>;
}

/// Serialisierbare Repräsentation einer [`Geschwindigkeit`].
#[derive(Debug, Clone, PartialEq, Eq, Hash, Serialize, Deserialize)]
pub struct GeschwindigkeitSerialisiert<LeiterSerialisiert> {
    /// Der Leiter der Geschwindigkeit.
    pub leiter: LeiterSerialisiert,
}

impl<S: Into<v6::LeiterSerialisiert>> From<GeschwindigkeitSerialisiert<S>>
    for v6::GeschwindigkeitSerialisiert
{
    fn from(value: GeschwindigkeitSerialisiert<S>) -> Self {
        v6::GeschwindigkeitSerialisiert { leiter: value.leiter.into() }
    }
}

#[cfg(test)]
mod test {
    use bincode_next::{
        config::legacy,
        serde::{decode_from_slice, encode_to_vec},
    };
    use serde::Serialize;
    use zugkontrolle_gleis::steuerung::geschwindigkeit::{
        GeschwindigkeitSerialisiert as Aktuell, LeiterSerialisiert, MittelleiterSerialisiert,
        ZweileiterSerialisiert,
    };

    use crate::zustand::v4::geschwindigkeit::GeschwindigkeitSerialisiert;

    /// Vergleichsdarstellung des bisherigen v4-Formats.
    #[derive(Serialize)]
    struct BisherigeGeschwindigkeit<T> {
        /// Serialisierte Leitersteuerung.
        leiter: T,
    }

    #[test]
    fn v4_geschwindigkeiten_behielten_format_und_konvertierung() {
        let optionen = legacy().with_fixed_int_encoding();
        let mittelleiter = MittelleiterSerialisiert::default();
        let zweileiter = ZweileiterSerialisiert::default();
        let bisher_mitte = BisherigeGeschwindigkeit { leiter: mittelleiter.clone() };
        let bisher_zwei = BisherigeGeschwindigkeit { leiter: zweileiter.clone() };
        let mitte = GeschwindigkeitSerialisiert { leiter: mittelleiter.clone() };
        let zwei = GeschwindigkeitSerialisiert { leiter: zweileiter.clone() };

        let bytes_mitte = encode_to_vec(&bisher_mitte, optionen).expect("Mittelleiter speichern");
        let bytes_zwei = encode_to_vec(&bisher_zwei, optionen).expect("Zweileiter speichern");
        assert_eq!(encode_to_vec(&mitte, optionen).expect("Mittelleiter speichern"), bytes_mitte);
        assert_eq!(encode_to_vec(&zwei, optionen).expect("Zweileiter speichern"), bytes_zwei);
        let (gelesen_mitte, länge_mitte): (
            GeschwindigkeitSerialisiert<MittelleiterSerialisiert>,
            _,
        ) = decode_from_slice(&bytes_mitte, optionen).expect("Mittelleiter laden");
        let (gelesen_zwei, länge_zwei): (GeschwindigkeitSerialisiert<ZweileiterSerialisiert>, _) =
            decode_from_slice(&bytes_zwei, optionen).expect("Zweileiter laden");
        assert_eq!(länge_mitte, bytes_mitte.len());
        assert_eq!(länge_zwei, bytes_zwei.len());
        let aktuell_mitte: Aktuell = gelesen_mitte.into();
        let aktuell_zwei: Aktuell = gelesen_zwei.into();
        assert_eq!(aktuell_mitte.leiter, LeiterSerialisiert::Mittelleiter(mittelleiter));
        assert_eq!(aktuell_zwei.leiter, LeiterSerialisiert::Zweileiter(zweileiter));
    }
}
