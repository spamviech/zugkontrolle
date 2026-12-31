//! Serialisierte Strukturen von Version 4.

use std::{collections::HashMap, fmt::Debug, time::Duration};

use serde::{Deserialize, Serialize};
use zugkontrolle_gleis::{
    gerade::{Gerade, GeradeUnit},
    kreuzung::{Kreuzung, KreuzungUnit},
    kurve::{Kurve, KurveUnit},
    steuerung::{
        geschwindigkeit::Name as GeschwindigkeitName,
        plan::Name as PlanName,
        streckenabschnitt::{self, StreckenabschnittSerialisiert},
    },
    weiche::{
        dreiwege::{DreiwegeWeiche, DreiwegeWeicheUnit},
        gerade::{Weiche, WeicheUnit},
        kurve::{KurvenWeiche, KurvenWeicheUnit},
        s_kurve::{SKurvenWeiche, SKurvenWeicheUnit},
    },
};
use zugkontrolle_typen::mm::Spurweite;
use zugkontrolle_util::eingeschränkt::NichtNegativ;

use crate::zustand::{
    GleisSerialisiert,
    v4::{
        geschwindigkeit::{GeschwindigkeitSerialisiert, Leiter},
        plan::PlanSerialisiert,
    },
};

pub mod geschwindigkeit;
pub mod plan;

/// Gespeicherte Streckenabschnitte mit optional zugeordneten Geschwindigkeiten.
type StreckenabschnittMapSerialisiert =
    HashMap<streckenabschnitt::Name, (StreckenabschnittSerialisiert, Option<GeschwindigkeitName>)>;

/// Gespeicherte Geschwindigkeiten mit ihren Namen.
type GeschwindigkeitMapSerialisiert<LeiterSerialisiert> =
    HashMap<GeschwindigkeitName, GeschwindigkeitSerialisiert<LeiterSerialisiert>>;

/// Die serialisierbare Darstellung des Zustands in Version 4.
#[derive(zugkontrolle_macros::Debug, Serialize, Deserialize)]
#[zugkontrolle_debug(L: Debug)]
#[zugkontrolle_debug(S: Debug)]
#[zugkontrolle_debug(<L as Leiter>::VerhältnisFahrspannungÜberspannung: Debug)]
#[zugkontrolle_debug(<L as Leiter>::UmdrehenZeit: Debug)]
#[zugkontrolle_debug(<L as Leiter>::Fahrtrichtung: Debug)]
#[serde(bound(
    serialize = "L: Leiter, <L as Leiter>::VerhältnisFahrspannungÜberspannung: Serialize, <L as \
                 Leiter>::UmdrehenZeit: Serialize, <L as Leiter>::Fahrtrichtung: Serialize, S: \
                 Serialize",
    deserialize = "L: Leiter, <L as Leiter>::VerhältnisFahrspannungÜberspannung: \
                   Deserialize<'de>, <L as Leiter>::UmdrehenZeit: Deserialize<'de>, <L as \
                   Leiter>::Fahrtrichtung: Deserialize<'de>, S: Deserialize<'de>",
))]
pub(crate) struct ZustandSerialisiert<L: Leiter, S> {
    /// Der serialisierbare Zugtyp.
    pub zugtyp: ZugtypSerialisiert<L>,
    /// Die serialisierbaren Geschwindigkeiten.
    pub geschwindigkeiten: GeschwindigkeitMapSerialisiert<S>,
    /// Die serialisierbaren Streckenabschnitte.
    pub streckenabschnitte: StreckenabschnittMapSerialisiert,
    /// Die serialisierbaren Gleise.
    pub gleise: GleiseDatenSerialisiert,
    /// Die serialisierbaren Pläne.
    pub pläne: HashMap<PlanName, PlanSerialisiert<L, S>>,
}

/// Spurweite, Leitervariante und alle bekannten Gleisdefinitionen in Version 4.
#[derive(zugkontrolle_macros::Debug, zugkontrolle_macros::Clone, Serialize, Deserialize)]
#[zugkontrolle_debug(<L as Leiter>::VerhältnisFahrspannungÜberspannung: Debug)]
#[zugkontrolle_debug(<L as Leiter>::UmdrehenZeit: Debug)]
#[serde(bound(
    serialize = "<L as Leiter>::VerhältnisFahrspannungÜberspannung: Serialize, <L as \
                 Leiter>::UmdrehenZeit: Serialize",
    deserialize = "<L as Leiter>::VerhältnisFahrspannungÜberspannung: Deserialize<'de>, <L as \
                   Leiter>::UmdrehenZeit: Deserialize<'de>",
))]
pub(crate) struct ZugtypSerialisiert<L: Leiter> {
    /// Name des Zugtyps.
    pub name: String,
    /// Name der Leiter-Art.
    pub leiter: String,
    /// Spurweite.
    pub spurweite: Spurweite,
    /// Unterstützte Geraden.
    pub geraden: HashMap<u32, GeradeUnit>,
    /// Unterstützte Kurven.
    pub kurven: HashMap<u32, KurveUnit>,
    /// Unterstützte Weichen.
    pub weichen: HashMap<u32, WeicheUnit>,
    /// Unterstützte Dreiwegeweichen.
    pub dreiwege_weichen: HashMap<u32, DreiwegeWeicheUnit>,
    /// Unterstützte Kurvenweichen.
    pub kurven_weichen: HashMap<u32, KurvenWeicheUnit>,
    /// Unterstützte S-Kurvenweichen.
    pub s_kurven_weichen: HashMap<u32, SKurvenWeicheUnit>,
    /// Unterstützte Kreuzungen.
    pub kreuzungen: HashMap<u32, KreuzungUnit>,
    /// PWM-Frequenz in Hertz.
    pub pwm_frequenz: NichtNegativ,
    /// Verhältnis von maximaler Fahrspannung zu Überspannung.
    pub verhältnis_fahrspannung_überspannung: <L as Leiter>::VerhältnisFahrspannungÜberspannung,
    /// Zeit zum Anhalten vor dem Umdrehen.
    pub stopp_zeit: Duration,
    /// Dauer der Überspannung beim Umdrehen.
    pub umdrehen_zeit: <L as Leiter>::UmdrehenZeit,
    /// Dauer der Spannung an Weichen.
    pub schalten_zeit: Duration,
}

/// Eine Map aller Gleise eines Typs, ansprechbar über ihrer gespeicherten Id.
type GleisMapSerialisiert<T> = HashMap<zugkontrolle_id::Repräsentation, GleisSerialisiert<T>>;

/// Serialisierbare Darstellung aller Gleise, wie sie in Version 4 verwendet wird.
#[derive(Debug, Serialize, Deserialize)]
pub struct GleiseDatenSerialisiert {
    /// Gespeicherte Geraden.
    pub geraden: GleisMapSerialisiert<Gerade>,
    /// Gespeicherte Kurven.
    pub kurven: GleisMapSerialisiert<Kurve>,
    /// Gespeicherte gerade Weichen.
    pub weichen: GleisMapSerialisiert<Weiche>,
    /// Gespeicherte Dreiwegeweichen.
    pub dreiwege_weichen: GleisMapSerialisiert<DreiwegeWeiche>,
    /// Gespeicherte Kurvenweichen.
    pub kurven_weichen: GleisMapSerialisiert<KurvenWeiche>,
    /// Gespeicherte S-Kurvenweichen.
    pub s_kurven_weichen: GleisMapSerialisiert<SKurvenWeiche>,
    /// Gespeicherte Kreuzungen.
    pub kreuzungen: GleisMapSerialisiert<Kreuzung>,
}

impl GleiseDatenSerialisiert {
    /// Verschmelze zwei [`GleiseDatenSerialisiert`], so dass `self` alle Gleise enthält.
    pub(crate) fn verschmelze(&mut self, andere: GleiseDatenSerialisiert) {
        /// Rufe [`Extend::extend`] auf den [`GleisMapSerialisiert`] auf.
        macro_rules! extend {
            ($($gleis_art: ident),*) => {$(
                self.$gleis_art.extend(andere.$gleis_art);
            )*};
        }
        extend!(
            geraden,
            kurven,
            weichen,
            dreiwege_weichen,
            kurven_weichen,
            s_kurven_weichen,
            kreuzungen
        );
    }
}

#[cfg(test)]
mod test {
    use std::collections::HashMap;

    use bincode_next::{
        config::legacy,
        serde::{decode_from_slice, encode_to_vec},
    };
    use serde::Serialize;
    use zugkontrolle_gleis::{
        gerade::Gerade,
        kreuzung::Kreuzung,
        kurve::Kurve,
        weiche::{
            dreiwege::DreiwegeWeiche, gerade::Weiche, kurve::KurvenWeiche, s_kurve::SKurvenWeiche,
        },
    };
    use zugkontrolle_typen::{canvas::Position, skalar::Skalar, vektor::Vektor, winkel::Winkel};

    use crate::zustand::{GleisSerialisiert, v4::GleiseDatenSerialisiert};

    /// V4-Gleissammlung in der bisherigen Feldreihenfolge.
    #[derive(Serialize)]
    struct BisherigeGleise {
        /// Gespeicherte Geraden.
        geraden: HashMap<u32, GleisSerialisiert<Gerade>>,
        /// Gespeicherte Kurven.
        kurven: HashMap<u32, GleisSerialisiert<Kurve>>,
        /// Gespeicherte gerade Weichen.
        weichen: HashMap<u32, GleisSerialisiert<Weiche>>,
        /// Gespeicherte Dreiwegeweichen.
        dreiwege_weichen: HashMap<u32, GleisSerialisiert<DreiwegeWeiche>>,
        /// Gespeicherte Kurvenweichen.
        kurven_weichen: HashMap<u32, GleisSerialisiert<KurvenWeiche>>,
        /// Gespeicherte S-Kurvenweichen.
        s_kurven_weichen: HashMap<u32, GleisSerialisiert<SKurvenWeiche>>,
        /// Gespeicherte Kreuzungen.
        kreuzungen: HashMap<u32, GleisSerialisiert<Kreuzung>>,
    }

    #[test]
    fn gleissammlung_behält_v4_format_und_verschmilzt() {
        let position =
            Position { punkt: Vektor { x: Skalar(10.), y: Skalar(20.) }, winkel: Winkel(0.) };
        /// Erzeuge ein gespeichertes Gleis ohne Steuerung.
        macro_rules! gleis {
            ($typ:ty, $id:expr) => {
                (
                    $id,
                    GleisSerialisiert::<$typ> {
                        definition: $id,
                        steuerung: None,
                        position: position.clone(),
                        streckenabschnitt: None,
                    },
                )
            };
        }
        let bisher = BisherigeGleise {
            geraden: [gleis!(Gerade, 1)].into_iter().collect(),
            kurven: [gleis!(Kurve, 2)].into_iter().collect(),
            weichen: [gleis!(Weiche, 3)].into_iter().collect(),
            dreiwege_weichen: [gleis!(DreiwegeWeiche, 4)].into_iter().collect(),
            kurven_weichen: [gleis!(KurvenWeiche, 5)].into_iter().collect(),
            s_kurven_weichen: [gleis!(SKurvenWeiche, 6)].into_iter().collect(),
            kreuzungen: [gleis!(Kreuzung, 7)].into_iter().collect(),
        };
        let neu = GleiseDatenSerialisiert {
            geraden: bisher.geraden.clone(),
            kurven: bisher.kurven.clone(),
            weichen: bisher.weichen.clone(),
            dreiwege_weichen: bisher.dreiwege_weichen.clone(),
            kurven_weichen: bisher.kurven_weichen.clone(),
            s_kurven_weichen: bisher.s_kurven_weichen.clone(),
            kreuzungen: bisher.kreuzungen.clone(),
        };
        let optionen = legacy().with_fixed_int_encoding();
        let bisher_bytes = encode_to_vec(&bisher, optionen).expect("V4-Gleise speichern");
        assert_eq!(encode_to_vec(&neu, optionen).expect("Gleise speichern"), bisher_bytes);
        let (gelesen, länge): (GleiseDatenSerialisiert, usize) =
            decode_from_slice(&bisher_bytes, optionen).expect("V4-Gleise laden");
        assert_eq!(länge, bisher_bytes.len());
        assert_eq!(gelesen.geraden.len(), 1);
        assert_eq!(gelesen.kurven.len(), 1);
        assert_eq!(gelesen.weichen.len(), 1);
        assert_eq!(gelesen.dreiwege_weichen.len(), 1);
        assert_eq!(gelesen.kurven_weichen.len(), 1);
        assert_eq!(gelesen.s_kurven_weichen.len(), 1);
        assert_eq!(gelesen.kreuzungen.len(), 1);
        let mut zusammen = gelesen;
        let mut zusätzliche = neu;
        let (id, zusätzliches_gleis) = gleis!(Gerade, 8);
        let _ = zusätzliche.geraden.insert(id, zusätzliches_gleis);
        zusammen.verschmelze(zusätzliche);
        assert_eq!(zusammen.geraden.len(), 2);
        assert!(zusammen.geraden.contains_key(&8));
        assert_eq!(zusammen.kreuzungen.len(), 1);
    }
}
