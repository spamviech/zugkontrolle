//! Serialisierte Strukturen von Version 2.X, die mit Version 3.0.0 geändert wurden.

use std::collections::HashMap;

use crate::zustand::v2::{
    gerade::GeradeSerialisiert,
    geschwindigkeit::{BekannterZugtyp, GeschwindigkeitMapSerialisiert},
    kreuzung::KreuzungSerialisiert,
    kurve::KurveSerialisiert,
    streckenabschnitt::{self, StreckenabschnittMapSerialisiert},
    weiche::{
        dreiwege::DreiwegeWeicheSerialisiert, gerade::WeicheSerialisiert,
        kurve::KurvenWeicheSerialisiert, s_kurve::SKurvenWeicheSerialisiert,
    },
};
use crate::zustand::{de_serialisieren::V4DeserialisierenFehler, v3::konvertieren as v3};
use serde::Deserialize;
use zugkontrolle_gleis::steuerung::plan;
use zugkontrolle_typen::canvas::Position;
use zugkontrolle_util::void::Void;

/// Darstellung eines [`Gleises`](aktuell::Gleis) bei Version 2.
#[derive(Debug, Deserialize)]
struct Gleis<T> {
    /// Die Definition des Gleises.
    definition: T,
    /// Die Position des Gleises.
    position: Position,
    /// Der Name des assoziierten Streckenabschnittes.
    streckenabschnitt: Option<streckenabschnitt::Name>,
}

/// Der serialisierbare Zustand, wie er in Version 2 verwendet wurde.
#[derive(Debug, Deserialize)]
#[allow(clippy::allow_attributes, reason = "unfulfilled_lint_expectations")]
#[allow(unfulfilled_lint_expectations, reason = "clippy::missing_docs_in_private_items")]
#[expect(clippy::missing_docs_in_private_items, reason = "Namen sind aussagekräftig genug.")]
pub(crate) struct GleiseVecs<LeiterV2> {
    /// Der Name des gespeicherten Zugtyps.
    name: String,
    geraden: Vec<Gleis<GeradeSerialisiert>>,
    kurven: Vec<Gleis<KurveSerialisiert>>,
    weichen: Vec<Gleis<WeicheSerialisiert>>,
    dreiwege_weichen: Vec<Gleis<DreiwegeWeicheSerialisiert>>,
    kurven_weichen: Vec<Gleis<KurvenWeicheSerialisiert>>,
    s_kurven_weichen: Vec<Gleis<SKurvenWeicheSerialisiert>>,
    kreuzungen: Vec<Gleis<KreuzungSerialisiert>>,
    streckenabschnitte: StreckenabschnittMapSerialisiert,
    geschwindigkeiten: GeschwindigkeitMapSerialisiert<LeiterV2>,
    /// Die Pläne. In Version 2 wurden keine Pläne unterstützt.
    #[expect(
        clippy::zero_sized_map_values,
        reason = "In Version 2 wurden keine Pläne unterstützt."
    )]
    pläne: HashMap<plan::Name, Void>,
}

impl<L: 'static + BekannterZugtyp, S: From<<L as BekannterZugtyp>::V2>>
    TryFrom<GleiseVecs<<L as BekannterZugtyp>::V2>> for v3::ZustandSerialisiert<L, S>
{
    type Error = V4DeserialisierenFehler;

    fn try_from(v2: GleiseVecs<<L as BekannterZugtyp>::V2>) -> Result<Self, Self::Error> {
        let Some(zugtyp) = L::bekannter_zugtyp(&v2.name) else {
            return Err(V4DeserialisierenFehler::UnbekannterZugtyp {
                zugtyp: v2.name,
                leiter: L::NAME,
            });
        };

        let mut ohne_streckenabschnitt = v3::GleiseDatenSerialisiert::neu();
        let mut streckenabschnitte: HashMap<_, _> = v2
            .streckenabschnitte
            .into_iter()
            .map(|(name, streckenabschnitt)| {
                (name.into(), (streckenabschnitt.into(), v3::GleiseDatenSerialisiert::neu()))
            })
            .collect();
        /// Verteile die Gleise in den `GleiseDaten` passend zum assoziiertem Streckenabschnitt.
        macro_rules! verteile_gleise {
            ($($gleis: ident),*) => {
                $(for Gleis { definition, position, streckenabschnitt } in v2.$gleis.into_iter() {
                    let daten = if let Some((_streckenabschnitt, daten)) =
                        streckenabschnitt.and_then(|name| streckenabschnitte.get_mut(&name.into()))
                    {
                        daten
                    } else {
                        &mut ohne_streckenabschnitt
                    };
                    daten.$gleis.push(v3::Gleis {definition: definition.into(), position})
                })*
            };
        }
        verteile_gleise! {
            geraden,
            kurven,
            weichen,
            dreiwege_weichen,
            kurven_weichen,
            s_kurven_weichen,
            kreuzungen
        }
        let geschwindigkeiten = v2
            .geschwindigkeiten
            .into_iter()
            .map(|(name, geschwindigkeit)| {
                (name.into(), (geschwindigkeit.into(), v3::StreckenabschnittMapSerialisiert::new()))
            })
            .collect();
        Ok(v3::ZustandSerialisiert {
            zugtyp,
            ohne_streckenabschnitt,
            ohne_geschwindigkeit: streckenabschnitte,
            geschwindigkeiten,
            pläne: v2.pläne.into_values().map(|void| void.unreachable()).collect(),
        })
    }
}

#[cfg(test)]
mod test {
    use std::collections::HashMap;

    use zugkontrolle_gleis::steuerung::geschwindigkeit::{
        Mittelleiter, MittelleiterSerialisiert as AktuellMittelleiter, Zweileiter,
        ZweileiterSerialisiert as AktuellZweileiter,
    };

    use crate::zustand::{
        de_serialisieren::V4DeserialisierenFehler,
        v2::{
            geschwindigkeit::{MittelleiterSerialisiert, ZweileiterSerialisiert},
            konvertieren::GleiseVecs,
        },
        v3::konvertieren::ZustandSerialisiert,
    };

    /// Erzeuge einen leeren v2-Zustand für den angegebenen Zugtyp.
    fn leer<T>(name: &str) -> GleiseVecs<T> {
        GleiseVecs {
            name: name.to_owned(),
            geraden: Vec::new(),
            kurven: Vec::new(),
            weichen: Vec::new(),
            dreiwege_weichen: Vec::new(),
            kurven_weichen: Vec::new(),
            s_kurven_weichen: Vec::new(),
            kreuzungen: Vec::new(),
            streckenabschnitte: HashMap::new(),
            geschwindigkeiten: HashMap::new(),
            pläne: [].into_iter().collect(),
        }
    }

    #[test]
    fn bekannte_zugtypen_werden_passend_zum_leiter_migriert() {
        let mitte: ZustandSerialisiert<Mittelleiter, AktuellMittelleiter> =
            leer::<MittelleiterSerialisiert>("Märklin").try_into().expect("Märklin bekannt");
        let zwei: ZustandSerialisiert<Zweileiter, AktuellZweileiter> =
            leer::<ZweileiterSerialisiert>("Lego").try_into().expect("Lego bekannt");
        assert_eq!(mitte.zugtyp.name, "Märklin");
        assert_eq!(zwei.zugtyp.name, "Lego");
        assert_eq!(mitte.ohne_streckenabschnitt.geraden.len(), 0);
        assert_eq!(zwei.ohne_streckenabschnitt.geraden.len(), 0);
    }

    #[test]
    fn unbekannter_zugtyp_wird_abgelehnt() {
        let ergebnis: Result<ZustandSerialisiert<Mittelleiter, AktuellMittelleiter>, _> =
            leer::<MittelleiterSerialisiert>("Lego").try_into();
        assert!(matches!(
            ergebnis,
            Err(V4DeserialisierenFehler::UnbekannterZugtyp { zugtyp, leiter: "Mittelleiter" })
                if zugtyp == "Lego"
        ));
    }
}
