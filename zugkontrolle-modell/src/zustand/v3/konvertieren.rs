//! Serialisierte Strukturen von Version 3.X, die mit Version 4.0.0 geändert wurden.

use std::{collections::HashMap, fmt::Debug};

use crate::zustand::{
    GleisSerialisiert,
    v3::{
        gerade::GeradeSerialisiert,
        kreuzung::KreuzungSerialisiert,
        kurve::KurveSerialisiert,
        weiche::{
            dreiwege::DreiwegeWeicheSerialisiert, gerade::WeicheSerialisiert,
            kurve::KurvenWeicheSerialisiert, s_kurve::SKurvenWeicheSerialisiert,
        },
        zugtyp::ZugtypSerialisiert,
    },
    v4::{
        self, GleiseDatenSerialisiert as V4GleiseDatenSerialisiert,
        ZugtypSerialisiert as V4ZugtypSerialisiert,
        geschwindigkeit::{GeschwindigkeitSerialisiert, Leiter},
        plan::PlanSerialisiert,
    },
};
use associated_list::{AssocList, entry::Entry};
use log::error;
use serde::Deserialize;
use zugkontrolle_gleis::{
    gerade::{Gerade, GeradeUnit},
    kreuzung::{Kreuzung, KreuzungUnit},
    kurve::{Kurve, KurveUnit},
    steuerung::{
        geschwindigkeit,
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
use zugkontrolle_id::eindeutig::KeineIdVerfügbar;
use zugkontrolle_typen::canvas::Position;

/// Definition und Position eines Gleises.
#[derive(Debug, Clone, Deserialize)]
pub(crate) struct Gleis<T> {
    /// Wie sieht da Gleis aus, welche [`Anschlüsse`](anschluss::Anschluss) hat es.
    pub definition: T,
    /// Wo auf dem [`Canvas`](iced::widget::canvas::Canvas) wird das Gleis gezeichnet.
    pub position: Position,
}

/// Die serialisierte Darstellung aller Gleise, wie sie in Version 3 verwendet wurde.
#[derive(Debug, Deserialize)]
pub(crate) struct GleiseDatenSerialisiert {
    /// Gespeicherte Geraden.
    pub geraden: Vec<Gleis<GeradeSerialisiert>>,
    /// Gespeicherte Kurven.
    pub kurven: Vec<Gleis<KurveSerialisiert>>,
    /// Gespeicherte Weichen.
    pub weichen: Vec<Gleis<WeicheSerialisiert>>,
    /// Gespeicherte Dreiwegeweichen.
    pub dreiwege_weichen: Vec<Gleis<DreiwegeWeicheSerialisiert>>,
    /// Gespeicherte Kurvenweichen.
    pub kurven_weichen: Vec<Gleis<KurvenWeicheSerialisiert>>,
    /// Gespeicherte S-Kurvenweichen.
    pub s_kurven_weichen: Vec<Gleis<SKurvenWeicheSerialisiert>>,
    /// Gespeicherte Kreuzungen.
    pub kreuzungen: Vec<Gleis<KreuzungSerialisiert>>,
}

impl GleiseDatenSerialisiert {
    /// Erzeuge ein neues, leeres [`GleiseDatenSerialisiert`].
    #[must_use]
    pub(crate) const fn neu() -> GleiseDatenSerialisiert {
        GleiseDatenSerialisiert {
            geraden: Vec::new(),
            kurven: Vec::new(),
            weichen: Vec::new(),
            dreiwege_weichen: Vec::new(),
            kurven_weichen: Vec::new(),
            s_kurven_weichen: Vec::new(),
            kreuzungen: Vec::new(),
        }
    }
}

/// Mapping von der serialisierten Darstellung zur assoziierten [`id::Repräsentation`]
/// für eine Definition. Verwendet in [`GleiseDatenSerialisiert::v4`].
#[derive(Debug)]
#[allow(clippy::allow_attributes, reason = "unfulfilled_lint_expectations")]
#[allow(unfulfilled_lint_expectations, reason = "clippy::missing_docs_in_private_items")]
#[expect(clippy::missing_docs_in_private_items, reason = "Namen sind aussagekräftig genug.")]
struct DefinitionMaps {
    geraden: AssocList<GeradeSerialisiert, (zugkontrolle_id::Repräsentation, GeradeUnit)>,
    kurven: AssocList<KurveSerialisiert, (zugkontrolle_id::Repräsentation, KurveUnit)>,
    weichen: AssocList<WeicheSerialisiert, (zugkontrolle_id::Repräsentation, WeicheUnit)>,
    dreiwege_weichen: AssocList<
        DreiwegeWeicheSerialisiert,
        (zugkontrolle_id::Repräsentation, DreiwegeWeicheUnit),
    >,
    kurven_weichen:
        AssocList<KurvenWeicheSerialisiert, (zugkontrolle_id::Repräsentation, KurvenWeicheUnit)>,
    s_kurven_weichen:
        AssocList<SKurvenWeicheSerialisiert, (zugkontrolle_id::Repräsentation, SKurvenWeicheUnit)>,
    kreuzungen: AssocList<KreuzungSerialisiert, (zugkontrolle_id::Repräsentation, KreuzungUnit)>,
}

impl DefinitionMaps {
    /// Erzeuge neue, leere [`DefinitionMaps`].
    fn neu() -> DefinitionMaps {
        DefinitionMaps {
            geraden: AssocList::new(),
            kurven: AssocList::new(),
            weichen: AssocList::new(),
            dreiwege_weichen: AssocList::new(),
            kurven_weichen: AssocList::new(),
            s_kurven_weichen: AssocList::new(),
            kreuzungen: AssocList::new(),
        }
    }
}

/// Die nächste freie [`zugkontrolle_id::Repräsentation`] für eine Definition.
#[derive(Debug)]
#[allow(clippy::allow_attributes, reason = "unfulfilled_lint_expectations")]
#[allow(unfulfilled_lint_expectations, reason = "clippy::missing_docs_in_private_items")]
#[expect(clippy::missing_docs_in_private_items, reason = "Namen sind aussagekräftig genug.")]
struct NächsteDefinitionIds {
    geraden: Option<zugkontrolle_id::Repräsentation>,
    kurven: Option<zugkontrolle_id::Repräsentation>,
    weichen: Option<zugkontrolle_id::Repräsentation>,
    dreiwege_weichen: Option<zugkontrolle_id::Repräsentation>,
    kurven_weichen: Option<zugkontrolle_id::Repräsentation>,
    s_kurven_weichen: Option<zugkontrolle_id::Repräsentation>,
    kreuzungen: Option<zugkontrolle_id::Repräsentation>,
}

impl NächsteDefinitionIds {
    /// Erzeuge eine neue [`NächsteDefinitionIds`], die alle mit [`Some(0)`](Some) initialisiert
    /// wurden.
    fn neu() -> NächsteDefinitionIds {
        NächsteDefinitionIds {
            geraden: Some(0),
            kurven: Some(0),
            weichen: Some(0),
            dreiwege_weichen: Some(0),
            kurven_weichen: Some(0),
            s_kurven_weichen: Some(0),
            kreuzungen: Some(0),
        }
    }
}

/// Die nächste freie [`zugkontrolle_id::Repräsentation`] für ein Gleis oder eine Definition.
#[derive(Debug)]
#[allow(clippy::allow_attributes, reason = "unfulfilled_lint_expectations")]
#[allow(unfulfilled_lint_expectations, reason = "clippy::missing_docs_in_private_items")]
#[expect(clippy::missing_docs_in_private_items, reason = "Namen sind aussagekräftig genug.")]
struct NächsteIds {
    geraden: Option<zugkontrolle_id::Repräsentation>,
    kurven: Option<zugkontrolle_id::Repräsentation>,
    weichen: Option<zugkontrolle_id::Repräsentation>,
    dreiwege_weichen: Option<zugkontrolle_id::Repräsentation>,
    kurven_weichen: Option<zugkontrolle_id::Repräsentation>,
    s_kurven_weichen: Option<zugkontrolle_id::Repräsentation>,
    kreuzungen: Option<zugkontrolle_id::Repräsentation>,
    definitionen: NächsteDefinitionIds,
}

impl NächsteIds {
    /// Erzeuge eine neue [`NächsteIds`], die alle mit [`Some(0)`](Some) initialisiert wurden.
    fn neu() -> NächsteIds {
        NächsteIds {
            geraden: Some(0),
            kurven: Some(0),
            weichen: Some(0),
            dreiwege_weichen: Some(0),
            kurven_weichen: Some(0),
            s_kurven_weichen: Some(0),
            kreuzungen: Some(0),
            definitionen: NächsteDefinitionIds::neu(),
        }
    }
}

impl GleiseDatenSerialisiert {
    /// Konvertiere in die serialisierbare Darstellung der Version 4.
    fn v4<L: Leiter>(
        self,
        zugtyp: &mut V4ZugtypSerialisiert<L>,
        definition_maps: &mut DefinitionMaps,
        nächste_ids: &mut NächsteIds,
        fehler: &mut Vec<KeineIdVerfügbar>,
        streckenabschnitt: Option<&streckenabschnitt::Name>,
    ) -> V4GleiseDatenSerialisiert {
        /// Erstelle die Maps für die übergebenen `(gleis_art, steuerung_ident, Typ)`-Tripel.
        macro_rules! erstelle_maps {
            ($($gleis_art: ident - $steuerung: ident : $typ: ident),* $(,)?) => {{
                let GleiseDatenSerialisiert { $($gleis_art),* } = self;
                $(
                    let definitionen = &mut zugtyp.$gleis_art;
                    let definitionen_invertiert = &mut definition_maps.$gleis_art;
                    let ($gleis_art, nächste_definition_id, nächste_gleis_id) = $gleis_art.into_iter().fold(
                        (HashMap::new(), nächste_ids.definitionen.$gleis_art, nächste_ids.$gleis_art),
                        |(mut elemente, mut nächste_definition_id, gleis_id), gleis| {
                            let Gleis { definition, position } = gleis;
                            let Some(gleis_id) = gleis_id else {
                                fehler.push(KeineIdVerfügbar::für_ref(&definition));
                                return (elemente, nächste_definition_id, gleis_id);
                            };
                            let steuerung = definition.$steuerung.clone().map(Into::into);
                            let (definition_id, definition)
                                = match definitionen_invertiert.entry(definition.clone()) {
                                    Entry::Occupied(occupied) => occupied.get().clone(),
                                    Entry::Vacant(vacant) => {
                                        let id = if let Some(id) = nächste_definition_id {
                                            nächste_definition_id = id.checked_add(1);
                                            id
                                        } else {
                                            fehler.push(KeineIdVerfügbar::für::<$typ<()>>());
                                            return (elemente, nächste_definition_id, Some(gleis_id));
                                        };
                                        let definition: $typ<()> = definition.into();
                                        let _ = vacant.insert((id, definition.clone()));
                                        (id, definition)
                                    },
                                };
                            let _ = definitionen.insert(definition_id, definition);
                            let v4_gleis: GleisSerialisiert<$typ> = GleisSerialisiert {
                                definition: definition_id,
                                steuerung,
                                position,
                                streckenabschnitt: streckenabschnitt.cloned(),
                            };
                            // gleis_id ist eindeutig, da es durch enumerate erzeugt wurde
                            let _ = elemente.insert(gleis_id, v4_gleis);
                            (elemente, nächste_definition_id, gleis_id.checked_add(1))
                        },
                    );
                    nächste_ids.$gleis_art = nächste_gleis_id;
                    nächste_ids.definitionen.$gleis_art = nächste_definition_id;
                )*
                V4GleiseDatenSerialisiert { $($gleis_art),* }
            }};
        }

        erstelle_maps!(
            geraden - kontakt : Gerade,
            kurven - kontakt : Kurve,
            weichen - steuerung : Weiche,
            dreiwege_weichen - steuerung : DreiwegeWeiche,
            kurven_weichen - steuerung : KurvenWeiche,
            s_kurven_weichen - steuerung : SKurvenWeiche,
            kreuzungen - steuerung : Kreuzung,
        )
    }
}

/// Serialisierbare Streckenabschnitte mit Name.
pub(crate) type StreckenabschnittMapSerialisiert =
    HashMap<streckenabschnitt::Name, (StreckenabschnittSerialisiert, GleiseDatenSerialisiert)>;
/// Serialisierbare Geschwindigkeiten mit Name.
type GeschwindigkeitMapSerialisiert<LeiterSerialisiert> = HashMap<
    geschwindigkeit::Name,
    (GeschwindigkeitSerialisiert<LeiterSerialisiert>, StreckenabschnittMapSerialisiert),
>;

/// Die serialisierbare Darstellung des aktuelle Zustands, wie sie in Version 3 verwendet wurde.
#[derive(zugkontrolle_macros::Debug, Deserialize)]
#[zugkontrolle_debug(L: Debug)]
#[zugkontrolle_debug(S: Debug)]
#[zugkontrolle_debug(<L as Leiter>::VerhältnisFahrspannungÜberspannung: Debug)]
#[zugkontrolle_debug(<L as Leiter>::UmdrehenZeit: Debug)]
#[zugkontrolle_debug(<L as Leiter>::Fahrtrichtung: Debug)]
#[serde(bound(deserialize = "L: Leiter, <L as Leiter>::VerhältnisFahrspannungÜberspannung: \
                             Deserialize<'de>, <L as Leiter>::UmdrehenZeit: Deserialize<'de>, \
                             <L as Leiter>::Fahrtrichtung: Deserialize<'de>, S: \
                             Deserialize<'de>",))]
pub(crate) struct ZustandSerialisiert<L: Leiter, S> {
    /// Der serialisierbare Zugtyp.
    pub zugtyp: ZugtypSerialisiert<L>,
    /// Gleise ohne einen assoziierten Streckenabschnitt.
    pub ohne_streckenabschnitt: GleiseDatenSerialisiert,
    /// Streckenabschnitte ohne assoziierte Geschwindigkeit, sowie zugehörige Gleise.
    pub ohne_geschwindigkeit: StreckenabschnittMapSerialisiert,
    /// Geschwindigkeiten und assoziierte Streckenabschnitte und Gleise.
    pub geschwindigkeiten: GeschwindigkeitMapSerialisiert<S>,
    /// Pläne.
    pub pläne: HashMap<PlanName, PlanSerialisiert<L, S>>,
}

impl<L: Leiter, S> ZustandSerialisiert<L, S> {
    /// Konvertiere in die serialisierbare Darstellung der Version 4.
    pub(crate) fn v4(self, fehler: &mut Vec<KeineIdVerfügbar>) -> v4::ZustandSerialisiert<L, S> {
        let ZustandSerialisiert {
            zugtyp,
            ohne_streckenabschnitt,
            ohne_geschwindigkeit,
            geschwindigkeiten,
            pläne,
        } = self;
        let mut zugtyp = zugtyp.v4(fehler);
        let mut definition_maps = DefinitionMaps::neu();
        let mut nächste_ids = NächsteIds::neu();
        let mut gleise = ohne_streckenabschnitt.v4(
            &mut zugtyp,
            &mut definition_maps,
            &mut nächste_ids,
            fehler,
            None,
        );
        let mut konvertiere_streckenabschnitt_map =
            |streckenabschnitt_map: StreckenabschnittMapSerialisiert,
             geschwindigkeit: Option<&geschwindigkeit::Name>| {
                let mut streckenabschnitte = HashMap::new();
                for (name, (streckenabschnitt, gleise_daten)) in streckenabschnitt_map {
                    gleise.verschmelze(gleise_daten.v4(
                        &mut zugtyp,
                        &mut definition_maps,
                        &mut nächste_ids,
                        fehler,
                        Some(&name),
                    ));
                    // name ist eindeutig, da er aus einer HashMap kommt
                    // (und Assoziation zu einer Geschwindigkeit in v3 nicht möglich ist)
                    let bisher = streckenabschnitte
                        .insert(name.clone(), (streckenabschnitt, geschwindigkeit.cloned()));
                    if let Some(bisher) = bisher {
                        error!("Streckenabschnitt {} überschrieben!\n{:?}", name.0, bisher);
                    }
                }
                streckenabschnitte
            };
        let mut streckenabschnitte = konvertiere_streckenabschnitt_map(ohne_geschwindigkeit, None);
        let mut v4_geschwindigkeiten = HashMap::new();
        for (name, (geschwindigkeit, streckenabschnitt_map)) in geschwindigkeiten {
            let neue_streckenabschnitte =
                konvertiere_streckenabschnitt_map(streckenabschnitt_map, Some(&name));
            streckenabschnitte.extend(neue_streckenabschnitte);
            // name ist eindeutig, da er aus einer HashMap kommt
            let _ = v4_geschwindigkeiten.insert(name, geschwindigkeit);
        }
        v4::ZustandSerialisiert {
            zugtyp,
            geschwindigkeiten: v4_geschwindigkeiten,
            streckenabschnitte,
            gleise,
            pläne,
        }
    }
}

#[cfg(test)]
mod test {
    use std::{collections::HashMap, time::Duration};

    use zugkontrolle_anschluss::{OutputSerialisiert, polarität::Polarität};
    use zugkontrolle_gleis::steuerung::{
        geschwindigkeit::{self, Mittelleiter, MittelleiterSerialisiert},
        streckenabschnitt::{self, StreckenabschnittSerialisiert},
    };
    use zugkontrolle_typen::{
        canvas::Position, farbe::Farbe, mm::Spurweite, skalar::Skalar, vektor::Vektor,
        winkel::Winkel,
    };
    use zugkontrolle_util::eingeschränkt::{NichtNegativ, NullBisEins};

    use crate::zustand::{
        v3::{
            gerade::GeradeSerialisiert,
            konvertieren::{Gleis, GleiseDatenSerialisiert, ZustandSerialisiert},
            zugtyp::ZugtypSerialisiert,
        },
        v4::geschwindigkeit::GeschwindigkeitSerialisiert,
    };

    #[test]
    fn migration_bewahrt_zuordnung_und_geteilte_gleisdefinition() {
        let definition = GeradeSerialisiert {
            länge: Skalar(100.),
            beschreibung: Some("Gerade".to_owned()),
            kontakt: None,
        };
        let position =
            Position { punkt: Vektor { x: Skalar(0.), y: Skalar(0.) }, winkel: Winkel(0.) };
        let mut ohne_streckenabschnitt = GleiseDatenSerialisiert::neu();
        ohne_streckenabschnitt
            .geraden
            .push(Gleis { definition: definition.clone(), position: position.clone() });
        let mut streckengleise = GleiseDatenSerialisiert::neu();
        streckengleise.geraden.push(Gleis { definition, position });
        let streckenname = streckenabschnitt::Name("Strecke".to_owned());
        let geschwindigkeitsname = geschwindigkeit::Name("Fahrt".to_owned());
        let streckenabschnitt = StreckenabschnittSerialisiert::neu_serialisiert(
            Farbe { rot: 1., grün: 0., blau: 0. },
            OutputSerialisiert::Pin { pin: 5, polarität: Polarität::default() },
        );
        let geschwindigkeit =
            GeschwindigkeitSerialisiert { leiter: MittelleiterSerialisiert::default() };
        let zugtyp = ZugtypSerialisiert::<Mittelleiter> {
            name: "Test".to_owned(),
            leiter: "Mittelleiter".to_owned(),
            spurweite: Spurweite::neu(16.5),
            geraden: Vec::new(),
            kurven: Vec::new(),
            weichen: Vec::new(),
            dreiwege_weichen: Vec::new(),
            kurven_weichen: Vec::new(),
            s_kurven_weichen: Vec::new(),
            kreuzungen: Vec::new(),
            pwm_frequenz: NichtNegativ::neu_unchecked(50.),
            verhältnis_fahrspannung_überspannung: NullBisEins::neu_unchecked(0.5),
            stopp_zeit: Duration::from_millis(100),
            umdrehen_zeit: Duration::from_millis(200),
            schalten_zeit: Duration::from_millis(300),
        };
        let zustand = ZustandSerialisiert {
            zugtyp,
            ohne_streckenabschnitt,
            ohne_geschwindigkeit: HashMap::new(),
            geschwindigkeiten: [(
                geschwindigkeitsname.clone(),
                (
                    geschwindigkeit,
                    [(streckenname.clone(), (streckenabschnitt, streckengleise))]
                        .into_iter()
                        .collect(),
                ),
            )]
            .into_iter()
            .collect(),
            pläne: HashMap::new(),
        };
        let mut fehler = Vec::new();
        let v4 = zustand.v4(&mut fehler);
        assert_eq!(fehler.len(), 0);
        assert_eq!(v4.zugtyp.geraden.len(), 1);
        assert_eq!(v4.gleise.geraden.len(), 2);
        let erste = v4.gleise.geraden.get(&0).expect("Gleis ohne Streckenabschnitt");
        let zweite = v4.gleise.geraden.get(&1).expect("Gleis im Streckenabschnitt");
        assert_eq!(erste.definition, zweite.definition);
        assert_eq!(erste.streckenabschnitt, None);
        assert_eq!(zweite.streckenabschnitt.as_ref(), Some(&streckenname));
        let (_strecke, zuordnung) = v4.streckenabschnitte.get(&streckenname).expect("Strecke");
        assert_eq!(zuordnung.as_ref(), Some(&geschwindigkeitsname));
        assert!(v4.geschwindigkeiten.contains_key(&geschwindigkeitsname));
    }
}
