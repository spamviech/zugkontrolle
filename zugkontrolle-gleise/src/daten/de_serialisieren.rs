//! speichern und laden Methode für [`Gleise`].

use std::{collections::HashMap, fs, io, path::Path};

use bincode_next::serde::encode_into_std_write;
use nonempty::NonEmpty;
use rstar::primitives::{GeomWithData, Rectangle};
use zugkontrolle_anschluss::{
    Lager,
    de_serialisieren::{Anschlüsse, Ergebnis, Reserviere, Serialisiere},
    pcf8574,
    pin::{self, input},
    polarität::Fließend,
};
use zugkontrolle_gleis::{
    gerade::Gerade,
    id::{AnyDefinitionId, AnyGleisDefinitionId, DefinitionId},
    kreuzung::Kreuzung,
    kurve::Kurve,
    steuerung::{
        aktualisieren::MitSteuerung,
        geschwindigkeit::{self, LeiterVariante},
        plan::{self, IdsSerialisieren, LaufzeitIds, SerialisiertIds, Übersetzen},
        status::{GeschwindigkeitStatus, StreckenabschnittStatus},
        streckenabschnitt,
    },
    weiche::{
        dreiwege::DreiwegeWeiche, gerade::Weiche, kurve::KurvenWeiche, s_kurve::SKurvenWeiche,
    },
    zugtyp::{DefinitionMap, Zugtyp},
};
use zugkontrolle_id::{GleisId, eindeutig::KeineIdVerfügbar};
use zugkontrolle_modell::zustand::{
    GleisSerialisiert,
    de_serialisieren::{
        BINCODE_OPTIONS, DecodeError, DeserialisierenFehler, V4DeserialisierenFehler,
        deserialisiere_zustand,
    },
    v4::{GleiseDatenSerialisiert, plan::PlanKonvertierenFehler},
    v6::{ZugtypSerialisiert, ZustandSerialisiert},
};
use zugkontrolle_typen::{Zeichnen, mm::Spurweite};

use crate::{
    Fehler, Gleise,
    daten::{GleisMap, GleiseDaten, RStern, RSternEintrag, Zustand},
};

/// Fehler der beim [`Laden`](Gleise::laden) auftreten kann.
#[derive(Debug, zugkontrolle_macros::From)]
pub enum LadenFehler {
    /// Ein IO-Fehler.
    IO(io::Error),
    /// Fehler beim reservieren eines [`Anschlusses`](anschluss::Anschluss).
    Anschluss(zugkontrolle_anschluss::Fehler),
    /// Der Leiter stimmt nicht mit dem Namen überein.
    ZugtypDeserialisieren(ZugtypDeserialisierenFehler),
    /// Fehler beim Deserialisieren (laden) gespeicherter Daten.
    BincodeDeserialisieren {
        /// Fehler beim Deserialisieren nach aktuellem Speicherformat.
        aktuell: DecodeError,
        /// Fehler beim Deserialisieren nach Version-4 (oder früher) Speicherformat (Mittelleiter).
        mittelleiter: V4DeserialisierenFehler,
        /// Fehler beim Deserialisieren nach Version-4 (oder früher) Speicherformat (Zweileiter).
        zweileiter: V4DeserialisierenFehler,
    },
    /// Fehler beim Konvertieren eines Plans aus einem älteren Speicherformat.
    PlanKonvertieren(PlanKonvertierenFehler),
    /// Ein [`Plan`](plan::Plan) referenziert eine unbekannte Steuerung.
    /// Der Plan wird nicht geladen.
    UnbekannteReferenz {
        /// Der Name des Plans.
        plan: plan::Name,
        /// Die unbekannte Referenz.
        referenz: UnbekannteReferenz,
    },
    /// Ein Gleis mit unbekannter [`DefinitionId`].
    UnbekannteDefinition {
        /// Die Id ohne zugehörigen Eintrag im [`Zugtyp`].
        id: AnyDefinitionId,
    },
}

/// Eine unbekannte Steuerung wird referenziert.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum UnbekannteReferenz {
    /// Eine unbekannte [`Geschwindigkeit`].
    Geschwindigkeit(geschwindigkeit::Name),
    /// Ein unbekannter [`Streckenabschnitt`].
    Streckenabschnitt(streckenabschnitt::Name),
    /// Ein unbekanntes Gleis.
    Gleis {
        /// Die Art des Gleises.
        art: &'static str,
        /// Die gespeicherte Id des Gleises.
        id: zugkontrolle_id::Repräsentation,
    },
}

impl From<DeserialisierenFehler> for LadenFehler {
    fn from(fehler: DeserialisierenFehler) -> Self {
        match fehler {
            DeserialisierenFehler::PlanKonvertieren(fehler) => {
                LadenFehler::PlanKonvertieren(fehler)
            },
            DeserialisierenFehler::BincodeDeserialisieren { aktuell, mittelleiter, zweileiter } => {
                LadenFehler::BincodeDeserialisieren { aktuell, mittelleiter, zweileiter }
            },
        }
    }
}

impl From<input::Fehler> for LadenFehler {
    fn from(fehler: input::Fehler) -> Self {
        LadenFehler::Anschluss(fehler.into())
    }
}

impl From<pcf8574::Fehler> for LadenFehler {
    fn from(fehler: pcf8574::Fehler) -> Self {
        LadenFehler::Anschluss(fehler.into())
    }
}

impl From<pin::ReservierenFehler> for LadenFehler {
    fn from(fehler: pin::ReservierenFehler) -> Self {
        LadenFehler::Anschluss(fehler.into())
    }
}
impl From<KeineIdVerfügbar> for LadenFehler {
    fn from(fehler: KeineIdVerfügbar) -> Self {
        LadenFehler::Anschluss(fehler.into())
    }
}

impl GleiseDaten {
    /// Erzeuge eine Serialisierbare Repräsentation.
    fn serialisiere(&self) -> GleiseDatenSerialisiert {
        /// Konvertiere die [`GleisMaps`](GleisMap) in ihre serialisierbare Repräsentation.
        macro_rules! konvertiere_maps {
            ($($map:ident),* $(,)?) => {
                GleiseDatenSerialisiert {
                    $($map: self.$map.iter().map(
                        |(id, (gleis, _rectangle))| (
                            id.repräsentation(),
                            GleisSerialisiert {
                                definition: gleis.definition.repräsentation(),
                                steuerung: gleis.steuerung.serialisiere(),
                                position: gleis.position.clone(),
                                streckenabschnitt: gleis.streckenabschnitt.clone(),
                            }
                        ))
                        .collect()
                    ),*
                }
            };
        }
        konvertiere_maps! {
            geraden,
            kurven,
            weichen,
            dreiwege_weichen,
            kurven_weichen,
            s_kurven_weichen,
            kreuzungen,
        }
    }
}

#[expect(clippy::too_many_arguments, reason = "Alle Argumente benötigt.")]
/// Reserviere die Anschlüsse für alle Gleise.
#[must_use]
fn reserviere_anschlüsse<T, S, Ss>(
    lager: &mut Lager,
    serialisiert: impl IntoIterator<Item = (zugkontrolle_id::Repräsentation, GleisSerialisiert<T>)>,
    spurweite: Spurweite,
    definitionen: &DefinitionMap<T>,
    anschlüsse: Anschlüsse,
    laden_fehler: &mut Vec<LadenFehler>,
    bekannte_ids: &mut HashMap<zugkontrolle_id::Repräsentation, GleisId<T>>,
    bekannte_definition_ids: &HashMap<zugkontrolle_id::Repräsentation, DefinitionId<T>>,
) -> (GleisMap<T>, Vec<RSternEintrag>, Anschlüsse)
where
    T: 'static + MitSteuerung<Steuerung = Option<S>, Serialisiert = Option<Ss>>,
    S: Serialisiere<Ss>,
    Ss: Reserviere<S, MoveArg = (), RefArg = (), MutRefArg = ()>,
    <T as MitSteuerung>::SelfUnit: Zeichnen<()>,
    AnyDefinitionId: From<DefinitionId<T>>,
    AnyGleisDefinitionId: From<(GleisId<T>, DefinitionId<T>)>,
{
    use Ergebnis::{Fehler, Wert, WertMitWarnungen};
    serialisiert.into_iter().fold(
        (GleisMap::new(), Vec::new(), anschlüsse),
        |(mut gleise, mut rstern_elemente, anschlüsse), (gespeicherte_id, gleis_serialisiert)| {
            let id = match bekannte_ids.get(&gespeicherte_id) {
                Some(id) => id.clone(),
                None => match GleisId::neu() {
                    Ok(id) => id,
                    Err(fehler) => {
                        laden_fehler.push(fehler.into());
                        return (gleise, rstern_elemente, anschlüsse);
                    },
                },
            };
            let (gleis, anschlüsse) = match gleis_serialisiert.reserviere(
                lager,
                anschlüsse,
                (),
                bekannte_definition_ids,
                &mut (),
            ) {
                Wert { anschluss, anschlüsse } => (anschluss, anschlüsse),
                WertMitWarnungen { anschluss, fehler, anschlüsse } => {
                    laden_fehler.extend(fehler.into_iter().map(LadenFehler::from));
                    (anschluss, anschlüsse)
                },
                Fehler { fehler, anschlüsse } => {
                    laden_fehler.extend(fehler.into_iter().map(LadenFehler::from));
                    return (gleise, rstern_elemente, anschlüsse);
                },
            };
            let Some(definition) = definitionen.get(&gleis.definition) else {
                laden_fehler
                    .push(LadenFehler::UnbekannteDefinition { id: gleis.definition.into() });
                return (gleise, rstern_elemente, anschlüsse);
            };
            // Bekannte Id sichern
            let _ = bekannte_ids.insert(gespeicherte_id, id.clone());
            // Rstern-Elemente (rectangle, id, position) sichern
            let rectangle =
                Rectangle::from(definition.rechteck_an_position(&(), spurweite, &gleis.position));
            rstern_elemente.push(GeomWithData::new(
                rectangle,
                (
                    AnyGleisDefinitionId::from((id.clone(), gleis.definition.clone())),
                    gleis.position.clone(),
                ),
            ));
            // Akkumulator aktualisieren
            let _ = gleise.insert(id, (gleis, rectangle));

            (gleise, rstern_elemente, anschlüsse)
        },
    )
}

/// Mapping von der Zahl aus der serialisierten Darstellung zur [`DefinitionId`].
#[derive(Debug)]
#[allow(clippy::allow_attributes, reason = "unfulfilled_lint_expectations")]
#[allow(unfulfilled_lint_expectations, reason = "clippy::missing_docs_in_private_items")]
#[expect(clippy::missing_docs_in_private_items, reason = "Namen sind aussagekräftig genug.")]
pub(crate) struct DefinitionIdMaps {
    geraden: HashMap<u32, DefinitionId<Gerade>>,
    kurven: HashMap<u32, DefinitionId<Kurve>>,
    weichen: HashMap<u32, DefinitionId<Weiche>>,
    dreiwege_weichen: HashMap<u32, DefinitionId<DreiwegeWeiche>>,
    kurven_weichen: HashMap<u32, DefinitionId<KurvenWeiche>>,
    s_kurven_weichen: HashMap<u32, DefinitionId<SKurvenWeiche>>,
    kreuzungen: HashMap<u32, DefinitionId<Kreuzung>>,
}

impl DefinitionIdMaps {
    /// Erzeuge eine neue, leere [`DefinitionIdMaps`].
    pub(crate) fn neu() -> DefinitionIdMaps {
        DefinitionIdMaps {
            geraden: HashMap::new(),
            kurven: HashMap::new(),
            weichen: HashMap::new(),
            dreiwege_weichen: HashMap::new(),
            kurven_weichen: HashMap::new(),
            s_kurven_weichen: HashMap::new(),
            kreuzungen: HashMap::new(),
        }
    }
}

/// Mapping von der Zahl aus der serialisierten Darstellung zur [`GleisId`].
#[derive(Debug)]
#[allow(clippy::allow_attributes, reason = "unfulfilled_lint_expectations")]
#[allow(unfulfilled_lint_expectations, reason = "clippy::missing_docs_in_private_items")]
#[expect(clippy::missing_docs_in_private_items, reason = "Namen sind aussagekräftig genug.")]
pub(crate) struct IdMaps {
    geraden: HashMap<u32, GleisId<Gerade>>,
    kurven: HashMap<u32, GleisId<Kurve>>,
    weichen: HashMap<u32, GleisId<Weiche>>,
    dreiwege_weichen: HashMap<u32, GleisId<DreiwegeWeiche>>,
    kurven_weichen: HashMap<u32, GleisId<KurvenWeiche>>,
    s_kurven_weichen: HashMap<u32, GleisId<SKurvenWeiche>>,
    kreuzungen: HashMap<u32, GleisId<Kreuzung>>,
    definitionen: DefinitionIdMaps,
}

impl IdMaps {
    /// Erzeuge eine neue, leere [`IdMaps`].
    pub(crate) fn neu() -> IdMaps {
        IdMaps {
            geraden: HashMap::new(),
            kurven: HashMap::new(),
            weichen: HashMap::new(),
            dreiwege_weichen: HashMap::new(),
            kurven_weichen: HashMap::new(),
            s_kurven_weichen: HashMap::new(),
            kreuzungen: HashMap::new(),
            definitionen: DefinitionIdMaps::neu(),
        }
    }
}

/// Reserviere alle benötigten Anschlüsse der gespeicherten Gleise.
#[must_use]
fn reserviere_gleise(
    serialisiert: GleiseDatenSerialisiert,
    zugtyp: &Zugtyp,
    lager: &mut Lager,
    anschlüsse: Anschlüsse,
    bekannte_ids: &mut IdMaps,
    laden_fehler: &mut Vec<LadenFehler>,
) -> (GleiseDaten, Anschlüsse) {
    let GleiseDatenSerialisiert {
        geraden,
        kurven,
        weichen,
        dreiwege_weichen,
        kurven_weichen,
        s_kurven_weichen,
        kreuzungen,
    } = serialisiert;
    let mut rstern_elemente = Vec::new();

    /// Reserviere die Anschlüsse der jeweiligen für alle `$gleise` mit dem `$steuerung`-Ident.
    macro_rules! reserviere_anschlüsse {
            ($anschlüsse: ident => $($gleise: ident),* $(,)?) => {$(
                let ($gleise, neue_rstern_elemente, $anschlüsse) = reserviere_anschlüsse(
                    lager,
                    $gleise,
                    zugtyp.spurweite,
                    &zugtyp.$gleise,
                    $anschlüsse,
                    laden_fehler,
                    &mut bekannte_ids.$gleise,
                    &bekannte_ids.definitionen.$gleise,
                );
                rstern_elemente.extend(neue_rstern_elemente);
            )*};
        }

    reserviere_anschlüsse!(
        anschlüsse =>
        geraden,
        kurven,
        weichen,
        dreiwege_weichen,
        kurven_weichen,
        s_kurven_weichen,
        kreuzungen,
    );

    let daten = GleiseDaten {
        geraden,
        kurven,
        weichen,
        dreiwege_weichen,
        kurven_weichen,
        s_kurven_weichen,
        kreuzungen,
        rstern: RStern::bulk_load(rstern_elemente),
    };

    (daten, anschlüsse)
}

/// Der Leiter stimmt nicht mit dem Namen überein.
#[derive(Debug, Clone, zugkontrolle_macros::From)]
pub enum ZugtypDeserialisierenFehler {
    /// Der Leiter des Zugtyps stimmt nicht mit dem Kommandozeilen-Argument überein.
    FalscherLeiter(String),
    /// Alle [`Ids`](crate::gleise::id::eindeutig::Id) wurden bereits verwendet.
    /// Es ist aktuell keine eindeutige [`Id`](crate::gleise::id::eindeutig::Id) verfügbar.
    KeineIdVerfügbar(KeineIdVerfügbar),
}

/// Erzeuge Maps mit [`DefinitionId`] für die Definitionen.
macro_rules! erzeuge_zugtyp_maps {
    ($id_maps: expr => $($gleise: ident : $typ: ty),* $(,)?) => {
        $(
        let ($gleise, ids) = $gleise
            .into_iter()
            .fold(
                Ok((HashMap::new(), HashMap::new())),
                |acc, (gespeicherte_id, definition)| -> Result<_, ZugtypDeserialisierenFehler> {
                    if let Ok((mut gleise, mut ids)) = acc {
                        let id = DefinitionId::<$typ>::neu()?;
                        // gespeicherte_id ist eindeutig, da es der Schlüssel einer HashMap war
                        let _ = ids.insert(gespeicherte_id, id.clone());
                        // id ist eindeutig, da es von GleisId::neu garantiert wird
                        let _ = gleise.insert(id, definition);
                        Ok((gleise, ids))
                    } else {
                        acc
                    }
                }
            )?;
        $id_maps.$gleise = ids;
        )*
    };
    ($($gleise: ident : $typ: ty | $expect_msg: literal),* $(,)?) => {$(
        #[expect(unused_qualifications)]
        let $gleise = $gleise
            .into_iter()
            .map(|definition| Ok((crate::gleise::id::DefinitionId::<$typ>::neu()?, definition)) )
            .collect::<
                Result<
                    crate::zugtyp::DefinitionMap<$typ>,
                    crate::gleise::daten::de_serialisieren::ZugtypDeserialisierenFehler
                >
            >().expect($expect_msg);
    )*};
}

/// Erzeuge die Laufzeit-Darstellung für einen [`Zugtyp`].
fn reserviere_zugtyp(
    serialisiert: ZugtypSerialisiert,
) -> Result<(Zugtyp, DefinitionIdMaps), ZugtypDeserialisierenFehler> {
    let ZugtypSerialisiert {
        name,
        leiter,
        spurweite,
        geraden,
        kurven,
        weichen,
        dreiwege_weichen,
        kurven_weichen,
        s_kurven_weichen,
        kreuzungen,
        pwm_frequenz,
        verhältnis_fahrspannung_überspannung,
        stopp_zeit,
        umdrehen_zeit,
        schalten_zeit,
    } = serialisiert;
    let leiter_variante =
        LeiterVariante::try_from(leiter).map_err(ZugtypDeserialisierenFehler::FalscherLeiter)?;

    let mut bekannte_ids = DefinitionIdMaps::neu();
    erzeuge_zugtyp_maps!(
        bekannte_ids =>
        geraden: Gerade,
        kurven: Kurve,
        weichen: Weiche,
        dreiwege_weichen: DreiwegeWeiche,
        kurven_weichen: KurvenWeiche,
        s_kurven_weichen: SKurvenWeiche,
        kreuzungen: Kreuzung,
    );

    let zugtyp = Zugtyp {
        name,
        leiter: leiter_variante,
        spurweite,
        geraden,
        kurven,
        weichen,
        dreiwege_weichen,
        kurven_weichen,
        s_kurven_weichen,
        kreuzungen,
        pwm_frequenz,
        verhältnis_fahrspannung_überspannung,
        stopp_zeit,
        umdrehen_zeit,
        schalten_zeit,
    };

    Ok((zugtyp, bekannte_ids))
}

impl Zustand {
    /// Erzeuge eine Serialisierbare Repräsentation.
    pub(crate) fn serialisiere(&self) -> ZustandSerialisiert {
        let Zustand {
            zugtyp,
            geschwindigkeiten,
            streckenabschnitte,
            gleise,
            pläne,
            weichen_status: _,
            kontakt_status: _,
        } = self;
        let geschwindigkeiten = geschwindigkeiten
            .iter()
            .map(|(name, status)| (name.clone(), status.serialisiert.clone()))
            .collect();
        let streckenabschnitte = streckenabschnitte
            .iter()
            .map(|(name, (status, geschwindigkeit))| {
                (name.clone(), (status.serialisiert.clone(), geschwindigkeit.clone()))
            })
            .collect();
        let pläne = pläne
            .iter()
            .map(|(name, plan)| (name.clone(), IdsSerialisieren::plan(plan.clone())))
            .collect();
        ZustandSerialisiert {
            zugtyp: ZugtypSerialisiert::from(zugtyp),
            geschwindigkeiten,
            streckenabschnitte,
            gleise: gleise.serialisiere(),
            pläne,
        }
    }
}

/// Ersetze die gespeicherten Verweise eines Plans durch die Ids der geladenen Steuerungen.
struct IdÜbersetzer<'t> {
    /// Die geladenen [`GleisIds`](GleisId).
    ids: &'t IdMaps,
    /// Die geladenen Geschwindigkeiten.
    geschwindigkeiten: &'t HashMap<geschwindigkeit::Name, GeschwindigkeitStatus>,
    /// Die geladenen Streckenabschnitte.
    streckenabschnitte: &'t HashMap<
        streckenabschnitt::Name,
        (StreckenabschnittStatus, Option<geschwindigkeit::Name>),
    >,
}

/// Erhalte die [`GleisId`] zur gespeicherten Id, oder einen [`UnbekannteReferenz`]-Fehler.
fn finde_id<T: 'static>(
    ids: &HashMap<zugkontrolle_id::Repräsentation, GleisId<T>>,
    art: &'static str,
    id: zugkontrolle_id::Repräsentation,
) -> Result<GleisId<T>, UnbekannteReferenz> {
    ids.get(&id).cloned().ok_or(UnbekannteReferenz::Gleis { art, id })
}

impl Übersetzen<SerialisiertIds, LaufzeitIds> for IdÜbersetzer<'_> {
    type Fehler = UnbekannteReferenz;

    fn geschwindigkeit(
        &mut self,
        geschwindigkeit: geschwindigkeit::Name,
    ) -> Result<geschwindigkeit::Name, UnbekannteReferenz> {
        if self.geschwindigkeiten.contains_key(&geschwindigkeit) {
            Ok(geschwindigkeit)
        } else {
            Err(UnbekannteReferenz::Geschwindigkeit(geschwindigkeit))
        }
    }

    fn streckenabschnitt(
        &mut self,
        streckenabschnitt: streckenabschnitt::Name,
    ) -> Result<streckenabschnitt::Name, UnbekannteReferenz> {
        if self.streckenabschnitte.contains_key(&streckenabschnitt) {
            Ok(streckenabschnitt)
        } else {
            Err(UnbekannteReferenz::Streckenabschnitt(streckenabschnitt))
        }
    }

    fn gerade_weiche(
        &mut self,
        weiche: <SerialisiertIds as plan::PlanIds>::GeradeWeiche,
    ) -> Result<<LaufzeitIds as plan::PlanIds>::GeradeWeiche, UnbekannteReferenz> {
        weiche.try_map(
            |id| finde_id(&self.ids.weichen, "Weiche", id),
            |id| finde_id(&self.ids.s_kurven_weichen, "SKurvenWeiche", id),
            |id| finde_id(&self.ids.kreuzungen, "Kreuzung", id),
        )
    }

    fn kurven_weiche(
        &mut self,
        weiche: zugkontrolle_id::Repräsentation,
    ) -> Result<GleisId<KurvenWeiche>, UnbekannteReferenz> {
        finde_id(&self.ids.kurven_weichen, "KurvenWeiche", weiche)
    }

    fn dreiwege_weiche(
        &mut self,
        weiche: zugkontrolle_id::Repräsentation,
    ) -> Result<GleisId<DreiwegeWeiche>, UnbekannteReferenz> {
        finde_id(&self.ids.dreiwege_weichen, "DreiwegeWeiche", weiche)
    }

    fn kontakt(
        &mut self,
        kontakt: <SerialisiertIds as plan::PlanIds>::Kontakt,
    ) -> Result<<LaufzeitIds as plan::PlanIds>::Kontakt, UnbekannteReferenz> {
        kontakt.try_map(
            |id| finde_id(&self.ids.geraden, "Gerade", id),
            |id| finde_id(&self.ids.kurven, "Kurve", id),
        )
    }
}

/// Erzeuge den Zustand aus den serialisierten Daten.
fn reserviere_zustand(
    zustand_serialisiert: ZustandSerialisiert,
    lager: &mut Lager,
    anschlüsse: Anschlüsse,
) -> Result<(Zustand, Vec<LadenFehler>), ZugtypDeserialisierenFehler> {
    let ZustandSerialisiert { zugtyp, geschwindigkeiten, streckenabschnitte, gleise, pläne } =
        zustand_serialisiert;

    let (zugtyp, bekannte_definition_ids) = reserviere_zugtyp(zugtyp)?;

    let mut bekannte_ids = IdMaps { definitionen: bekannte_definition_ids, ..IdMaps::neu() };

    let mut laden_fehler: Vec<LadenFehler> = Vec::new();

    let geschwindigkeiten = geschwindigkeiten
        .into_iter()
        .map(|(name, serialisiert)| (name, GeschwindigkeitStatus::neu(serialisiert, 0, None)))
        .collect::<HashMap<_, _>>();
    let streckenabschnitte = streckenabschnitte
        .into_iter()
        .map(|(name, (serialisiert, geschwindigkeit))| {
            (
                name,
                (StreckenabschnittStatus::neu(serialisiert, Fließend::Gesperrt), geschwindigkeit),
            )
        })
        .collect::<HashMap<_, _>>();
    let (gleise, _anschlüsse) =
        reserviere_gleise(gleise, &zugtyp, lager, anschlüsse, &mut bekannte_ids, &mut laden_fehler);
    let mut übersetzer = IdÜbersetzer {
        ids: &bekannte_ids,
        geschwindigkeiten: &geschwindigkeiten,
        streckenabschnitte: &streckenabschnitte,
    };
    let pläne = pläne.into_iter().fold(HashMap::new(), |mut acc_pläne, (name, plan)| {
        let plan = match übersetzer.übersetze_plan(plan) {
            Ok(plan) => plan,
            Err(referenz) => {
                laden_fehler.push(LadenFehler::UnbekannteReferenz { plan: name, referenz });
                return acc_pläne;
            },
        };
        // Name ist eindeutig, da die serialisierte Struktur ebenfalls eine HashMap war.
        let _ = acc_pläne.insert(name, plan);
        acc_pläne
    });

    let zustand = Zustand {
        zugtyp,
        geschwindigkeiten,
        streckenabschnitte,
        weichen_status: HashMap::new(),
        kontakt_status: HashMap::new(),
        gleise,
        pläne,
    };
    Ok((zustand, laden_fehler))
}

impl<AktualisierenNachricht> Gleise<AktualisierenNachricht> {
    /// Speicher alle Gleise, [`Streckenabschnitte`](streckenabschnitt::Streckenabschnitt),
    /// [Geschwindigkeiten](geschwindigkeit::Geschwindigkeit) und den verwendeten [`Zugtyp`]
    /// in einer Datei.
    ///
    /// ## Errors
    ///
    /// Fehler beim Schreiben der Datei.
    pub fn speichern(&self, pfad: impl AsRef<Path>) -> Result<(), Fehler> {
        let serialisiert = self.zustand.serialisiere();
        let mut file = fs::File::create(pfad)?;
        let _bytes = encode_into_std_write(serialisiert, &mut file, BINCODE_OPTIONS)?;
        Ok(())
    }

    /// Lade Gleise, [`Streckenabschnitte`](streckenabschnitt::Streckenabschnitt),
    /// [Geschwindigkeiten](geschwindigkeit::Geschwindigkeit) und den verwendeten [`Zugtyp`]
    /// aus einer Datei.
    ///
    /// ## Errors
    ///
    /// - Fehler beim Lesen der Datei.
    /// - Invalides Speicherformat der Datei.
    /// - Fehler beim [`Reservieren`](Reserviere::reserviere) der benötigen Anschlüsse.
    pub fn laden(
        &mut self,
        lager: &mut Lager,
        pfad: impl AsRef<Path>,
    ) -> Result<(), NonEmpty<LadenFehler>> {
        // aktuellen Zustand zurücksetzen, bisherige Anschlüsse sammeln
        self.erzwinge_neuzeichnen();
        let anschlüsse = Anschlüsse::default();

        // pivot, skalieren, modus, letzte_maus_position, letzte_canvas_größe nicht anpassen

        // lese & parse Datei
        let content = fs::read(pfad).map_err(|fehler| NonEmpty::singleton(fehler.into()))?;
        let (zustand_serialisiert, id_fehler) = deserialisiere_zustand(&content)
            .map_err(|fehler| NonEmpty::singleton(fehler.into()))?;

        // reserviere Anschlüsse
        let (zustand, reservieren_fehler) =
            reserviere_zustand(zustand_serialisiert, lager, anschlüsse)
                .map_err(|fehler| NonEmpty::singleton(LadenFehler::from(fehler)))?;
        self.zustand = zustand;
        if let Some(non_empty) = NonEmpty::collect(
            id_fehler.into_iter().map(LadenFehler::from).chain(reservieren_fehler),
        ) {
            Err(non_empty)
        } else {
            Ok(())
        }
    }
}

#[cfg(test)]
mod test {
    use std::{
        collections::HashMap,
        sync::{Mutex, MutexGuard, PoisonError},
        time::Duration,
    };

    use nonempty::NonEmpty;
    use zugkontrolle_anschluss::{
        InputSerialisiert, Lager, OutputSerialisiert,
        de_serialisieren::Anschlüsse,
        level::Level,
        polarität::{Fließend, Polarität},
        trigger::Trigger,
    };
    use zugkontrolle_argumente::I2cSettings;
    use zugkontrolle_gleis::{
        gerade::GeradeUnit,
        id::AnyIdSteuerungSerialisiert,
        steuerung::{
            geschwindigkeit::{self, GeschwindigkeitSerialisiert, MittelleiterSerialisiert},
            kontakt::{self, KontaktSerialisiert},
            plan::{
                self, AktionEnum, AktionGeschwindigkeit, AktionStreckenabschnitt, AktionWarten,
                KontaktId, PlanEnum, PlanSerialisiert,
            },
            streckenabschnitt::{self, StreckenabschnittSerialisiert},
        },
    };
    use zugkontrolle_modell::{
        Ereignis, Status,
        zustand::{
            GleisSerialisiert,
            de_serialisieren::{DeserialisierenFehler, deserialisiere_zustand},
            v4::{
                GleiseDatenSerialisiert,
                plan::{FehlendeWeichensteuerung, PlanKonvertierenFehler},
            },
            v6::{ZugtypSerialisiert, ZustandSerialisiert},
        },
    };
    use zugkontrolle_typen::{
        canvas::Position,
        farbe::Farbe,
        mm::{Länge, Spurweite},
        skalar::Skalar,
        vektor::Vektor,
        winkel::Winkel,
    };
    use zugkontrolle_util::eingeschränkt::{NichtNegativ, NullBisEins};

    use super::{LadenFehler, UnbekannteReferenz};
    use crate::daten::Zustand;

    #[test]
    fn formatfehler_werden_als_ladefehler_übernommen() {
        let formatfehler = deserialisiere_zustand(&[]).map_err(LadenFehler::from);
        assert!(matches!(
            formatfehler,
            Err(LadenFehler::BincodeDeserialisieren { aktuell: _, mittelleiter: _, zweileiter: _ })
        ));
        let planfehler = DeserialisierenFehler::PlanKonvertieren(
            PlanKonvertierenFehler::FehlendeWeichensteuerung(FehlendeWeichensteuerung {
                weichenart: "Gerade",
                plan: Some(plan::Name("Plan".to_owned())),
            }),
        );
        assert!(matches!(
            LadenFehler::from(planfehler),
            LadenFehler::PlanKonvertieren(PlanKonvertierenFehler::FehlendeWeichensteuerung(fehler))
                if fehler.weichenart == "Gerade" && fehler.plan == Some(plan::Name("Plan".to_owned()))
        ));
    }

    /// Der Name der Geschwindigkeit im Test-Zustand.
    fn geschwindigkeit_name() -> geschwindigkeit::Name {
        geschwindigkeit::Name("Geschwindigkeit".into())
    }

    /// Der Name des Streckenabschnittes im Test-Zustand.
    fn streckenabschnitt_name() -> streckenabschnitt::Name {
        streckenabschnitt::Name("Strecke".into())
    }

    /// Der Name des Plans im Test-Zustand.
    fn plan_name() -> plan::Name {
        plan::Name("Plan".into())
    }

    /// Die gespeicherte Id der Gerade mit Kontakt im Test-Zustand.
    const GERADE_ID: zugkontrolle_id::Repräsentation = 17;

    /// Erzeuge einen [`ZustandSerialisiert`] mit Geschwindigkeit, Streckenabschnitt und einer
    /// Gerade mit Kontakt, sowie einem Plan, der alle referenziert.
    fn test_zustand(kontakt_id: zugkontrolle_id::Repräsentation) -> ZustandSerialisiert {
        let zugtyp = ZugtypSerialisiert {
            name: "Test".into(),
            leiter: "Mittelleiter".into(),
            spurweite: Spurweite::neu(16.5),
            geraden: [(0, GeradeUnit::neu(Länge::neu(100.)))].into_iter().collect(),
            kurven: HashMap::new(),
            weichen: HashMap::new(),
            dreiwege_weichen: HashMap::new(),
            kurven_weichen: HashMap::new(),
            s_kurven_weichen: HashMap::new(),
            kreuzungen: HashMap::new(),
            pwm_frequenz: NichtNegativ::neu_unchecked(50.),
            verhältnis_fahrspannung_überspannung: NullBisEins::neu_unchecked(0.5),
            stopp_zeit: Duration::from_millis(1),
            umdrehen_zeit: Duration::from_millis(1),
            schalten_zeit: Duration::from_millis(1),
        };
        let geschwindigkeit = GeschwindigkeitSerialisiert {
            leiter: MittelleiterSerialisiert::KonstanteSpannung {
                geschwindigkeit: NonEmpty::singleton(OutputSerialisiert::Pin {
                    pin: 5,
                    polarität: Polarität::default(),
                }),
                umdrehen: OutputSerialisiert::Pin { pin: 6, polarität: Polarität::default() },
            }
            .into(),
        };
        let streckenabschnitt = StreckenabschnittSerialisiert::neu_serialisiert(
            Farbe { rot: 1., grün: 0., blau: 0. },
            OutputSerialisiert::Pin { pin: 7, polarität: Polarität::default() },
        );
        let kontakt = KontaktSerialisiert::neu(
            kontakt::Name("Kontakt".into()),
            InputSerialisiert::Pin { pin: 8 },
            Trigger::RisingEdge,
        );
        let mut gleise = GleiseDatenSerialisiert {
            geraden: HashMap::new(),
            kurven: HashMap::new(),
            weichen: HashMap::new(),
            dreiwege_weichen: HashMap::new(),
            kurven_weichen: HashMap::new(),
            s_kurven_weichen: HashMap::new(),
            kreuzungen: HashMap::new(),
        };
        let _ = gleise.geraden.insert(
            GERADE_ID,
            GleisSerialisiert {
                definition: 0,
                steuerung: Some(kontakt),
                position: Position {
                    punkt: Vektor { x: Skalar(0.), y: Skalar(0.) },
                    winkel: Winkel(0.),
                },
                streckenabschnitt: Some(streckenabschnitt_name()),
            },
        );
        let plan: PlanSerialisiert = PlanEnum {
            aktionen: vec![
                AktionEnum::Geschwindigkeit(AktionGeschwindigkeit::Geschwindigkeit {
                    geschwindigkeit: geschwindigkeit_name(),
                    wert: 3,
                }),
                AktionEnum::Streckenabschnitt(AktionStreckenabschnitt::Strom {
                    streckenabschnitt: streckenabschnitt_name(),
                    fließend: Fließend::Fließend,
                }),
                AktionEnum::Warten(AktionWarten::WartenAuf {
                    kontakt: KontaktId::Gerade(kontakt_id),
                }),
            ],
            endlosschleife: false,
        };
        ZustandSerialisiert {
            zugtyp,
            geschwindigkeiten: [(geschwindigkeit_name(), geschwindigkeit)].into_iter().collect(),
            streckenabschnitte: [(streckenabschnitt_name(), (streckenabschnitt, None))]
                .into_iter()
                .collect(),
            gleise,
            pläne: [(plan_name(), plan)].into_iter().collect(),
        }
    }

    /// Alle Tests verwenden die selben Pins, sie dürfen nicht gleichzeitig laufen.
    static PIN_SPERRE: Mutex<()> = Mutex::new(());

    /// Sperre die verwendeten Pins für die Dauer des Tests.
    fn sperre_pins() -> MutexGuard<'static, ()> {
        PIN_SPERRE.lock().unwrap_or_else(PoisonError::into_inner)
    }

    /// Erzeuge ein [`Lager`] für Tests.
    fn test_lager() -> Lager {
        let i2c_settings =
            I2cSettings { i2c0_1: false, i2c3: false, i2c4: false, i2c5: false, i2c6: false };
        Lager::neu(i2c_settings).expect("Lager erstellen fehlgeschlagen!")
    }

    /// Lade einen [`ZustandSerialisiert`].
    fn lade(serialisiert: ZustandSerialisiert) -> (Zustand, Vec<LadenFehler>) {
        super::reserviere_zustand(serialisiert, &mut test_lager(), Anschlüsse::default())
            .expect("Zugtyp gültig")
    }

    #[test]
    fn status_ereignis_aktualisiert_kopie() {
        let _sperre = sperre_pins();
        let (mut zustand, fehler) = lade(test_zustand(GERADE_ID));
        assert!(fehler.is_empty(), "{fehler:?}");

        zustand.modell_status(&Ereignis::Status(Status::Geschwindigkeit {
            name: geschwindigkeit_name(),
            wert: 5,
            fahrtrichtung: None,
        }));
        assert_eq!(
            zustand
                .geschwindigkeit_status(&geschwindigkeit_name())
                .expect("Geschwindigkeits-Status vorhanden")
                .wert,
            5
        );

        zustand.modell_status(&Ereignis::Status(Status::Streckenabschnitt {
            name: streckenabschnitt_name(),
            fließend: true,
        }));
        assert_eq!(
            zustand
                .streckenabschnitt_status(&streckenabschnitt_name())
                .expect("Streckenabschnitt-Status vorhanden")
                .fließend,
            Fließend::Fließend
        );

        zustand.modell_status(&Ereignis::Status(Status::Kontakt {
            name: "Kontakt".to_owned(),
            level: Level::High,
        }));
        let kontakt_level = zustand
            .gleise
            .geraden
            .values()
            .find_map(|(gleis, _rectangle)| gleis.steuerung.as_ref()?.level)
            .expect("Kontakt-Level aktualisiert");
        assert_eq!(kontakt_level, Level::High);
    }

    #[test]
    fn laden_daten_enthalten_hardware_kopien() {
        let _sperre = sperre_pins();
        let (zustand, fehler) = lade(test_zustand(GERADE_ID));
        assert!(fehler.is_empty(), "{fehler:?}");

        let daten = zustand.laden_daten();
        assert_eq!(daten.geschwindigkeiten.len(), 1);
        assert_eq!(
            daten.geschwindigkeiten.first().expect("Geschwindigkeit vorhanden").0,
            geschwindigkeit_name()
        );
        assert_eq!(daten.streckenabschnitte.len(), 1);
        assert_eq!(
            daten.streckenabschnitte.first().expect("Streckenabschnitt vorhanden").0,
            streckenabschnitt_name()
        );
        assert!(matches!(
            daten.gleis_steuerungen.as_slice(),
            [AnyIdSteuerungSerialisiert::Gerade(_, Some(kontakt))]
                if kontakt.name.0 == "Kontakt"
        ));
    }

    #[test]
    fn plan_roundtrip_ids() {
        let _sperre = sperre_pins();
        let (zustand, fehler) = lade(test_zustand(GERADE_ID));
        assert!(fehler.is_empty(), "{fehler:?}");

        let gespeichert = zustand.serialisiere();
        let gleis_ids: Vec<_> = gespeichert.gleise.geraden.keys().copied().collect();
        assert_eq!(gleis_ids.len(), 1, "Genau eine Gerade erwartet: {gleis_ids:?}");
        let gleis_id = gleis_ids.first().expect("Genau eine Gerade");
        let plan = gespeichert.pläne.get(&plan_name()).expect("Plan gespeichert");
        assert!(matches!(
            plan.aktionen.as_slice(),
            [
                AktionEnum::Geschwindigkeit(AktionGeschwindigkeit::Geschwindigkeit { geschwindigkeit, wert: 3 }),
                AktionEnum::Streckenabschnitt(AktionStreckenabschnitt::Strom { streckenabschnitt, fließend: _ }),
                AktionEnum::Warten(AktionWarten::WartenAuf { kontakt: KontaktId::Gerade(kontakt) }),
            ] if *geschwindigkeit == geschwindigkeit_name()
                && *streckenabschnitt == streckenabschnitt_name()
                && kontakt == gleis_id
        ));

        // Erneutes Laden der gespeicherten Daten liefert wieder einen gültigen Plan.
        drop(zustand);
        let (_neuer_zustand, neue_fehler) = lade(gespeichert);
        assert!(neue_fehler.is_empty(), "{neue_fehler:?}");
    }

    #[test]
    fn plan_unbekannte_id_ladefehler() {
        let _sperre = sperre_pins();
        let (zustand, fehler) = lade(test_zustand(GERADE_ID + 1));
        assert!(
            matches!(
                fehler.as_slice(),
                [LadenFehler::UnbekannteReferenz {
                    plan,
                    referenz: UnbekannteReferenz::Gleis { art: "Gerade", id },
                }] if *plan == plan_name() && *id == GERADE_ID + 1
            ),
            "{fehler:?}"
        );
        assert!(zustand.pläne.is_empty(), "Plan mit unbekannter Referenz wird übersprungen.");
    }
}
