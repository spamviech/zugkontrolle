//! speichern und laden Methode für [`Gleise`].

use std::{collections::HashMap, fs, io, path::Path, sync::mpsc::Sender};

use bincode_next::{
    self,
    config::{
        BincodeLegacyFormat, Configuration, FingerprintDisabled, Fixint, LittleEndian, LsbFirst,
        NoLimit, SkipBitPacking, legacy,
    },
    error,
    serde::{decode_from_slice, encode_into_std_write},
};
use nonempty::NonEmpty;
use rstar::primitives::{GeomWithData, Rectangle};
use serde::{Deserialize, de::DeserializeOwned};
use zugkontrolle_anschluss::{
    Lager,
    de_serialisieren::{Anschlüsse, Ergebnis, Reserviere, Serialisiere},
    pcf8574,
    pin::{self, input},
};
use zugkontrolle_gleis::{
    gerade::Gerade,
    id::{AnyDefinitionId, AnyGleisDefinitionId, DefinitionId},
    kreuzung::Kreuzung,
    kurve::Kurve,
    steuerung::{
        aktualisieren::{Aktualisieren, MitSteuerung, SomeAktualisierenSender},
        geschwindigkeit::{
            self, Geschwindigkeit, LeiterVariante, Mittelleiter, MittelleiterSerialisiert,
            Zweileiter, ZweileiterSerialisiert,
        },
        plan::{self, IdsSerialisieren, LaufzeitIds, SerialisiertIds, Übersetzen},
        streckenabschnitt::{self, Streckenabschnitt},
    },
    weiche::{
        dreiwege::DreiwegeWeiche, gerade::Weiche, kurve::KurvenWeiche, s_kurve::SKurvenWeiche,
    },
    zugtyp::{DefinitionMap, Zugtyp},
};
use zugkontrolle_id::{GleisId, eindeutig::KeineIdVerfügbar};
use zugkontrolle_typen::{Zeichnen, mm::Spurweite};

use crate::{
    Fehler, Gleise,
    daten::{
        GleisMap, GleiseDaten, RStern, RSternEintrag, Zustand,
        v2::{self, geschwindigkeit::BekannterZugtyp},
        v3,
        v4::{self, GleisSerialisiert, GleiseDatenSerialisiert, plan::PlanKonvertierenFehler},
        v6::{ZugtypSerialisiert, ZustandSerialisiert},
    },
};

/// [`bincode`]-Optionen, bei denen trailing bytes abgelehnt werden.
///
/// Im Gegensatz zu [`DefaultOptions`] verwendet [die Standard-Funktion](bincode::deserialize)
/// fixint-encoding. <https://docs.rs/bincode/1.3.3/bincode/config/index.html#options-struct-vs-bincode-functions>.
const BINCODE_OPTIONS: Configuration<
    LittleEndian,
    Fixint,
    NoLimit,
    SkipBitPacking,
    LsbFirst,
    FingerprintDisabled,
    BincodeLegacyFormat,
> = legacy().with_fixed_int_encoding();

/// Fehler beim deserialisieren mit bincode.
#[derive(Debug)]
pub enum DecodeError {
    /// Fehler beim deserialisieren.
    Decode(error::DecodeError),
    /// Nicht alle Bytes wurden gelesen.
    TrailingBytes(usize),
}

impl From<error::DecodeError> for DecodeError {
    fn from(value: error::DecodeError) -> Self {
        DecodeError::Decode(value)
    }
}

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
    arg: &<Ss as Reserviere<S>>::MoveArg,
) -> (GleisMap<T>, Vec<RSternEintrag>, Anschlüsse)
where
    T: 'static + MitSteuerung<Steuerung = Option<S>, Serialisiert = Option<Ss>>,
    S: Serialisiere<Ss>,
    Ss: Reserviere<S, RefArg = (), MutRefArg = ()>,
    <Ss as Reserviere<S>>::MoveArg: Clone,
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
                arg.clone(),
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

impl GleiseDatenSerialisiert {
    /// Reserviere alle benötigten Anschlüsse.
    #[must_use]
    fn reserviere<Nachricht>(
        self,
        zugtyp: &Zugtyp,
        lager: &mut Lager,
        anschlüsse: Anschlüsse,
        bekannte_ids: &mut IdMaps,
        laden_fehler: &mut Vec<LadenFehler>,
        sender: &Sender<Nachricht>,
    ) -> (GleiseDaten, Anschlüsse)
    where
        Nachricht: 'static + From<Aktualisieren> + Send,
    {
        let GleiseDatenSerialisiert {
            geraden,
            kurven,
            weichen,
            dreiwege_weichen,
            kurven_weichen,
            s_kurven_weichen,
            kreuzungen,
        } = self;
        let aktualisieren_sender = SomeAktualisierenSender::from((sender.clone(), Nachricht::from));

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
                    &aktualisieren_sender,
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
}

impl From<&Zugtyp> for ZugtypSerialisiert {
    /// Erzeuge eine serialisierbare Darstellung eines [`Zugtyp`].
    fn from(zugtyp: &Zugtyp) -> ZugtypSerialisiert {
        let Zugtyp {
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
        } = zugtyp;
        let leiter = leiter.to_string();
        /// Erzeuge eine serialisierbare Darstellung für die [`DefinitionMaps`](DefinitionMap).
        macro_rules! erzeuge_zugtyp_maps {
            ($($gleise: ident),* $(,)?) => {$(
                let $gleise = $gleise.into_iter().map(|(id, gleis)| (id.repräsentation(), gleis.clone())).collect();
            )*};
        }
        erzeuge_zugtyp_maps!(
            geraden,
            kurven,
            weichen,
            dreiwege_weichen,
            kurven_weichen,
            s_kurven_weichen,
            kreuzungen,
        );
        ZugtypSerialisiert {
            name: name.clone(),
            leiter,
            spurweite: *spurweite,
            geraden,
            kurven,
            weichen,
            dreiwege_weichen,
            kurven_weichen,
            s_kurven_weichen,
            kreuzungen,
            pwm_frequenz: *pwm_frequenz,
            verhältnis_fahrspannung_überspannung: *verhältnis_fahrspannung_überspannung,
            stopp_zeit: *stopp_zeit,
            umdrehen_zeit: *umdrehen_zeit,
            schalten_zeit: *schalten_zeit,
        }
    }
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

impl ZugtypSerialisiert {
    /// Erzeuge die Laufzeit-Darstellung für einen [`Zugtyp`].
    fn reserviere(self) -> Result<(Zugtyp, DefinitionIdMaps), ZugtypDeserialisierenFehler> {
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
        } = self;
        let leiter_variante = LeiterVariante::try_from(leiter)
            .map_err(ZugtypDeserialisierenFehler::FalscherLeiter)?;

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
}

impl Zustand {
    /// Erzeuge eine Serialisierbare Repräsentation.
    pub(crate) fn serialisiere(&self) -> ZustandSerialisiert {
        let Zustand { zugtyp, geschwindigkeiten, streckenabschnitte, gleise, pläne, .. } = self;
        /// Serialisiere das erste Argument, klone alle folgenden.
        macro_rules! serialisiere_head_clone_tail {
            ($head: ident $(, $tail: ident)* $(,)?) => {
                ($head.serialisiere() $(, $tail.clone())*)
            };
        }
        /// Erzeuge eine serialisierbare Darstellung für die jeweiligen [`HashMaps`](HashMap).
        macro_rules! serialisiere_maps {
            ($(($($matching: ident),*): $map: ident - $serialize_id: ident),* $(,)?) => {$(
                #[expect(clippy::allow_attributes, reason = "unused_parens nur bei Aufruf mit einem einzelnen Argument.")]
                #[allow(unused_parens, reason = "Aufruf mit einem einzelnen Argument.")]
                let $map = $map
                    .iter()
                    .map(|(id, ($($matching),*))| (id.$serialize_id(), serialisiere_head_clone_tail!($($matching),*)))
                    .collect();
            )*};
        }
        serialisiere_maps!(
            (geschwindigkeit): geschwindigkeiten - clone,
            (streckenabschnitt, geschwindigkeit): streckenabschnitte - clone,
        );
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

    /// Gebe alle im [`Zustand`] verwendeten [`Anschlüsse`] zurück.
    fn anschlüsse_ausgeben(&mut self) -> Anschlüsse {
        let Zustand { zugtyp: _, geschwindigkeiten, streckenabschnitte, gleise, .. } = self;
        let GleiseDaten {
            geraden,
            kurven,
            weichen,
            dreiwege_weichen,
            kurven_weichen,
            s_kurven_weichen,
            kreuzungen,
            rstern: _,
        } = gleise;
        let mut anschlüsse = Anschlüsse::default();
        /// Gebe das erste Argument zurück.
        macro_rules! head {
            ($head:ident $(, $tail:ident)* $(,)?) => {
                $head
            };
        }
        /// Sammle alle Anschlüsse in den [`HashMaps`](HashMap),
        /// mit den entsprechenden `$matching`-pattern für die Werte.
        ///
        /// Auf das erste pattern-argument wird [`Serialisiere::anschlüsse`] aufgerufen.
        macro_rules! collect_anschlüsse {
            (($($matching: ident),+) : $map: ident) => {
                #[expect(clippy::allow_attributes, reason = "unused_parens")]
                #[allow(unused_parens, reason = "Aufruf mit einem einzelnen Argument.")]
                for (_id, ($($matching),+)) in $map.drain() {
                    anschlüsse.anhängen(head!($($matching),+).anschlüsse());
                }
            };
        }
        collect_anschlüsse!((geschwindigkeit): geschwindigkeiten);
        collect_anschlüsse!((streckenabschnitt, _geschwindigkeit): streckenabschnitte);
        collect_anschlüsse!((gerade, _streckenabschnitt): geraden);
        collect_anschlüsse!((kurve, _streckenabschnitt): kurven);
        collect_anschlüsse!((weiche, _streckenabschnitt): weichen);
        collect_anschlüsse!((dreiwege_weiche, _streckenabschnitt): dreiwege_weichen);
        collect_anschlüsse!((kurven_weiche, _streckenabschnitt): kurven_weichen);
        collect_anschlüsse!((s_kurven_weiche, _streckenabschnitt): s_kurven_weichen);
        collect_anschlüsse!((kreuzung, _streckenabschnitt): kreuzungen);
        anschlüsse
    }
}

/// Ersetze die gespeicherten Verweise eines Plans durch die Ids der geladenen Steuerungen.
struct IdÜbersetzer<'t> {
    /// Die geladenen [`GleisIds`](GleisId).
    ids: &'t IdMaps,
    /// Die geladenen Geschwindigkeiten.
    geschwindigkeiten: &'t HashMap<geschwindigkeit::Name, Geschwindigkeit>,
    /// Die geladenen Streckenabschnitte.
    streckenabschnitte:
        &'t HashMap<streckenabschnitt::Name, (Streckenabschnitt, Option<geschwindigkeit::Name>)>,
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

impl ZustandSerialisiert {
    /// Reserviere alle benötigten Anschlüsse.
    fn reserviere<Nachricht: 'static + From<Aktualisieren> + Send>(
        self,
        lager: &mut Lager,
        anschlüsse: Anschlüsse,
        sender: &Sender<Nachricht>,
    ) -> Result<(Zustand, Vec<LadenFehler>), ZugtypDeserialisierenFehler> {
        let ZustandSerialisiert { zugtyp, geschwindigkeiten, streckenabschnitte, gleise, pläne } =
            self;

        let (zugtyp, bekannte_definition_ids) = zugtyp.reserviere()?;

        let mut bekannte_ids = IdMaps { definitionen: bekannte_definition_ids, ..IdMaps::neu() };

        let mut laden_fehler: Vec<LadenFehler> = Vec::new();

        /// Reserviere die benötigten Anschlüsse für die übergebenen [`HashMaps`](HashMap).
        macro_rules! reserviere_maps {
            ($anschlüsse: ident => $($elemente: ident $(, $extra_info: ident)?);* $(;)? ) => {$(
                #[expect(clippy::allow_attributes, reason = "unused_parens")]
                #[allow(unused_parens, reason = "Aufruf mit einem einzelnen Argument.")]
                let ($elemente, $anschlüsse) = $elemente.into_iter().fold(
                    (HashMap::new(), $anschlüsse),
                    |(mut elemente, anschlüsse), (name, (serialisiert $(, $extra_info)?))| {
                        let ergebnis = serialisiert.reserviere(lager, anschlüsse, (), &(), &mut ());
                        let (anschluss, fehler, anschlüsse) = match ergebnis {
                            Ergebnis::Wert { anschluss, anschlüsse } => {
                                (Some(anschluss), None, anschlüsse)
                            },
                            Ergebnis::WertMitWarnungen { anschluss, fehler, anschlüsse } => {
                                (Some(anschluss), Some(fehler), anschlüsse)
                            },
                            Ergebnis::Fehler { fehler, anschlüsse } => {
                                (None, Some(fehler), anschlüsse)
                            },
                        };
                        if let Some(anschluss) = anschluss {
                            // Name ist eindeutig, da die serialisierte Struktur ebenfalls eine HashMap war.
                            let _ = elemente.insert(name, (anschluss $(, $extra_info.clone())?));
                        }
                        if let Some(fehler) = fehler {
                            laden_fehler.extend(fehler.map(LadenFehler::from));
                        }
                        (elemente, anschlüsse)
                    },
                );
            )*};
        }

        reserviere_maps!(
            anschlüsse =>
            geschwindigkeiten;
            streckenabschnitte, geschwindigkeit;
        );
        let (gleise, _anschlüsse) = gleise.reserviere(
            &zugtyp,
            lager,
            anschlüsse,
            &mut bekannte_ids,
            &mut laden_fehler,
            sender,
        );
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

        let geschwindigkeits_status = geschwindigkeiten
            .iter()
            .map(|(name, geschwindigkeit)| {
                let serialisiert = geschwindigkeit.serialisiere();
                (
                    name.clone(),
                    zugkontrolle_gleis::steuerung::status::GeschwindigkeitStatus::neu(
                        serialisiert,
                        geschwindigkeit.aktuelle_geschwindigkeit(),
                        geschwindigkeit.aktuelle_fahrtrichtung(),
                    ),
                )
            })
            .collect();
        let streckenabschnitt_status = streckenabschnitte
            .iter()
            .map(|(name, (streckenabschnitt, _))| {
                (
                    name.clone(),
                    zugkontrolle_gleis::steuerung::status::StreckenabschnittStatus::neu(
                        streckenabschnitt.serialisiere(),
                        streckenabschnitt.fließend(),
                    ),
                )
            })
            .collect();
        let zustand = Zustand {
            zugtyp,
            geschwindigkeiten,
            geschwindigkeits_status,
            streckenabschnitte,
            streckenabschnitt_status,
            weichen_status: HashMap::new(),
            kontakt_status: HashMap::new(),
            gleise,
            pläne,
        };
        Ok((zustand, laden_fehler))
    }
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
    ) -> Result<(), NonEmpty<LadenFehler>>
    where
        AktualisierenNachricht: 'static + From<Aktualisieren> + Send,
    {
        // aktuellen Zustand zurücksetzen, bisherige Anschlüsse sammeln
        self.erzwinge_neuzeichnen();
        let anschlüsse = self.zustand.anschlüsse_ausgeben();

        // pivot, skalieren, modus, letzte_maus_position, letzte_canvas_größe nicht anpassen

        // lese & parse Datei
        let content = fs::read(pfad).map_err(|fehler| NonEmpty::singleton(fehler.into()))?;
        let slice = content.as_slice();
        let mut id_fehler = Vec::new();
        let zustand_serialisiert: ZustandSerialisiert = deserialize(slice)
            .or_else(
                #[expect(clippy::result_large_err, reason = "Viele Fehlerquellen.")]
                |aktuell| match deserialisiere_v4::<Mittelleiter, MittelleiterSerialisiert>(
                    slice,
                    &mut id_fehler,
                ) {
                    Ok(mittelleiter) => ZustandSerialisiert::try_from(mittelleiter)
                        .map_err(LadenFehler::PlanKonvertieren),
                    Err(mittelleiter) => {
                        match deserialisiere_v4::<Zweileiter, ZweileiterSerialisiert>(
                            slice,
                            &mut id_fehler,
                        ) {
                            Ok(zweileiter) => ZustandSerialisiert::try_from(zweileiter)
                                .map_err(LadenFehler::PlanKonvertieren),
                            Err(zweileiter) => Err(LadenFehler::BincodeDeserialisieren {
                                aktuell,
                                mittelleiter,
                                zweileiter,
                            }),
                        }
                    },
                },
            )
            .map_err(NonEmpty::singleton)?;

        // reserviere Anschlüsse
        let (zustand, reservieren_fehler) = zustand_serialisiert
            .reserviere(lager, anschlüsse, &self.sender)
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

/// Deserialisiere einen beliebigen Typ aus einem slice.
fn deserialize<T: DeserializeOwned>(slice: &[u8]) -> Result<T, DecodeError> {
    let (decoded, bytes): (T, usize) = decode_from_slice(slice, BINCODE_OPTIONS)?;
    #[expect(clippy::arithmetic_side_effects, reason = "bytes at maximum length of the slice")]
    let trailing_bytes = slice.len() - bytes;
    if trailing_bytes > 0 { Err(DecodeError::TrailingBytes(trailing_bytes)) } else { Ok(decoded) }
}

/// Fehler beim Deserialisieren (laden) gespeicherter Daten im [`v4`] (oder früher) Format.
#[derive(Debug)]
pub enum V4DeserialisierenFehler {
    /// (siehe [`LadenFehler::UnbekannterZugtyp`]).
    UnbekannterZugtyp {
        /// Der gespeicherte Zugtyp.
        zugtyp: String,
        /// Der Name des aktuellen Leiters.
        leiter: &'static str,
    },
    /// (siehe [`LadenFehler::BincodeDeserialisieren`]).
    BincodeDeserialisieren {
        /// Fehler beim Deserialisieren nach Version-4 Speicherformat.
        v4: DecodeError,
        /// Fehler beim Deserialisieren nach Version-3 Speicherformat.
        v3: DecodeError,
        /// Fehler beim Deserialisieren nach Version-2 Speicherformat.
        v2: DecodeError,
    },
}

/// Hilfsfunktion zum Deserialisieren von Version-4 (oder älter) Speicherformat.
fn deserialisiere_v4<L, S>(
    slice: &[u8],
    id_fehler: &mut Vec<KeineIdVerfügbar>,
) -> Result<v4::ZustandSerialisiert<L, S>, V4DeserialisierenFehler>
where
    L: 'static + v4::geschwindigkeit::Leiter + BekannterZugtyp,
    for<'de> <L as v4::geschwindigkeit::Leiter>::VerhältnisFahrspannungÜberspannung:
        Deserialize<'de>,
    for<'de> <L as v4::geschwindigkeit::Leiter>::UmdrehenZeit: Deserialize<'de>,
    for<'de> <L as v4::geschwindigkeit::Leiter>::Fahrtrichtung: Deserialize<'de>,
    for<'de> <L as BekannterZugtyp>::V2: Deserialize<'de>,
    for<'de> S: From<<L as BekannterZugtyp>::V2> + Deserialize<'de>,
{
    match deserialize::<v4::ZustandSerialisiert<L, S>>(slice) {
        Ok(v4) => Ok(v4),
        Err(v4) => match deserialize::<v3::ZustandSerialisiert<L, S>>(slice) {
            Ok(v3) => Ok(v3.v4(id_fehler)),
            Err(v3) => match deserialize::<v2::GleiseVecs<<L as BekannterZugtyp>::V2>>(slice) {
                Ok(v2) => match v3::ZustandSerialisiert::try_from(v2) {
                    Ok(v3_from_v2) => Ok(v3_from_v2.v4(id_fehler)),
                    Err(fehler) => Err(fehler),
                },
                Err(v2) => Err(V4DeserialisierenFehler::BincodeDeserialisieren { v4, v3, v2 }),
            },
        },
    }
}

#[cfg(test)]
mod test {
    use std::{
        collections::HashMap,
        sync::{
            Mutex, MutexGuard, PoisonError,
            mpsc::{Sender, channel},
        },
        time::Duration,
    };

    use nonempty::NonEmpty;
    use zugkontrolle_anschluss::{
        InputSerialisiert, Lager, OutputSerialisiert,
        de_serialisieren::Anschlüsse,
        polarität::{Fließend, Polarität},
        trigger::Trigger,
    };
    use zugkontrolle_argumente::I2cSettings;
    use zugkontrolle_gleis::{
        gerade::GeradeUnit,
        id::AnyId,
        modell::{Ereignis, Status},
        steuerung::{
            aktualisieren::Aktualisieren,
            geschwindigkeit::{self, GeschwindigkeitSerialisiert, MittelleiterSerialisiert},
            kontakt::{self, KontaktSerialisiert},
            plan::{
                self, AktionEnum, AktionGeschwindigkeit, AktionStreckenabschnitt, AktionWarten,
                KontaktId, PlanEnum, PlanSerialisiert,
            },
            streckenabschnitt::{self, StreckenabschnittSerialisiert},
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
    use crate::daten::{
        VerknüpfenFehler, Zustand,
        v4::{GleisSerialisiert, GleiseDatenSerialisiert},
        v6::{ZugtypSerialisiert, ZustandSerialisiert},
    };

    /// Eine Nachricht, die nur das Aktualisieren des Zustands signalisiert.
    #[derive(Debug)]
    struct TestNachricht;

    impl From<Aktualisieren> for TestNachricht {
        fn from(_aktualisieren: Aktualisieren) -> Self {
            TestNachricht
        }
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
    fn lade(
        serialisiert: ZustandSerialisiert,
        sender: &Sender<TestNachricht>,
    ) -> (Zustand, Vec<LadenFehler>) {
        serialisiert
            .reserviere(&mut test_lager(), Anschlüsse::default(), sender)
            .expect("Zugtyp gültig")
    }

    #[test]
    fn status_ereignis_aktualisiert_kopie() {
        let _sperre = sperre_pins();
        let (sender, _empfänger) = channel();
        let (mut zustand, fehler) = lade(test_zustand(GERADE_ID), &sender);
        assert!(fehler.is_empty(), "{fehler:?}");

        zustand.modell_status(&Ereignis::Status(Status::Geschwindigkeit {
            name: geschwindigkeit_name(),
            wert: 5,
            fahrtrichtung: None,
        }));
        assert_eq!(
            zustand
                .geschwindigkeits_status
                .get(&geschwindigkeit_name())
                .expect("Geschwindigkeitsstatus vorhanden")
                .wert,
            5
        );

        zustand.modell_status(&Ereignis::Status(Status::Streckenabschnitt {
            name: streckenabschnitt_name(),
            fließend: true,
        }));
        assert_eq!(
            zustand
                .streckenabschnitt_status
                .get(&streckenabschnitt_name())
                .expect("Streckenabschnittstatus vorhanden")
                .fließend,
            Fließend::Fließend
        );
    }

    #[test]
    fn plan_roundtrip_ids() {
        let _sperre = sperre_pins();
        let (sender, _empfänger) = channel();
        let (zustand, fehler) = lade(test_zustand(GERADE_ID), &sender);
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
        let (_neuer_zustand, neue_fehler) = lade(gespeichert, &sender);
        assert!(neue_fehler.is_empty(), "{neue_fehler:?}");
    }

    #[test]
    fn plan_unbekannte_id_ladefehler() {
        let _sperre = sperre_pins();
        let (sender, _empfänger) = channel();
        let (zustand, fehler) = lade(test_zustand(GERADE_ID + 1), &sender);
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

    #[test]
    fn verknüpfe_findet_handles() {
        let _sperre = sperre_pins();
        let (sender, _empfänger) = channel();
        let (mut zustand, fehler) = lade(test_zustand(GERADE_ID), &sender);
        assert!(fehler.is_empty(), "{fehler:?}");

        let plan = zustand.verknüpfe_plan(&plan_name(), &sender).expect("Plan verknüpfbar");
        assert_eq!(plan.aktionen.len(), 3);
        assert!(matches!(
            zustand.verknüpfe_plan(&plan::Name("Unbekannt".into()), &sender),
            Err(VerknüpfenFehler::PlanNichtGefunden(_))
        ));

        // Gleis entfernt.
        let plan_id = zustand.pläne.get(&plan_name()).expect("Plan bekannt").clone();
        let gleis = match plan_id.aktionen.last() {
            Some(AktionEnum::Warten(AktionWarten::WartenAuf {
                kontakt: KontaktId::Gerade(gleis),
            })) => Some(gleis.clone()),
            _ => None,
        }
        .expect("Warten-Aktion auf Kontakt einer Gerade erwartet");
        let _gleis = zustand.entfernen(AnyId::from(gleis)).expect("Gleis entfernen");
        assert!(matches!(
            zustand.verknüpfe(&plan_id, &sender),
            Err(VerknüpfenFehler::GleisNichtGefunden(_))
        ));

        // Streckenabschnitt entfernt.
        let _streckenabschnitt = zustand
            .streckenabschnitt_entfernen(&streckenabschnitt_name())
            .expect("Streckenabschnitt entfernen");
        assert!(matches!(
            zustand.verknüpfe(&plan_id, &sender),
            Err(VerknüpfenFehler::StreckenabschnittNichtGefunden(_))
        ));

        // Geschwindigkeit entfernt.
        let _geschwindigkeit = zustand
            .geschwindigkeit_entfernen(&geschwindigkeit_name())
            .expect("Geschwindigkeit entfernen");
        assert!(matches!(
            zustand.verknüpfe(&plan_id, &sender),
            Err(VerknüpfenFehler::GeschwindigkeitNichtGefunden(_))
        ));
    }
}
