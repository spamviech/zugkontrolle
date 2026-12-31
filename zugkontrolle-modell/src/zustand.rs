//! Daten und geometrische Grundlagen des Anlagenzustands.

use std::{
    any::{TypeId, type_name},
    collections::HashMap,
    fmt::Debug,
};

use nonempty::nonempty;
use rstar::{
    RTree, RTreeObject as _,
    primitives::{GeomWithData, Rectangle},
};
use serde::{Deserialize, Serialize};
use zugkontrolle_anschluss::{
    Fehler, Lager,
    de_serialisieren::{Anschlüsse, Ergebnis, Reserviere, Serialisiere},
};
use zugkontrolle_gleis::{
    id::{AnyGleisDefinitionId, AnyId, DefinitionId, erzeuge_any_enum, mit_any_id},
    steuerung::{aktualisieren::MitSteuerung, streckenabschnitt},
    zugtyp::Zugtyp,
};
use zugkontrolle_typen::{
    Zeichnen,
    canvas::Position,
    nachschlagen::Nachschlagen as _,
    rechteck::Rechteck,
    skalar::Skalar,
    vektor::Vektor,
    verbindung::{self, Verbindung},
};

pub mod de_serialisieren;
pub mod ids;
pub mod v2;
pub mod v3;
pub mod v4;
pub mod v6;
pub mod zugtyp;

/// Definition, Steuerung und Position eines Gleises.
#[derive(zugkontrolle_macros::Debug, zugkontrolle_macros::Clone)]
#[zugkontrolle_debug(<T as MitSteuerung>::Steuerung: Debug)]
#[zugkontrolle_clone(<T as MitSteuerung>::Steuerung: Clone)]
#[zugkontrolle_clone(<T as MitSteuerung>::SelfUnit: Clone)]
pub struct Gleis<T: MitSteuerung>
where
    <T as MitSteuerung>::SelfUnit: 'static,
{
    /// Die Definition des Gleises.
    pub definition: DefinitionId<T>,
    /// Die Steuerung des Gleises.
    pub steuerung: <T as MitSteuerung>::Steuerung,
    /// Die Position des Gleises auf der Anlage.
    pub position: Position,
    /// Der zugeordnete Streckenabschnitt.
    pub streckenabschnitt: Option<streckenabschnitt::Name>,
}

erzeuge_any_enum! {
    (pub) AnyGleis,
    "Ein beliebiges Gleis.",
    [Debug, Clone],
    (Gleis<[]>),
}

/// Serialisierte Definition, Steuerung und Position eines Gleises.
#[derive(zugkontrolle_macros::Debug, zugkontrolle_macros::Clone, Serialize, Deserialize)]
#[zugkontrolle_debug(<T as MitSteuerung>::Serialisiert: Debug)]
#[zugkontrolle_clone(<T as MitSteuerung>::Serialisiert: Clone)]
#[serde(bound(
    serialize = "T: MitSteuerung, <T as MitSteuerung>::Serialisiert: Serialize",
    deserialize = "T: MitSteuerung, <T as MitSteuerung>::Serialisiert: Deserialize<'de>",
))]
pub struct GleisSerialisiert<T: MitSteuerung> {
    /// Die gespeicherte Id der Definition.
    pub definition: zugkontrolle_id::Repräsentation,
    /// Die serialisierte Steuerung des Gleises.
    pub steuerung: <T as MitSteuerung>::Serialisiert,
    /// Die Position des Gleises auf der Anlage.
    pub position: Position,
    /// Der zugeordnete Streckenabschnitt.
    pub streckenabschnitt: Option<streckenabschnitt::Name>,
}

impl<T: MitSteuerung> Serialisiere<GleisSerialisiert<T>> for Gleis<T> {
    fn serialisiere(&self) -> GleisSerialisiert<T> {
        GleisSerialisiert {
            definition: self.definition.repräsentation(),
            position: self.position.clone(),
            steuerung: T::serialisiere_kopie(&self.steuerung),
            streckenabschnitt: self.streckenabschnitt.clone(),
        }
    }

    fn anschlüsse(self) -> Anschlüsse {
        Anschlüsse::default()
    }
}

impl<T: 'static + MitSteuerung> Reserviere<Gleis<T>> for GleisSerialisiert<T> {
    type MoveArg = ();
    type MutRefArg = ();
    type RefArg = HashMap<zugkontrolle_id::Repräsentation, DefinitionId<T>>;

    fn reserviere(
        self,
        _lager: &mut Lager,
        anschlüsse: Anschlüsse,
        _move_arg: Self::MoveArg,
        ref_arg: &Self::RefArg,
        _mut_ref_arg: &mut Self::MutRefArg,
    ) -> Ergebnis<Gleis<T>> {
        let GleisSerialisiert {
            definition,
            position,
            steuerung: steuerung_serialisiert,
            streckenabschnitt,
        } = self;
        let Some(id) = ref_arg.get(&definition) else {
            return Ergebnis::Fehler {
                fehler: nonempty![Fehler::UnbekannteGespeicherteDefinition {
                    id: definition,
                    type_id: TypeId::of::<T>(),
                    type_name: type_name::<T>()
                }],
                anschlüsse,
            };
        };
        let steuerung = T::kopie_von_serialisiert(&steuerung_serialisiert);
        Ergebnis::Wert {
            anschluss: Gleis { definition: id.clone(), position, steuerung, streckenabschnitt },
            anschlüsse,
        }
    }
}

/// Ein Gleis mit seiner Position und dem zugehörigen umschließenden Rechteck.
pub type RSternEintrag = GeomWithData<Rectangle<Vektor>, (AnyGleisDefinitionId, Position)>;

/// Alle Gleise und ihre Positionen, optimiert für die örtliche Suche.
pub type RStern = RTree<RSternEintrag>;

/// Wie weit dürfen Verbindungen voneinander entfernt sein,
/// bevor sie nicht mehr als überlappend angesehen werden.
const ÜBERLAPPENDE_VERBINDUNG_GENAUIGKEIT: Skalar = Skalar(5.);

/// Alle Verbindungen in der Nähe der übergebenen Position im zugehörigen [`RStern`].
/// Der erste Rückgabewert sind alle [`Verbindungen`](Verbindung) in der Nähe,
/// der zweite, ob eine Verbindung eines gehaltenen Gleises darunter war.
#[must_use]
pub fn überlappende_verbindungen<'t>(
    rstern: &'t RStern,
    zugtyp: &'t Zugtyp,
    verbindung: &'t Verbindung,
    eigene_id: Option<&'t AnyId>,
    ist_gehalten: impl 't + Fn(AnyId) -> bool,
) -> (Vec<Verbindung>, bool) {
    let vektor_genauigkeit =
        Vektor { x: ÜBERLAPPENDE_VERBINDUNG_GENAUIGKEIT, y: ÜBERLAPPENDE_VERBINDUNG_GENAUIGKEIT };
    #[expect(
        clippy::arithmetic_side_effects,
        reason = "Wie f32: Schlimmstenfalls kommt es zu Genauigkeits-Problemen"
    )]
    let kandidaten_rechteck = Rechteck {
        ecke_a: verbindung.position + vektor_genauigkeit,
        ecke_b: verbindung.position - vektor_genauigkeit,
    };
    let kandidaten =
        rstern.locate_in_envelope_intersecting(Rectangle::from(kandidaten_rechteck).envelope());
    let mut gehalten = false;
    let überlappend = kandidaten.flat_map(|kandidat| {
        /// Erhalte alle Verbindungen für eine Definition.
        fn alle_verbindungen<T, Name>(definition: &T) -> Vec<Verbindung>
        where
            T: verbindung::Nachschlagen<Name>,
        {
            definition.referenzen().into_iter().map(|(_name, verbindung)| *verbindung).collect()
        }

        let (kandidat_ids, position) = &kandidat.data;
        let mut überlappend = Vec::new();

        /// Hilfs-Makro für [`mit_any_id`]:
        /// Erhalte alle Verbindungen für die `kandidat_id` und ob sie aktuell gehalten ist.
        macro_rules! erhalte_alle_verbindungen {
            ($definitionen:expr, $gleis_id:expr, $definition_id:expr) => {{
                let kandidat_id = AnyId::from($gleis_id.clone());
                let nicht_eigene_id = Some(&kandidat_id) != eigene_id;
                nicht_eigene_id.then(|| {
                    $definitionen.get(&$definition_id).map(|definition| {
                        (
                            alle_verbindungen(&definition.verbindungen_an_position(
                                &(),
                                zugtyp.spurweite,
                                position.clone(),
                            )),
                            ist_gehalten(kandidat_id),
                        )
                    })
                })
            }};
        }

        let (kandidat_verbindungen, kandidat_ist_gehalten) = {
            mit_any_id!(
                {ref zugtyp},
                [AnyGleisDefinitionId => gleis_id, definition_id] &kandidat_ids
                => erhalte_alle_verbindungen!()
            )
        }
        .flatten()
        .unwrap_or((Vec::new(), false));
        for kandidat_verbindung in kandidat_verbindungen {
            #[expect(
                clippy::arithmetic_side_effects,
                reason = "Wie f32: Schlimmstenfalls kommt es zu Genauigkeits-Problemen"
            )]
            if (verbindung.position - kandidat_verbindung.position).länge()
                < ÜBERLAPPENDE_VERBINDUNG_GENAUIGKEIT
            {
                überlappend.push(kandidat_verbindung);
                gehalten |= kandidat_ist_gehalten;
            }
        }
        überlappend
    });
    (überlappend.collect(), gehalten)
}

/// Berechne die Einraste-Position für ein Gleis an der `position`.
/// Wenn eine Verbindung der Definition mit einer Verbindung aus dem [`RStern`]
/// überlappt, wird die Position so angepasst, dass die Verbindungen entgegengesetzt
/// an gleicher Position sind. Andernfalls bleibt die Position unverändert.
#[must_use]
pub fn einraste_position<U: Zeichnen<Z>, Z>(
    rstern: &RStern,
    zugtyp: &Zugtyp,
    definition: &U,
    id: Option<&AnyId>,
    z: &Z,
    position: Position,
) -> Position {
    let mut snap = None;
    let verbindungen = definition.verbindungen_an_position(z, zugtyp.spurweite, position.clone());
    verbindungen.für_alle(|verbindung_name, verbindung| {
        if snap.is_none() {
            let (überlappende, _gehalten) =
                überlappende_verbindungen(rstern, zugtyp, verbindung, id, |_gleis_id| false);
            snap =
                überlappende.into_iter().next().map(|überlappend| (verbindung_name, überlappend));
        }
    });
    snap.map_or(position, |(einrasten_name, einrasten_verbindung)| {
        Position::anliegend_position(
            definition,
            z,
            zugtyp.spurweite,
            &einrasten_name,
            einrasten_verbindung,
        )
    })
}

#[cfg(test)]
mod test {
    use std::collections::HashMap;

    use bincode_next::{
        config::legacy,
        serde::{decode_from_slice, encode_to_vec},
    };
    use rstar::primitives::{GeomWithData, Rectangle};
    use serde::Serialize;
    use zugkontrolle_anschluss::{
        Fehler, Lager,
        de_serialisieren::{Anschlüsse, Ergebnis, Reserviere as _, Serialisiere as _},
    };
    use zugkontrolle_argumente::I2cSettings;
    use zugkontrolle_gleis::{
        gerade::Gerade,
        id::AnyId,
        steuerung::{kontakt::KontaktSerialisiert, streckenabschnitt},
        zugtyp::Zugtyp,
    };
    use zugkontrolle_id::GleisId;
    use zugkontrolle_typen::{
        Zeichnen as _, canvas::Position, nachschlagen::Nachschlagen as _, skalar::Skalar,
        vektor::Vektor, winkel::Winkel,
    };

    use crate::zustand::{
        Gleis, GleisSerialisiert, RStern, einraste_position, überlappende_verbindungen,
    };

    /// Vergleichsdarstellung mit der bisherigen Reihenfolge der gespeicherten Felder.
    #[derive(Serialize)]
    struct BisherigesGleis {
        /// Gespeicherte Definitions-Id.
        definition: zugkontrolle_id::Repräsentation,
        /// Gespeicherte Kontaktsteuerung.
        steuerung: Option<KontaktSerialisiert>,
        /// Gespeicherte Position.
        position: Position,
        /// Zugeordneter Streckenabschnitt.
        streckenabschnitt: Option<streckenabschnitt::Name>,
    }

    #[test]
    fn gleis_serialisierung_behält_das_bisherige_format() {
        let position =
            Position { punkt: Vektor { x: Skalar(10.), y: Skalar(20.) }, winkel: Winkel(0.) };
        let streckenabschnitt = Some(streckenabschnitt::Name("Abschnitt".to_owned()));
        let neu = GleisSerialisiert::<Gerade> {
            definition: 17,
            steuerung: None,
            position: position.clone(),
            streckenabschnitt: streckenabschnitt.clone(),
        };
        let bisher =
            BisherigesGleis { definition: 17, steuerung: None, position, streckenabschnitt };
        let optionen = legacy().with_fixed_int_encoding();
        let bisher_bytes =
            encode_to_vec(&bisher, optionen).expect("Bisheriges Format serialisieren");
        let neu_bytes = encode_to_vec(&neu, optionen).expect("Gleis serialisieren");
        assert_eq!(neu_bytes, bisher_bytes);
        let (gelesen, länge): (GleisSerialisiert<Gerade>, usize) =
            decode_from_slice(&bisher_bytes, optionen).expect("Bisheriges Gleis lesen");
        assert_eq!(länge, bisher_bytes.len());
        assert_eq!(gelesen.definition, bisher.definition);
        assert_eq!(gelesen.position, bisher.position);
        assert_eq!(gelesen.streckenabschnitt, bisher.streckenabschnitt);
        assert!(gelesen.steuerung.is_none());
    }

    #[test]
    fn gleis_reservieren_übersetzt_definition_und_meldet_unbekannte_id() {
        let einstellungen =
            I2cSettings { i2c0_1: false, i2c3: false, i2c4: false, i2c5: false, i2c6: false };
        let mut lager = Lager::neu(einstellungen).expect("Lager erstellen");
        let zugtyp = Zugtyp::lego();
        let definition = zugtyp.geraden.keys().next().expect("Lego-Gerade").clone();
        let position =
            Position { punkt: Vektor { x: Skalar(10.), y: Skalar(20.) }, winkel: Winkel(0.) };
        let original = Gleis::<Gerade> {
            definition: definition.clone(),
            steuerung: None,
            position: position.clone(),
            streckenabschnitt: Some(streckenabschnitt::Name("Abschnitt".to_owned())),
        };
        let serialisiert = original.serialisiere();
        let bekannte = [(serialisiert.definition, definition.clone())].into_iter().collect();
        let geladen = serialisiert.clone().reserviere(
            &mut lager,
            Anschlüsse::default(),
            (),
            &bekannte,
            &mut (),
        );
        assert!(matches!(&geladen, Ergebnis::Wert { anschluss: _, anschlüsse: _ }));
        if let Ergebnis::Wert { anschluss, anschlüsse: _ } = geladen {
            assert_eq!(anschluss.definition, definition);
            assert_eq!(anschluss.position, position);
            assert_eq!(anschluss.streckenabschnitt, original.streckenabschnitt);
            assert!(anschluss.steuerung.is_none());
        }
        let unbekannt = serialisiert.reserviere(
            &mut lager,
            Anschlüsse::default(),
            (),
            &HashMap::new(),
            &mut (),
        );
        assert!(matches!(
            unbekannt,
            Ergebnis::Fehler { fehler, anschlüsse: _ }
                if matches!(fehler.head, Fehler::UnbekannteGespeicherteDefinition {
                    id: _, type_id: _, type_name: _,
                })
        ));
    }

    #[test]
    fn verbindungen_berücksichtigen_eigene_und_gehaltene_gleise() {
        let zugtyp = Zugtyp::lego();
        let (definition_id, definition) = zugtyp.geraden.iter().next().expect("Lego-Gerade");
        let gleis_id = GleisId::neu().expect("Gleis-Id verfügbar");
        let position =
            Position { punkt: Vektor { x: Skalar(0.), y: Skalar(0.) }, winkel: Winkel(0.) };
        let rechteck =
            Rectangle::from(definition.rechteck_an_position(&(), zugtyp.spurweite, &position));
        let mut rstern = RStern::new();
        rstern.insert(GeomWithData::new(
            rechteck,
            ((gleis_id.clone(), definition_id.clone()).into(), position.clone()),
        ));
        let verbindungen = definition.verbindungen_an_position(&(), zugtyp.spurweite, position);
        let mut verbindung = None;
        verbindungen.für_alle(|_name, wert| {
            verbindung = Some(*wert);
        });
        let verbindung = verbindung.expect("Gerade hat Verbindungen");
        let id = AnyId::from(gleis_id);
        let (überlappend, gehalten) =
            überlappende_verbindungen(&rstern, zugtyp, &verbindung, None, |kandidat| {
                kandidat == id
            });
        assert_eq!(überlappend.len(), 1);
        assert!(gehalten);
        let (ohne_eigene, eigene_gehalten) =
            überlappende_verbindungen(&rstern, zugtyp, &verbindung, Some(&id), |_kandidat| true);
        assert_eq!(ohne_eigene.len(), 0);
        assert!(!eigene_gehalten);
    }

    #[test]
    fn einrasten_ohne_nachbarn_ändert_position_nicht() {
        let zugtyp = Zugtyp::lego();
        let definition = zugtyp.geraden.values().next().expect("Lego-Gerade");
        let position =
            Position { punkt: Vektor { x: Skalar(10.), y: Skalar(20.) }, winkel: Winkel(0.) };
        let ergebnis =
            einraste_position(&RStern::new(), zugtyp, definition, None, &(), position.clone());
        assert_eq!(ergebnis, position);
    }
}
