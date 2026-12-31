//! Geometrische Grundlagen des Anlagenzustands.

use rstar::{
    RTree, RTreeObject as _,
    primitives::{GeomWithData, Rectangle},
};
use zugkontrolle_gleis::{
    id::{AnyGleisDefinitionId, AnyId, mit_any_id},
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
    use rstar::primitives::{GeomWithData, Rectangle};
    use zugkontrolle_gleis::{id::AnyId, zugtyp::Zugtyp};
    use zugkontrolle_id::GleisId;
    use zugkontrolle_typen::{
        Zeichnen as _, canvas::Position, nachschlagen::Nachschlagen as _, skalar::Skalar,
        vektor::Vektor, winkel::Winkel,
    };

    use crate::zustand::{RStern, einraste_position, überlappende_verbindungen};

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
