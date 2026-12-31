//! Darstellung des Gleiszustands.

use iced::{
    Color,
    widget::canvas::{
        Text,
        fill::{self, Fill},
        stroke::{self, Stroke},
    },
};
use log::error;
use zugkontrolle_anschluss::polarität::Fließend;
use zugkontrolle_gleis::{
    id::{AnyGleisDefinitionId, AnyId, mit_any_id},
    steuerung::aktualisieren::MitSteuerung,
    zugtyp::Zugtyp,
};
use zugkontrolle_id::GleisId;
use zugkontrolle_modell::zustand::{RStern, überlappende_verbindungen};
use zugkontrolle_typen::{
    Transparenz, Zeichnen,
    canvas::{Frame, Position, pfad},
    farbe::Farbe,
    mm::Spurweite,
    nachschlagen::Nachschlagen as _,
    skalar::Skalar,
    vektor::Vektor,
    verbindung::Verbindung,
    winkel::{self, Winkel},
};

use zugkontrolle_modell::zustand::{Anlage, GleiseDaten, StreckenabschnittMap};

use crate::{draw::bewege_an_position, knopf};

/// Färbe den Hintergrund eines Gleises.
fn fülle_gleis<T>(
    frame: &mut Frame<'_>,
    spurweite: Spurweite,
    definition: &<T as MitSteuerung>::SelfUnit,
    steuerung: &<T as MitSteuerung>::Steuerung,
    gleis_id: &GleisId<T>,
    transparent: impl Fn(AnyId, Fließend) -> Transparenz,
    streckenabschnitt: Option<(Farbe, Fließend)>,
) where
    AnyId: From<GleisId<T>>,
    T: MitSteuerung,
    <T as MitSteuerung>::SelfUnit: Zeichnen<<T as MitSteuerung>::Steuerung>,
{
    for (pfad, farbe, transparenz) in definition.fülle(steuerung, spurweite) {
        let farbe_alpha = match (farbe, streckenabschnitt) {
            (None, None) => None,
            (None, Some((farbe, fließend))) => Some((
                farbe,
                transparent(AnyId::from(gleis_id.clone()), fließend)
                    .kombiniere(transparenz)
                    .alpha(),
            )),
            (Some(farbe), None) => Some((farbe, 1.)),
            (Some(farbe), Some((_farbe, fließend))) => Some((
                farbe,
                transparent(AnyId::from(gleis_id.clone()), fließend)
                    .kombiniere(transparenz)
                    .alpha(),
            )),
        };
        if let Some((Farbe { rot, grün, blau }, alpha)) = farbe_alpha {
            frame.with_save(|frame| {
                let color = Color { r: rot, g: grün, b: blau, a: alpha };
                frame.fill(
                    &pfad,
                    Fill { style: fill::Style::Solid(color), rule: fill::Rule::EvenOdd },
                );
            });
        }
    }
}

/// Zeichne die Kontur eines Gleises.
fn zeichne_gleis<T>(
    frame: &mut Frame<'_>,
    spurweite: Spurweite,
    definition: &<T as MitSteuerung>::SelfUnit,
    steuerung: &<T as MitSteuerung>::Steuerung,
    gleis_id: &GleisId<T>,
    ist_gehalten: impl Fn(AnyId) -> bool,
    farbe: Farbe,
) where
    AnyId: From<GleisId<T>>,
    T: MitSteuerung,
    <T as MitSteuerung>::SelfUnit: Zeichnen<<T as MitSteuerung>::Steuerung>,
{
    for path in definition.zeichne(steuerung, spurweite) {
        frame.with_save(|frame| {
            let alpha =
                Transparenz::true_reduziert(ist_gehalten(AnyId::from(gleis_id.clone()))).alpha();
            frame.stroke(
                &path,
                Stroke {
                    style: stroke::Style::Solid(Color { a: alpha, ..Color::from(farbe) }),
                    width: 1.5,
                    ..Stroke::default()
                },
            );
        });
    }
}

#[expect(clippy::struct_excessive_bools, reason = "Internes struct")]
/// Hilfs-Typ für [`ist_gehalten_und_andere_verbindung`].
struct GehaltenVerbindung {
    /// Ist die `gleis_id` aktuell gehalten.
    gehalten: bool,
    /// Gibt es eine überlappende Verbindung.
    andere: bool,
    /// Gibt es eine entgegengesetzte, überlappende Verbindung.
    andere_entgegengesetzt: bool,
    /// Gibt es eine gehaltene überlappende Verbindung.
    andere_gehalten: bool,
}

/// Ist die `gleis_id` aktuell gehalten und gibt es im `rstern` Gleise mit überlappender Verbindung.
fn ist_gehalten_und_andere_verbindung(
    rstern: &RStern,
    zugtyp: &Zugtyp,
    ist_gehalten: impl Fn(AnyId) -> bool,
    gleis_id: &AnyId,
    verbindung: Verbindung,
) -> GehaltenVerbindung {
    let gehalten = ist_gehalten(gleis_id.clone());
    let (überlappende, andere_gehalten) =
        überlappende_verbindungen(rstern, zugtyp, &verbindung, Some(gleis_id), &ist_gehalten);
    let andere = !überlappende.is_empty();
    #[expect(
        clippy::arithmetic_side_effects,
        reason = "Wie f32: Schlimmstenfalls kommt es zu Genauigkeits-Problemen"
    )]
    let ist_entgegengesetzt = |überlappend: Verbindung| {
        (winkel::PI + verbindung.richtung - überlappend.richtung).normalisiert().abs() < Winkel(0.1)
    };
    let andere_entgegengesetzt = überlappende.into_iter().any(ist_entgegengesetzt);
    GehaltenVerbindung { gehalten, andere, andere_entgegengesetzt, andere_gehalten }
}

#[expect(clippy::too_many_arguments, reason = "Alle Argumente benötigt")]
/// Zeichne die Verbindungen eines Gleises.
fn zeichne_verbindungen<T>(
    frame: &mut Frame<'_>,
    rstern: &RStern,
    zugtyp: &Zugtyp,
    definition: &<T as MitSteuerung>::SelfUnit,
    steuerung: &<T as MitSteuerung>::Steuerung,
    gleis_id: &GleisId<T>,
    ist_gehalten: impl Fn(AnyId) -> bool,
    position: &Position,
) where
    AnyId: From<GleisId<T>>,
    T: MitSteuerung,
    <T as MitSteuerung>::SelfUnit: Zeichnen<<T as MitSteuerung>::Steuerung>,
{
    // zeichne Verbindungen
    definition.verbindungen(steuerung, zugtyp.spurweite).für_alle(|_name, &verbindung| {
        #[expect(
            clippy::arithmetic_side_effects,
            reason = "Wie f32: Schlimmstenfalls kommt es zu Genauigkeits-Problemen"
        )]
        let verbindung_an_position = Verbindung {
            position: position.transformation(verbindung.position),
            richtung: position.winkel + verbindung.richtung,
        };
        let GehaltenVerbindung { gehalten, andere_entgegengesetzt, andere, andere_gehalten } =
            ist_gehalten_und_andere_verbindung(
                rstern,
                zugtyp,
                &ist_gehalten,
                &AnyId::from(gleis_id.clone()),
                verbindung_an_position,
            );
        frame.with_save(|frame| {
            let alpha = Transparenz::true_reduziert(gehalten).alpha();
            let grün = if andere_entgegengesetzt { 1. } else { 0. };
            let color = Color { r: 0., g: grün, b: 1. - grün, a: alpha };
            let richtung = Vektor::polar_koordinaten(Skalar(5.), verbindung.richtung);
            #[expect(
                clippy::arithmetic_side_effects,
                reason = "Wie f32: Schlimmstenfalls kommt es zu Genauigkeits-Problemen"
            )]
            let richtung_seite = Skalar(0.5) * richtung.rotiert(&winkel::FRAC_PI_2);
            let verbindung_position = verbindung.position;
            let mut path_builder = pfad::Erbauer::neu();
            #[expect(
                clippy::arithmetic_side_effects,
                reason = "Wie f32: Schlimmstenfalls kommt es zu Genauigkeits-Problemen"
            )]
            path_builder.move_to(verbindung_position + richtung_seite);
            #[expect(
                clippy::arithmetic_side_effects,
                reason = "Wie f32: Schlimmstenfalls kommt es zu Genauigkeits-Problemen"
            )]
            path_builder.line_to(verbindung_position + richtung);
            #[expect(
                clippy::arithmetic_side_effects,
                reason = "Wie f32: Schlimmstenfalls kommt es zu Genauigkeits-Problemen"
            )]
            path_builder.line_to(verbindung_position - richtung_seite);
            let path = path_builder.baue();
            frame.stroke(
                &path,
                Stroke { style: stroke::Style::Solid(color), width: 1.5, ..Stroke::default() },
            );
            // Füllen für verbundene/einrasten bei drag&drop
            if andere_gehalten || (gehalten && andere) {
                frame.fill(&path, Fill { style: fill::Style::Solid(color), ..Fill::default() });
            }
        });
    });
}

#[expect(clippy::too_many_arguments, reason = "Alle Argumente benötigt")]
/// Erzeuge den Text für Beschreibung und Name eines Gleises.
fn schreibe_gleis_beschreibung_name<T, Thema>(
    frame: &mut Frame<'_>,
    spurweite: Spurweite,
    definition: &<T as MitSteuerung>::SelfUnit,
    steuerung: &<T as MitSteuerung>::Steuerung,
    gleis_id: &GleisId<T>,
    ist_gehalten: impl Fn(AnyId) -> bool,
    farbe: Farbe,
    skalieren: Skalar,
    thema: &Thema,
) where
    AnyId: From<GleisId<T>>,
    T: MitSteuerung,
    <T as MitSteuerung>::SelfUnit: Zeichnen<<T as MitSteuerung>::Steuerung>,
    Thema: knopf::Catalog,
{
    let (relative_position, beschreibung, name) =
        definition.beschreibung_und_name(steuerung, spurweite);
    if let Some(content) = match (beschreibung, name) {
        (Some(beschreibung), Some(name)) => Some(format!("{name} ({beschreibung})")),
        (None, Some(name)) => Some(String::from(name)),
        (Some(beschreibung), None) => Some(String::from(beschreibung)),
        (None, None) => None,
    } {
        frame.with_save(|frame| {
            bewege_an_position(frame, &relative_position);
            let alpha =
                Transparenz::true_reduziert(ist_gehalten(AnyId::from(gleis_id.clone()))).alpha();
            let mut text = Text {
                content,
                color: Color { a: alpha, ..Color::from(farbe) },
                ..thema.standard_text()
            };
            #[expect(
                clippy::arithmetic_side_effects,
                reason = "Wie f32: Schlimmstenfalls kommt es zu Genauigkeits-Problemen."
            )]
            {
                text.size = text.size * skalieren.0;
            }
            frame.fill_text(text);
        });
    }
}

/// Lokales Zeichnen-Erweiterungstrait für Modell-Gleisdaten.
trait ZeichneGleiseDaten {
    /// Färbe alle Gleishintergründe.
    fn färbe_alle_hintergründe(
        &self,
        frame: &mut Frame<'_>,
        zugtyp: &Zugtyp,
        streckenabschnitte: &StreckenabschnittMap,
        transparent_hintergrund: impl Fn(AnyId, Fließend) -> Transparenz,
    );
    /// Zeichne alle Gleiskonturen.
    fn zeichne_alle_konturen(
        &self,
        frame: &mut Frame<'_>,
        zugtyp: &Zugtyp,
        ist_gehalten: impl Fn(AnyId) -> bool,
        farbe: Farbe,
    );
    /// Zeichne alle Gleisverbindungen.
    fn zeichne_alle_verbindungen(
        &self,
        frame: &mut Frame<'_>,
        zugtyp: &Zugtyp,
        ist_gehalten: impl Fn(AnyId) -> bool,
    );
    /// Schreibe alle Gleisnamen und -beschreibungen.
    fn schreibe_alle_namen_und_beschreibungen<Thema: knopf::Catalog>(
        &self,
        frame: &mut Frame<'_>,
        zugtyp: &Zugtyp,
        ist_gehalten: impl Fn(AnyId) -> bool,
        farbe: Farbe,
        skalieren: Skalar,
        thema: &Thema,
    );
    /// Zeichne sämtliche Gleise in einem Frame.
    #[expect(
        clippy::too_many_arguments,
        reason = "Alle Argumente werden für die Darstellung benötigt."
    )]
    fn darstellen_aller_gleise<Thema: knopf::Catalog>(
        &self,
        frame: &mut Frame<'_>,
        zugtyp: &Zugtyp,
        streckenabschnitte: &StreckenabschnittMap,
        transparent_hintergrund: impl Fn(AnyId, Fließend) -> Transparenz,
        ist_gehalten: impl Fn(AnyId) -> bool,
        farbe: Farbe,
        skalieren: Skalar,
        thema: &Thema,
    );
}

impl ZeichneGleiseDaten for GleiseDaten {
    /// Füge die gefärbten Hintergründe aller Gleise dem Frame hinzu.
    fn färbe_alle_hintergründe(
        &self,
        frame: &mut Frame<'_>,
        zugtyp: &Zugtyp,
        streckenabschnitte: &StreckenabschnittMap,
        transparent_hintergrund: impl Fn(AnyId, Fließend) -> Transparenz,
    ) {
        /// Färbe den Hintergrund des zur `$gleis_id` gehörenden Gleises.
        macro_rules! färbe_hintergrund {
            (
            $gleise:expr,
            $definitionen:expr,
            $gleis_id:expr,
            $definition_id:expr,
            $spurweite:expr,
            $position:expr
        ) => {{
                let Some((gleis, _rectangle)) = $gleise.get($gleis_id) else {
                    error!("Gleis mit Id '{:?}' nicht gefunden!", $gleis_id);
                    continue;
                };
                let Some(definition) = $definitionen.get(&gleis.definition) else {
                    error!("Definition mit Id '{:?}' nicht gefunden!", $definition_id);
                    continue;
                };
                let streckenabschnitt = gleis
                    .streckenabschnitt
                    .as_ref()
                    .and_then(|name| streckenabschnitte.get(name))
                    .map(|(status, _)| (status.serialisiert.farbe(), status.fließend));
                frame.with_save(|frame| {
                    bewege_an_position(frame, $position);
                    // Färbe Hintergrund.
                    fülle_gleis(
                        frame,
                        $spurweite,
                        definition,
                        &gleis.steuerung,
                        $gleis_id,
                        &transparent_hintergrund,
                        streckenabschnitt,
                    );
                })
            }};
        }
        for geom_with_data in &self.rstern {
            let (gleis_definition_id, position) = &geom_with_data.data;
            mit_any_id!(
                {ref self, ref zugtyp},
                [AnyGleisDefinitionId => gleis_id, definition_id] gleis_definition_id
                => färbe_hintergrund!(zugtyp.spurweite, position)
            );
        }
    }

    /// Füge die Konturen aller Gleise dem Frame hinzu.
    fn zeichne_alle_konturen(
        &self,
        frame: &mut Frame<'_>,
        zugtyp: &Zugtyp,
        ist_gehalten: impl Fn(AnyId) -> bool,
        farbe: Farbe,
    ) {
        /// Zeichne den Kontur des zur `$gleis_id` gehörenden Gleises.
        macro_rules! zeichne_kontur {
            (
            $gleise:expr,
            $definitionen:expr,
            $gleis_id:expr,
            $definition_id:expr,
            $spurweite:expr,
            $position:expr
        ) => {{
                let Some((gleis, _rectangle)) = $gleise.get($gleis_id) else {
                    error!("Gleis mit Id '{:?}' nicht gefunden!", $gleis_id);
                    continue;
                };
                let Some(definition) = $definitionen.get(&gleis.definition) else {
                    error!("Definition mit Id '{:?}' nicht gefunden!", $definition_id);
                    continue;
                };
                frame.with_save(|frame| {
                    bewege_an_position(frame, $position);
                    // Zeichne Kontur.
                    zeichne_gleis(
                        frame,
                        $spurweite,
                        definition,
                        &gleis.steuerung,
                        $gleis_id,
                        &ist_gehalten,
                        farbe,
                    );
                })
            }};
        }
        for geom_with_data in &self.rstern {
            let (gleis_definition_id, position) = &geom_with_data.data;
            mit_any_id!(
                {ref self, ref zugtyp},
                [AnyGleisDefinitionId => gleis_id, definition_id] gleis_definition_id
                => zeichne_kontur!(zugtyp.spurweite, position)
            );
        }
    }

    /// Füge die Darstellung der Verbindungen aller Gleise dem Frame hinzu.
    fn zeichne_alle_verbindungen(
        &self,
        frame: &mut Frame<'_>,
        zugtyp: &Zugtyp,
        ist_gehalten: impl Fn(AnyId) -> bool,
    ) {
        /// Zeichne und Färbe die Verbindungen des zur `$gleis_id` gehörenden Gleises.
        macro_rules! zeichne_verbindungen {
            (
            $gleise:expr,
            $definitionen:expr,
            $gleis_id:expr,
            $definition_id:expr,
            $spurweite:expr,
            $position:expr
        ) => {{
                let Some((gleis, _rectangle)) = $gleise.get($gleis_id) else {
                    error!("Gleis mit Id '{:?}' nicht gefunden!", $gleis_id);
                    continue;
                };
                let Some(definition) = $definitionen.get(&gleis.definition) else {
                    error!("Definition mit Id '{:?}' nicht gefunden!", $definition_id);
                    continue;
                };
                frame.with_save(|frame| {
                    bewege_an_position(frame, $position);
                    // Zeichne Verbindungen.
                    zeichne_verbindungen(
                        frame,
                        &self.rstern,
                        zugtyp,
                        definition,
                        &gleis.steuerung,
                        $gleis_id,
                        &ist_gehalten,
                        $position,
                    );
                })
            }};
        }
        for geom_with_data in &self.rstern {
            let (gleis_definition_id, position) = &geom_with_data.data;
            mit_any_id!(
                {ref self, ref zugtyp},
                [AnyGleisDefinitionId => gleis_id, definition_id] gleis_definition_id
                => zeichne_verbindungen!(zugtyp.spurweite, position)
            );
        }
    }

    /// Füge die Namen und Beschreibungen aller Gleise dem Frame hinzu.
    fn schreibe_alle_namen_und_beschreibungen<Thema: knopf::Catalog>(
        &self,
        frame: &mut Frame<'_>,
        zugtyp: &Zugtyp,
        ist_gehalten: impl Fn(AnyId) -> bool,
        farbe: Farbe,
        skalieren: Skalar,
        thema: &Thema,
    ) {
        /// Erzeuge den Text für Name und Beschreibung des zur `$gleis_id` gehörenden Gleises.
        macro_rules! schreibe_name_und_beschreibung {
            (
            $gleise:expr,
            $definitionen:expr,
            $gleis_id:expr,
            $definition_id:expr,
            $spurweite:expr,
            $position:expr,
            $thema:expr
        ) => {{
                let Some((gleis, _rectangle)) = $gleise.get($gleis_id) else {
                    error!("Gleis mit Id '{:?}' nicht gefunden!", $gleis_id);
                    continue;
                };
                let Some(definition) = $definitionen.get(&gleis.definition) else {
                    error!("Definition mit Id '{:?}' nicht gefunden!", $definition_id);
                    continue;
                };
                frame.with_save(|frame| {
                    bewege_an_position(frame, $position);
                    // Schreibe Name und Beschreibung.
                    schreibe_gleis_beschreibung_name(
                        frame,
                        $spurweite,
                        definition,
                        &gleis.steuerung,
                        $gleis_id,
                        &ist_gehalten,
                        farbe,
                        skalieren,
                        $thema,
                    );
                })
            }};
        }
        for geom_with_data in &self.rstern {
            let (gleis_definition_id, position) = &geom_with_data.data;
            mit_any_id!(
                {ref self, ref zugtyp},
                [AnyGleisDefinitionId => gleis_id, definition_id] gleis_definition_id
                => schreibe_name_und_beschreibung!(zugtyp.spurweite, position, thema)
            );
        }
    }

    /// Füge die Darstellung aller Gleise dem Frame hinzu.
    fn darstellen_aller_gleise<Thema: knopf::Catalog>(
        &self,
        frame: &mut Frame<'_>,
        zugtyp: &Zugtyp,
        streckenabschnitte: &StreckenabschnittMap,
        transparent_hintergrund: impl Fn(AnyId, Fließend) -> Transparenz,
        ist_gehalten: impl Fn(AnyId) -> bool,
        farbe: Farbe,
        skalieren: Skalar,
        thema: &Thema,
    ) {
        self.färbe_alle_hintergründe(frame, zugtyp, streckenabschnitte, &transparent_hintergrund);
        self.zeichne_alle_konturen(frame, zugtyp, &ist_gehalten, farbe);
        self.zeichne_alle_verbindungen(frame, zugtyp, &ist_gehalten);
        self.schreibe_alle_namen_und_beschreibungen(
            frame,
            zugtyp,
            ist_gehalten,
            farbe,
            skalieren,
            thema,
        );
    }
}

/// Zeichne die Gleise eines Zustands.
pub(crate) trait ZeichneZustand {
    /// Füge die Darstellung aller Gleise dem Frame hinzu.
    fn darstellen_aller_gleise<Thema: knopf::Catalog>(
        &self,
        frame: &mut Frame<'_>,
        transparent_hintergrund: impl Fn(AnyId, Fließend) -> Transparenz,
        ist_gehalten: impl Fn(AnyId) -> bool,
        farbe: Farbe,
        skalieren: Skalar,
        thema: &Thema,
    );
}

impl ZeichneZustand for Anlage {
    fn darstellen_aller_gleise<Thema: knopf::Catalog>(
        &self,
        frame: &mut Frame<'_>,
        transparent_hintergrund: impl Fn(AnyId, Fließend) -> Transparenz,
        ist_gehalten: impl Fn(AnyId) -> bool,
        farbe: Farbe,
        skalieren: Skalar,
        thema: &Thema,
    ) {
        self.gleise().darstellen_aller_gleise(
            frame,
            self.zugtyp(),
            self.streckenabschnitt_status_map(),
            transparent_hintergrund,
            ist_gehalten,
            farbe,
            skalieren,
            thema,
        );
    }
}
