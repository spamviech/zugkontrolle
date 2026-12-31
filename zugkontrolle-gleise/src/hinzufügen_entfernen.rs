//! Methoden zum hinzufügen, verschieben und entfernen von Gleisen.

use log::{debug, error};
use zugkontrolle_gleis::{
    id::{AnyDefinitionIdSteuerung, AnyId, AnyIdSteuerung, AnyIdSteuerungSerialisiert},
    steuerung::{aktualisieren::Aktualisieren, streckenabschnitt},
};
use zugkontrolle_modell::zustand::AnyGleis;
use zugkontrolle_typen::{canvas::Position, klick_quelle::KlickQuelle, vektor::Vektor};

use crate::{
    Gehalten, Gleise, ModusDaten,
    daten::{
        BewegenFehler, EntfernenFehler, GleisNichtGefunden, HinzufügenFehler,
        SetzteStreckenabschnittFehler,
    },
};

impl<AktualisierenNachricht> Gleise<AktualisierenNachricht> {
    /// Füge ein neues Gleis an der [Position] mit dem gewählten
    /// [`Streckenabschnitt`](streckenabschnitt::Streckenabschnitt) hinzu.
    ///
    /// ## Errors
    ///
    /// Es wurde kein zur [`DefinitionId`](crate::gleise::id::DefinitionId) gehörende
    /// Definition gefunden, oder es war keine [`GleisId`](crate::gleise::id::GleisId)
    /// verfügbar.
    pub fn hinzufügen(
        &mut self,
        definition_steuerung: AnyDefinitionIdSteuerung,
        position: Position,
        streckenabschnitt: Option<streckenabschnitt::Name>,
        einrasten: bool,
    ) -> Result<AnyId, HinzufügenFehler> {
        self.canvas.leeren();
        self.zustand.hinzufügen(definition_steuerung, position, streckenabschnitt, einrasten)
    }

    /// Füge ein Gleis zur letzten bekannten Maus-Position,
    /// beschränkt durch die zuletzt bekannte Canvas-Größe hinzu.
    ///
    /// Anmerkung: Das neue Gleis wird nur gehalten,
    /// wenn sich die [`Gleise`]-Struktur aktuell im [`Modus::Bauen`] befindet.
    ///
    /// ## Errors
    /// Es wurde kein zur [`DefinitionId`] gehörende Definition gefunden,
    /// oder es war keine [`GleisId`] verfügbar.
    pub fn hinzufügen_gehalten_bei_maus(
        &mut self,
        definition_steuerung: AnyDefinitionIdSteuerung,
        klick_quelle: KlickQuelle,
        halte_position: Vektor,
        streckenabschnitt: Option<streckenabschnitt::Name>,
        einrasten: bool,
    ) -> Result<AnyId, HinzufügenFehler>
    where
        AktualisierenNachricht: 'static + From<Aktualisieren> + Send,
    {
        #[expect(
            clippy::arithmetic_side_effects,
            reason = "Wie f32: Schlimmstenfalls kommt es zu Genauigkeits-Problemen."
        )]
        let punkt = self.letzte_maus_position - halte_position;
        #[expect(
            clippy::arithmetic_side_effects,
            reason = "Wie f32: Schlimmstenfalls kommt es zu Genauigkeits-Problemen."
        )]
        let winkel = -self.pivot.winkel;
        let gleis_id = self.hinzufügen(
            definition_steuerung.clone(),
            Position { punkt, winkel },
            streckenabschnitt,
            einrasten,
        )?;
        if let ModusDaten::Bauen { gehalten, letzter_klick: _ } = &mut self.modus {
            let gleis_steuerung = match (&gleis_id, definition_steuerung) {
                (AnyId::Gerade(id), AnyDefinitionIdSteuerung::Gerade(_definition, steuerung)) => {
                    AnyIdSteuerung::Gerade(id.clone(), steuerung)
                },
                (AnyId::Kurve(id), AnyDefinitionIdSteuerung::Kurve(_definition, steuerung)) => {
                    AnyIdSteuerung::Kurve(id.clone(), steuerung)
                },
                (AnyId::Weiche(id), AnyDefinitionIdSteuerung::Weiche(_definition, steuerung)) => {
                    AnyIdSteuerung::Weiche(id.clone(), steuerung)
                },
                (
                    AnyId::DreiwegeWeiche(id),
                    AnyDefinitionIdSteuerung::DreiwegeWeiche(_definition, steuerung),
                ) => AnyIdSteuerung::DreiwegeWeiche(id.clone(), steuerung),
                (
                    AnyId::KurvenWeiche(id),
                    AnyDefinitionIdSteuerung::KurvenWeiche(_definition, steuerung),
                ) => AnyIdSteuerung::KurvenWeiche(id.clone(), steuerung),
                (
                    AnyId::SKurvenWeiche(id),
                    AnyDefinitionIdSteuerung::SKurvenWeiche(_definition, steuerung),
                ) => AnyIdSteuerung::SKurvenWeiche(id.clone(), steuerung),
                (
                    AnyId::Kreuzung(id),
                    AnyDefinitionIdSteuerung::Kreuzung(_definition, steuerung),
                ) => AnyIdSteuerung::Kreuzung(id.clone(), steuerung),
                wert => unreachable!("Inkompatible GleisId und Steuerung: {wert:?}"),
            };
            let bisher = gehalten.insert(
                klick_quelle,
                Gehalten { gleis_steuerung, halte_position, winkel, bewegt: true },
            );
            if let Some(bisher) = bisher {
                error!("Gehaltenes Gleis für {klick_quelle:?} ersetzt: {bisher:?}");
            } else {
                debug!("Neues gehaltenes Gleis für {klick_quelle:?}.");
            }
        }
        Ok(gleis_id)
    }

    /// Entferne das [Gleis] assoziiert mit der [`GleisId`].
    ///
    /// ## Errors
    ///
    /// Es wurde kein zur [`GleisId`](crate::gleise::id::GleisId) gehörendes Gleis gefunden.
    pub(crate) fn entfernen(
        &mut self,
        gleis_id: impl Into<AnyId>,
    ) -> Result<AnyGleis, EntfernenFehler> {
        self.zustand.entfernen(gleis_id.into())
    }

    /// Bewege das gehaltene Gleis an die übergebene Position.
    ///
    /// ## Errors
    ///
    /// Es wurde kein zur [`GleisId`](crate::gleise::id::GleisId) gehörendes Gleis gefunden.
    pub(crate) fn gehalten_bewegen(
        &mut self,
        klick_quelle: &KlickQuelle,
        canvas_pos: Vektor,
    ) -> Result<(), BewegenFehler> {
        if let ModusDaten::Bauen { gehalten, letzter_klick: _ } = &mut self.modus
            && let Some(Gehalten { gleis_steuerung, halte_position, winkel, bewegt }) =
                gehalten.get_mut(klick_quelle)
        {
            #[expect(
                clippy::arithmetic_side_effects,
                reason = "Wie f32: Schlimmstenfalls kommt es zu Genauigkeits-Problemen."
            )]
            let punkt = canvas_pos - halte_position;
            let id = gleis_steuerung.id();
            self.zustand.bewegen(id, Position { punkt, winkel: *winkel }, true)?;
            *bewegt = true;
            self.erzwinge_neuzeichnen();
        }
        Ok(())
    }

    /// Setzte (oder entferne) den [`Streckenabschnitt`](streckenabschnitt::Streckenabschnitt)
    /// für das [Gleis] assoziiert mit der [`GleisId`].
    ///
    /// Rückgabewert ist der [`Name`](streckenabschnitt::Name) des bisherigen
    /// [`Streckenabschnittes`](streckenabschnitt::Streckenabschnitt) (falls einer gesetzt war).
    ///
    /// ## Errors
    ///
    /// Es wurde kein zur `gleis_id` gehörendes Gleis gefunden.
    pub fn setze_streckenabschnitt(
        &mut self,
        gleis_id: impl Into<AnyId>,
        streckenabschnitt: Option<streckenabschnitt::Name>,
    ) -> Result<Option<streckenabschnitt::Name>, SetzteStreckenabschnittFehler> {
        self.zustand.setze_streckenabschnitt(gleis_id, streckenabschnitt)
    }

    /// Passe die Anschlüsse für ein Gleis an.
    ///
    /// ## Errors
    ///
    /// Es wurde kein zur [`GleisId`](crate::gleise::id::GleisId) gehörendes Gleis gefunden.
    pub fn steuerung_kopie_aktualisieren(
        &mut self,
        gleis_steuerung: AnyIdSteuerungSerialisiert,
    ) -> Result<(), GleisNichtGefunden> {
        self.zustand.steuerung_aktualisieren(gleis_steuerung)
    }

    /// Entferne die Anschlüsse eines Gleises.
    ///
    /// ## Errors
    ///
    /// Es wurde kein zur [`GleisId`](crate::gleise::id::GleisId) gehörendes Gleis gefunden.
    pub fn steuerung_entfernen(&mut self, gleis: AnyId) -> Result<(), GleisNichtGefunden> {
        let ohne_steuerung = match gleis {
            AnyId::Gerade(id) => AnyIdSteuerungSerialisiert::Gerade(id, None),
            AnyId::Kurve(id) => AnyIdSteuerungSerialisiert::Kurve(id, None),
            AnyId::Weiche(id) => AnyIdSteuerungSerialisiert::Weiche(id, None),
            AnyId::DreiwegeWeiche(id) => AnyIdSteuerungSerialisiert::DreiwegeWeiche(id, None),
            AnyId::KurvenWeiche(id) => AnyIdSteuerungSerialisiert::KurvenWeiche(id, None),
            AnyId::SKurvenWeiche(id) => AnyIdSteuerungSerialisiert::SKurvenWeiche(id, None),
            AnyId::Kreuzung(id) => AnyIdSteuerungSerialisiert::Kreuzung(id, None),
        };
        self.steuerung_kopie_aktualisieren(ohne_steuerung)
    }

    /// Sind für ein Gleis Anschlüsse definiert?
    ///
    /// ## Errors
    ///
    /// Es wurde kein zur [`GleisId`](crate::gleise::id::GleisId) gehörendes Gleis gefunden.
    pub fn hat_steuerung(&self, gleis: AnyId) -> Result<bool, GleisNichtGefunden> {
        self.zustand.hat_steuerung(gleis)
    }
}
