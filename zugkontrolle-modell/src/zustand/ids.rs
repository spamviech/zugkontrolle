//! Zuordnung und Übersetzung gespeicherter Gleis- und Steuerungs-IDs.

use std::collections::HashMap;

use zugkontrolle_gleis::{
    gerade::Gerade,
    kreuzung::Kreuzung,
    kurve::Kurve,
    steuerung::{
        geschwindigkeit,
        plan::{self, LaufzeitIds, SerialisiertIds, Übersetzen},
        status::{GeschwindigkeitStatus, StreckenabschnittStatus},
        streckenabschnitt,
    },
    weiche::{
        dreiwege::DreiwegeWeiche, gerade::Weiche, kurve::KurvenWeiche, s_kurve::SKurvenWeiche,
    },
};
use zugkontrolle_id::GleisId;

use crate::zustand::{de_serialisieren::UnbekannteReferenz, zugtyp::DefinitionIdMaps};

/// Zuordnung gespeicherter Gleis- und Definitions-IDs zu ihren Laufzeit-IDs.
#[derive(Debug, Default)]
pub struct IdMaps {
    /// IDs der Geraden.
    pub geraden: HashMap<u32, GleisId<Gerade>>,
    /// IDs der Kurven.
    pub kurven: HashMap<u32, GleisId<Kurve>>,
    /// IDs der Weichen.
    pub weichen: HashMap<u32, GleisId<Weiche>>,
    /// IDs der Dreiwegeweichen.
    pub dreiwege_weichen: HashMap<u32, GleisId<DreiwegeWeiche>>,
    /// IDs der Kurvenweichen.
    pub kurven_weichen: HashMap<u32, GleisId<KurvenWeiche>>,
    /// IDs der S-Kurvenweichen.
    pub s_kurven_weichen: HashMap<u32, GleisId<SKurvenWeiche>>,
    /// IDs der Kreuzungen.
    pub kreuzungen: HashMap<u32, GleisId<Kreuzung>>,
    /// IDs der Gleisdefinitionen.
    pub definitionen: DefinitionIdMaps,
}

/// Ersetze gespeicherte Planverweise durch IDs und Namen der geladenen Steuerungen.
#[derive(Debug)]
pub struct IdÜbersetzer<'t> {
    /// Die geladenen Gleis-IDs.
    pub ids: &'t IdMaps,
    /// Die geladenen Geschwindigkeiten.
    pub geschwindigkeiten: &'t HashMap<geschwindigkeit::Name, GeschwindigkeitStatus>,
    /// Die geladenen Streckenabschnitte und ihre Geschwindigkeitszuordnung.
    pub streckenabschnitte: &'t HashMap<
        streckenabschnitt::Name,
        (StreckenabschnittStatus, Option<geschwindigkeit::Name>),
    >,
}

/// Erhalte die Laufzeit-ID zur gespeicherten Gleis-ID.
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

#[cfg(test)]
mod test {
    use zugkontrolle_anschluss::{
        OutputSerialisiert,
        polarität::{Fließend, Polarität},
    };
    use zugkontrolle_gleis::{
        gerade::Gerade,
        steuerung::{
            geschwindigkeit::{self, GeschwindigkeitSerialisiert, MittelleiterSerialisiert},
            plan::{KontaktId, Übersetzen as _},
            status::{GeschwindigkeitStatus, StreckenabschnittStatus},
            streckenabschnitt::{self, StreckenabschnittSerialisiert},
        },
    };
    use zugkontrolle_id::GleisId;
    use zugkontrolle_typen::farbe::Farbe;

    use crate::zustand::{
        de_serialisieren::UnbekannteReferenz,
        ids::{IdMaps, IdÜbersetzer},
    };

    #[test]
    fn planverweise_werden_nur_für_bekannte_steuerungen_übersetzt() {
        let gleis_id = GleisId::<Gerade>::neu().expect("Gleis-ID verfügbar");
        let mut ids = IdMaps::default();
        let _ = ids.geraden.insert(17, gleis_id.clone());
        let geschwindigkeitsname = geschwindigkeit::Name("Fahrt".to_owned());
        let geschwindigkeit = GeschwindigkeitStatus::neu(
            GeschwindigkeitSerialisiert { leiter: MittelleiterSerialisiert::default().into() },
            0,
            None,
        );
        let streckenname = streckenabschnitt::Name("Strecke".to_owned());
        let strecke = StreckenabschnittStatus::neu(
            StreckenabschnittSerialisiert::neu_serialisiert(
                Farbe::default(),
                OutputSerialisiert::Pin { pin: 5, polarität: Polarität::default() },
            ),
            Fließend::Gesperrt,
        );
        let geschwindigkeiten =
            [(geschwindigkeitsname.clone(), geschwindigkeit)].into_iter().collect();
        let streckenabschnitte = [(streckenname.clone(), (strecke, None))].into_iter().collect();
        let mut übersetzer = IdÜbersetzer {
            ids: &ids,
            geschwindigkeiten: &geschwindigkeiten,
            streckenabschnitte: &streckenabschnitte,
        };
        let kontakt = übersetzer.kontakt(KontaktId::Gerade(17));
        assert!(matches!(kontakt, Ok(KontaktId::Gerade(id)) if id == gleis_id));
        let unbekannt = übersetzer.kontakt(KontaktId::Gerade(18));
        assert!(matches!(unbekannt, Err(UnbekannteReferenz::Gleis { art: "Gerade", id: 18 })));
        let fahrt = übersetzer.geschwindigkeit(geschwindigkeitsname.clone());
        assert_eq!(fahrt, Ok(geschwindigkeitsname));
        let abschnitt = übersetzer.streckenabschnitt(streckenname.clone());
        assert_eq!(abschnitt, Ok(streckenname));
        let fehlende_geschwindigkeit =
            übersetzer.geschwindigkeit(geschwindigkeit::Name("Fehlt".to_owned()));
        assert!(matches!(fehlende_geschwindigkeit, Err(UnbekannteReferenz::Geschwindigkeit(_))));
        let fehlender_abschnitt =
            übersetzer.streckenabschnitt(streckenabschnitt::Name("Fehlt".to_owned()));
        assert!(matches!(fehlender_abschnitt, Err(UnbekannteReferenz::Streckenabschnitt(_))));
    }
}
