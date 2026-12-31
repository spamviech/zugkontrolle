//! Rekonstruktion gespeicherter Zugtypen und ihrer Definitions-IDs.

use std::collections::HashMap;

use zugkontrolle_gleis::{
    gerade::Gerade,
    id::DefinitionId,
    kreuzung::Kreuzung,
    kurve::Kurve,
    steuerung::geschwindigkeit::LeiterVariante,
    weiche::{
        dreiwege::DreiwegeWeiche, gerade::Weiche, kurve::KurvenWeiche, s_kurve::SKurvenWeiche,
    },
    zugtyp::Zugtyp,
};
use zugkontrolle_id::eindeutig::KeineIdVerfügbar;

use crate::zustand::v6::ZugtypSerialisiert;

/// Zuordnung gespeicherter Definitions-IDs zu ihren Laufzeit-IDs.
#[derive(Debug, Default)]
pub struct DefinitionIdMaps {
    /// IDs der Geraden.
    geraden: HashMap<u32, DefinitionId<Gerade>>,
    /// IDs der Kurven.
    kurven: HashMap<u32, DefinitionId<Kurve>>,
    /// IDs der Weichen.
    weichen: HashMap<u32, DefinitionId<Weiche>>,
    /// IDs der Dreiwegeweichen.
    dreiwege_weichen: HashMap<u32, DefinitionId<DreiwegeWeiche>>,
    /// IDs der Kurvenweichen.
    kurven_weichen: HashMap<u32, DefinitionId<KurvenWeiche>>,
    /// IDs der S-Kurvenweichen.
    s_kurven_weichen: HashMap<u32, DefinitionId<SKurvenWeiche>>,
    /// IDs der Kreuzungen.
    kreuzungen: HashMap<u32, DefinitionId<Kreuzung>>,
}

/// Erzeuge lesende Zugriffe auf gespeicherte Definitions-ID-Zuordnungen.
macro_rules! definition_id_zugriffe {
    ($( $name:ident : $typ:ty => $doku:literal ),* $(,)?) => {
        $(
            #[doc = $doku]
            #[must_use]
            pub fn $name(&self) -> &HashMap<u32, DefinitionId<$typ>> {
                &self.$name
            }
        )*
    };
}

impl DefinitionIdMaps {
    definition_id_zugriffe!(
        geraden: Gerade => "Definitions-ID-Zuordnungen der [`Geraden`](Gerade).",
        kurven: Kurve => "Definitions-ID-Zuordnungen der [`Kurven`](Kurve).",
        weichen: Weiche => "Definitions-ID-Zuordnungen der [`Weichen`](Weiche).",
        dreiwege_weichen: DreiwegeWeiche => "Definitions-ID-Zuordnungen der [`DreiwegeWeichen`](DreiwegeWeiche).",
        kurven_weichen: KurvenWeiche => "Definitions-ID-Zuordnungen der [`KurvenWeichen`](KurvenWeiche).",
        s_kurven_weichen: SKurvenWeiche => "Definitions-ID-Zuordnungen der [`S-Kurvenweichen`](SKurvenWeiche).",
        kreuzungen: Kreuzung => "Definitions-ID-Zuordnungen der Kreuzungen.",
    );
}

/// Fehler beim Rekonstruieren eines gespeicherten Zugtyps.
#[derive(Debug, Clone, zugkontrolle_macros::From)]
pub enum ZugtypDeserialisierenFehler {
    /// Der Name der Leiter-Art wird nicht unterstützt.
    FalscherLeiter(String),
    /// Es ist keine eindeutige ID verfügbar.
    KeineIdVerfügbar(KeineIdVerfügbar),
}

/// Erzeuge einen Zugtyp und die Zuordnung gespeicherter zu neuen Definitions-IDs.
///
/// # Errors
/// Der gespeicherte Leiter ist unbekannt oder es ist keine Definitions-ID verfügbar.
pub fn reserviere_zugtyp(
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

    let mut bekannte_ids = DefinitionIdMaps::default();
    /// Erzeuge Definitions-Maps und zugehörige ID-Zuordnungen.
    macro_rules! erzeuge_zugtyp_maps {
        ($id_maps:expr => $($gleise:ident : $typ:ty),* $(,)?) => {
            $(
                let ($gleise, ids) = $gleise.into_iter().fold(
                    Ok((HashMap::new(), HashMap::new())),
                    |acc, (gespeicherte_id, definition)| -> Result<_, ZugtypDeserialisierenFehler> {
                        if let Ok((mut gleise, mut ids)) = acc {
                            let id = DefinitionId::<$typ>::neu()?;
                            let _ = ids.insert(gespeicherte_id, id.clone());
                            let _ = gleise.insert(id, definition);
                            Ok((gleise, ids))
                        } else {
                            acc
                        }
                    },
                )?;
                $id_maps.$gleise = ids;
            )*
        };
    }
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

#[cfg(test)]
mod test {
    use std::collections::HashMap;

    use zugkontrolle_gleis::zugtyp::Zugtyp;
    use zugkontrolle_id::GleisId;

    use crate::zustand::{
        v6::ZugtypSerialisiert,
        zugtyp::{ZugtypDeserialisierenFehler, reserviere_zugtyp},
    };

    /// Prüfe, dass alle gespeicherten IDs auf neue, im Zugtyp vorhandene IDs abgebildet wurden.
    fn prüfe_zuordnung<T: 'static>(
        vorher: &HashMap<u32, T>,
        nachher: &HashMap<GleisId<T>, T>,
        ids: &HashMap<u32, GleisId<T>>,
    ) {
        assert_eq!(vorher.len(), nachher.len());
        assert_eq!(vorher.len(), ids.len());
        for gespeichert in vorher.keys() {
            let id = ids.get(gespeichert).expect("Definitions-ID zugeordnet");
            assert!(nachher.contains_key(id));
            assert_ne!(id.repräsentation(), *gespeichert);
        }
    }

    #[test]
    fn zugtyp_rekonstruktion_ordet_alle_definitionen_neu_zu() {
        let original = Zugtyp::lego();
        let serialisiert = ZugtypSerialisiert::from(original);
        let vergleich = serialisiert.clone();
        let (geladen, ids) = reserviere_zugtyp(serialisiert).expect("Gültiger Zugtyp");
        assert_eq!(geladen.name, original.name);
        assert_eq!(geladen.leiter.to_string(), original.leiter.to_string());
        assert_eq!(geladen.spurweite, original.spurweite);
        assert_eq!(geladen.pwm_frequenz, original.pwm_frequenz);
        assert_eq!(
            geladen.verhältnis_fahrspannung_überspannung,
            original.verhältnis_fahrspannung_überspannung
        );
        assert_eq!(geladen.stopp_zeit, original.stopp_zeit);
        assert_eq!(geladen.umdrehen_zeit, original.umdrehen_zeit);
        assert_eq!(geladen.schalten_zeit, original.schalten_zeit);
        prüfe_zuordnung(&vergleich.geraden, &geladen.geraden, ids.geraden());
        prüfe_zuordnung(&vergleich.kurven, &geladen.kurven, ids.kurven());
        prüfe_zuordnung(&vergleich.weichen, &geladen.weichen, ids.weichen());
        prüfe_zuordnung(
            &vergleich.dreiwege_weichen,
            &geladen.dreiwege_weichen,
            ids.dreiwege_weichen(),
        );
        prüfe_zuordnung(&vergleich.kurven_weichen, &geladen.kurven_weichen, ids.kurven_weichen());
        prüfe_zuordnung(
            &vergleich.s_kurven_weichen,
            &geladen.s_kurven_weichen,
            ids.s_kurven_weichen(),
        );
        prüfe_zuordnung(&vergleich.kreuzungen, &geladen.kreuzungen, ids.kreuzungen());
    }

    #[test]
    fn zugtyp_rekonstruktion_lehnt_unbekannten_leiter_ab() {
        let mut serialisiert = ZugtypSerialisiert::from(Zugtyp::lego());
        serialisiert.leiter = "Unbekannt".to_owned();
        let ergebnis = reserviere_zugtyp(serialisiert);
        assert!(matches!(
            ergebnis,
            Err(ZugtypDeserialisierenFehler::FalscherLeiter(leiter)) if leiter == "Unbekannt"
        ));
    }
}
