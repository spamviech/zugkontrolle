//! Daten und geometrische Grundlagen des Anlagenzustands.

use std::{
    any::{TypeId, type_name},
    collections::HashMap,
    fmt::{self, Debug, Display, Formatter},
};

use log::error;
use nonempty::nonempty;
use rstar::{
    RTree, RTreeObject as _,
    primitives::{GeomWithData, Rectangle},
};
use serde::{Deserialize, Serialize};
use thiserror::Error;
use zugkontrolle_anschluss::{
    Fehler, Lager,
    de_serialisieren::{Anschlüsse, Ergebnis, Reserviere, Serialisiere},
    level::Level,
    polarität::Fließend,
};
use zugkontrolle_gleis::{
    gerade::Gerade,
    id::{
        AnyDefinitionId, AnyDefinitionIdSteuerung, AnyGleisDefinitionId, AnyId, AnyIdSteuerung,
        AnyIdSteuerungSerialisiert, DefinitionId, erzeuge_any_enum, mit_any_id,
    },
    kreuzung::Kreuzung,
    kurve::Kurve,
    steuerung::{
        aktualisieren::MitSteuerung,
        geschwindigkeit,
        kontakt::KontaktAnzeige,
        plan::{self, PlanMitIds},
        status::{
            GeschwindigkeitStatus, KontaktStatus, StreckenabschnittStatus, WeicheStatus,
            WeichenStatusRichtung,
        },
        streckenabschnitt,
        weiche::{Name as WeicheName, WeicheSerialisiert},
    },
    weiche::{
        dreiwege::DreiwegeWeiche, gerade::Weiche, kurve::KurvenWeiche, s_kurve::SKurvenWeiche,
    },
    zugtyp::Zugtyp,
};
use zugkontrolle_id::{GleisId, eindeutig::KeineIdVerfügbar};
use zugkontrolle_typen::{
    Innerhalb, Zeichnen,
    canvas::Position,
    nachschlagen::Nachschlagen as _,
    rechteck::Rechteck,
    skalar::Skalar,
    vektor::Vektor,
    verbindung::{self, Verbindung},
    winkel::Winkel,
};

use crate::{Ereignis, LadenDaten, Status};

/// Streckenabschnitte und ihre GUI-Statuskopien.
pub type StreckenabschnittMap =
    HashMap<streckenabschnitt::Name, (StreckenabschnittStatus, Option<geschwindigkeit::Name>)>;
/// Geschwindigkeiten und ihre GUI-Statuskopien.
pub type GeschwindigkeitMap = HashMap<geschwindigkeit::Name, GeschwindigkeitStatus>;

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

/// Alle [Gleise](Gleis), [Geschwindigkeiten](Geschwindigkeit),
/// [`Streckenabschnitte`](Streckenabschnitt), [Pläne](PlanMitIds),
/// sowie der verwendete [`Zugtyp`].
#[derive(Debug)]
pub struct Anlage {
    /// Der verwendete Zugtyp.
    zugtyp: Zugtyp,
    /// Aktuell bekannte Geschwindigkeiten.
    geschwindigkeiten: GeschwindigkeitMap,
    /// Aktuell bekannte Streckenabschnitte samt kopiertem Laufzeitstatus.
    streckenabschnitte: StreckenabschnittMap,
    /// Kopierter Laufzeitstatus bekannter Weichen.
    weichen_status: HashMap<String, WeicheStatus>,
    /// Kopierter Laufzeitstatus bekannter Kontakte.
    kontakt_status: HashMap<String, KontaktStatus>,
    /// Aktuell bekannte Gleise.
    gleise: GleiseDaten,
    /// Aktuell bekannte Pläne.
    ///
    /// Pläne referenzieren Steuerungen nur über Laufzeit-Ids und Namen.
    pläne: HashMap<plan::Name, PlanMitIds>,
}

/// Die gesuchte [`Geschwindigkeit`] wurde entfernt.
#[derive(Debug, Error, PartialEq, Eq)]
#[error("Geschwindigkeit {0} wurde entfernt")]
pub struct GeschwindigkeitEntferntFehler(pub geschwindigkeit::Name);

/// Der gesuchte [`Streckenabschnitt`] wurde entfernt.
#[derive(Debug, Error, PartialEq, Eq)]
#[error("Streckenabschnitt {0} wurde entfernt")]
pub struct StreckenabschnittEntferntFehler(pub streckenabschnitt::Name);

/// Eine Anlageänderung konnte nicht angewendet werden.
#[derive(Debug, Error, PartialEq, Eq)]
pub enum ÄnderungFehler {
    /// Die Geschwindigkeit ist nicht vorhanden.
    #[error(transparent)]
    Geschwindigkeit(#[from] GeschwindigkeitEntferntFehler),
    /// Der Streckenabschnitt ist nicht vorhanden.
    #[error(transparent)]
    Streckenabschnitt(#[from] StreckenabschnittEntferntFehler),
}

/// Eine Änderung am Anlagenzustand, die Modell und GUI gemeinsam anwenden.
#[derive(Debug, Clone)]
pub enum Änderung {
    /// Eine Geschwindigkeit wurde hinzugefügt oder ersetzt.
    GeschwindigkeitHinzugefügt {
        /// Name der Geschwindigkeit.
        name: geschwindigkeit::Name,
        /// Neue Statuskopie.
        status: GeschwindigkeitStatus,
    },
    /// Eine Geschwindigkeit wurde entfernt.
    GeschwindigkeitEntfernt {
        /// Name der entfernten Geschwindigkeit.
        name: geschwindigkeit::Name,
    },
    /// Ein Streckenabschnitt wurde hinzugefügt oder ersetzt.
    StreckenabschnittHinzugefügt {
        /// Name des Streckenabschnitts.
        name: streckenabschnitt::Name,
        /// Neue Statuskopie.
        status: StreckenabschnittStatus,
        /// Zugeordnete Geschwindigkeit.
        geschwindigkeit: Option<geschwindigkeit::Name>,
    },
    /// Ein Streckenabschnitt wurde entfernt.
    StreckenabschnittEntfernt {
        /// Name des entfernten Streckenabschnitts.
        name: streckenabschnitt::Name,
    },
}

impl Anlage {
    /// Wende eine Änderung auf die vollständige GUI-/Modellkopie an.
    ///
    /// # Errors
    /// Das Entfernen referenziert eine nicht vorhandene Geschwindigkeit oder einen
    /// nicht vorhandenen Streckenabschnitt.
    pub fn anwenden(&mut self, änderung: Änderung) -> Result<(), ÄnderungFehler> {
        match änderung {
            Änderung::GeschwindigkeitHinzugefügt { name, status } => {
                let _ = self.geschwindigkeit_hinzufügen(name, status);
                Ok(())
            },
            Änderung::GeschwindigkeitEntfernt { name } => self
                .geschwindigkeit_entfernen(&name)
                .map(|_| ())
                .map_err(ÄnderungFehler::Geschwindigkeit),
            Änderung::StreckenabschnittHinzugefügt { name, status, geschwindigkeit } => {
                let _ = self.streckenabschnitt_hinzufügen(name, status, geschwindigkeit);
                Ok(())
            },
            Änderung::StreckenabschnittEntfernt { name } => self
                .streckenabschnitt_entfernen(&name)
                .map(|_| ())
                .map_err(ÄnderungFehler::Streckenabschnitt),
        }
    }

    /// Erstelle einen neuen [`Anlage`].
    #[must_use]
    pub fn neu(zugtyp: Zugtyp) -> Self {
        Anlage {
            zugtyp,
            geschwindigkeiten: GeschwindigkeitMap::new(),
            streckenabschnitte: StreckenabschnittMap::new(),
            weichen_status: HashMap::new(),
            kontakt_status: HashMap::new(),
            gleise: GleiseDaten::neu(),
            pläne: HashMap::new(),
        }
    }

    /// Gibt es weder Gleise, Geschwindigkeiten, Streckenabschnitte, noch Pläne.
    #[must_use]
    pub fn ist_leer(&self) -> bool {
        let Anlage {
            zugtyp: _,
            geschwindigkeiten,
            streckenabschnitte,
            weichen_status: _,
            kontakt_status: _,
            gleise,
            pläne,
        } = self;
        gleise.rstern.size() == 0
            && geschwindigkeiten.is_empty()
            && streckenabschnitte.is_empty()
            && pläne.is_empty()
    }

    /// Aktualisiere die GUI-Kopie aus einem Modell-Ereignis.
    pub fn modell_status(&mut self, ereignis: &Ereignis) {
        match ereignis {
            Ereignis::Status(status) => match status {
                Status::Geschwindigkeit { name, wert, fahrtrichtung } => {
                    self.status_geschwindigkeit(name, *wert, *fahrtrichtung);
                },
                Status::Streckenabschnitt { name, fließend } => {
                    self.status_streckenabschnitt(name, *fließend);
                },
                Status::Weiche { name, richtung } => {
                    self.status_weiche(name, *richtung);
                },
                Status::Kontakt { name, level } => {
                    self.status_kontakt(name, *level);
                },
            },
            Ereignis::Geändert(_)
            | Ereignis::Fehler { titel: _, nachricht: _ }
            | Ereignis::AusführungBeendet { id: _, ergebnis: _ } => {},
        }
    }

    /// Übernehme Geschwindigkeit und Fahrtrichtung in die Anzeigekopie.
    fn status_geschwindigkeit(
        &mut self,
        name: &geschwindigkeit::Name,
        wert: u8,
        fahrtrichtung: Option<geschwindigkeit::Fahrtrichtung>,
    ) {
        if let Some(kopie) = self.geschwindigkeiten.get_mut(name) {
            kopie.wert = wert;
            kopie.fahrtrichtung = fahrtrichtung;
        }
    }

    /// Übernehme den Stromzustand in die Anzeigekopie des Streckenabschnitts.
    fn status_streckenabschnitt(&mut self, name: &streckenabschnitt::Name, fließend: bool) {
        if let Some((kopie, _geschwindigkeit)) = self.streckenabschnitte.get_mut(name) {
            kopie.fließend = if fließend { Fließend::Fließend } else { Fließend::Gesperrt };
        }
    }

    /// Übernehme den Weichenstatus und aktualisiere die zugehörigen Gleiskopien.
    fn status_weiche(&mut self, name: &WeicheName, richtung: Option<WeichenStatusRichtung>) {
        let status = WeicheStatus { name: name.clone(), richtung };
        let _ = self.weichen_status.insert(name.0.clone(), status);

        if let Some(WeichenStatusRichtung::Gerade(neue_richtung)) = richtung {
            aktualisiere_weichen_status(&mut self.gleise.weichen, name, |ziel| {
                *ziel = neue_richtung;
            });
            aktualisiere_weichen_status(&mut self.gleise.s_kurven_weichen, name, |ziel| {
                *ziel = neue_richtung;
            });
            aktualisiere_weichen_status(&mut self.gleise.kreuzungen, name, |ziel| {
                *ziel = neue_richtung;
            });
        }
        if let Some(WeichenStatusRichtung::Kurve(neue_richtung)) = richtung {
            aktualisiere_weichen_status(&mut self.gleise.kurven_weichen, name, |ziel| {
                *ziel = neue_richtung;
            });
        }
        if let Some(WeichenStatusRichtung::Dreiwege(neue_richtung)) = richtung {
            aktualisiere_weichen_status(&mut self.gleise.dreiwege_weichen, name, |ziel| {
                ziel.aktuelle_richtung = neue_richtung;
            });
        }
    }

    /// Übernehme den Kontaktpegel in die Status- und Gleiskopien.
    fn status_kontakt(&mut self, name: &str, level: Level) {
        if let Some(kopie) = self.kontakt_status.get_mut(name) {
            kopie.level = Some(level);
        }
        aktualisiere_kontakt_status(&mut self.gleise.geraden, name, level);
        aktualisiere_kontakt_status(&mut self.gleise.kurven, name, level);
    }

    /// Erzeuge die Hardware-Beschreibungen für den Modell-Thread.
    #[must_use]
    pub fn laden_daten(&self) -> LadenDaten {
        LadenDaten {
            geschwindigkeiten: self
                .geschwindigkeiten
                .iter()
                .map(|(name, status)| (name.clone(), status.serialisiert.clone()))
                .collect(),
            streckenabschnitte: self
                .streckenabschnitte
                .iter()
                .map(|(name, (status, geschwindigkeit))| {
                    (name.clone(), status.serialisiert.clone(), geschwindigkeit.clone())
                })
                .collect(),
            gleis_steuerungen: self.gleise.steuerungen_serialisiert(),
        }
    }

    /// Erhalte den verwendeten [Zugtyp].
    /// Erhalte das Gleisdaten-Objekt der Anlage.
    #[must_use]
    pub fn gleise(&self) -> &GleiseDaten {
        &self.gleise
    }

    /// Erhalte den verwendeten Zugtyp.
    #[must_use]
    pub fn zugtyp(&self) -> &Zugtyp {
        &self.zugtyp
    }

    /// Erhalte die GUI-Kopien aller Geschwindigkeiten.
    #[must_use]
    pub fn geschwindigkeits_status(
        &self,
    ) -> &HashMap<geschwindigkeit::Name, GeschwindigkeitStatus> {
        &self.geschwindigkeiten
    }

    /// Erhalte die GUI-Kopie einer Geschwindigkeit.
    ///
    /// # Errors
    /// Die Geschwindigkeit ist nicht vorhanden.
    pub fn geschwindigkeit_status(
        &self,
        name: &geschwindigkeit::Name,
    ) -> Result<&GeschwindigkeitStatus, GeschwindigkeitEntferntFehler> {
        self.geschwindigkeiten.get(name).ok_or_else(|| GeschwindigkeitEntferntFehler(name.clone()))
    }

    /// Erhalte eine veränderliche GUI-Kopie einer Geschwindigkeit.
    ///
    /// # Errors
    /// Die Geschwindigkeit ist nicht vorhanden.
    pub fn geschwindigkeit_mut(
        &mut self,
        name: &geschwindigkeit::Name,
    ) -> Result<&mut GeschwindigkeitStatus, GeschwindigkeitEntferntFehler> {
        self.geschwindigkeiten
            .get_mut(name)
            .ok_or_else(|| GeschwindigkeitEntferntFehler(name.clone()))
    }

    /// Füge eine neue [Geschwindigkeit] hinzu.
    ///
    /// Wenn es bereits eine [Geschwindigkeit] mit Name `name` gibt,
    /// wird diese ersetzt und zurückgegeben.
    pub fn geschwindigkeit_hinzufügen(
        &mut self,
        name: geschwindigkeit::Name,
        status: GeschwindigkeitStatus,
    ) -> Option<GeschwindigkeitStatus> {
        self.geschwindigkeiten.insert(name, status)
    }

    /// Entferne eine [Geschwindigkeit] mit Name `name` und gebe sie zurück.
    ///
    /// ## Errors
    ///
    /// Es gibt keine [Geschwindigkeit] mit Name `name`.
    pub fn geschwindigkeit_entfernen(
        &mut self,
        name: &geschwindigkeit::Name,
    ) -> Result<GeschwindigkeitStatus, GeschwindigkeitEntferntFehler> {
        for (_streckenabschnitt, geschwindigkeit) in self.streckenabschnitte.values_mut() {
            if Some(name) == geschwindigkeit.as_ref() {
                *geschwindigkeit = None;
            }
        }
        self.geschwindigkeiten
            .remove(name)
            .ok_or_else(|| GeschwindigkeitEntferntFehler(name.clone()))
    }

    /// Erhalte die GUI-Kopien aller Streckenabschnitte.
    #[must_use]
    pub fn streckenabschnitt_status_map(&self) -> &StreckenabschnittMap {
        &self.streckenabschnitte
    }

    /// Erhalte die GUI-Kopie eines Streckenabschnitts.
    ///
    /// # Errors
    /// Der Streckenabschnitt ist nicht vorhanden.
    pub fn streckenabschnitt_status(
        &self,
        name: &streckenabschnitt::Name,
    ) -> Result<&StreckenabschnittStatus, StreckenabschnittEntferntFehler> {
        self.streckenabschnitte
            .get(name)
            .map(|(status, _)| status)
            .ok_or_else(|| StreckenabschnittEntferntFehler(name.clone()))
    }

    /// Erhalte eine veränderliche Referenz des [Streckenabschnittes](Streckenabschnitt)
    /// und der assoziierten [Geschwindigkeit] mit Name `name`.
    ///
    /// # Errors
    /// Der Streckenabschnitt ist nicht vorhanden.
    pub fn streckenabschnitt_mut(
        &mut self,
        name: &streckenabschnitt::Name,
    ) -> Result<
        &mut (StreckenabschnittStatus, Option<geschwindigkeit::Name>),
        StreckenabschnittEntferntFehler,
    > {
        self.streckenabschnitte
            .get_mut(name)
            .ok_or_else(|| StreckenabschnittEntferntFehler(name.clone()))
    }

    /// Füge einen neuen [Streckenabschnitt] hinzu.
    ///
    /// Wenn es bereits einen [Streckenabschnitt] mit Name `name` gibt,
    /// wird dieser (zusammen mit seiner assoziierten [Geschwindigkeit]) zurückgegeben.
    pub fn streckenabschnitt_hinzufügen(
        &mut self,
        name: streckenabschnitt::Name,
        status: StreckenabschnittStatus,
        geschwindigkeit: Option<geschwindigkeit::Name>,
    ) -> Option<(StreckenabschnittStatus, Option<geschwindigkeit::Name>)> {
        self.streckenabschnitte.insert(name, (status, geschwindigkeit))
    }

    /// Entferne einen [Streckenabschnitt] mit Name `name` und gebe sie zurück.
    ///
    /// ## Errors
    ///
    /// Es gibt keinen [Streckenabschnitt] mit Name `name`.
    pub fn streckenabschnitt_entfernen(
        &mut self,
        name: &streckenabschnitt::Name,
    ) -> Result<
        (StreckenabschnittStatus, Option<geschwindigkeit::Name>),
        StreckenabschnittEntferntFehler,
    > {
        self.gleise.entferne_streckenabschnitt(name);
        self.streckenabschnitte
            .remove(name)
            .ok_or_else(|| StreckenabschnittEntferntFehler(name.clone()))
    }

    /// Füge ein neues [Gleis] an der [Position] mit dem gewählten [`Streckenabschnitt`] hinzu.
    ///
    /// ## Errors
    ///
    /// Es wurde kein zur [`DefinitionId`](crate::gleise::id::DefinitionId) gehörende
    /// Definition gefunden, oder es war keine [`GleisId`](crate::gleise::id::GleisId)
    /// verfügbar.
    pub fn hinzufügen(
        &mut self,
        definition_steuerung: impl Into<AnyDefinitionIdSteuerung>,
        position: Position,
        streckenabschnitt: Option<streckenabschnitt::Name>,
        einrasten: bool,
    ) -> Result<AnyId, HinzufügenFehler> {
        self.gleise.hinzufügen(
            &self.zugtyp,
            definition_steuerung.into(),
            position,
            streckenabschnitt,
            einrasten,
        )
    }

    /// Bewege ein [Gleis] an die neue [`Position`].
    ///
    /// ## Errors
    ///
    /// Es wurde kein zur [`GleisId`](crate::gleise::id::GleisId) gehörendes Gleis gefunden.
    pub fn bewegen(
        &mut self,
        gleis_id: impl Into<AnyId>,
        position: Position,
        einrasten: bool,
    ) -> Result<(), BewegenFehler> {
        self.gleise.bewegen(&self.zugtyp, gleis_id.into(), position, einrasten)
    }

    /// Entferne das [Gleis] assoziiert mit der [`GleisId`].
    ///
    /// # Errors
    /// Das Gleis ist nicht vorhanden.
    pub fn entfernen(&mut self, gleis_id: impl Into<AnyId>) -> Result<AnyGleis, EntfernenFehler> {
        self.gleise.entfernen(gleis_id.into())
    }

    /// Setzte (oder entferne) den [Streckenabschnitt] für das [Gleis] assoziiert mit der
    /// [`GleisId`].
    ///
    /// Rückgabewert ist der [`Name`](streckenabschnitt::Name) des bisherigen
    /// [`Streckenabschnittes`](Streckenabschnitt) (falls einer gesetzt war).
    ///
    /// ## Errors
    ///
    /// Es wurde kein zur `gleis_id` gehörendes Gleis gefunden.
    pub fn setze_streckenabschnitt(
        &mut self,
        gleis_id: impl Into<AnyId>,
        streckenabschnitt: Option<streckenabschnitt::Name>,
    ) -> Result<Option<streckenabschnitt::Name>, SetzteStreckenabschnittFehler> {
        self.gleise.setze_streckenabschnitt(gleis_id.into(), streckenabschnitt)
    }

    /// Aktualisiere die GUI-Kopie der Steuerung eines Gleises.
    ///
    /// ## Errors
    ///
    /// Das Gleis wurde nicht gefunden.
    pub fn steuerung_aktualisieren(
        &mut self,
        gleis_steuerung: AnyIdSteuerungSerialisiert,
    ) -> Result<(), GleisNichtGefunden> {
        self.gleise.steuerung_aktualisieren(gleis_steuerung)
    }

    /// Sind für ein Gleis Anschlüsse definiert?
    ///
    /// ## Errors
    ///
    /// Es wurde kein zur [`GleisId`](crate::gleise::id::GleisId) gehörendes Gleis gefunden.
    pub fn hat_steuerung(&self, gleis: AnyId) -> Result<bool, GleisNichtGefunden> {
        self.gleise.hat_steuerung(gleis)
    }

    /// Erhalte die Id, Steuerung, relative Klick-Position, Winkel und Streckenabschnitt
    /// des Gleises an der gesuchten Position.
    #[must_use]
    pub fn gleis_an_position(&self, canvas_pos: Vektor) -> Option<GleisAnPosition<'_>> {
        let (id_steuerung, position, winkel, streckenabschnitt_id) =
            self.gleise.gleis_an_position(&self.zugtyp, canvas_pos)?;
        let streckenabschnitt = streckenabschnitt_id.clone().and_then(|streckenabschnitt_name| {
            self.streckenabschnitte
                .get(&streckenabschnitt_name)
                .map(|(status, _geschwindigkeit_name)| status)
        });
        Some(GleisAnPosition {
            id_steuerung,
            position,
            winkel,
            streckenabschnitt_name: streckenabschnitt_id,
            streckenabschnitt,
        })
    }
}

/// Hilfs-Struktur für [`Anlage::gleis_an_position`]:
/// Informationen über das Gleis an der gesuchten Position.
#[derive(Debug)]
pub struct GleisAnPosition<'t> {
    /// Id, Steuerung.
    pub id_steuerung: AnyIdSteuerung,
    /// Relative Klick-Position.
    pub position: Vektor,
    /// Winkel.
    pub winkel: Winkel,
    /// Name des zugeordneten Streckenabschnitts.
    pub streckenabschnitt_name: Option<streckenabschnitt::Name>,
    /// Streckenabschnitt.
    pub streckenabschnitt: Option<&'t StreckenabschnittStatus>,
}

/// Alle Gleise, sowie das Rechteck zum speichern im [`RStern`] mit ihrer Id.
pub type GleisMap<T> = HashMap<GleisId<T>, (Gleis<T>, Rectangle<Vektor>)>;

/// Aktualisiere die Richtungs-Kopien aller Weichen mit dem angegebenen Namen.
fn aktualisiere_weichen_status<T, Richtung, Anschlüsse, F>(
    gleise: &mut GleisMap<T>,
    name: &WeicheName,
    mut aktualisieren: F,
) where
    T: MitSteuerung<Steuerung = Option<WeicheSerialisiert<Richtung, Anschlüsse>>>,
    F: FnMut(&mut Richtung),
{
    for (gleis, _rectangle) in gleise.values_mut() {
        if let Some(kopie) = gleis.steuerung.as_mut()
            && kopie.name.0.as_str() == name.0.as_str()
        {
            aktualisieren(&mut kopie.richtung);
        }
    }
}

/// Aktualisiere den Pegel aller Kontaktkopien mit dem angegebenen Namen.
fn aktualisiere_kontakt_status<T>(gleise: &mut GleisMap<T>, name: &str, level: Level)
where
    T: MitSteuerung<Steuerung = Option<KontaktAnzeige>>,
{
    for (gleis, _rectangle) in gleise.values_mut() {
        if let Some(kontakt) = gleis.steuerung.as_mut()
            && let Some(serialisiert) = kontakt.kontakt.as_mut()
            && serialisiert.name.0.as_str() == name
        {
            kontakt.level = Some(level);
        }
    }
}

/// Alle aktuell bekannten Gleise.
#[derive(Debug)]
pub struct GleiseDaten {
    /// Alle bekannten [`Geraden`](Gerade).
    pub geraden: GleisMap<Gerade>,
    /// Alle bekannten [`Kurven`](Kurve).
    pub kurven: GleisMap<Kurve>,
    /// Alle bekannten [`Weichen`](Weiche).
    pub weichen: GleisMap<Weiche>,
    /// Alle bekannten [`DreiwegeWeichen`](DreiwegeWeiche).
    pub dreiwege_weichen: GleisMap<DreiwegeWeiche>,
    /// Alle bekannten [`KurvenWeichen`](KurvenWeiche).
    pub kurven_weichen: GleisMap<KurvenWeiche>,
    /// Alle bekannten [`SKurvenWeichen`](SKurvenWeiche).
    pub s_kurven_weichen: GleisMap<SKurvenWeiche>,
    /// Alle bekannten [`Kreuzungen`](Kreuzung).
    pub kreuzungen: GleisMap<Kreuzung>,
    /// Alle Gleise/GleisIds, optimiert für die örtliche Suche,
    /// z.B. alle Einträge innerhalb eines Rechtecks.
    ///
    /// Invariante: Jeder Eintrag hat einen zur Position passenden Eintrag in der RStern-Struktur.
    pub rstern: RStern,
}

impl GleiseDaten {
    /// Serialisiere alle Gleissteuerungen unter ihren Laufzeit-Ids.
    fn steuerungen_serialisiert(&self) -> Vec<AnyIdSteuerungSerialisiert> {
        let mut steuerungen = Vec::new();
        steuerungen.extend(self.geraden.iter().map(|(id, (gleis, _))| {
            AnyIdSteuerungSerialisiert::Gerade(
                id.clone(),
                Gerade::serialisiere_kopie(&gleis.steuerung),
            )
        }));
        steuerungen.extend(self.kurven.iter().map(|(id, (gleis, _))| {
            AnyIdSteuerungSerialisiert::Kurve(
                id.clone(),
                Kurve::serialisiere_kopie(&gleis.steuerung),
            )
        }));
        steuerungen.extend(self.weichen.iter().map(|(id, (gleis, _))| {
            AnyIdSteuerungSerialisiert::Weiche(
                id.clone(),
                Weiche::serialisiere_kopie(&gleis.steuerung),
            )
        }));
        steuerungen.extend(self.dreiwege_weichen.iter().map(|(id, (gleis, _))| {
            AnyIdSteuerungSerialisiert::DreiwegeWeiche(
                id.clone(),
                DreiwegeWeiche::serialisiere_kopie(&gleis.steuerung),
            )
        }));
        steuerungen.extend(self.kurven_weichen.iter().map(|(id, (gleis, _))| {
            AnyIdSteuerungSerialisiert::KurvenWeiche(
                id.clone(),
                KurvenWeiche::serialisiere_kopie(&gleis.steuerung),
            )
        }));
        steuerungen.extend(self.s_kurven_weichen.iter().map(|(id, (gleis, _))| {
            AnyIdSteuerungSerialisiert::SKurvenWeiche(
                id.clone(),
                SKurvenWeiche::serialisiere_kopie(&gleis.steuerung),
            )
        }));
        steuerungen.extend(self.kreuzungen.iter().map(|(id, (gleis, _))| {
            AnyIdSteuerungSerialisiert::Kreuzung(
                id.clone(),
                Kreuzung::serialisiere_kopie(&gleis.steuerung),
            )
        }));
        steuerungen
    }

    /// Erstelle eine leere [`GleiseDaten`]-Struktur.
    #[must_use]
    pub fn neu() -> Self {
        GleiseDaten {
            geraden: GleisMap::new(),
            kurven: GleisMap::new(),
            weichen: GleisMap::new(),
            dreiwege_weichen: GleisMap::new(),
            kurven_weichen: GleisMap::new(),
            s_kurven_weichen: GleisMap::new(),
            kreuzungen: GleisMap::new(),
            rstern: RStern::new(),
        }
    }
}

/// Fehler beim [`hinzufügen`](crate::gleise::Gleise::hinzufügen) eines Gleises.
#[derive(Debug, Clone, zugkontrolle_macros::From)]
pub enum HinzufügenFehler {
    /// Unbekannte Definition-Id für das neue Gleis.
    DefinitionNichtGefunden(AnyDefinitionId),
    /// Es ist aktuell keine [`GleisId`] verfügbar.
    KeineIdVerfügbar(KeineIdVerfügbar),
}

impl GleiseDaten {
    /// Füge ein neues [`Gleis`] hinzu.
    ///
    /// ## Errors
    ///
    /// Es wurde kein zur [`DefinitionId`](crate::gleise::id::DefinitionId) gehörende
    /// Definition gefunden, oder es war keine [`GleisId`](crate::gleise::id::GleisId)
    /// verfügbar.
    pub fn hinzufügen(
        &mut self,
        zugtyp: &Zugtyp,
        definition_steuerung: AnyDefinitionIdSteuerung,
        mut position: Position,
        streckenabschnitt: Option<streckenabschnitt::Name>,
        einrasten: bool,
    ) -> Result<AnyId, HinzufügenFehler> {
        /// Hilfs-Makro für [`mit_any_id`].
        macro_rules! hinzufügen_aux {
            ($gleise:expr, $definitionen:expr, $definition_id:expr, $steuerung:expr) => {{
                // Erhalte Definition.
                let Some(definition) = $definitionen.get(&$definition_id) else {
                    return Err(HinzufügenFehler::DefinitionNichtGefunden(AnyDefinitionId::from(
                        $definition_id,
                    )));
                };
                // Passe Position an, wenn es eine Verbindung in der Nähe gibt.
                if einrasten {
                    position =
                        einraste_position(&self.rstern, zugtyp, definition, None, &(), position)
                }
                // Erzeuge neue Id.
                let id = GleisId::neu()?;
                // Berechne Bounding Box.
                let rectangle = Rectangle::from(definition.rechteck_an_position(
                    &(),
                    zugtyp.spurweite,
                    &position,
                ));
                // Füge zu RStern hinzu.
                self.rstern.insert(GeomWithData::new(
                    rectangle.clone(),
                    (
                        AnyGleisDefinitionId::from((id.clone(), $definition_id.clone())),
                        position.clone(),
                    ),
                ));
                // Füge zu GleiseDaten hinzu.
                let bisher = $gleise.insert(
                    id.clone(),
                    (
                        Gleis {
                            definition: $definition_id,
                            steuerung: $steuerung,
                            position,
                            streckenabschnitt,
                        },
                        rectangle,
                    ),
                );
                if let Some(bisher) = bisher {
                    error!("Gleis {bisher:?} mit Id {id:?} ersetzt!");
                }
                // Rückgabewert
                Ok(AnyId::from(id))
            }};
        }
        mit_any_id!(
            {mut self, ref zugtyp},
            [AnyDefinitionIdSteuerung => definition, steuerung] definition_steuerung
             =>hinzufügen_aux!()
        )
    }
}

/// Fehler beim [`bewegen`](crate::gleise::Gleise::bewegen) eines Gleises.
#[derive(Debug, Clone)]
pub enum BewegenFehler {
    /// Unbekannte Definition-Id für das bewegte Gleis.
    DefinitionNichtGefunden(AnyDefinitionId),
    /// Ein unbekanntes Gleis sollte bewegt werden.
    GleisNichtGefunden(AnyId),
}

impl GleiseDaten {
    /// Bewege ein [`Gleis`] an die `neue_position`.
    fn bewegen(
        &mut self,
        zugtyp: &Zugtyp,
        gleis_id: AnyId,
        mut neue_position: Position,
        einrasten: bool,
    ) -> Result<(), BewegenFehler> {
        /// Hilfs-Makro für [`mit_any_id`].
        macro_rules! bewegen_aux {
            ($gleise:expr, $definitionen:expr, $gleis_id:expr) => {{
                // Erhalte Referenz auf das Gleis.
                let Some((gleis, rectangle)) = $gleise.get_mut(&$gleis_id) else {
                    return Err(BewegenFehler::GleisNichtGefunden(AnyId::from($gleis_id)));
                };
                let neues_rectangle = match $definitionen.get(&gleis.definition) {
                    Some(definition) => {
                        // Passe Position an, wenn es eine Verbindung in der Nähe gibt.
                        if einrasten {
                            neue_position = einraste_position(
                                &self.rstern,
                                zugtyp,
                                definition,
                                Some(&AnyId::from($gleis_id.clone())),
                                &(),
                                neue_position,
                            );
                        }
                        // Berechne neue Bounding Box.
                        Rectangle::from(definition.rechteck_an_position(
                            &(),
                            zugtyp.spurweite,
                            &neue_position,
                        ))
                    },
                    None => {
                        return Err(BewegenFehler::DefinitionNichtGefunden(AnyDefinitionId::from(
                            gleis.definition.clone(),
                        )));
                    },
                };
                // Entferne alten Eintrag aus RStern.
                let result = self.rstern.remove(&GeomWithData::new(
                    rectangle.clone(),
                    (
                        AnyGleisDefinitionId::from(($gleis_id.clone(), gleis.definition.clone())),
                        gleis.position.clone(),
                    ),
                ));
                if result.is_none() {
                    error!(
                        "Rectangle für Gleis mit Id {:?} konnte nicht entfernt werden!",
                        $gleis_id
                    );
                }
                // Füge neuen Eintrag zu RStern hinzu.
                self.rstern.insert(GeomWithData::new(
                    neues_rectangle.clone(),
                    (
                        AnyGleisDefinitionId::from(($gleis_id.clone(), gleis.definition.clone())),
                        neue_position.clone(),
                    ),
                ));
                // Aktualisiere gespeicherte Position und Bounding Box.
                gleis.position = neue_position;
                *rectangle = neues_rectangle;
                Ok(())
            }};
        }
        mit_any_id!({mut self, ref zugtyp}, [AnyId => id] gleis_id => bewegen_aux!())
    }
}

/// Fehler beim [`entfernen`](crate::gleise::Gleise::entfernen) eines Gleises.
#[derive(Debug, Clone, Error)]
#[error("Fehler beim entfernen des Gleises {0:?}!")]
pub struct EntfernenFehler(AnyId);

impl GleiseDaten {
    /// Entferne ein [`Gleis`].
    fn entfernen(&mut self, gleis_id: AnyId) -> Result<AnyGleis, EntfernenFehler> {
        /// Hilfs-Makro für [`mit_any_id`].
        macro_rules! entfernen_aux {
            ($gleise:expr, $gleis_id:expr) => {{
                let Some((gleis, rectangle)) = $gleise.remove(&$gleis_id) else {
                    return Err(EntfernenFehler(AnyId::from($gleis_id)));
                };
                let id_clone = $gleis_id.clone();
                let result = self.rstern.remove(&GeomWithData::new(
                    rectangle,
                    (
                        AnyGleisDefinitionId::from(($gleis_id, gleis.definition.clone())),
                        gleis.position.clone(),
                    ),
                ));
                if result.is_none() {
                    error!(
                        "Rectangle für Gleis {gleis:?} mit Id {id_clone:?} konnte nicht entfernt \
                         werden!"
                    );
                }
                Ok(AnyGleis::from(gleis))
            }};
        }
        mit_any_id!({mut self}, [AnyId => id] gleis_id => entfernen_aux!())
    }
}

/// Fehler beim [setzen des Streckenabschnitts](crate::gleise::Gleise::setzte_streckenabschnitt)
/// eines Gleises.
#[derive(Debug, Clone, Error)]
pub struct SetzteStreckenabschnittFehler(AnyId, Option<streckenabschnitt::Name>);

impl Display for SetzteStreckenabschnittFehler {
    fn fmt(&self, formatter: &mut Formatter<'_>) -> fmt::Result {
        #[expect(clippy::use_debug, reason = "Darstellen der Id nur über Debug möglich.")]
        match &self.1 {
            Some(streckenabschnitt) => {
                write!(
                    formatter,
                    "Fehler beim setzten den Streckenabschnittes {streckenabschnitt} für Gleis \
                     {:?}!",
                    self.0
                )
            },
            None => {
                write!(
                    formatter,
                    "Fehler beim entfernen des Streckenabschnittes für Gleis {:?}",
                    self.0
                )
            },
        }
    }
}

impl GleiseDaten {
    /// Setzte (oder entferne) den [Streckenabschnitt] für das [Gleis] assoziiert mit der
    /// [`GleisId`].
    ///
    /// Rückgabewert ist der [`Name`](streckenabschnitt::Name) des bisherigen
    /// [`Streckenabschnittes`](Streckenabschnitt) (falls einer gesetzt war).
    ///
    /// ## Errors
    ///
    /// Es wurde kein zur `gleis_id` gehörendes Gleis gefunden.
    fn setze_streckenabschnitt(
        &mut self,
        gleis_id: AnyId,
        mut streckenabschnitt: Option<streckenabschnitt::Name>,
    ) -> Result<Option<streckenabschnitt::Name>, SetzteStreckenabschnittFehler> {
        /// Hilfs-Makro für [`mit_any_id`].
        macro_rules! setze_streckenabschnitt_aux {
            ($gleise:expr, $gleis_id:expr) => {{
                let Some((gleis, _rectangle)) = $gleise.get_mut(&$gleis_id) else {
                    return Err(SetzteStreckenabschnittFehler(
                        AnyId::from($gleis_id),
                        streckenabschnitt,
                    ));
                };
                std::mem::swap(&mut gleis.streckenabschnitt, &mut streckenabschnitt);
                Ok(streckenabschnitt)
            }};
        }
        mit_any_id!({mut self}, [AnyId => id] gleis_id => setze_streckenabschnitt_aux!())
    }

    /// Entferne einen [`Streckenabschnitt`] aus allen Gleisen.
    fn entferne_streckenabschnitt(&mut self, streckenabschnitt: &streckenabschnitt::Name) {
        for (gleis, _rectangle) in self.geraden.values_mut() {
            if Some(streckenabschnitt) == gleis.streckenabschnitt.as_ref() {
                gleis.streckenabschnitt = None;
            }
        }
        /// Hilfs-Makro für [`mit_any_id`].
        macro_rules! entferne_streckenabschnitt_aux {
            ($($gleis_map: ident),* $(,)?) => {{$(
                for (_id, (gleis, _rectangle)) in self.$gleis_map.iter_mut() {
                    if Some(streckenabschnitt) == gleis.streckenabschnitt.as_ref() {
                        gleis.streckenabschnitt = None;
                    }
                }
            )*}};
        }
        entferne_streckenabschnitt_aux!(
            geraden,
            kurven,
            weichen,
            dreiwege_weichen,
            kurven_weichen,
            s_kurven_weichen,
            kreuzungen,
        );
    }
}

/// Das Gleis wurde nicht gefunden.
#[derive(Debug, Clone, Error)]
#[error("Gleis {0:?} nicht gefunden!")]
pub struct GleisNichtGefunden(AnyId);

impl GleiseDaten {
    /// Aktualisiere die serielle GUI-Kopie der Steuerung eines Gleises.
    fn steuerung_aktualisieren(
        &mut self,
        gleis_steuerung: AnyIdSteuerungSerialisiert,
    ) -> Result<(), GleisNichtGefunden> {
        macro_rules! aktualisiere {
            ($gleise:expr, $id:expr, $serialisiert:expr, $typ:ty) => {{
                let Some((gleis, _rectangle)) = $gleise.get_mut(&$id) else {
                    return Err(GleisNichtGefunden(AnyId::from($id)));
                };
                gleis.steuerung = <$typ>::kopie_von_serialisiert(&$serialisiert);
                Ok(())
            }};
        }
        match gleis_steuerung {
            AnyIdSteuerungSerialisiert::Gerade(id, steuerung) => {
                aktualisiere!(self.geraden, id, steuerung, Gerade)
            },
            AnyIdSteuerungSerialisiert::Kurve(id, steuerung) => {
                aktualisiere!(self.kurven, id, steuerung, Kurve)
            },
            AnyIdSteuerungSerialisiert::Weiche(id, steuerung) => {
                aktualisiere!(self.weichen, id, steuerung, Weiche)
            },
            AnyIdSteuerungSerialisiert::DreiwegeWeiche(id, steuerung) => {
                aktualisiere!(self.dreiwege_weichen, id, steuerung, DreiwegeWeiche)
            },
            AnyIdSteuerungSerialisiert::KurvenWeiche(id, steuerung) => {
                aktualisiere!(self.kurven_weichen, id, steuerung, KurvenWeiche)
            },
            AnyIdSteuerungSerialisiert::SKurvenWeiche(id, steuerung) => {
                aktualisiere!(self.s_kurven_weichen, id, steuerung, SKurvenWeiche)
            },
            AnyIdSteuerungSerialisiert::Kreuzung(id, steuerung) => {
                aktualisiere!(self.kreuzungen, id, steuerung, Kreuzung)
            },
        }
    }

    /// Sind für ein Gleis Anschlüsse definiert?
    fn hat_steuerung(&self, gleis: AnyId) -> Result<bool, GleisNichtGefunden> {
        /// Hilfs-Makro für [`mit_any_id`].
        macro_rules! hat_steuerung_aux {
            ($gleise:expr, $gleis_id:expr) => {{
                let (
                    Gleis { steuerung, definition: _, position: _, streckenabschnitt: _ },
                    _rectangle,
                ) = $gleise.get(&$gleis_id).ok_or(GleisNichtGefunden(AnyId::from($gleis_id)))?;
                Ok(steuerung.is_some())
            }};
        }
        mit_any_id!(
            {ref self},
            [AnyId => gleis_id] gleis
            => hat_steuerung_aux!()
        )
    }
}

/// Wie weit kann neben ein Gleis geklickt werden, so dass es trotzdem erkannt wird.
const KLICK_GENAUIGKEIT: Skalar = Skalar(5.);

impl GleiseDaten {
    /// Erhalte die Id, Steuerung, relative Klick-Position, Winkel und Streckenabschnitt des Gleises
    /// an der gesuchten Position.
    fn gleis_an_position(
        &self,
        zugtyp: &Zugtyp,
        canvas_pos: Vektor,
    ) -> Option<(AnyIdSteuerung, Vektor, Winkel, Option<streckenabschnitt::Name>)> {
        let mut ergebnis = None;
        for geom_with_data in self.rstern.locate_all_at_point(canvas_pos) {
            let (gleis_definition_id, position) = &geom_with_data.data;
            #[expect(
                clippy::arithmetic_side_effects,
                reason = "Wie f32: Schlimmstenfalls kommt es zu Genauigkeits-Problemen."
            )]
            let relative_pos = canvas_pos - position.punkt;
            #[expect(
                clippy::arithmetic_side_effects,
                reason = "Wie f32: Schlimmstenfalls kommt es zu Genauigkeits-Problemen."
            )]
            let rotated_pos = relative_pos.rotiert(&(-position.winkel));
            /// Hilfs-Makro für [`mit_any_id`].
            macro_rules! gleis_an_position_aux {
                ($gleise:expr, $definitionen:expr, $gleis_id:expr, $definition_id:expr) => {{
                    let (gleis, _rectangle) = $gleise.get($gleis_id)?;
                    let definition = $definitionen.get($definition_id)?;
                    let erzeuge_ergebnis_für_gleis = || {
                        Some((
                            AnyIdSteuerung::from(($gleis_id.clone(), gleis.steuerung.clone())),
                            relative_pos,
                            position.winkel,
                            gleis.streckenabschnitt.clone(),
                        ))
                    };
                    match definition.innerhalb(
                        &(),
                        zugtyp.spurweite,
                        rotated_pos,
                        KLICK_GENAUIGKEIT,
                    ) {
                        Innerhalb::Innerhalb => {
                            return erzeuge_ergebnis_für_gleis();
                        },
                        Innerhalb::Toleranz if ergebnis.is_none() => {
                            ergebnis = erzeuge_ergebnis_für_gleis();
                        },
                        Innerhalb::Toleranz | Innerhalb::Außerhalb => {},
                    }
                }};
            }
            mit_any_id!(
                {ref self, ref zugtyp},
                [AnyGleisDefinitionId => gleis_id, definition_id] gleis_definition_id
                => gleis_an_position_aux!()
            );
        }
        ergebnis
    }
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
        steuerung::{
            geschwindigkeit::{
                GeschwindigkeitSerialisiert, MittelleiterSerialisiert, Name as GeschwindigkeitsName,
            },
            kontakt::KontaktSerialisiert,
            status::GeschwindigkeitStatus,
            streckenabschnitt,
        },
        zugtyp::Zugtyp,
    };
    use zugkontrolle_id::GleisId;
    use zugkontrolle_typen::{
        Zeichnen as _, canvas::Position, nachschlagen::Nachschlagen as _, skalar::Skalar,
        vektor::Vektor, winkel::Winkel,
    };

    use crate::zustand::{
        Anlage, GeschwindigkeitEntferntFehler, Gleis, GleisSerialisiert, RStern,
        StreckenabschnittEntferntFehler, einraste_position, Änderung, ÄnderungFehler,
        überlappende_verbindungen,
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
    fn änderegeschwindigkeit_wird_von_anlage_angewandt() {
        let mut anlage = Anlage::neu(Zugtyp::lego().clone());
        let name = GeschwindigkeitsName("Fahrt".to_owned());
        let status = GeschwindigkeitStatus::neu(
            GeschwindigkeitSerialisiert { leiter: MittelleiterSerialisiert::default().into() },
            0,
            None,
        );
        anlage
            .anwenden(Änderung::GeschwindigkeitHinzugefügt { name: name.clone(), status })
            .expect("Geschwindigkeit hinzufügen");
        assert_eq!(anlage.geschwindigkeit_status(&name).map(|kopie| kopie.wert), Ok(0));
        anlage
            .anwenden(Änderung::GeschwindigkeitEntfernt { name: name.clone() })
            .expect("Geschwindigkeit entfernen");
        assert!(matches!(
            anlage.geschwindigkeit_status(&name),
            Err(GeschwindigkeitEntferntFehler(_))
        ));
    }

    #[test]
    fn unbekannte_entfernung_wird_von_anlage_gemeldet() {
        let mut anlage = Anlage::neu(Zugtyp::lego().clone());
        let geschwindigkeit = GeschwindigkeitsName("Unbekannt".to_owned());
        let fehler = anlage
            .anwenden(Änderung::GeschwindigkeitEntfernt { name: geschwindigkeit.clone() })
            .expect_err("Unbekannte Geschwindigkeit darf nicht entfernt werden");
        assert_eq!(
            fehler,
            ÄnderungFehler::Geschwindigkeit(GeschwindigkeitEntferntFehler(geschwindigkeit))
        );

        let streckenabschnitt = streckenabschnitt::Name("Unbekannt".to_owned());
        let strecken_fehler = anlage
            .anwenden(Änderung::StreckenabschnittEntfernt { name: streckenabschnitt.clone() })
            .expect_err("Unbekannter Streckenabschnitt darf nicht entfernt werden");
        assert_eq!(
            strecken_fehler,
            ÄnderungFehler::Streckenabschnitt(StreckenabschnittEntferntFehler(streckenabschnitt))
        );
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
