//! Struktur zum Speichern aller Gleise.

use std::{
    any::{TypeId, type_name},
    collections::hash_map::HashMap,
    fmt::{self, Debug, Display, Formatter},
    sync::mpsc::Sender,
};

use iced::{
    Color,
    widget::canvas::{
        Text,
        fill::{self, Fill},
        stroke::{self, Stroke},
    },
};
use log::error;
use nonempty::{NonEmpty, nonempty};
use rstar::{
    RTree, RTreeObject as _,
    primitives::{GeomWithData, Rectangle},
};
use thiserror::Error;
use zugkontrolle_anschluss::{
    Fehler, Lager,
    de_serialisieren::{Anschlüsse, Ergebnis, Reserviere, Serialisiere},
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
    modell::{Ereignis, Status},
    steuerung::{
        aktualisieren::{Aktualisieren, MitSteuerung, SomeAktualisierenSender, Steuerung},
        geschwindigkeit::{self, Geschwindigkeit},
        kontakt::Kontakt,
        plan::{
            self, GeradeWeicheId, HandleIds, KontaktId, LaufzeitIds, Plan, PlanMitIds, Übersetzen,
        },
        status::{GeschwindigkeitStatus, KontaktStatus, StreckenabschnittStatus, WeicheStatus},
        streckenabschnitt::{self, Streckenabschnitt},
    },
    weiche::{
        dreiwege::DreiwegeWeiche, gerade::Weiche, kurve::KurvenWeiche, s_kurve::SKurvenWeiche,
    },
    zugtyp::Zugtyp,
};
use zugkontrolle_id::{GleisId, eindeutig::KeineIdVerfügbar};
use zugkontrolle_typen::{
    Innerhalb, Transparenz, Zeichnen,
    canvas::{
        Frame, Position,
        pfad::{self, Transformation},
    },
    farbe::Farbe,
    mm::Spurweite,
    nachschlagen::Nachschlagen as _,
    rechteck::Rechteck,
    skalar::Skalar,
    vektor::Vektor,
    verbindung::{self, Verbindung},
    winkel::{self, Winkel},
};

use self::v4::GleisSerialisiert;
use crate::knopf;

pub mod de_serialisieren;
pub mod v2;
pub mod v3;
pub mod v4;
pub mod v6;

/// Definition und Position eines Gleises.
#[derive(zugkontrolle_macros::Debug, zugkontrolle_macros::Clone)]
#[zugkontrolle_debug(<T as MitSteuerung>::Steuerung: Debug)]
#[zugkontrolle_clone(<T as MitSteuerung>::Steuerung: Clone)]
#[zugkontrolle_clone(<T as MitSteuerung>::SelfUnit: Clone)]
pub struct Gleis<T: MitSteuerung>
where
    <T as MitSteuerung>::SelfUnit: 'static,
{
    /// Die [`Zeichnen`]-Definition des Gleises.
    pub definition: DefinitionId<T>,
    /// Die [`Anschlüsse`](anschluss::Anschluss) des Gleises.
    pub steuerung: <T as MitSteuerung>::Steuerung,
    /// Die Position des Gleises auf dem [`Canvas`](iced::widget::canvas::Canvas).
    pub position: Position,
    /// Der [`Streckenabschnitt`] des Gleises.
    pub streckenabschnitt: Option<streckenabschnitt::Name>,
}

erzeuge_any_enum! {
    (pub) AnyGleis,
    "Ein beliebiges Gleis.",
    [Debug, Clone],
    (Gleis<[]>),
}

impl<T> Serialisiere<GleisSerialisiert<T>> for Gleis<T>
where
    T: MitSteuerung,
{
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

impl<T> Reserviere<Gleis<T>> for GleisSerialisiert<T>
where
    T: 'static + MitSteuerung,
{
    type MoveArg = ();
    type MutRefArg = ();
    type RefArg = HashMap<zugkontrolle_id::Repräsentation, DefinitionId<T>>;

    fn reserviere(
        self,
        lager: &mut Lager,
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

/// Streckenabschnitte und ihre Namen.
pub(crate) type StreckenabschnittMap =
    HashMap<streckenabschnitt::Name, (Streckenabschnitt, Option<geschwindigkeit::Name>)>;
type StreckenabschnittStatusMap = HashMap<streckenabschnitt::Name, StreckenabschnittStatus>;
/// Geschwindigkeiten und ihre Namen.
type GeschwindigkeitMap = HashMap<geschwindigkeit::Name, Geschwindigkeit>;

/// Alle [Gleise](Gleis), [Geschwindigkeiten](Geschwindigkeit),
/// [`Streckenabschnitte`](Streckenabschnitt), [Pläne](PlanMitIds),
/// sowie der verwendete [`Zugtyp`].
#[derive(Debug)]
pub(crate) struct Zustand {
    /// Der verwendete Zugtyp.
    zugtyp: Zugtyp,
    /// Aktuell bekannte Geschwindigkeiten.
    geschwindigkeiten: GeschwindigkeitMap,
    /// Kopierter Laufzeitstatus bekannter Geschwindigkeiten.
    geschwindigkeits_status: HashMap<geschwindigkeit::Name, GeschwindigkeitStatus>,
    /// Aktuell bekannte Streckenabschnitte.
    streckenabschnitte: StreckenabschnittMap,
    /// Kopierter Laufzeitstatus bekannter Streckenabschnitte.
    streckenabschnitt_status: HashMap<streckenabschnitt::Name, StreckenabschnittStatus>,
    /// Kopierter Laufzeitstatus bekannter Weichen.
    weichen_status: HashMap<String, WeicheStatus>,
    /// Kopierter Laufzeitstatus bekannter Kontakte.
    kontakt_status: HashMap<String, KontaktStatus>,
    /// Aktuell bekannte Gleise.
    gleise: GleiseDaten,
    /// Aktuell bekannte Pläne.
    ///
    /// Pläne referenzieren Steuerungen nur über Ids/Namen,
    /// siehe [`Zustand::verknüpfe`] um einen ausführbaren [`Plan`] zu erhalten.
    pläne: HashMap<plan::Name, PlanMitIds>,
}

/// Fehler beim Verknüpfen der Ids eines [`PlanMitIds`] in die zugehörigen Steuerungen.
#[derive(Debug, Clone)]
pub enum VerknüpfenFehler {
    /// Es gibt keinen Plan mit dem Namen.
    PlanNichtGefunden(plan::Name),
    /// Die [`Geschwindigkeit`] wurde nicht gefunden.
    GeschwindigkeitNichtGefunden(geschwindigkeit::Name),
    /// Der [`Streckenabschnitt`] wurde nicht gefunden.
    StreckenabschnittNichtGefunden(streckenabschnitt::Name),
    /// Das Gleis wurde nicht gefunden.
    GleisNichtGefunden(AnyId),
    /// Das Gleis hat keine Steuerung.
    KeineSteuerung(AnyId),
}

/// Ersetze die Ids eines Plans durch die Steuerungen des [`Zustands`](Zustand).
struct HandleVerknüpfer<'t, Nachricht> {
    /// Der [`Zustand`], in dem die Steuerungen gesucht werden.
    zustand: &'t Zustand,
    /// Der [`Sender`] für [`Aktualisieren`]-Nachrichten bei Änderungen einer Steuerung.
    sender: &'t Sender<Nachricht>,
}

impl<Nachricht: 'static + From<Aktualisieren> + Send> HandleVerknüpfer<'_, Nachricht> {
    /// Erzeuge eine [`Steuerung`], die bei Änderung eine [`Aktualisieren`]-Nachricht schickt.
    fn steuerung<T>(&self, steuerung: T) -> Steuerung<T> {
        Steuerung::neu(steuerung, (self.sender.clone(), Nachricht::from))
    }

    /// Erhalte die Steuerung eines Gleises.
    fn gleis_steuerung<T, S>(
        &self,
        gleise: &GleisMap<T>,
        id: &GleisId<T>,
    ) -> Result<Steuerung<S>, VerknüpfenFehler>
    where
        T: MitSteuerung<Steuerung = Option<S>>,
        <T as MitSteuerung>::SelfUnit: 'static,
        S: Clone,
        AnyId: From<GleisId<T>>,
    {
        let (gleis, _rectangle) = gleise
            .get(id)
            .ok_or_else(|| VerknüpfenFehler::GleisNichtGefunden(id.clone().into()))?;
        let steuerung = gleis
            .steuerung
            .clone()
            .ok_or_else(|| VerknüpfenFehler::KeineSteuerung(id.clone().into()))?;
        Ok(self.steuerung(steuerung))
    }
}

impl<Nachricht: 'static + From<Aktualisieren> + Send> Übersetzen<LaufzeitIds, HandleIds>
    for HandleVerknüpfer<'_, Nachricht>
{
    type Fehler = VerknüpfenFehler;

    fn geschwindigkeit(
        &mut self,
        geschwindigkeit: geschwindigkeit::Name,
    ) -> Result<Geschwindigkeit, VerknüpfenFehler> {
        self.zustand
            .geschwindigkeiten
            .get(&geschwindigkeit)
            .cloned()
            .ok_or(VerknüpfenFehler::GeschwindigkeitNichtGefunden(geschwindigkeit))
    }

    fn streckenabschnitt(
        &mut self,
        streckenabschnitt: streckenabschnitt::Name,
    ) -> Result<Steuerung<Streckenabschnitt>, VerknüpfenFehler> {
        let (gefunden, _geschwindigkeit) = self
            .zustand
            .streckenabschnitte
            .get(&streckenabschnitt)
            .ok_or(VerknüpfenFehler::StreckenabschnittNichtGefunden(streckenabschnitt))?;
        Ok(self.steuerung(gefunden.clone()))
    }

    fn gerade_weiche(
        &mut self,
        weiche: <LaufzeitIds as plan::PlanIds>::GeradeWeiche,
    ) -> Result<Steuerung<plan::GeradeWeiche>, VerknüpfenFehler> {
        let gleise = &self.zustand.gleise;
        match weiche {
            GeradeWeicheId::Weiche(id) => self.gleis_steuerung(&gleise.weichen, &id),
            GeradeWeicheId::SKurvenWeiche(id) => {
                self.gleis_steuerung(&gleise.s_kurven_weichen, &id)
            },
            GeradeWeicheId::Kreuzung(id) => self.gleis_steuerung(&gleise.kreuzungen, &id),
        }
    }

    fn kurven_weiche(
        &mut self,
        weiche: GleisId<KurvenWeiche>,
    ) -> Result<Steuerung<plan::KurvenWeiche>, VerknüpfenFehler> {
        self.gleis_steuerung(&self.zustand.gleise.kurven_weichen, &weiche)
    }

    fn dreiwege_weiche(
        &mut self,
        weiche: GleisId<DreiwegeWeiche>,
    ) -> Result<Steuerung<plan::DreiwegeWeiche>, VerknüpfenFehler> {
        self.gleis_steuerung(&self.zustand.gleise.dreiwege_weichen, &weiche)
    }

    fn kontakt(
        &mut self,
        kontakt: <LaufzeitIds as plan::PlanIds>::Kontakt,
    ) -> Result<Steuerung<Kontakt>, VerknüpfenFehler> {
        let gleise = &self.zustand.gleise;
        match kontakt {
            KontaktId::Gerade(id) => self.gleis_steuerung(&gleise.geraden, &id),
            KontaktId::Kurve(id) => self.gleis_steuerung(&gleise.kurven, &id),
        }
    }
}

/// Die gesuchte [`Geschwindigkeit`] wurde entfernt.
#[derive(Debug)]
pub struct GeschwindigkeitEntferntFehler(pub geschwindigkeit::Name);

/// Der gesuchte [`Streckenabschnitt`] wurde entfernt.
#[derive(Debug)]
pub struct StreckenabschnittEntferntFehler(pub streckenabschnitt::Name);

impl Zustand {
    /// Erstelle einen neuen [`Zustand`].
    pub(crate) fn neu(zugtyp: Zugtyp) -> Self {
        Zustand {
            zugtyp,
            geschwindigkeiten: GeschwindigkeitMap::new(),
            geschwindigkeits_status: HashMap::new(),
            streckenabschnitte: StreckenabschnittMap::new(),
            streckenabschnitt_status: HashMap::new(),
            weichen_status: HashMap::new(),
            kontakt_status: HashMap::new(),
            gleise: GleiseDaten::neu(),
            pläne: HashMap::new(),
        }
    }

    /// Aktualisiere die GUI-Kopie aus einem Modell-Ereignis.
    pub(crate) fn modell_status(&mut self, ereignis: &Ereignis) {
        match ereignis {
            Ereignis::Status(status) => match status {
                Status::Geschwindigkeit { name, wert, fahrtrichtung } => {
                    if let Some(kopie) = self.geschwindigkeits_status.get_mut(name) {
                        kopie.wert = *wert;
                        kopie.fahrtrichtung = *fahrtrichtung;
                    }
                },
                Status::Streckenabschnitt { name, fließend } => {
                    if let Some(kopie) = self.streckenabschnitt_status.get_mut(name) {
                        kopie.fließend =
                            if *fließend { Fließend::Fließend } else { Fließend::Gesperrt };
                    }
                },
                Status::Weiche { name, richtung } => {
                    let status = WeicheStatus {
                        name: zugkontrolle_gleis::steuerung::weiche::Name(name.clone()),
                        richtung: richtung.clone(),
                    };
                    let _ = self.weichen_status.insert(name.clone(), status);
                },
                Status::Kontakt { name, level } => {
                    if let Some(kopie) = self.kontakt_status.get_mut(name) {
                        kopie.level = Some(*level);
                    }
                },
            },
            Ereignis::AusführungBeendet { .. } => {},
        }
    }

    /// verknüpfe die Ids eines Plans in die zugehörigen Steuerungen auf.
    ///
    /// Der erhaltene [`Plan`] ist ausführbar.
    ///
    /// ## Errors
    ///
    /// Eine referenzierte Geschwindigkeit, ein Streckenabschnitt oder ein Gleis (oder dessen
    /// Steuerung) existiert nicht (mehr).
    pub(crate) fn verknüpfe<Nachricht: 'static + From<Aktualisieren> + Send>(
        &self,
        plan: &PlanMitIds,
        sender: &Sender<Nachricht>,
    ) -> Result<Plan, VerknüpfenFehler> {
        HandleVerknüpfer { zustand: self, sender }.übersetze_plan(plan.clone())
    }

    /// verknüpfe die Ids des Plans mit dem Namen `name` in die zugehörigen Steuerungen auf.
    ///
    /// ## Errors
    ///
    /// Es gibt keinen Plan mit dem Namen, oder siehe [`Zustand::verknüpfe`].
    pub(crate) fn verknüpfe_plan<Nachricht: 'static + From<Aktualisieren> + Send>(
        &self,
        name: &plan::Name,
        sender: &Sender<Nachricht>,
    ) -> Result<Plan, VerknüpfenFehler> {
        let plan = self
            .pläne
            .get(name)
            .ok_or_else(|| VerknüpfenFehler::PlanNichtGefunden(name.clone()))?;
        self.verknüpfe(plan, sender)
    }

    /// Erhalte den verwendeten [Zugtyp].
    pub(crate) fn zugtyp(&self) -> &Zugtyp {
        &self.zugtyp
    }

    /// Erhalte die aktuell bekannten [Geschwindigkeiten](Geschwindigkeit).
    pub(crate) fn geschwindigkeiten(&self) -> &GeschwindigkeitMap {
        &self.geschwindigkeiten
    }

    /// Erhalte die GUI-Kopien aller Geschwindigkeiten.
    pub(crate) fn geschwindigkeits_status(
        &self,
    ) -> &HashMap<geschwindigkeit::Name, GeschwindigkeitStatus> {
        &self.geschwindigkeits_status
    }

    /// Erhalte die GUI-Kopie einer Geschwindigkeit.
    pub(crate) fn geschwindigkeit_status(
        &self,
        name: &geschwindigkeit::Name,
    ) -> Result<&GeschwindigkeitStatus, GeschwindigkeitEntferntFehler> {
        self.geschwindigkeits_status
            .get(name)
            .ok_or_else(|| GeschwindigkeitEntferntFehler(name.clone()))
    }

    /// Erhalte eine Referenz der [Geschwindigkeit] mit Name `name`.
    pub(crate) fn geschwindigkeit(
        &self,
        name: &geschwindigkeit::Name,
    ) -> Result<&Geschwindigkeit, GeschwindigkeitEntferntFehler> {
        self.geschwindigkeiten.get(name).ok_or_else(|| GeschwindigkeitEntferntFehler(name.clone()))
    }

    /// Erhalte eine veränderliche Referenz der [Geschwindigkeit] mit Name `name`.
    pub(crate) fn geschwindigkeit_mut(
        &mut self,
        name: &geschwindigkeit::Name,
    ) -> Result<&mut Geschwindigkeit, GeschwindigkeitEntferntFehler> {
        self.geschwindigkeiten
            .get_mut(name)
            .ok_or_else(|| GeschwindigkeitEntferntFehler(name.clone()))
    }

    /// Füge eine neue [Geschwindigkeit] hinzu.
    ///
    /// Wenn es bereits eine [Geschwindigkeit] mit Name `name` gibt,
    /// wird diese ersetzt und zurückgegeben.
    pub(crate) fn geschwindigkeit_hinzufügen(
        &mut self,
        name: geschwindigkeit::Name,
        geschwindigkeit: Geschwindigkeit,
    ) -> Option<Geschwindigkeit> {
        let serialisiert = geschwindigkeit.serialisiere();
        let wert = geschwindigkeit.aktuelle_geschwindigkeit();
        let fahrtrichtung = geschwindigkeit.aktuelle_fahrtrichtung();
        let _ = self
            .geschwindigkeits_status
            .insert(name.clone(), GeschwindigkeitStatus::neu(serialisiert, wert, fahrtrichtung));
        self.geschwindigkeiten.insert(name, geschwindigkeit)
    }

    /// Entferne eine [Geschwindigkeit] mit Name `name` und gebe sie zurück.
    ///
    /// ## Errors
    ///
    /// Es gibt keine [Geschwindigkeit] mit Name `name`.
    pub(crate) fn geschwindigkeit_entfernen(
        &mut self,
        name: &geschwindigkeit::Name,
    ) -> Result<Geschwindigkeit, GeschwindigkeitEntferntFehler> {
        let _ = self.geschwindigkeits_status.remove(name);
        for (_streckenabschnitt, geschwindigkeit) in self.streckenabschnitte.values_mut() {
            if Some(name) == geschwindigkeit.as_ref() {
                *geschwindigkeit = None;
            }
        }
        self.geschwindigkeiten
            .remove(name)
            .ok_or_else(|| GeschwindigkeitEntferntFehler(name.clone()))
    }

    /// Erhalte die aktuell bekannten [Streckenabschnitte](Streckenabschnitt).
    pub(crate) fn streckenabschnitte(&self) -> &StreckenabschnittMap {
        &self.streckenabschnitte
    }

    /// Erhalte die GUI-Kopien aller Streckenabschnitte.
    pub(crate) fn streckenabschnitt_status_map(
        &self,
    ) -> &HashMap<streckenabschnitt::Name, StreckenabschnittStatus> {
        &self.streckenabschnitt_status
    }

    /// Erhalte die GUI-Kopie eines Streckenabschnitts.
    pub(crate) fn streckenabschnitt_status(
        &self,
        name: &streckenabschnitt::Name,
    ) -> Result<&StreckenabschnittStatus, StreckenabschnittEntferntFehler> {
        self.streckenabschnitt_status
            .get(name)
            .ok_or_else(|| StreckenabschnittEntferntFehler(name.clone()))
    }

    /// Erhalte eine Referenz des [Streckenabschnittes](Streckenabschnitt)
    /// und der assoziierten [Geschwindigkeit] mit Name `name`.
    pub(crate) fn streckenabschnitt(
        &self,
        name: &streckenabschnitt::Name,
    ) -> Result<&(Streckenabschnitt, Option<geschwindigkeit::Name>), StreckenabschnittEntferntFehler>
    {
        self.streckenabschnitte
            .get(name)
            .ok_or_else(|| StreckenabschnittEntferntFehler(name.clone()))
    }

    /// Erhalte eine veränderliche Referenz des [Streckenabschnittes](Streckenabschnitt)
    /// und der assoziierten [Geschwindigkeit] mit Name `name`.
    pub(crate) fn streckenabschnitt_mut(
        &mut self,
        name: &streckenabschnitt::Name,
    ) -> Result<
        &mut (Streckenabschnitt, Option<geschwindigkeit::Name>),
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
    pub(crate) fn streckenabschnitt_hinzufügen(
        &mut self,
        name: streckenabschnitt::Name,
        streckenabschnitt: Streckenabschnitt,
        geschwindigkeit: Option<geschwindigkeit::Name>,
    ) -> Option<(Streckenabschnitt, Option<geschwindigkeit::Name>)> {
        let serialisiert = streckenabschnitt.serialisiere();
        let fließend = streckenabschnitt.fließend();
        let _ = self
            .streckenabschnitt_status
            .insert(name.clone(), StreckenabschnittStatus::neu(serialisiert, fließend));
        self.streckenabschnitte.insert(name, (streckenabschnitt, geschwindigkeit))
    }

    /// Entferne einen [Streckenabschnitt] mit Name `name` und gebe sie zurück.
    ///
    /// ## Errors
    ///
    /// Es gibt keinen [Streckenabschnitt] mit Name `name`.
    pub(crate) fn streckenabschnitt_entfernen(
        &mut self,
        name: &streckenabschnitt::Name,
    ) -> Result<(Streckenabschnitt, Option<geschwindigkeit::Name>), StreckenabschnittEntferntFehler>
    {
        let _ = self.streckenabschnitt_status.remove(name);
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
    pub(crate) fn hinzufügen(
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
    pub(crate) fn bewegen(
        &mut self,
        gleis_id: impl Into<AnyId>,
        position: Position,
        einrasten: bool,
    ) -> Result<(), BewegenFehler> {
        self.gleise.bewegen(&self.zugtyp, gleis_id.into(), position, einrasten)
    }

    /// Entferne das [Gleis] assoziiert mit der [`GleisId`].
    pub(crate) fn entfernen(
        &mut self,
        gleis_id: impl Into<AnyId>,
    ) -> Result<AnyGleis, EntfernenFehler> {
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
    pub(crate) fn setze_streckenabschnitt(
        &mut self,
        gleis_id: impl Into<AnyId>,
        streckenabschnitt: Option<streckenabschnitt::Name>,
    ) -> Result<Option<streckenabschnitt::Name>, SetzteStreckenabschnittFehler> {
        self.gleise.setze_streckenabschnitt(gleis_id.into(), streckenabschnitt)
    }

    /// Aktualisiere die Steuerung für ein [`Gleis`].
    ///
    /// ## Errors
    ///
    /// Es wurde kein zur [`GleisId`](crate::gleise::id::GleisId) gehörendes Gleis gefunden.
    pub(crate) fn steuerung_aktualisieren(
        &mut self,
        lager: &mut Lager,
        gleis_steuerung: AnyIdSteuerungSerialisiert,
        sender: SomeAktualisierenSender,
    ) -> Result<(), Box<SteuerungAktualisierenFehler>> {
        self.gleise.steuerung_aktualisieren(lager, gleis_steuerung, sender)
    }

    /// Sind für ein Gleis Anschlüsse definiert?
    ///
    /// ## Errors
    ///
    /// Es wurde kein zur [`GleisId`](crate::gleise::id::GleisId) gehörendes Gleis gefunden.
    pub(crate) fn hat_steuerung(&self, gleis: AnyId) -> Result<bool, GleisNichtGefunden> {
        self.gleise.hat_steuerung(gleis)
    }

    /// Füge die Darstellung aller Gleise dem Frame hinzu.
    pub(crate) fn darstellen_aller_gleise<Thema: knopf::Catalog>(
        &self,
        frame: &mut Frame<'_>,
        transparent_hintergrund: impl Fn(AnyId, Fließend) -> Transparenz,
        ist_gehalten: impl Fn(AnyId) -> bool,
        farbe: Farbe,
        skalieren: Skalar,
        thema: &Thema,
    ) {
        self.gleise.darstellen_aller_gleise(
            frame,
            &self.zugtyp,
            &self.streckenabschnitt_status,
            transparent_hintergrund,
            ist_gehalten,
            farbe,
            skalieren,
            thema,
        );
    }

    /// Erhalte die Id, Steuerung, relative Klick-Position, Winkel und Streckenabschnitt
    /// des Gleises an der gesuchten Position.
    pub(crate) fn gleis_an_position(&self, canvas_pos: Vektor) -> Option<GleisAnPosition<'_>> {
        let (id_steuerung, position, winkel, streckenabschnitt_id) =
            self.gleise.gleis_an_position(&self.zugtyp, canvas_pos)?;
        let streckenabschnitt = streckenabschnitt_id.and_then(|streckenabschnitt_name| {
            self.streckenabschnitte
                .get(&streckenabschnitt_name)
                .map(|(streckenabschnitt, _geschwindigkeit_name)| streckenabschnitt)
        });
        Some(GleisAnPosition { id_steuerung, position, winkel, streckenabschnitt })
    }
}

/// Hilfs-Struktur für [`Zustand::gleis_an_position`]:
/// Informationen über das Gleis an der gesuchten Position.
pub(crate) struct GleisAnPosition<'t> {
    /// Id, Steuerung.
    pub id_steuerung: AnyIdSteuerung,
    /// Relative Klick-Position.
    pub position: Vektor,
    /// Winkel.
    pub winkel: Winkel,
    /// Streckenabschnitt.
    pub streckenabschnitt: Option<&'t Streckenabschnitt>,
}

/// Alle Gleise, sowie das Rechteck zum speichern im [`RStern`] mit ihrer Id.
type GleisMap<T> = HashMap<GleisId<T>, (Gleis<T>, Rectangle<Vektor>)>;

/// Ein Element im [`RStern`].
type RSternEintrag = GeomWithData<Rectangle<Vektor>, (AnyGleisDefinitionId, Position)>;

/// Alle Gleise/GleisIds, optimiert für die örtliche Suche,
/// z.B. alle Einträge innerhalb eines Rechtecks.
pub(crate) type RStern = RTree<RSternEintrag>;

/// Alle aktuell bekannten Gleise.
#[derive(Debug)]
pub(crate) struct GleiseDaten {
    /// Alle bekannten [`Geraden`](Gerade).
    geraden: GleisMap<Gerade>,
    /// Alle bekannten [`Kurven`](Kurve).
    kurven: GleisMap<Kurve>,
    /// Alle bekannten [`Weichen`](Weiche).
    weichen: GleisMap<Weiche>,
    /// Alle bekannten [`DreiwegeWeichen`](DreiwegeWeiche).
    dreiwege_weichen: GleisMap<DreiwegeWeiche>,
    /// Alle bekannten [`KurvenWeichen`](KurvenWeiche).
    kurven_weichen: GleisMap<KurvenWeiche>,
    /// Alle bekannten [`SKurvenWeichen`](SKurvenWeiche).
    s_kurven_weichen: GleisMap<SKurvenWeiche>,
    /// Alle bekannten [`Kreuzungen`](Kreuzung).
    kreuzungen: GleisMap<Kreuzung>,
    /// Alle Gleise/GleisIds, optimiert für die örtliche Suche,
    /// z.B. alle Einträge innerhalb eines Rechtecks.
    ///
    /// Invariante: Jeder Eintrag hat einen zur Position passenden Eintrag in der RStern-Struktur.
    rstern: RStern,
}

impl GleiseDaten {
    /// Erstelle eine leere [`GleiseDaten`]-Struktur.
    pub(crate) fn neu() -> Self {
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

/// Wie weit dürfen Verbindungen voneinander entfernt sein,
/// bevor sie nicht mehr als überlappend angesehen werden.
const ÜBERLAPPENDE_VERBINDUNG_GENAUIGKEIT: Skalar = Skalar(5.);

/// Alle Verbindungen in der Nähe der übergebenen Position im zugehörigen [`RStern`].
/// Der erste Rückgabewert sind alle [`Verbindungen`](Verbindung) in der Nähe,
/// der zweite, ob eine Verbindung der `gehalten_id` darunter war.
fn überlappende_verbindungen<'t>(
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

/// Berechne die Einraste-Position für ein Gleis `U` an der `position`,
/// abhängig von den Gleisen im [`RStern`]:\
/// Wenn eine [`Verbindung`] der `definition` mit einer Verbindung aus dem [`RStern`]
/// [überlappt](ÜBERLAPPENDE_VERBINDUNG_GENAUIGKEIT) wird die `position` so angepasst,
/// dass die Verbindungen entgegengesetzt an gleicher Position sind.\
/// Wenn keine Verbindung überlappt, gebe die `position` unverändert zurück.
fn einraste_position<U: Zeichnen<Z>, Z>(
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
    fn hinzufügen(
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

/// Fehler beim aktualisieren der Steuerung eines Gleises.
#[derive(Debug)]
pub enum SteuerungAktualisierenFehler {
    /// Das Gleis wurde nicht gefunden.
    GleisNichtGefunden(AnyId),
    /// Ein Fehler beim [Reservieren](crate::anschluss::Reserviere::reserviere) der
    /// [`Anschlüsse`](anschluss::Anschluss).
    Reservieren {
        /// Der Fehler beim reservieren der neuen Anschlüsse.
        fehler: NonEmpty<Fehler>,
        /// Ein Fehler beim Wiederherstellen der ursprünglichen Anschlüsse,
        /// sowie eine Repräsentation der ursprünglichen Anschlüsse.
        wiederherstellen_fehler: Option<(NonEmpty<Fehler>, String)>,
    },
    /// Warnungen beim [Reservieren](crate::anschluss::Reserviere::reserviere) der
    /// [`Anschlüsse`](anschluss::Anschluss).
    ReservierenWarnung(NonEmpty<Fehler>),
}

/// Das Gleis wurde nicht gefunden.
#[derive(Debug, Clone, Error)]
#[error("Gleis {0:?} nicht gefunden!")]
pub struct GleisNichtGefunden(AnyId);

impl GleiseDaten {
    /// Aktualisiere die Steuerung für ein [`Gleis`].
    fn steuerung_aktualisieren(
        &mut self,
        lager: &mut Lager,
        gleis_steuerung: AnyIdSteuerungSerialisiert,
        sender: SomeAktualisierenSender,
    ) -> Result<(), Box<SteuerungAktualisierenFehler>> {
        /// Hilfs-Makro für [`mit_any_id`].
        macro_rules! steuerung_aktualisieren_aux {
            ($gleise: expr, $gleis_id: expr, $anschlüsse_serialisiert: expr) => {{
                let (Gleis { steuerung, definition: _, position: _, streckenabschnitt: _ }, _rectangle) =
                    $gleise.get_mut(&$gleis_id).ok_or(
                        SteuerungAktualisierenFehler::GleisNichtGefunden(AnyId::from($gleis_id)),
                    )?;

                let Some(anschlüsse_serialisiert) = $anschlüsse_serialisiert else {
                    let _ = steuerung.take();
                    return Ok(());
                };
                let (steuerung_serialisiert, anschlüsse) = if let Some(steuerung) = steuerung.take() {
                    (Some(steuerung.serialisiere()), steuerung.anschlüsse())
                } else {
                    (None, Anschlüsse::default())
                };
                let (fehler, anschlüsse) =
                    match anschlüsse_serialisiert.reserviere(
                        lager,
                        anschlüsse,
                        sender.clone(),
                        &(),
                        &mut ()
                    ) {
                        Ergebnis::Wert { anschluss, anschlüsse: _ } => {
                            let _ = steuerung.insert(anschluss);
                            return Ok(());
                        },
                        Ergebnis::WertMitWarnungen { anschluss, fehler, anschlüsse: _ } => {
                            let _ = steuerung.insert(anschluss);
                            return Err(Box::new(SteuerungAktualisierenFehler::ReservierenWarnung(fehler)));
                        },
                        Ergebnis::Fehler { fehler, anschlüsse } => (fehler, anschlüsse),
                    };
                let mut wiederherstellen_fehler = None;
                if let Some(steuerung_serialisiert) = steuerung_serialisiert {
                    let serialisiert_string = format!("{steuerung_serialisiert:?}");
                    match steuerung_serialisiert.reserviere(lager, anschlüsse, sender, &(), &mut ()) {
                        Ergebnis::Wert { anschluss, anschlüsse: _ } => {
                            let _ = steuerung.insert(anschluss);
                        },
                        Ergebnis::WertMitWarnungen { anschluss, fehler, anschlüsse: _ } => {
                            let _ = steuerung.insert(anschluss);
                            wiederherstellen_fehler = Some((fehler, serialisiert_string));
                        },
                        Ergebnis::Fehler { fehler, anschlüsse: _ } => {
                            wiederherstellen_fehler = Some((fehler, serialisiert_string))
                        },
                    }
                }
                Err(Box::new(SteuerungAktualisierenFehler::Reservieren {
                    fehler,
                    wiederherstellen_fehler,
                }))
            }};
        }
        mit_any_id!(
            {mut self},
            [AnyIdSteuerungSerialisiert => gleis_id, steuerung_serialisiert] gleis_steuerung
            => steuerung_aktualisieren_aux!()
        )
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

/// Führe die notwendigen [`Transformationen`](Transformation) aus,
/// um folgende aktionen relativ zur übergebenen [`Position`] auszuführen.
pub(crate) fn bewege_an_position(frame: &mut Frame<'_>, position: &Position) {
    // bewege Kontext zur Position
    frame.transformation(&Transformation::Translation(position.punkt));
    // drehe Kontext um (0,0)
    frame.transformation(&Transformation::Rotation(position.winkel));
}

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
pub(crate) struct GehaltenVerbindung {
    /// Ist die `gleis_id` aktuell gehalten.
    gehalten: bool,
    /// Gibt es eine [überlappende](ÜBERLAPPENDE_VERBINDUNG_GENAUIGKEIT) Verbindung.
    andere: bool,
    /// Gibt es eine entgegengesetzte,
    /// [überlappende](ÜBERLAPPENDE_VERBINDUNG_GENAUIGKEIT) Verbindung.
    andere_entgegengesetzt: bool,
    /// Gibt es eine gehaltene [überlappende](ÜBERLAPPENDE_VERBINDUNG_GENAUIGKEIT) Verbindung.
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

impl GleiseDaten {
    /// Füge die gefärbten Hintergründe aller Gleise dem Frame hinzu.
    pub(crate) fn färbe_alle_hintergründe(
        &self,
        frame: &mut Frame<'_>,
        zugtyp: &Zugtyp,
        streckenabschnitte: &StreckenabschnittStatusMap,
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
                    .map(|status| (status.serialisiert.farbe(), status.fließend));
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
    pub(crate) fn zeichne_alle_konturen(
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
    pub(crate) fn zeichne_alle_verbindungen(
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
    pub(crate) fn schreibe_alle_namen_und_beschreibungen<Thema: knopf::Catalog>(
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

    #[expect(clippy::too_many_arguments, reason = "Alle Argumente benötigt")]
    /// Füge die Darstellung aller Gleise dem Frame hinzu.
    pub(crate) fn darstellen_aller_gleise<Thema: knopf::Catalog>(
        &self,
        frame: &mut Frame<'_>,
        zugtyp: &Zugtyp,
        streckenabschnitte: &StreckenabschnittStatusMap,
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
