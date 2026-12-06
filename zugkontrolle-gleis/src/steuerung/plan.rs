//! Eine Sammlung an Aktionen, die in vorgegebener Reihenfolge ausgeführt werden können.
//!
//! Gespeicherte Pläne ([`PlanSerialisiert`]) und Pläne im Zustand ([`PlanMitIds`]) verweisen
//! nur über Ids/Namen auf Steuerungen. Zum Ausführen werden die Verweise
//! in die entsprechenden Steuerungen aufgelöst (siehe [`Übersetzen`], [`HandleIds`]).

use std::{
    convert::Infallible,
    fmt::Debug,
    sync::mpsc::{RecvError, Sender},
    thread::{self, JoinHandle},
    time::Duration,
};

use serde::{Deserialize, Serialize};
use zugkontrolle_anschluss::{OutputAnschluss, polarität::Fließend};
use zugkontrolle_id::{GleisId, Repräsentation};
use zugkontrolle_typen::nachschlagen::Nachschlagen;
use zugkontrolle_util::eingeschränkt::{NichtNegativ, NullBisEins};

use crate::{
    gerade::Gerade,
    kreuzung::Kreuzung,
    kurve::Kurve,
    steuerung::{
        self,
        aktualisieren::Steuerung,
        geschwindigkeit::{self, AsyncAktion, Fahrtrichtung, Geschwindigkeit},
        kontakt::Kontakt,
        streckenabschnitt::{self, Streckenabschnitt},
        weiche::{Weiche, WeicheSerialisiert},
    },
    weiche,
    zugtyp::Zugtyp,
};

/// Name eines [`Plans`](Plan).
#[derive(Debug, Clone, PartialEq, Eq, PartialOrd, Ord, Hash, Serialize, Deserialize)]
pub struct Name(pub String);

/// Bei einer asynchronen Aktion aufgetretene Nachricht.
#[derive(Debug)]
pub enum AsyncNachricht {
    /// Aktualisiere das GUI, damit Zustands-Änderungen korrekt dargestellt werden.
    Aktualisieren,
    /// Behandle einen bei einer asynchronen Aktion aufgetretenen Fehler.
    Fehler {
        /// Der Titel der Fehlermeldung.
        titel: String,
        /// Die Nachricht der Fehlermeldung.
        nachricht: String,
    },
}

/// Einstellungen, die das [`Ausführen`] von Aktionen beeinflussen.
#[expect(missing_copy_implementations, reason = "Zu groß für Copy.")]
#[derive(Debug, Clone)]
pub struct Einstellungen {
    /// Frequenz in Herz für den Pwm-Antrieb.
    pub pwm_frequenz: NichtNegativ,
    /// Verhältnis von maximaler Fahrspannung zu Überspannung zum Umdrehen.
    pub verhältnis_fahrspannung_überspannung: NullBisEins,
    /// Zeit zum Anhalten vor dem Umdrehen.
    pub stopp_zeit: Duration,
    /// Zeit die zum Umdrehen verwendete Überspannung anliegt.
    pub umdrehen_zeit: Duration,
    /// Zeit die Spannung an Weichen anliegt um diese zu schalten.
    pub schalten_zeit: Duration,
}

impl From<Zugtyp> for Einstellungen {
    fn from(zugtyp: Zugtyp) -> Self {
        let Zugtyp {
            pwm_frequenz,
            verhältnis_fahrspannung_überspannung,
            stopp_zeit,
            umdrehen_zeit,
            schalten_zeit,
            name: _,
            leiter: _,
            spurweite: _,
            geraden: _,
            kurven: _,
            weichen: _,
            dreiwege_weichen: _,
            kurven_weichen: _,
            s_kurven_weichen: _,
            kreuzungen: _,
        } = zugtyp;
        Einstellungen {
            pwm_frequenz,
            verhältnis_fahrspannung_überspannung,
            stopp_zeit,
            umdrehen_zeit,
            schalten_zeit,
        }
    }
}

impl From<&Zugtyp> for Einstellungen {
    fn from(zugtyp: &Zugtyp) -> Self {
        let Zugtyp {
            pwm_frequenz,
            verhältnis_fahrspannung_überspannung,
            stopp_zeit,
            umdrehen_zeit,
            schalten_zeit,
            name: _,
            leiter: _,
            spurweite: _,
            geraden: _,
            kurven: _,
            weichen: _,
            dreiwege_weichen: _,
            kurven_weichen: _,
            s_kurven_weichen: _,
            kreuzungen: _,
        } = zugtyp;
        Einstellungen {
            pwm_frequenz: *pwm_frequenz,
            verhältnis_fahrspannung_überspannung: *verhältnis_fahrspannung_überspannung,
            stopp_zeit: *stopp_zeit,
            umdrehen_zeit: *umdrehen_zeit,
            schalten_zeit: *schalten_zeit,
        }
    }
}

/// Etwas ausführbares.
pub trait Ausführen {
    /// Mögliche Fehler, die beim ausführen auftreten können.
    type Fehler;

    /// Ausführen im aktuellen Thread. Kann den aktuellen Thread blockieren.
    ///
    /// ## Errors
    ///
    /// Fehler beim Ausführen. Details hängen vom implementierenden Typ ab.
    fn ausführen(&mut self, einstellungen: Einstellungen) -> Result<(), Self::Fehler>;

    /// Erstelle einen neuen Thread aus und führe es dort aus.
    /// Wenn ein Fehler auftritt wird dieser über den Channel gesendet.
    fn async_ausführen<Nachricht: 'static + From<AsyncNachricht> + Send>(
        &mut self,
        einstellungen: Einstellungen,
        sender: Sender<Nachricht>,
    ) -> JoinHandle<()>;
}

/// Erzeuge eine `Nachricht`, die eine Änderung des Zustands signalisiert.
pub(crate) fn erzeuge_aktualisieren_nachricht<Nachricht: From<AsyncNachricht>>() -> Nachricht {
    AsyncNachricht::Aktualisieren.into()
}

/// Führe etwas, das [`Ausführen`] implementiert, in einem neuen Thread aus.
macro_rules! async_ausführen {
    (
        $sender: expr,
        $erzeuge_aktualisieren_nachricht: expr,
        $erzeuge_fehler_nachricht: expr,
        $aktion_beschreibung: expr,
        $funktion: ident ($self:expr $(=> $as_mut: ident)? $(, $($args: tt)*)?)
    ) => {{
        let mut clone = $self.clone();
        std::thread::spawn(move || {
            let sende_nachricht = |nachricht|
            if let Err(fehler) = $sender.send(nachricht) {
                log::error!(
                    "Kein Empfänger wartet auf die Fehlermeldung {}: {fehler}",
                    $aktion_beschreibung,
                )
            };
            #[expect(unused_mut, reason = "Erlaube verwendung mit impl FnMut.")]
            if let Err(fehler) = $funktion(&mut clone $(.$as_mut())? $(, $($args)*)?) {
                sende_nachricht($erzeuge_fehler_nachricht(clone, fehler))
            } else if let Some(mut erzeuge_nachricht) = $erzeuge_aktualisieren_nachricht {
                sende_nachricht(erzeuge_nachricht());
            } else {
                // Keine zu sendende Nachricht.
            }
        })
    }}
}
pub(crate) use async_ausführen;

/// Implementiere ausführen, unter der Annahme, dass der Typ eine `ausführen`-Methode ohne weitere
/// Argumente implementiert.
macro_rules! impl_ausführen_simple {
    ($type:ty, $ausführen:ident, $fehler:ty, $aktion_beschreibung:expr) => {
        impl Ausführen for $type {
            type Fehler = $fehler;

            fn ausführen(&mut self, _einstellungen: Einstellungen) -> Result<(), Self::Fehler> {
                self.$ausführen()
            }

            fn async_ausführen<Nachricht: 'static + From<AsyncNachricht> + Send>(
                &mut self,
                _einstellungen: Einstellungen,
                sender: Sender<Nachricht>,
            ) -> JoinHandle<()> {
                let erzeuge_fehler_nachricht = |clone, fehler| {
                    AsyncNachricht::Fehler {
                        titel: format!("{clone:?}"),
                        nachricht: format!("{fehler:?}"),
                    }
                    .into()
                };
                let ausführen = Self::$ausführen;
                async_ausführen!(
                    sender,
                    Some(erzeuge_aktualisieren_nachricht),
                    erzeuge_fehler_nachricht,
                    $aktion_beschreibung,
                    ausführen(self)
                )
            }
        }
    };
}

#[expect(clippy::module_name_repetitions, reason = "Sollte nicht direkt verwendet werden.")]
/// Ein Fahrplan. Wird normalerweise über das [`Plan`]-alias verwendet.
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct PlanEnum<Aktion> {
    /// Alle [`Aktionen`](Aktion) des Plans.
    pub aktionen: Vec<Aktion>,
    /// Werden die Aktionen nach ausführen der letzten wiederholt?
    pub endlosschleife: bool,
}

/// Ein Fahrplan.
pub type Plan = PlanEnum<Aktion>;

/// Fehler beim Ausführen eines Plans.
#[derive(Debug)]
pub struct Fehler {
    /// Der aufgetretene Fehler.
    pub fehler: AktionFehler,
    /// Der Index des aufgetretenen Fehlers.
    pub aktion: usize,
}

impl Ausführen for Plan {
    type Fehler = Fehler;

    fn ausführen(&mut self, einstellungen: Einstellungen) -> Result<(), Self::Fehler> {
        let Plan { aktionen, endlosschleife } = self;
        let mut erstes = true;
        while erstes || *endlosschleife {
            erstes = false;
            for (i, aktion) in aktionen.iter_mut().enumerate() {
                aktion
                    .ausführen(einstellungen.clone())
                    .map_err(|fehler| Fehler { fehler, aktion: i })?;
            }
        }
        Ok(())
    }

    fn async_ausführen<Nachricht: 'static + From<AsyncNachricht> + Send>(
        &mut self,
        einstellungen: Einstellungen,
        sender: Sender<Nachricht>,
    ) -> JoinHandle<()> {
        let erzeuge_fehler_nachricht = |clone, fehler| {
            AsyncNachricht::Fehler { titel: format!("{clone:?}"), nachricht: format!("{fehler:?}") }
                .into()
        };
        let ausführen = Self::ausführen;
        async_ausführen!(
            sender,
            Some(erzeuge_aktualisieren_nachricht),
            erzeuge_fehler_nachricht,
            "eines Plans",
            ausführen(self, einstellungen)
        )
    }
}

/// Bündelt die Typen, mit denen ein Plan auf Steuerungen verweist.
pub trait PlanIds {
    /// Verweis auf eine [`Geschwindigkeit`].
    type Geschwindigkeit;
    /// Verweis auf einen [`Streckenabschnitt`].
    type Streckenabschnitt;
    /// Verweis auf die Steuerung einer [`Weiche`](weiche::gerade::Weiche),
    /// [`SKurvenWeiche`](weiche::s_kurve::SKurvenWeiche) oder
    /// [`Kreuzung`](crate::kreuzung::Kreuzung).
    type GeradeWeiche;
    /// Verweis auf die Steuerung einer [`KurvenWeiche`](weiche::kurve::KurvenWeiche).
    type KurvenWeiche;
    /// Verweis auf die Steuerung einer [`DreiwegeWeiche`](weiche::dreiwege::DreiwegeWeiche).
    type DreiwegeWeiche;
    /// Verweis auf einen [`Kontakt`].
    type Kontakt;
}

/// Eine Aktion in einem Fahrplan, mit den Verweisen aus `I`.
pub type AktionMit<I> = AktionEnum<
    AktionGeschwindigkeit<<I as PlanIds>::Geschwindigkeit>,
    AktionStreckenabschnitt<<I as PlanIds>::Streckenabschnitt>,
    AnyAktionSchalten<
        <I as PlanIds>::GeradeWeiche,
        <I as PlanIds>::KurvenWeiche,
        <I as PlanIds>::DreiwegeWeiche,
    >,
    AktionWarten<<I as PlanIds>::Kontakt>,
>;

/// Ein Fahrplan, mit den Verweisen aus `I`.
pub type PlanMit<I> = PlanEnum<AktionMit<I>>;

/// Die Id einer [`Weiche`](weiche::gerade::Weiche),
/// [`SKurvenWeiche`](weiche::s_kurve::SKurvenWeiche) oder [`Kreuzung`](crate::kreuzung::Kreuzung).
///
/// Die Ids der verschiedenen Gleis-Arten sind nur innerhalb ihrer Art eindeutig.
#[derive(Debug, Clone, PartialEq, Eq, Hash, Serialize, Deserialize)]
pub enum GeradeWeicheId<W, S, K> {
    /// Eine [`Weiche`](weiche::gerade::Weiche).
    Weiche(W),
    /// Eine [`SKurvenWeiche`](weiche::s_kurve::SKurvenWeiche).
    SKurvenWeiche(S),
    /// Eine [`Kreuzung`](crate::kreuzung::Kreuzung).
    Kreuzung(K),
}

impl<W, S, K> GeradeWeicheId<W, S, K> {
    /// Wende eine Funktion auf die enthaltene Id an.
    ///
    /// ## Errors
    ///
    /// Fehler einer der Funktionen.
    pub fn try_map<W2, S2, K2, E>(
        self,
        weiche: impl FnOnce(W) -> Result<W2, E>,
        s_kurven_weiche: impl FnOnce(S) -> Result<S2, E>,
        kreuzung: impl FnOnce(K) -> Result<K2, E>,
    ) -> Result<GeradeWeicheId<W2, S2, K2>, E> {
        Ok(match self {
            GeradeWeicheId::Weiche(id) => GeradeWeicheId::Weiche(weiche(id)?),
            GeradeWeicheId::SKurvenWeiche(id) => {
                GeradeWeicheId::SKurvenWeiche(s_kurven_weiche(id)?)
            },
            GeradeWeicheId::Kreuzung(id) => GeradeWeicheId::Kreuzung(kreuzung(id)?),
        })
    }
}

/// Die Id eines [`Kontaktes`](Kontakt), gespeichert in einer [`Gerade`](crate::gerade::Gerade)
/// oder [`Kurve`](crate::kurve::Kurve).
///
/// Die Ids der verschiedenen Gleis-Arten sind nur innerhalb ihrer Art eindeutig.
#[derive(Debug, Clone, PartialEq, Eq, Hash, Serialize, Deserialize)]
pub enum KontaktId<G, K> {
    /// Ein Kontakt einer [`Gerade`](crate::gerade::Gerade).
    Gerade(G),
    /// Ein Kontakt einer [`Kurve`](crate::kurve::Kurve).
    Kurve(K),
}

impl<G, K> KontaktId<G, K> {
    /// Wende eine Funktion auf die enthaltene Id an.
    ///
    /// ## Errors
    ///
    /// Fehler einer der Funktionen.
    pub fn try_map<G2, K2, E>(
        self,
        gerade: impl FnOnce(G) -> Result<G2, E>,
        kurve: impl FnOnce(K) -> Result<K2, E>,
    ) -> Result<KontaktId<G2, K2>, E> {
        Ok(match self {
            KontaktId::Gerade(id) => KontaktId::Gerade(gerade(id)?),
            KontaktId::Kurve(id) => KontaktId::Kurve(kurve(id)?),
        })
    }
}

/// Verweise über Laufzeit-Ids ([`GleisId`]) und Namen.
#[derive(Debug, Clone, Copy)]
pub enum LaufzeitIds {}

impl PlanIds for LaufzeitIds {
    type Geschwindigkeit = geschwindigkeit::Name;
    type Streckenabschnitt = streckenabschnitt::Name;
    type GeradeWeiche = GeradeWeicheId<
        GleisId<weiche::gerade::Weiche>,
        GleisId<weiche::s_kurve::SKurvenWeiche>,
        GleisId<Kreuzung>,
    >;
    type KurvenWeiche = GleisId<weiche::kurve::KurvenWeiche>;
    type DreiwegeWeiche = GleisId<weiche::dreiwege::DreiwegeWeiche>;
    type Kontakt = KontaktId<GleisId<Gerade>, GleisId<Kurve>>;
}

/// Verweise über die [`Repräsentation`] der Ids und Namen (speicherbar).
#[derive(Debug, Clone, Copy)]
pub enum SerialisiertIds {}

impl PlanIds for SerialisiertIds {
    type Geschwindigkeit = geschwindigkeit::Name;
    type Streckenabschnitt = streckenabschnitt::Name;
    type GeradeWeiche = GeradeWeicheId<Repräsentation, Repräsentation, Repräsentation>;
    type KurvenWeiche = Repräsentation;
    type DreiwegeWeiche = Repräsentation;
    type Kontakt = KontaktId<Repräsentation, Repräsentation>;
}

/// Verweise über die Steuerungen selbst, siehe [`Aktion`].
#[derive(Debug, Clone, Copy)]
pub enum HandleIds {}

impl PlanIds for HandleIds {
    type Geschwindigkeit = Geschwindigkeit;
    type Streckenabschnitt = Steuerung<Streckenabschnitt>;
    type GeradeWeiche = Steuerung<GeradeWeiche>;
    type KurvenWeiche = Steuerung<KurvenWeiche>;
    type DreiwegeWeiche = Steuerung<DreiwegeWeiche>;
    type Kontakt = Steuerung<Kontakt>;
}

/// Eine Aktion in einem Fahrplan, die Steuerungen über ihre Ids referenziert.
pub type AktionMitIds = AktionMit<LaufzeitIds>;

/// Ein Fahrplan, der Steuerungen über ihre Ids referenziert.
pub type PlanMitIds = PlanMit<LaufzeitIds>;

/// Serialisierbare Repräsentation einer Aktion in einem Fahrplan.
pub type AktionSerialisiert = AktionMit<SerialisiertIds>;

#[expect(
    clippy::module_name_repetitions,
    reason = "Verwende Konvention TypName->TypNameSerialisiert"
)]
/// Serialisierbare Repräsentation eines Fahrplans.
pub type PlanSerialisiert = PlanMit<SerialisiertIds>;

/// Konvertiere die Verweise eines Plans von `Von` nach `Nach`.
pub trait Übersetzen<Von: PlanIds, Nach: PlanIds> {
    /// Der Fehler, wenn ein Verweis nicht konvertiert werden kann.
    type Fehler;

    /// Konvertiere den Verweis auf eine [`Geschwindigkeit`].
    ///
    /// ## Errors
    ///
    /// Der Verweis kann nicht konvertiert werden.
    fn geschwindigkeit(
        &mut self,
        geschwindigkeit: <Von as PlanIds>::Geschwindigkeit,
    ) -> Result<<Nach as PlanIds>::Geschwindigkeit, Self::Fehler>;

    /// Konvertiere den Verweis auf einen [`Streckenabschnitt`].
    ///
    /// ## Errors
    ///
    /// Der Verweis kann nicht konvertiert werden.
    fn streckenabschnitt(
        &mut self,
        streckenabschnitt: <Von as PlanIds>::Streckenabschnitt,
    ) -> Result<<Nach as PlanIds>::Streckenabschnitt, Self::Fehler>;

    /// Konvertiere den Verweis auf eine gerade Weiche.
    ///
    /// ## Errors
    ///
    /// Der Verweis kann nicht konvertiert werden.
    fn gerade_weiche(
        &mut self,
        weiche: <Von as PlanIds>::GeradeWeiche,
    ) -> Result<<Nach as PlanIds>::GeradeWeiche, Self::Fehler>;

    /// Konvertiere den Verweis auf eine [`KurvenWeiche`](weiche::kurve::KurvenWeiche).
    ///
    /// ## Errors
    ///
    /// Der Verweis kann nicht konvertiert werden.
    fn kurven_weiche(
        &mut self,
        weiche: <Von as PlanIds>::KurvenWeiche,
    ) -> Result<<Nach as PlanIds>::KurvenWeiche, Self::Fehler>;

    /// Konvertiere den Verweis auf eine [`DreiwegeWeiche`](weiche::dreiwege::DreiwegeWeiche).
    ///
    /// ## Errors
    ///
    /// Der Verweis kann nicht konvertiert werden.
    fn dreiwege_weiche(
        &mut self,
        weiche: <Von as PlanIds>::DreiwegeWeiche,
    ) -> Result<<Nach as PlanIds>::DreiwegeWeiche, Self::Fehler>;

    /// Konvertiere den Verweis auf einen [`Kontakt`].
    ///
    /// ## Errors
    ///
    /// Der Verweis kann nicht konvertiert werden.
    fn kontakt(
        &mut self,
        kontakt: <Von as PlanIds>::Kontakt,
    ) -> Result<<Nach as PlanIds>::Kontakt, Self::Fehler>;

    /// Konvertiere die Verweise eines Plans.
    ///
    /// ## Errors
    ///
    /// Ein Verweis kann nicht konvertiert werden.
    fn übersetze_plan(&mut self, plan: PlanMit<Von>) -> Result<PlanMit<Nach>, Self::Fehler> {
        let PlanEnum { aktionen, endlosschleife } = plan;
        let aktionen = aktionen
            .into_iter()
            .map(|aktion| self.übersetze_aktion(aktion))
            .collect::<Result<_, _>>()?;
        Ok(PlanEnum { aktionen, endlosschleife })
    }

    /// Konvertiere die Verweise einer Aktion.
    ///
    /// ## Errors
    ///
    /// Ein Verweis kann nicht konvertiert werden.
    fn übersetze_aktion(
        &mut self,
        aktion: AktionMit<Von>,
    ) -> Result<AktionMit<Nach>, Self::Fehler> {
        Ok(match aktion {
            AktionEnum::Geschwindigkeit(aktion) => AktionEnum::Geschwindigkeit(
                aktion.try_map(|geschwindigkeit| self.geschwindigkeit(geschwindigkeit))?,
            ),
            AktionEnum::Streckenabschnitt(aktion) => AktionEnum::Streckenabschnitt(
                aktion.try_map(|streckenabschnitt| self.streckenabschnitt(streckenabschnitt))?,
            ),
            AktionEnum::Schalten(aktion) => AktionEnum::Schalten(match aktion {
                AnyAktionSchalten::SchalteGerade(AktionSchalten { weiche, richtung }) => {
                    AnyAktionSchalten::SchalteGerade(AktionSchalten {
                        weiche: self.gerade_weiche(weiche)?,
                        richtung,
                    })
                },
                AnyAktionSchalten::SchalteKurve(AktionSchalten { weiche, richtung }) => {
                    AnyAktionSchalten::SchalteKurve(AktionSchalten {
                        weiche: self.kurven_weiche(weiche)?,
                        richtung,
                    })
                },
                AnyAktionSchalten::SchalteDreiwege(AktionSchalten { weiche, richtung }) => {
                    AnyAktionSchalten::SchalteDreiwege(AktionSchalten {
                        weiche: self.dreiwege_weiche(weiche)?,
                        richtung,
                    })
                },
            }),
            AktionEnum::Warten(aktion) => {
                AktionEnum::Warten(aktion.try_map(|kontakt| self.kontakt(kontakt))?)
            },
            AktionEnum::Ausführen(plan) => AktionEnum::Ausführen(self.übersetze_plan(plan)?),
        })
    }
}

/// Konvertiert Laufzeit-Ids in ihre [`Repräsentation`] zum Speichern.
#[derive(Debug, Clone, Copy)]
pub struct IdsSerialisieren;

impl IdsSerialisieren {
    /// Erzeuge die serialisierbare Repräsentation eines Plans.
    #[must_use]
    pub fn plan(plan: PlanMitIds) -> PlanSerialisiert {
        match IdsSerialisieren.übersetze_plan(plan) {
            Ok(serialisiert) => serialisiert,
            Err(fehler) => match fehler {},
        }
    }
}

impl Übersetzen<LaufzeitIds, SerialisiertIds> for IdsSerialisieren {
    type Fehler = Infallible;

    fn geschwindigkeit(
        &mut self,
        geschwindigkeit: geschwindigkeit::Name,
    ) -> Result<geschwindigkeit::Name, Infallible> {
        Ok(geschwindigkeit)
    }

    fn streckenabschnitt(
        &mut self,
        streckenabschnitt: streckenabschnitt::Name,
    ) -> Result<streckenabschnitt::Name, Infallible> {
        Ok(streckenabschnitt)
    }

    fn gerade_weiche(
        &mut self,
        weiche: <LaufzeitIds as PlanIds>::GeradeWeiche,
    ) -> Result<<SerialisiertIds as PlanIds>::GeradeWeiche, Infallible> {
        weiche.try_map(
            |id| Ok(id.repräsentation()),
            |id| Ok(id.repräsentation()),
            |id| Ok(id.repräsentation()),
        )
    }

    fn kurven_weiche(
        &mut self,
        weiche: <LaufzeitIds as PlanIds>::KurvenWeiche,
    ) -> Result<Repräsentation, Infallible> {
        Ok(weiche.repräsentation())
    }

    fn dreiwege_weiche(
        &mut self,
        weiche: <LaufzeitIds as PlanIds>::DreiwegeWeiche,
    ) -> Result<Repräsentation, Infallible> {
        Ok(weiche.repräsentation())
    }

    fn kontakt(
        &mut self,
        kontakt: <LaufzeitIds as PlanIds>::Kontakt,
    ) -> Result<<SerialisiertIds as PlanIds>::Kontakt, Infallible> {
        kontakt.try_map(|id| Ok(id.repräsentation()), |id| Ok(id.repräsentation()))
    }
}

/// Die Steuerung einer [`Weiche`](weiche::gerade::Weiche),
/// [`SKurvenWeiche`](weiche::s_kurve::SKurvenWeiche) und [`Kreuzung`](crate::kreuzung::Kreuzung).
pub type GeradeWeiche = Weiche<weiche::gerade::Richtung, weiche::gerade::RichtungAnschlüsse>;
/// Die serialisierbare Steuerung einer [`Weiche`](weiche::gerade::Weiche),
/// [`SKurvenWeiche`](weiche::s_kurve::SKurvenWeiche) und [`Kreuzung`](crate::kreuzung::Kreuzung).
pub type GeradeWeicheSerialisiert =
    WeicheSerialisiert<weiche::gerade::Richtung, weiche::gerade::RichtungAnschlüsseSerialisiert>;
/// Die Steuerung einer [`KurvenWeiche`](weiche::kurve::KurvenWeiche).
pub type KurvenWeiche = Weiche<weiche::kurve::Richtung, weiche::kurve::RichtungAnschlüsse>;
/// Die serialisierbare Steuerung einer [`KurvenWeiche`](weiche::kurve::KurvenWeiche).
pub type KurvenWeicheSerialisiert =
    WeicheSerialisiert<weiche::kurve::Richtung, weiche::kurve::RichtungAnschlüsseSerialisiert>;
/// Die Steuerung einer [`DreiwegeWeiche`](weiche::dreiwege::DreiwegeWeiche).
pub type DreiwegeWeiche =
    Weiche<weiche::dreiwege::RichtungInformation, weiche::dreiwege::RichtungAnschlüsse>;
/// Die serialisierbare Steuerung einer [`DreiwegeWeiche`](weiche::dreiwege::DreiwegeWeiche).
pub type DreiwegeWeicheSerialisiert = WeicheSerialisiert<
    weiche::dreiwege::RichtungInformation,
    weiche::dreiwege::RichtungAnschlüsseSerialisiert,
>;

/// Eine Aktionen in einem Fahrplan.
#[derive(Debug, Clone, Serialize, Deserialize)]
pub enum AktionEnum<Geschwindigkeit, Streckenabschnitt, Schalten, Warten> {
    /// Eine [`AktionGeschwindigkeit`].
    Geschwindigkeit(Geschwindigkeit),
    /// Eine [`AktionStreckenabschnitt`].
    Streckenabschnitt(Streckenabschnitt),
    /// Eine [`AnyAktionSchalten`].
    Schalten(Schalten),
    /// Eine [`AktionWarten`].
    Warten(Warten),
    /// Ausführen eines [`Plans`](Plan).
    Ausführen(PlanEnum<Self>),
}

/// Eine Aktionen in einem Fahrplan.
pub type Aktion =
    AktionEnum<AktionGeschwindigkeit, AktionStreckenabschnitt, AnyAktionSchalten, AktionWarten>;

/// Ein Fehler der beim Ausführen einer [`Aktion`] auftreten kann.
#[derive(Debug)]
pub enum AktionFehler {
    /// Fehler beim Ausführen einer [`AktionGeschwindigkeit`].
    Geschwindigkeit(geschwindigkeit::Fehler),
    /// Fehler beim Ausführen einer [`AktionStreckenabschnitt`].
    Streckenabschnitt(zugkontrolle_anschluss::Fehler),
    /// Fehler beim Ausführen einer [`AktionSchalten`].
    Schalten(zugkontrolle_anschluss::Fehler),
    /// Fehler beim Ausführen einer [`AktionWarten`].
    Warten(RecvError),
    /// Fehler beim Ausführen eines [`Plans`](Plan).
    Ausführen(Box<Fehler>),
}

impl Ausführen for Aktion {
    type Fehler = AktionFehler;

    fn ausführen(&mut self, einstellungen: Einstellungen) -> Result<(), Self::Fehler> {
        match self {
            Aktion::Geschwindigkeit(aktion) => {
                aktion.ausführen(einstellungen).map_err(AktionFehler::Geschwindigkeit)
            },
            Aktion::Streckenabschnitt(aktion) => {
                aktion.ausführen_aux().map_err(AktionFehler::Streckenabschnitt)
            },
            Aktion::Schalten(aktion) => {
                aktion.ausführen(einstellungen).map_err(AktionFehler::Schalten)
            },
            Aktion::Warten(aktion) => aktion.ausführen_aux().map_err(AktionFehler::Warten),
            Aktion::Ausführen(plan) => plan
                .ausführen(einstellungen)
                .map_err(|fehler| AktionFehler::Ausführen(Box::new(fehler))),
        }
    }

    fn async_ausführen<Nachricht: 'static + From<AsyncNachricht> + Send>(
        &mut self,
        einstellungen: Einstellungen,
        sender: Sender<Nachricht>,
    ) -> JoinHandle<()> {
        match self {
            Aktion::Geschwindigkeit(aktion) => aktion.async_ausführen(einstellungen, sender),
            Aktion::Streckenabschnitt(aktion) => aktion.async_ausführen(einstellungen, sender),
            Aktion::Schalten(aktion) => aktion.async_ausführen(einstellungen, sender),
            Aktion::Warten(aktion) => aktion.async_ausführen(einstellungen, sender),
            Aktion::Ausführen(plan) => plan.async_ausführen(einstellungen, sender),
        }
    }
}

/// Eine Aktion mit einer [`Geschwindigkeit`].
///
/// Der Typ-Parameter `G` bestimmt, wie auf die [`Geschwindigkeit`] verwiesen wird.
#[derive(Debug, Clone, Serialize, Deserialize)]
pub enum AktionGeschwindigkeit<G = Geschwindigkeit> {
    /// Einstellen der Fahrgeschwindigkeit.
    Geschwindigkeit {
        /// Die Anschlüsse zur Steuerung der Geschwindigkeit.
        geschwindigkeit: G,
        /// Die neue Geschwindigkeit.
        wert: u8,
    },
    /// Umdrehen der Fahrtrichtung.
    Umdrehen {
        /// Die Anschlüsse zur Steuerung der Geschwindigkeit.
        geschwindigkeit: G,
    },
    /// Einstellen der Fahrtrichtung.
    Fahrtrichtung {
        /// Die Anschlüsse zur Steuerung der Geschwindigkeit.
        geschwindigkeit: G,
        /// Die neue Fahrtrichtung.
        fahrtrichtung: Fahrtrichtung,
    },
}

impl<G> AktionGeschwindigkeit<G> {
    /// Wende eine Funktion auf den Verweis auf die [`Geschwindigkeit`] an.
    ///
    /// ## Errors
    ///
    /// Fehler der Funktion.
    pub fn try_map<G2, E>(
        self,
        funktion: impl FnOnce(G) -> Result<G2, E>,
    ) -> Result<AktionGeschwindigkeit<G2>, E> {
        Ok(match self {
            AktionGeschwindigkeit::Geschwindigkeit { geschwindigkeit, wert } => {
                AktionGeschwindigkeit::Geschwindigkeit {
                    geschwindigkeit: funktion(geschwindigkeit)?,
                    wert,
                }
            },
            AktionGeschwindigkeit::Umdrehen { geschwindigkeit } => {
                AktionGeschwindigkeit::Umdrehen { geschwindigkeit: funktion(geschwindigkeit)? }
            },
            AktionGeschwindigkeit::Fahrtrichtung { geschwindigkeit, fahrtrichtung } => {
                AktionGeschwindigkeit::Fahrtrichtung {
                    geschwindigkeit: funktion(geschwindigkeit)?,
                    fahrtrichtung,
                }
            },
        })
    }
}

impl Ausführen for AktionGeschwindigkeit {
    type Fehler = geschwindigkeit::Fehler;

    fn ausführen(&mut self, einstellungen: Einstellungen) -> Result<(), Self::Fehler> {
        match self {
            AktionGeschwindigkeit::Geschwindigkeit { geschwindigkeit, wert } => geschwindigkeit
                .geschwindigkeit(
                    *wert,
                    einstellungen.pwm_frequenz,
                    einstellungen.verhältnis_fahrspannung_überspannung,
                ),
            AktionGeschwindigkeit::Umdrehen { geschwindigkeit } => geschwindigkeit
                .umdrehen_allgemein(
                    einstellungen.pwm_frequenz,
                    einstellungen.verhältnis_fahrspannung_überspannung,
                    einstellungen.stopp_zeit,
                    einstellungen.umdrehen_zeit,
                ),
            AktionGeschwindigkeit::Fahrtrichtung { geschwindigkeit, fahrtrichtung } => {
                geschwindigkeit.fahrtrichtung_allgemein(
                    *fahrtrichtung,
                    einstellungen.pwm_frequenz,
                    einstellungen.verhältnis_fahrspannung_überspannung,
                    einstellungen.stopp_zeit,
                    einstellungen.umdrehen_zeit,
                )
            },
        }
    }

    fn async_ausführen<Nachricht: 'static + From<AsyncNachricht> + Send>(
        &mut self,
        einstellungen: Einstellungen,
        sender: Sender<Nachricht>,
    ) -> JoinHandle<()> {
        let erzeuge_aktualisieren_nachricht = || AsyncNachricht::Aktualisieren.into();
        let titel = format!("{self:?}");
        let erzeuge_fehler_nachricht =
            |fehler| AsyncNachricht::Fehler { titel, nachricht: format!("{fehler:?}") }.into();
        match self {
            AktionGeschwindigkeit::Geschwindigkeit { geschwindigkeit, wert } => {
                let wert = *wert;
                let pwm_frequenz = einstellungen.pwm_frequenz;
                let verhältnis_fahrspannung_überspannung =
                    einstellungen.verhältnis_fahrspannung_überspannung;
                let ausführen = Geschwindigkeit::geschwindigkeit;
                async_ausführen!(
                    sender,
                    Some(erzeuge_aktualisieren_nachricht),
                    |_clone, fehler| erzeuge_fehler_nachricht(fehler),
                    "einer Geschwindigkeit-Aktion",
                    ausführen(
                        geschwindigkeit,
                        wert,
                        pwm_frequenz,
                        verhältnis_fahrspannung_überspannung,
                    )
                )
            },
            AktionGeschwindigkeit::Umdrehen { geschwindigkeit } => geschwindigkeit
                .async_umdrehen_allgemein(
                    einstellungen.pwm_frequenz,
                    einstellungen.verhältnis_fahrspannung_überspannung,
                    einstellungen.stopp_zeit,
                    einstellungen.umdrehen_zeit,
                    AsyncAktion {
                        sender,
                        erzeuge_aktualisieren_nachricht: Some(erzeuge_aktualisieren_nachricht),
                        erzeuge_fehler_nachricht: |_clone, fehler| erzeuge_fehler_nachricht(fehler),
                    },
                ),
            AktionGeschwindigkeit::Fahrtrichtung { geschwindigkeit, fahrtrichtung } => {
                geschwindigkeit.async_fahrtrichtung_allgemein(
                    *fahrtrichtung,
                    einstellungen.pwm_frequenz,
                    einstellungen.verhältnis_fahrspannung_überspannung,
                    einstellungen.stopp_zeit,
                    einstellungen.umdrehen_zeit,
                    AsyncAktion {
                        sender,
                        erzeuge_aktualisieren_nachricht: Some(erzeuge_aktualisieren_nachricht),
                        erzeuge_fehler_nachricht: |_clone, fehler| erzeuge_fehler_nachricht(fehler),
                    },
                )
            },
        }
    }
}

/// Eine Aktion mit einem [`Streckenabschnitt`].
#[derive(Debug, Clone, Serialize, Deserialize)]
pub enum AktionStreckenabschnitt<S = Steuerung<Streckenabschnitt>> {
    /// Strom auf einem Streckenabschnitt einstellen.
    Strom {
        /// Die Anschlüsse zur Steuerung des Streckenabschnittes.
        streckenabschnitt: S,
        /// Wird der Strom an- oder abgestellt.
        fließend: Fließend,
    },
}

impl_ausführen_simple! {
    AktionStreckenabschnitt,
    ausführen_aux,
    zugkontrolle_anschluss::Fehler,
    "einer Streckenabschnitt-Aktion"
}

impl AktionStreckenabschnitt {
    /// Schalte den Strom für einen [`Streckenabschnitt`] an oder aus.
    fn ausführen_aux(&mut self) -> Result<(), zugkontrolle_anschluss::Fehler> {
        let AktionStreckenabschnitt::Strom { streckenabschnitt, fließend } = self;
        streckenabschnitt.as_mut().strom(*fließend)
    }
}

/// Eine Aktion mit einer [`Weiche`].
#[derive(Debug, Clone, Serialize, Deserialize)]
pub enum AnyAktionSchalten<
    Gerade = Steuerung<GeradeWeiche>,
    Kurve = Steuerung<KurvenWeiche>,
    Dreiwege = Steuerung<DreiwegeWeiche>,
> {
    /// Schalten einer [Weiche](weiche::gerade::Weiche),
    /// [`SKurvenWeiche`](weiche::s_kurve::SKurvenWeiche)
    /// oder [`Kreuzung`](crate::gleis::kreuzung::Kreuzung).
    SchalteGerade(AktionSchalten<Gerade, weiche::gerade::Richtung>),
    /// Schalten einer [`KurvenWeiche`](weiche::kurve::KurvenWeiche).
    SchalteKurve(AktionSchalten<Kurve, weiche::kurve::Richtung>),
    /// Schalten einer [`DreiwegeWeiche`](weiche::dreiwege::DreiwegeWeiche).
    SchalteDreiwege(AktionSchalten<Dreiwege, weiche::dreiwege::Richtung>),
}

impl Ausführen for AnyAktionSchalten {
    type Fehler = zugkontrolle_anschluss::Fehler;

    fn ausführen(&mut self, einstellungen: Einstellungen) -> Result<(), Self::Fehler> {
        match self {
            AnyAktionSchalten::SchalteGerade(aktion) => aktion.ausführen(einstellungen)?,
            AnyAktionSchalten::SchalteKurve(aktion) => aktion.ausführen(einstellungen)?,
            AnyAktionSchalten::SchalteDreiwege(aktion) => aktion.ausführen(einstellungen)?,
        }
        Ok(())
    }

    fn async_ausführen<Nachricht: 'static + From<AsyncNachricht> + Send>(
        &mut self,
        einstellungen: Einstellungen,
        sender: Sender<Nachricht>,
    ) -> JoinHandle<()> {
        match self {
            AnyAktionSchalten::SchalteGerade(aktion) => {
                aktion.async_ausführen(einstellungen, sender)
            },
            AnyAktionSchalten::SchalteKurve(aktion) => {
                aktion.async_ausführen(einstellungen, sender)
            },
            AnyAktionSchalten::SchalteDreiwege(aktion) => {
                aktion.async_ausführen(einstellungen, sender)
            },
        }
    }
}

#[derive(Debug, Clone, Serialize, Deserialize)]
/// Schalten einer [`Weiche`].
pub struct AktionSchalten<Weiche, Richtung> {
    /// Die Anschlüsse zum Schalten der Weiche.
    pub weiche: Weiche,
    /// Die neue Richtung.
    pub richtung: Richtung,
}

impl<Anschlüsse, T, Richtung> Ausführen
    for AktionSchalten<Steuerung<Weiche<T, Anschlüsse>>, Richtung>
where
    T: 'static + Debug + Clone + steuerung::weiche::Steuerung<Richtung> + Send,
    Richtung: 'static + Debug + Clone + Send,
    Anschlüsse: 'static + Debug + Nachschlagen<Richtung, OutputAnschluss> + Send,
{
    type Fehler = zugkontrolle_anschluss::Fehler;

    fn ausführen(&mut self, einstellungen: Einstellungen) -> Result<(), Self::Fehler> {
        let AktionSchalten { weiche, richtung } = self;
        weiche.as_mut().schalten(richtung.clone(), einstellungen.schalten_zeit)
    }

    fn async_ausführen<Nachricht: 'static + From<AsyncNachricht> + Send>(
        &mut self,
        einstellungen: Einstellungen,
        sender: Sender<Nachricht>,
    ) -> JoinHandle<()> {
        let erzeuge_aktualisieren_nachricht = || AsyncNachricht::Aktualisieren.into();
        let titel = format!("{self:?}");
        let erzeuge_fehler_nachricht =
            |fehler| AsyncNachricht::Fehler { titel, nachricht: format!("{fehler:?}") }.into();
        let AktionSchalten { weiche, richtung } = self;
        weiche.as_mut().async_schalten(
            richtung.clone(),
            einstellungen.schalten_zeit,
            sender,
            Some(erzeuge_aktualisieren_nachricht),
            erzeuge_fehler_nachricht,
        )
    }
}

/// Eine Warte-Aktion.
#[derive(Debug, Clone, Serialize, Deserialize)]
pub enum AktionWarten<K = Steuerung<Kontakt>> {
    /// Warte auf das Auslösen eines [`Kontaktes`](Kontakt).
    WartenAuf {
        /// Die Anschlüsse des Kontaktes.
        kontakt: K,
    },
    /// Warte für eine festgelegte Zeit.
    /// Es kann vorkommen, dass etwas länger gewartet wird, siehe [`std::thread::sleep`].
    WartenFür {
        /// Die Wartezeit.
        zeit: Duration,
    },
}

impl_ausführen_simple! {AktionWarten, ausführen_aux, RecvError, "einer Warte-Aktion"}

impl AktionWarten {
    /// Warte auf das [`Trigger`](crate::anschluss::trigger::Trigger)-Event eines Kontaktes,
    /// oder bis eine bestimmte [`Zeitspanne`](Duration) abgelaufen ist.
    fn ausführen_aux(&mut self) -> Result<(), RecvError> {
        match self {
            AktionWarten::WartenAuf { kontakt } => {
                let _ = kontakt.as_mut().warte_auf_trigger()?;
            },
            AktionWarten::WartenFür { zeit } => thread::sleep(*zeit),
        }
        Ok(())
    }
}

impl<S> AktionStreckenabschnitt<S> {
    /// Wende eine Funktion auf den Verweis auf den [`Streckenabschnitt`] an.
    ///
    /// ## Errors
    ///
    /// Fehler der Funktion.
    pub fn try_map<S2, E>(
        self,
        funktion: impl FnOnce(S) -> Result<S2, E>,
    ) -> Result<AktionStreckenabschnitt<S2>, E> {
        let AktionStreckenabschnitt::Strom { streckenabschnitt, fließend } = self;
        Ok(AktionStreckenabschnitt::Strom {
            streckenabschnitt: funktion(streckenabschnitt)?,
            fließend,
        })
    }
}

impl<K> AktionWarten<K> {
    /// Wende eine Funktion auf den Verweis auf den [`Kontakt`] an.
    ///
    /// ## Errors
    ///
    /// Fehler der Funktion.
    pub fn try_map<K2, E>(
        self,
        funktion: impl FnOnce(K) -> Result<K2, E>,
    ) -> Result<AktionWarten<K2>, E> {
        Ok(match self {
            AktionWarten::WartenAuf { kontakt } => {
                AktionWarten::WartenAuf { kontakt: funktion(kontakt)? }
            },
            AktionWarten::WartenFür { zeit } => AktionWarten::WartenFür { zeit },
        })
    }
}

#[cfg(test)]
mod test {
    use std::time::Duration;

    use bincode_next::{
        config::standard,
        serde::{decode_from_slice, encode_to_vec},
    };
    use zugkontrolle_anschluss::polarität::Fließend;
    use zugkontrolle_id::GleisId;

    use super::{
        AktionEnum, AktionGeschwindigkeit, AktionMitIds, AktionSchalten, AktionStreckenabschnitt,
        AktionWarten, AnyAktionSchalten, GeradeWeicheId, IdsSerialisieren, KontaktId, PlanEnum,
        PlanMitIds, PlanSerialisiert,
    };
    use crate::{
        gerade::Gerade,
        kreuzung::Kreuzung,
        steuerung::{geschwindigkeit, streckenabschnitt},
        weiche::{self, dreiwege::DreiwegeWeiche, gerade::Weiche, kurve::KurvenWeiche},
    };

    /// Erzeuge einen Plan, der alle Aktions-Arten (inklusive verschachteltem Plan) enthält.
    fn beispiel_plan() -> PlanMitIds {
        let innerer_plan = PlanEnum {
            aktionen: vec![AktionMitIds::Warten(AktionWarten::WartenFür {
                zeit: Duration::from_millis(5),
            })],
            endlosschleife: true,
        };
        PlanEnum {
            aktionen: vec![
                AktionEnum::Geschwindigkeit(AktionGeschwindigkeit::Geschwindigkeit {
                    geschwindigkeit: geschwindigkeit::Name("Geschwindigkeit".into()),
                    wert: 7,
                }),
                AktionEnum::Streckenabschnitt(AktionStreckenabschnitt::Strom {
                    streckenabschnitt: streckenabschnitt::Name("Strecke".into()),
                    fließend: Fließend::Fließend,
                }),
                AktionEnum::Schalten(AnyAktionSchalten::SchalteGerade(AktionSchalten {
                    weiche: GeradeWeicheId::Kreuzung(
                        GleisId::<Kreuzung>::neu().expect("Id verfügbar"),
                    ),
                    richtung: weiche::gerade::Richtung::Kurve,
                })),
                AktionEnum::Schalten(AnyAktionSchalten::SchalteKurve(AktionSchalten {
                    weiche: GleisId::<KurvenWeiche>::neu().expect("Id verfügbar"),
                    richtung: weiche::kurve::Richtung::Innen,
                })),
                AktionEnum::Schalten(AnyAktionSchalten::SchalteDreiwege(AktionSchalten {
                    weiche: GleisId::<DreiwegeWeiche>::neu().expect("Id verfügbar"),
                    richtung: weiche::dreiwege::Richtung::Links,
                })),
                AktionEnum::Warten(AktionWarten::WartenAuf {
                    kontakt: KontaktId::Gerade(GleisId::<Gerade>::neu().expect("Id verfügbar")),
                }),
                AktionEnum::Ausführen(innerer_plan),
            ],
            endlosschleife: false,
        }
    }

    #[test]
    fn plan_id_serde_roundtrip() {
        // Ids werden nicht gespeichert, nur ihre Repräsentation.
        let weiche_id = GleisId::<Weiche>::neu().expect("Id verfügbar");
        let plan = PlanEnum {
            aktionen: vec![AktionEnum::Schalten(AnyAktionSchalten::SchalteGerade(
                AktionSchalten {
                    weiche: GeradeWeicheId::Weiche(weiche_id.clone()),
                    richtung: weiche::gerade::Richtung::Gerade,
                },
            ))],
            endlosschleife: false,
        };
        let serialisiert = IdsSerialisieren::plan(plan);
        assert!(matches!(
            serialisiert.aktionen.as_slice(),
            [AktionEnum::Schalten(AnyAktionSchalten::SchalteGerade(AktionSchalten {
                weiche: GeradeWeicheId::Weiche(repräsentation),
                richtung: _,
            }))] if *repräsentation == weiche_id.repräsentation()
        ));

        let beispiel = IdsSerialisieren::plan(beispiel_plan());
        let bytes = encode_to_vec(&beispiel, standard()).expect("Plan serialisierbar");
        let (gelesen, gelesene_bytes): (PlanSerialisiert, usize) =
            decode_from_slice(&bytes, standard()).expect("Plan deserialisierbar");
        assert_eq!(gelesene_bytes, bytes.len());
        assert_eq!(format!("{beispiel:?}"), format!("{gelesen:?}"));
        assert_eq!(gelesen.aktionen.len(), 7);
    }
}
