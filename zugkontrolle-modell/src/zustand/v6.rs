//! Serialisierte Strukturen von Version 6.X.

use std::{collections::HashMap, marker::PhantomData, time::Duration};

use crate::zustand::v4::{
    self, GleiseDatenSerialisiert, ZugtypSerialisiert as V4ZugtypSerialisiert, geschwindigkeit,
    plan,
};
use serde::{Deserialize, Serialize};
use zugkontrolle_gleis::{
    gerade::GeradeUnit,
    kreuzung::KreuzungUnit,
    kurve::KurveUnit,
    steuerung::{
        geschwindigkeit::{
            GeschwindigkeitSerialisiert, LeiterSerialisiert, Mittelleiter,
            Name as GeschwindigkeitName, Zweileiter,
        },
        plan::{self as plan_v6, PlanSerialisiert, Übersetzen as _},
        streckenabschnitt::{self, StreckenabschnittSerialisiert},
    },
    weiche::{
        dreiwege::DreiwegeWeicheUnit, gerade::WeicheUnit, kurve::KurvenWeicheUnit,
        s_kurve::SKurvenWeicheUnit,
    },
    zugtyp::Zugtyp,
};
use zugkontrolle_typen::mm::Spurweite;
use zugkontrolle_util::eingeschränkt::{NichtNegativ, NullBisEins};

/// Streckenabschnitte und ihre Namen.
type StreckenabschnittMapSerialisiert =
    HashMap<streckenabschnitt::Name, (StreckenabschnittSerialisiert, Option<GeschwindigkeitName>)>;
/// Geschwindigkeiten und ihre Namen.
type GeschwindigkeitMapSerialisiert = HashMap<GeschwindigkeitName, GeschwindigkeitSerialisiert>;

/// Die serialisierbare Darstellung des aktuellen Zustandes, wie er in Version 4 verwendet wird.
#[derive(Debug, Serialize, Deserialize)]
pub struct ZustandSerialisiert {
    /// Der serialisierbare Zugtyp.
    pub zugtyp: ZugtypSerialisiert,
    /// Die serialisierbaren Geschwindigkeiten.
    pub geschwindigkeiten: GeschwindigkeitMapSerialisiert,
    /// Die serialisierbaren Streckenabschnitte.
    pub streckenabschnitte: StreckenabschnittMapSerialisiert,
    /// Die serialisierbaren Gleise.
    pub gleise: GleiseDatenSerialisiert,
    /// Die serialisierbaren Pläne.
    pub pläne: HashMap<plan_v6::Name, PlanSerialisiert>,
}

impl<L, S> TryFrom<v4::ZustandSerialisiert<L, S>> for ZustandSerialisiert
where
    L: geschwindigkeit::Leiter,
    <L as geschwindigkeit::Leiter>::VerhältnisFahrspannungÜberspannung:
        TypeOrPhantomData<NullBisEins>,
    <L as geschwindigkeit::Leiter>::UmdrehenZeit: TypeOrPhantomData<Duration>,
    S: Into<LeiterSerialisiert>,
    plan::AktionGeschwindigkeitSerialisiert<L, S>:
        Into<plan_v6::AktionGeschwindigkeit<GeschwindigkeitSerialisiert>>,
{
    type Error = plan::PlanKonvertierenFehler;

    fn try_from(value: v4::ZustandSerialisiert<L, S>) -> Result<Self, Self::Error> {
        let geschwindigkeiten = from_geschwindigkeiten_v4(value.geschwindigkeiten);
        let kontext = plan::V4Übersetzer {
            geschwindigkeiten: &geschwindigkeiten,
            streckenabschnitte: &value.streckenabschnitte,
            gleise: &value.gleise,
        };
        let pläne = try_from_pläne_v4(value.pläne, kontext)?;
        Ok(ZustandSerialisiert {
            zugtyp: value.zugtyp.into(),
            geschwindigkeiten,
            streckenabschnitte: value.streckenabschnitte,
            gleise: value.gleise,
            pläne,
        })
    }
}

/// Konvertiere [`GeschwindigkeitSerialisiert`] aus ihrer v4-Repräsentation.
fn from_geschwindigkeiten_v4<S: Into<LeiterSerialisiert>>(
    geschwindigkeiten: HashMap<
        GeschwindigkeitName,
        geschwindigkeit::GeschwindigkeitSerialisiert<S>,
    >,
) -> HashMap<GeschwindigkeitName, GeschwindigkeitSerialisiert> {
    geschwindigkeiten
        .into_iter()
        .map(|(name, geschwindigkeit)| (name, geschwindigkeit.into()))
        .collect()
}

/// Konvertiere [`PlanSerialisiert`] aus ihrer v4-Repräsentation.
///
/// Verweise über Anschlüsse werden dabei durch Ids/Namen der bekannten Steuerungen ersetzt.
fn try_from_pläne_v4<L: geschwindigkeit::Leiter, S>(
    pläne: HashMap<plan_v6::Name, plan::PlanSerialisiert<L, S>>,
    mut kontext: plan::V4Übersetzer<'_>,
) -> Result<HashMap<plan_v6::Name, PlanSerialisiert>, plan::PlanKonvertierenFehler>
where
    plan::AktionGeschwindigkeitSerialisiert<L, S>:
        Into<plan_v6::AktionGeschwindigkeit<GeschwindigkeitSerialisiert>>,
{
    pläne
        .into_iter()
        .map(|(name, v4_plan)| {
            let anschlüsse: plan_v6::PlanMit<plan::AnschlussIds> =
                v4_plan.try_into().map_err(|fehler: plan::FehlendeWeichensteuerung| {
                    plan::PlanKonvertierenFehler::from(fehler).mit_plan(name.clone())
                })?;
            let v6_plan = kontext.übersetze_plan(anschlüsse).map_err(|fehler| {
                plan::PlanKonvertierenFehler::from(fehler).mit_plan(name.clone())
            })?;
            Ok((name, v6_plan))
        })
        .collect()
}

/// Spurweite, Leitervariante (als Phantomtyp) und alle bekannten Gleise.
#[derive(zugkontrolle_macros::Debug, zugkontrolle_macros::Clone, Serialize, Deserialize)]
pub struct ZugtypSerialisiert {
    /// Der Name des Zugtyps.
    pub name: String,
    /// Der [Name der Leiter-Art](BekannterLeiter::NAME) des Zugtyps.
    pub leiter: String,
    /// [`Spurweite`].
    pub spurweite: Spurweite,
    /// Alle unterstützten [`Geraden`](crate::gleis::gerade::Gerade).
    pub geraden: HashMap<u32, GeradeUnit>,
    /// Alle unterstützten [`Kurven`](crate::gleis::kurve::Kurve).
    pub kurven: HashMap<u32, KurveUnit>,
    /// Alle unterstützten [`Weichen`](crate::gleis::weiche::gerade::Weiche).
    pub weichen: HashMap<u32, WeicheUnit>,
    /// Alle unterstützten [`Dreiwege-Weichen`](crate::gleis::weiche::dreiwege::DreiwegeWeiche).
    pub dreiwege_weichen: HashMap<u32, DreiwegeWeicheUnit>,
    /// Alle unterstützten [`Kurven-Weichen`](crate::gleis::weiche::kurve::KurvenWeiche).
    pub kurven_weichen: HashMap<u32, KurvenWeicheUnit>,
    /// Alle unterstützten [`S-Kurven-Weichen`](crate::gleis::weiche::s_kurve::SKurvenWeiche).
    pub s_kurven_weichen: HashMap<u32, SKurvenWeicheUnit>,
    /// Alle unterstützten [`Kreuzungen`](crate::gleis::kreuzung::Kreuzung).
    pub kreuzungen: HashMap<u32, KreuzungUnit>,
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

impl ZugtypSerialisiert {
    /// Konvertiere den Zugtyp in die v4-Darstellung für Mittelleiter.
    #[must_use]
    pub(crate) fn v4_mittelleiter(self) -> V4ZugtypSerialisiert<Mittelleiter> {
        V4ZugtypSerialisiert {
            name: self.name,
            leiter: self.leiter,
            spurweite: self.spurweite,
            geraden: self.geraden,
            kurven: self.kurven,
            weichen: self.weichen,
            dreiwege_weichen: self.dreiwege_weichen,
            kurven_weichen: self.kurven_weichen,
            s_kurven_weichen: self.s_kurven_weichen,
            kreuzungen: self.kreuzungen,
            pwm_frequenz: self.pwm_frequenz,
            verhältnis_fahrspannung_überspannung: self.verhältnis_fahrspannung_überspannung,
            stopp_zeit: self.stopp_zeit,
            umdrehen_zeit: self.umdrehen_zeit,
            schalten_zeit: self.schalten_zeit,
        }
    }

    /// Konvertiere den Zugtyp in die v4-Darstellung für Zweileiter.
    #[must_use]
    pub(crate) fn v4_zweileiter(self) -> V4ZugtypSerialisiert<Zweileiter> {
        V4ZugtypSerialisiert {
            name: self.name,
            leiter: self.leiter,
            spurweite: self.spurweite,
            geraden: self.geraden,
            kurven: self.kurven,
            weichen: self.weichen,
            dreiwege_weichen: self.dreiwege_weichen,
            kurven_weichen: self.kurven_weichen,
            s_kurven_weichen: self.s_kurven_weichen,
            kreuzungen: self.kreuzungen,
            pwm_frequenz: self.pwm_frequenz,
            verhältnis_fahrspannung_überspannung: PhantomData,
            stopp_zeit: self.stopp_zeit,
            umdrehen_zeit: PhantomData,
            schalten_zeit: self.schalten_zeit,
        }
    }
}

impl From<&Zugtyp> for ZugtypSerialisiert {
    fn from(zugtyp: &Zugtyp) -> Self {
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
        /// Erzeuge serialisierbare Darstellungen der Definitions-Maps.
        macro_rules! erzeuge_zugtyp_maps {
            ($($gleise: ident),* $(,)?) => {$(
                let $gleise = $gleise.iter().map(|(id, gleis)| (id.repräsentation(), gleis.clone())).collect();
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

/// Helper-Trait to write generic code for a type or [`PhantomData`] of the same type.
trait TypeOrPhantomData<T> {
    /// Return [`Some`] value or [`None`] when receiving [`PhantomData`].
    fn into_option(self) -> Option<T>;
}

impl<T> TypeOrPhantomData<T> for PhantomData<T> {
    fn into_option(self) -> Option<T> {
        None
    }
}

impl<T> TypeOrPhantomData<T> for T {
    fn into_option(self) -> Option<T> {
        Some(self)
    }
}

impl<L> From<V4ZugtypSerialisiert<L>> for ZugtypSerialisiert
where
    L: geschwindigkeit::Leiter,
    <L as geschwindigkeit::Leiter>::VerhältnisFahrspannungÜberspannung:
        TypeOrPhantomData<NullBisEins>,
    <L as geschwindigkeit::Leiter>::UmdrehenZeit: TypeOrPhantomData<Duration>,
{
    fn from(value: V4ZugtypSerialisiert<L>) -> Self {
        ZugtypSerialisiert {
            name: value.name,
            leiter: value.leiter,
            spurweite: value.spurweite,
            geraden: value.geraden,
            kurven: value.kurven,
            weichen: value.weichen,
            dreiwege_weichen: value.dreiwege_weichen,
            kurven_weichen: value.kurven_weichen,
            s_kurven_weichen: value.s_kurven_weichen,
            kreuzungen: value.kreuzungen,
            pwm_frequenz: value.pwm_frequenz,
            verhältnis_fahrspannung_überspannung: value
                .verhältnis_fahrspannung_überspannung
                .into_option()
                .unwrap_or(NullBisEins::neu_unchecked(0.)),
            stopp_zeit: value.stopp_zeit,
            umdrehen_zeit: value.umdrehen_zeit.into_option().unwrap_or(Duration::from_secs(0)),
            schalten_zeit: value.schalten_zeit,
        }
    }
}

#[cfg(test)]
mod test {
    use std::{collections::HashMap, time::Duration};

    use zugkontrolle_anschluss::{
        InputSerialisiert, OutputSerialisiert,
        polarität::{Fließend, Polarität},
        trigger::Trigger,
    };
    use zugkontrolle_gleis::{
        kreuzung::Kreuzung,
        kurve::Kurve,
        steuerung::{
            geschwindigkeit::{
                self, GeschwindigkeitSerialisiert, Mittelleiter, MittelleiterSerialisiert,
            },
            kontakt::{self, KontaktSerialisiert},
            streckenabschnitt::{self, StreckenabschnittSerialisiert},
            weiche,
        },
        weiche::{dreiwege, gerade, kurve, orientierung::Orientierung},
    };
    use zugkontrolle_typen::{
        canvas::Position, farbe::Farbe, skalar::Skalar, vektor::Vektor, winkel::Winkel,
    };

    use crate::zustand::{
        GleisSerialisiert,
        v4::{GleiseDatenSerialisiert, geschwindigkeit as v4_g},
    };

    use super::{plan, plan_v6};

    /// Die Zwischenstufe einer Weichen-Aktion (Steuerungen statt Ids).
    type Zwischenstufe = plan_v6::AnyAktionSchalten<
        plan_v6::GeradeWeicheSerialisiert,
        plan_v6::KurvenWeicheSerialisiert,
        plan_v6::DreiwegeWeicheSerialisiert,
    >;

    #[test]
    fn aktionen_konvertieren() {
        {
            let strom = plan::AktionStreckenabschnitt::Strom {
                streckenabschnitt: 7u8,
                fließend: Fließend::Fließend,
            };
            let strom: plan_v6::AktionStreckenabschnitt<u16> = strom.into();
            assert!(matches!(
                strom,
                plan_v6::AktionStreckenabschnitt::Strom {
                    streckenabschnitt: 7,
                    fließend: Fließend::Fließend
                }
            ));
        }

        {
            let warten: plan::AktionWarten<u8> = plan::AktionWarten::WartenAuf { kontakt: 3 };
            let warten: plan_v6::AktionWarten<u16> = warten.into();
            assert!(matches!(warten, plan_v6::AktionWarten::WartenAuf { kontakt: 3 }));
        }

        {
            let warten: plan::AktionWarten<u8> =
                plan::AktionWarten::WartenFür { zeit: Duration::from_secs(2) };
            let warten: plan_v6::AktionWarten<u16> = warten.into();
            assert!(
                matches!(warten, plan_v6::AktionWarten::WartenFür { zeit } if zeit == Duration::from_secs(2))
            );
        }
    }

    #[test]
    #[expect(clippy::too_many_lines, reason = "test function")]
    fn weichen_aktionen_mit_und_ohne_steuerung() {
        let gerade_steuerung = weiche::WeicheSerialisiert::neu(
            weiche::Name("Gerade".into()),
            gerade::Richtung::Gerade,
            gerade::RichtungAnschlüsseSerialisiert::default(),
        );
        let kurve_steuerung = weiche::WeicheSerialisiert::neu(
            weiche::Name("Kurve".into()),
            kurve::Richtung::Innen,
            kurve::RichtungAnschlüsseSerialisiert::default(),
        );
        let dreiwege_steuerung = weiche::WeicheSerialisiert::neu(
            weiche::Name("Dreiwege".into()),
            dreiwege::RichtungInformation::default(),
            dreiwege::RichtungAnschlüsseSerialisiert::default(),
        );
        let gerade = gerade::WeicheSerialisiert {
            länge: Skalar(1.),
            radius: Skalar(2.),
            winkel: Winkel(0.5),
            orientierung: Orientierung::Links,
            beschreibung: None,
            steuerung: Some(gerade_steuerung.clone()),
        };
        let kurve = kurve::KurvenWeicheSerialisiert {
            länge: Skalar(1.),
            radius: Skalar(2.),
            winkel: Winkel(0.5),
            orientierung: Orientierung::Rechts,
            beschreibung: None,
            steuerung: Some(kurve_steuerung.clone()),
        };
        let dreiwege = dreiwege::DreiwegeWeicheSerialisiert {
            länge: Skalar(1.),
            radius: Skalar(2.),
            winkel: Winkel(0.5),
            beschreibung: None,
            steuerung: Some(dreiwege_steuerung.clone()),
        };
        let aktionen = [
            plan::AnyAktionSchalten::SchalteGerade(plan_v6::AktionSchalten {
                weiche: gerade.clone(),
                richtung: gerade::Richtung::Kurve,
            }),
            plan::AnyAktionSchalten::SchalteKurve(plan_v6::AktionSchalten {
                weiche: kurve.clone(),
                richtung: kurve::Richtung::Außen,
            }),
            plan::AnyAktionSchalten::SchalteDreiwege(plan_v6::AktionSchalten {
                weiche: dreiwege.clone(),
                richtung: dreiwege::Richtung::Links,
            }),
        ];
        let innerer_plan = plan::PlanSerialisiert::<Mittelleiter, MittelleiterSerialisiert> {
            aktionen: aktionen.iter().cloned().map(plan::AktionEnum::Schalten).collect(),
            endlosschleife: false,
        };
        let äußerer_plan = plan::PlanSerialisiert::<Mittelleiter, MittelleiterSerialisiert> {
            aktionen: vec![plan::AktionEnum::Ausführen(innerer_plan)],
            endlosschleife: true,
        };
        let konvertiert =
            plan_v6::PlanMit::<plan::AnschlussIds>::try_from(äußerer_plan).expect("gültiger Plan");
        assert!(konvertiert.endlosschleife);
        assert!(
            matches!(konvertiert.aktionen.as_slice(), [plan_v6::AktionEnum::Ausführen(plan)] if !plan.endlosschleife && plan.aktionen.len() == 3)
        );

        let [gerade_aktion, kurve_aktion, dreiwege_aktion] = aktionen;
        assert!(
            matches!(Zwischenstufe::try_from(gerade_aktion), Ok(plan_v6::AnyAktionSchalten::SchalteGerade(aktion)) if aktion.weiche == gerade_steuerung && aktion.richtung == gerade::Richtung::Kurve)
        );
        assert!(
            matches!(Zwischenstufe::try_from(kurve_aktion), Ok(plan_v6::AnyAktionSchalten::SchalteKurve(aktion)) if aktion.weiche == kurve_steuerung && aktion.richtung == kurve::Richtung::Außen)
        );
        assert!(
            matches!(Zwischenstufe::try_from(dreiwege_aktion), Ok(plan_v6::AnyAktionSchalten::SchalteDreiwege(aktion)) if aktion.weiche == dreiwege_steuerung && aktion.richtung == dreiwege::Richtung::Links)
        );

        let fehlende = [
            (
                "Gerade",
                plan::AnyAktionSchalten::SchalteGerade(plan_v6::AktionSchalten {
                    weiche: gerade::WeicheSerialisiert { steuerung: None, ..gerade },
                    richtung: gerade::Richtung::Gerade,
                }),
            ),
            (
                "Kurve",
                plan::AnyAktionSchalten::SchalteKurve(plan_v6::AktionSchalten {
                    weiche: kurve::KurvenWeicheSerialisiert { steuerung: None, ..kurve },
                    richtung: kurve::Richtung::Innen,
                }),
            ),
            (
                "Dreiwege",
                plan::AnyAktionSchalten::SchalteDreiwege(plan_v6::AktionSchalten {
                    weiche: dreiwege::DreiwegeWeicheSerialisiert { steuerung: None, ..dreiwege },
                    richtung: dreiwege::Richtung::Gerade,
                }),
            ),
        ];
        let leere_geschwindigkeiten = HashMap::new();
        let leere_streckenabschnitte = HashMap::new();
        let leere_gleise = leere_gleise();
        for (weichenart, aktion) in fehlende {
            let ergebnis_aktion = Zwischenstufe::try_from(aktion.clone());
            assert!(
                matches!(ergebnis_aktion, Err(fehler) if fehler.weichenart == weichenart && fehler.plan.is_none())
            );
            let innerer_plan_fehlend =
                plan::PlanSerialisiert::<Mittelleiter, MittelleiterSerialisiert> {
                    aktionen: vec![plan::AktionEnum::Schalten(aktion)],
                    endlosschleife: false,
                };
            let äußerer_plan_fehlend =
                plan::PlanSerialisiert::<Mittelleiter, MittelleiterSerialisiert> {
                    aktionen: vec![plan::AktionEnum::Ausführen(innerer_plan_fehlend)],
                    endlosschleife: true,
                };
            let name = plan_v6::Name("Fahrplan".into());
            let kontext = plan::V4Übersetzer {
                geschwindigkeiten: &leere_geschwindigkeiten,
                streckenabschnitte: &leere_streckenabschnitte,
                gleise: &leere_gleise,
            };
            let ergebnis = super::try_from_pläne_v4(
                [(name.clone(), äußerer_plan_fehlend)].into_iter().collect(),
                kontext,
            );
            assert!(
                matches!(ergebnis, Err(plan::PlanKonvertierenFehler::FehlendeWeichensteuerung(fehler)) if fehler.weichenart == weichenart && fehler.plan == Some(name))
            );
        }
    }

    /// Erzeuge leere [`GleiseDatenSerialisiert`].
    fn leere_gleise() -> GleiseDatenSerialisiert {
        GleiseDatenSerialisiert {
            geraden: HashMap::new(),
            kurven: HashMap::new(),
            weichen: HashMap::new(),
            dreiwege_weichen: HashMap::new(),
            kurven_weichen: HashMap::new(),
            s_kurven_weichen: HashMap::new(),
            kreuzungen: HashMap::new(),
        }
    }

    #[test]
    #[expect(clippy::too_many_lines, reason = "test function")]
    fn v4_plan_zu_ids() {
        let position =
            Position { punkt: Vektor { x: Skalar(0.), y: Skalar(0.) }, winkel: Winkel(0.) };
        let weichen_steuerung = |name: &str, richtung| {
            weiche::WeicheSerialisiert::neu(
                weiche::Name(name.into()),
                richtung,
                gerade::RichtungAnschlüsseSerialisiert::default(),
            )
        };
        let kontakt = KontaktSerialisiert::neu(
            kontakt::Name("Kontakt".into()),
            InputSerialisiert::Pin { pin: 7 },
            Trigger::RisingEdge,
        );
        let strecke = StreckenabschnittSerialisiert::neu_serialisiert(
            Farbe { rot: 1., grün: 0., blau: 0. },
            OutputSerialisiert::Pin { pin: 5, polarität: Polarität::default() },
        );
        let geschwindigkeit =
            GeschwindigkeitSerialisiert { leiter: MittelleiterSerialisiert::default().into() };
        let geschwindigkeit_name = geschwindigkeit::Name("Geschwindigkeit".into());
        let strecke_name = streckenabschnitt::Name("Strecke".into());

        let mut gleise = leere_gleise();
        let weiche_gleis = |steuerung| GleisSerialisiert::<gerade::Weiche> {
            definition: 0,
            steuerung,
            position: position.clone(),
            streckenabschnitt: None,
        };
        let _ = gleise.weichen.insert(3, weiche_gleis(None));
        let _ = gleise
            .weichen
            .insert(4, weiche_gleis(Some(weichen_steuerung("Weiche", gerade::Richtung::Gerade))));
        let _ = gleise.kreuzungen.insert(
            2,
            GleisSerialisiert::<Kreuzung> {
                definition: 0,
                steuerung: Some(weichen_steuerung("Kreuzung", gerade::Richtung::Gerade)),
                position: position.clone(),
                streckenabschnitt: None,
            },
        );
        let _ = gleise.kurven.insert(
            9,
            GleisSerialisiert::<Kurve> {
                definition: 0,
                steuerung: Some(kontakt.clone()),
                position: position.clone(),
                streckenabschnitt: None,
            },
        );

        let geschwindigkeiten: HashMap<_, _> =
            [(geschwindigkeit_name.clone(), geschwindigkeit.clone())].into_iter().collect();
        let streckenabschnitte: HashMap<_, _> =
            [(strecke_name.clone(), (strecke.clone(), None))].into_iter().collect();
        let kontext = plan::V4Übersetzer {
            geschwindigkeiten: &geschwindigkeiten,
            streckenabschnitte: &streckenabschnitte,
            gleise: &gleise,
        };

        let v4_plan = |gesuchter_kontakt: KontaktSerialisiert, weiche_name: &str| {
            // Die Richtung im Plan darf von der Richtung im Gleis abweichen.
            let weiche = gerade::WeicheSerialisiert {
                länge: Skalar(1.),
                radius: Skalar(2.),
                winkel: Winkel(0.5),
                orientierung: Orientierung::Links,
                beschreibung: None,
                steuerung: Some(weichen_steuerung(weiche_name, gerade::Richtung::Kurve)),
            };
            plan::PlanSerialisiert::<Mittelleiter, MittelleiterSerialisiert> {
                aktionen: vec![
                    plan::AktionEnum::Geschwindigkeit(
                        plan::AktionGeschwindigkeitSerialisiert::Geschwindigkeit {
                            geschwindigkeit: v4_g::GeschwindigkeitSerialisiert {
                                leiter: MittelleiterSerialisiert::default(),
                            },
                            wert: 3,
                        },
                    ),
                    plan::AktionEnum::Streckenabschnitt(plan::AktionStreckenabschnitt::Strom {
                        streckenabschnitt: strecke.clone(),
                        fließend: Fließend::Fließend,
                    }),
                    plan::AktionEnum::Schalten(plan::AnyAktionSchalten::SchalteGerade(
                        plan_v6::AktionSchalten { weiche, richtung: gerade::Richtung::Kurve },
                    )),
                    plan::AktionEnum::Warten(plan::AktionWarten::WartenAuf {
                        kontakt: gesuchter_kontakt,
                    }),
                ],
                endlosschleife: false,
            }
        };
        let name = plan_v6::Name("Plan".into());

        // Erfolgreiche Konvertierung
        let pläne = super::try_from_pläne_v4(
            [(name.clone(), v4_plan(kontakt.clone(), "Kreuzung"))].into_iter().collect(),
            kontext,
        )
        .expect("alle Referenzen bekannt");
        let plan = pläne.get(&name).expect("Plan vorhanden");
        assert!(matches!(
            plan.aktionen.as_slice(),
            [
                plan_v6::AktionEnum::Geschwindigkeit(plan_v6::AktionGeschwindigkeit::Geschwindigkeit { geschwindigkeit: gefunden, wert: 3 }),
                plan_v6::AktionEnum::Streckenabschnitt(plan_v6::AktionStreckenabschnitt::Strom { streckenabschnitt, fließend: _ }),
                plan_v6::AktionEnum::Schalten(plan_v6::AnyAktionSchalten::SchalteGerade(plan_v6::AktionSchalten {
                    weiche: plan_v6::GeradeWeicheId::Kreuzung(2),
                    richtung: gerade::Richtung::Kurve,
                })),
                plan_v6::AktionEnum::Warten(plan_v6::AktionWarten::WartenAuf { kontakt: plan_v6::KontaktId::Kurve(9) }),
            ] if *gefunden == geschwindigkeit_name && *streckenabschnitt == strecke_name
        ));

        // Unbekannte Referenzen
        let unbekannte_weiche = super::try_from_pläne_v4(
            [(name.clone(), v4_plan(kontakt.clone(), "Unbekannt"))].into_iter().collect(),
            kontext,
        );
        assert!(
            matches!(unbekannte_weiche, Err(plan::PlanKonvertierenFehler::UnbekannteReferenz(fehler)) if fehler.art == "Weiche" && fehler.plan == Some(name.clone()))
        );
        let unbekannter_kontakt = KontaktSerialisiert { trigger: Trigger::FallingEdge, ..kontakt };
        let unbekannter_kontakt = super::try_from_pläne_v4(
            [(name.clone(), v4_plan(unbekannter_kontakt, "Kreuzung"))].into_iter().collect(),
            kontext,
        );
        assert!(
            matches!(unbekannter_kontakt, Err(plan::PlanKonvertierenFehler::UnbekannteReferenz(fehler)) if fehler.art == "Kontakt" && fehler.plan == Some(name))
        );
    }
}
