//! Einstellen der Geschwindigkeit.

use std::{
    fmt::{self, Debug, Display, Formatter},
    hash::Hash,
    marker::PhantomData,
};

use log::error;
use nonempty::NonEmpty;
use serde::{Deserialize, Serialize};
use zugkontrolle_anschluss::{
    Lager, OutputAnschluss, OutputSerialisiert,
    de_serialisieren::{Anschlüsse, Ergebnis, Reserviere, Serialisiere},
    pin::pwm,
    polarität::{Fließend, Polarität},
};
use zugkontrolle_util::eingeschränkt::{NichtNegativ, NullBisEins};

/// Name einer [`Geschwindigkeit`].
#[derive(Debug, Clone, PartialEq, Eq, PartialOrd, Ord, Hash, Serialize, Deserialize)]
pub struct Name(pub String);

impl AsRef<str> for Name {
    fn as_ref(&self) -> &str {
        self.0.as_ref()
    }
}

impl Display for Name {
    fn fmt(&self, formatter: &mut Formatter<'_>) -> fmt::Result {
        Display::fmt(&self.0, formatter)
    }
}

/// Die Variante der Leiter-Art.
#[derive(Debug, Clone, Copy)]
pub enum LeiterVariante {
    /// Mittelleiter.
    Mittelleiter,
    /// Zweileiter.
    Zweileiter,
}

impl LeiterVariante {
    /// Textuelle Darstellung von [`Mittelleiter`](LeiterVariante::Mittelleiter).
    const MITTELLEITER: &str = "Mittelleiter";
    /// Textuelle Darstellung von [`Zweileiter`](LeiterVariante::Zweileiter).
    const ZWEILEITER: &str = "Zweileiter";
}

impl Display for LeiterVariante {
    fn fmt(&self, fmt: &mut Formatter<'_>) -> fmt::Result {
        match self {
            Self::Mittelleiter => fmt.write_str(LeiterVariante::MITTELLEITER),
            Self::Zweileiter => fmt.write_str(LeiterVariante::ZWEILEITER),
        }
    }
}

impl<'t> TryFrom<&'t str> for LeiterVariante {
    type Error = &'t str;

    fn try_from(value: &'t str) -> Result<Self, Self::Error> {
        match value {
            LeiterVariante::MITTELLEITER => Ok(LeiterVariante::Mittelleiter),
            LeiterVariante::ZWEILEITER => Ok(LeiterVariante::Zweileiter),
            _ => Err(value),
        }
    }
}

impl TryFrom<String> for LeiterVariante {
    type Error = String;

    fn try_from(value: String) -> Result<Self, Self::Error> {
        match value.as_str() {
            LeiterVariante::MITTELLEITER => Ok(LeiterVariante::Mittelleiter),
            LeiterVariante::ZWEILEITER => Ok(LeiterVariante::Zweileiter),
            _ => Err(value),
        }
    }
}

/// Die Leiter-Art samt Anschlüssen.
#[derive(Debug)]
pub enum Leiter {
    /// Steuerung eines Mittelleiter-Antriebs.
    Mittelleiter(Mittelleiter),
    /// Steuerung eines Zweileiter-Antriebs.
    Zweileiter(Zweileiter),
}

impl Display for Leiter {
    fn fmt(&self, fmt: &mut Formatter<'_>) -> fmt::Result {
        match self {
            Self::Mittelleiter(mittelleiter) => <Mittelleiter as Display>::fmt(mittelleiter, fmt),
            Self::Zweileiter(zweileiter) => <Zweileiter as Display>::fmt(zweileiter, fmt),
        }
    }
}

/// Serialisierte Variante von [`Leiter`].
#[derive(Debug, Clone, PartialEq, Eq, Hash, Serialize, Deserialize, zugkontrolle_macros::From)]
pub enum LeiterSerialisiert {
    /// Serialisierte Mittelleiter-Steuerung.
    Mittelleiter(MittelleiterSerialisiert),
    /// Serialisierte Zweileiter-Steuerung.
    Zweileiter(ZweileiterSerialisiert),
}

impl Display for LeiterSerialisiert {
    fn fmt(&self, formatter: &mut Formatter<'_>) -> fmt::Result {
        match self {
            LeiterSerialisiert::Mittelleiter(mittelleiter_serialisiert) => {
                <MittelleiterSerialisiert as Display>::fmt(mittelleiter_serialisiert, formatter)
            },
            LeiterSerialisiert::Zweileiter(zweileiter_serialisiert) => {
                <ZweileiterSerialisiert as Display>::fmt(zweileiter_serialisiert, formatter)
            },
        }
    }
}

impl Serialisiere<LeiterSerialisiert> for Leiter {
    fn serialisiere(&self) -> LeiterSerialisiert {
        match self {
            Leiter::Mittelleiter(mittelleiter) => {
                LeiterSerialisiert::Mittelleiter(mittelleiter.serialisiere())
            },
            Leiter::Zweileiter(zweileiter) => {
                LeiterSerialisiert::Zweileiter(zweileiter.serialisiere())
            },
        }
    }

    fn anschlüsse(self) -> Anschlüsse {
        match self {
            Leiter::Mittelleiter(mittelleiter) => mittelleiter.anschlüsse(),
            Leiter::Zweileiter(zweileiter) => zweileiter.anschlüsse(),
        }
    }
}

impl Reserviere<Leiter> for LeiterSerialisiert {
    type MoveArg = ();
    type MutRefArg = ();
    type RefArg = ();

    fn reserviere(
        self,
        lager: &mut Lager,
        anschlüsse: Anschlüsse,
        move_arg: Self::MoveArg,
        ref_arg: &Self::RefArg,
        mut_ref_arg: &mut Self::MutRefArg,
    ) -> Ergebnis<Leiter> {
        match self {
            LeiterSerialisiert::Mittelleiter(mittelleiter_serialisiert) => {
                mittelleiter_serialisiert
                    .reserviere(lager, anschlüsse, move_arg, ref_arg, mut_ref_arg)
                    .konvertiere(Leiter::Mittelleiter)
            },
            LeiterSerialisiert::Zweileiter(zweileiter_serialisiert) => zweileiter_serialisiert
                .reserviere(lager, anschlüsse, move_arg, ref_arg, mut_ref_arg)
                .konvertiere(Leiter::Zweileiter),
        }
    }
}

/// Ein [`Leiter`] ermöglicht ein Einstellen der Geschwindigkeit und Umdrehen der Fahrtrichtung.
impl Leiter {
    /// Der Name des Leiters.
    #[must_use]
    pub fn name(&self) -> &'static str {
        match self {
            Leiter::Mittelleiter(_mittelleiter) => "Mittelleiter",
            Leiter::Zweileiter(_zweileiter) => "Zweileiter",
        }
    }

    /// Wie viele Anschlüsse zum einstellen der Geschwindigkeit wurden konfiguriert?
    #[must_use]
    pub fn ks_länge(&self) -> Option<usize> {
        match self {
            Leiter::Mittelleiter(mittelleiter) => mittelleiter.ks_länge(),
            Leiter::Zweileiter(zweileiter) => zweileiter.ks_länge(),
        }
    }

    /// Anpassen der Fahrgeschwindigkeit.
    ///
    /// 0 deaktiviert die Stromzufuhr.
    /// Werte über dem Maximalwert werden wie der Maximalwert behandelt.
    /// Pwm: 0-[`u8::MAX`]
    /// Konstante Spannung: 0-#Anschlüsse (geordnete Liste).
    ///
    /// ## Errors
    ///
    /// Einstellen der Geschwindigkeit ist fehlgeschlagen.
    fn geschwindigkeit(
        &mut self,
        wert: u8,
        pwm_frequenz: NichtNegativ,
        verhältnis_fahrspannung_überspannung: NullBisEins,
    ) -> Result<(), Fehler> {
        match self {
            Leiter::Mittelleiter(mittelleiter) => mittelleiter.geschwindigkeit(
                wert,
                pwm_frequenz,
                verhältnis_fahrspannung_überspannung,
            ),
            Leiter::Zweileiter(zweileiter) => {
                zweileiter.geschwindigkeit(wert, pwm_frequenz, PhantomData)
            },
        }
    }

    /// Die aktuell eingestellte Fahrgeschwindigkeit.
    fn aktuelle_geschwindigkeit(&self) -> u8 {
        match self {
            Leiter::Mittelleiter(mittelleiter) => mittelleiter.aktuelle_geschwindigkeit(),
            Leiter::Zweileiter(zweileiter) => zweileiter.aktuelle_geschwindigkeit(),
        }
    }

    /// Die aktuell eingestellte Fahrtrichtung, falls bekannt.
    fn aktuelle_fahrtrichtung(&self) -> Option<Fahrtrichtung> {
        match self {
            Leiter::Mittelleiter(_mittelleiter) => Mittelleiter::aktuelle_fahrtrichtung(),
            Leiter::Zweileiter(zweileiter) => Some(zweileiter.aktuelle_fahrtrichtung()),
        }
    }
}

/// Einstellen der Fahrgeschwindigkeit und Fahrtrichtung.
#[derive(Debug)]
pub struct Geschwindigkeit {
    /// Die Anschlüsse zur Steuerung abhängig von der Leiter-Art.
    pub leiter: Leiter,
}

impl Display for Geschwindigkeit {
    fn fmt(&self, formatter: &mut Formatter<'_>) -> fmt::Result {
        Display::fmt(&self.leiter, formatter)
    }
}

impl Geschwindigkeit {
    /// Erstelle eine neue [`Geschwindigkeit`].
    #[must_use]
    pub fn neu(leiter: Leiter) -> Self {
        Geschwindigkeit { leiter }
    }

    /// Die [`LeiterVariante`] der Geschwindigkeit.
    #[must_use]
    pub fn leiter_variante(&self) -> LeiterVariante {
        match &self.leiter {
            Leiter::Mittelleiter(_mittelleiter) => LeiterVariante::Mittelleiter,
            Leiter::Zweileiter(_zweileiter) => LeiterVariante::Zweileiter,
        }
    }

    /// Wie viele Anschlüsse zum einstellen der Geschwindigkeit wurden konfiguriert?
    #[must_use]
    pub fn ks_länge(&self) -> Option<usize> {
        self.leiter.ks_länge()
    }
}

impl Geschwindigkeit {
    /// Anpassen der Fahrgeschwindigkeit.
    ///
    /// 0 deaktiviert die Stromzufuhr.
    /// Werte über dem Maximalwert werden wie der Maximalwert behandelt.
    /// Pwm: 0-[`u8::MAX`]
    /// Konstante Spannung: 0-#Anschlüsse (geordnete Liste).
    ///
    /// ## Errors
    ///
    /// [`Leiter::geschwindigkeit`].
    pub fn geschwindigkeit(
        &mut self,
        wert: u8,
        pwm_frequenz: NichtNegativ,
        verhältnis_fahrspannung_überspannung: NullBisEins,
    ) -> Result<(), Fehler> {
        self.leiter.geschwindigkeit(wert, pwm_frequenz, verhältnis_fahrspannung_überspannung)
    }

    /// Die aktuell eingestellte Fahrgeschwindigkeit.
    #[must_use]
    pub fn aktuelle_geschwindigkeit(&self) -> u8 {
        self.leiter.aktuelle_geschwindigkeit()
    }

    /// Die aktuell eingestellte Fahrtrichtung, falls bekannt.
    #[must_use]
    pub fn aktuelle_fahrtrichtung(&self) -> Option<Fahrtrichtung> {
        self.leiter.aktuelle_fahrtrichtung()
    }
}

#[expect(
    clippy::module_name_repetitions,
    reason = "Folgt der allgemeinen Konvention TypName -> TypNameSerialisiert"
)]
/// Serialisierbare Repräsentation einer [`Geschwindigkeit`].
#[derive(Debug, Clone, PartialEq, Eq, Hash, Serialize, Deserialize)]
pub struct GeschwindigkeitSerialisiert {
    /// Der Leiter der Geschwindigkeit.
    pub leiter: LeiterSerialisiert,
}

impl Display for GeschwindigkeitSerialisiert {
    fn fmt(&self, formatter: &mut Formatter<'_>) -> fmt::Result {
        Display::fmt(&self.leiter, formatter)
    }
}

impl Serialisiere<GeschwindigkeitSerialisiert> for Geschwindigkeit {
    fn serialisiere(&self) -> GeschwindigkeitSerialisiert {
        GeschwindigkeitSerialisiert { leiter: self.leiter.serialisiere() }
    }

    fn anschlüsse(self) -> Anschlüsse {
        self.leiter.anschlüsse()
    }
}

impl Reserviere<Geschwindigkeit> for GeschwindigkeitSerialisiert {
    type MoveArg = <LeiterSerialisiert as Reserviere<Leiter>>::MoveArg;
    type MutRefArg = <LeiterSerialisiert as Reserviere<Leiter>>::MutRefArg;
    type RefArg = <LeiterSerialisiert as Reserviere<Leiter>>::RefArg;

    fn reserviere(
        self,
        lager: &mut Lager,
        anschlüsse: Anschlüsse,
        move_arg: Self::MoveArg,
        ref_arg: &Self::RefArg,
        mut_ref_arg: &mut Self::MutRefArg,
    ) -> Ergebnis<Geschwindigkeit> {
        self.leiter
            .reserviere(lager, anschlüsse, move_arg, ref_arg, mut_ref_arg)
            .konvertiere(Geschwindigkeit::neu)
    }
}

/// Stelle eine durch einen [`pwm::Pin`] gesteuerte [`Geschwindigkeit`] ein.
fn geschwindigkeit_pwm(
    pin: &mut pwm::Pin,
    letzter_wert: &mut u8,
    wert: u8,
    frequenz: NichtNegativ,
    faktor: NullBisEins,
    polarität: Polarität,
) -> Result<(), pwm::Fehler> {
    // 0 <= u8 / u8::MAX <= 1
    let verhältnis = NullBisEins::neu_unchecked(f64::from(wert) / f64::from(u8::MAX));
    #[expect(clippy::arithmetic_side_effects, reason = "saturating Mult-Implementierung.")]
    let betriebszyklus = faktor * verhältnis;
    pin.aktiviere_mit_konfiguration(pwm::Konfiguration {
        polarität,
        zeit: pwm::Zeit { frequenz, betriebszyklus },
    })?;
    *letzter_wert = wert;
    Ok(())
}

/// Stelle eine durch mehrere [Anschlüsse](crate::anschluss::Anschluss) gesteuerte
/// [`Geschwindigkeit`] ein.
fn geschwindigkeit_ks(
    geschwindigkeit: &mut NonEmpty<OutputAnschluss>,
    letzter_wert: &mut u8,
    wert: u8,
) -> Result<(), Fehler> {
    let wert_usize = usize::from(wert);
    let length = geschwindigkeit.len();
    if wert_usize > length {
        return Err(Fehler::ZuWenigAnschlüsse { geschwindigkeit: wert, vorhanden: length });
    }
    // aktuellen Anschluss ausstellen
    if *letzter_wert == 0 {
        // Geschwindigkeit war aus, es muss also kein Anschluss ausgeschaltet werden
    } else if let Some(anschluss) = geschwindigkeit.get_mut(usize::from(
        #[expect(clippy::arithmetic_side_effects, reason = "*letzter_wert > 0")]
        {
            *letzter_wert - 1
        },
    )) {
        anschluss.einstellen(Fließend::Gesperrt)?;
    } else {
        error!(
            "Letzter Wert ist {letzter_wert}, Geschwindigkeit hat aber nur {length} Anschlüsse!"
        );
    }
    // neuen anstellen
    if wert_usize > 0 {
        #[expect(clippy::arithmetic_side_effects, reason = "*wert_usize > 0")]
        let anschluss_index = wert_usize - 1;
        if let Some(anschluss) = geschwindigkeit.get_mut(anschluss_index) {
            anschluss.einstellen(Fließend::Fließend)?;
        } else {
            error!(
                "{wert_usize} <= {length}, aber geschwindigkeit.get_mut({anschluss_index}) == None"
            );
            return Err(Fehler::ZuWenigAnschlüsse { geschwindigkeit: wert, vorhanden: length });
        }
    }
    *letzter_wert = wert;
    Ok(())
}

/// Antrieb über einen Mittelleiter.
#[derive(Debug)]
pub enum Mittelleiter {
    /// Steuerung über ein Pwm-Signal.
    Pwm {
        /// Der [`Pwm-Pin`](pwm::Pin).
        pin: pwm::Pin,
        /// Der letzte eingestellte Wert.
        letzter_wert: u8,
        /// Die Polarität des Pwm-Signals.
        polarität: Polarität,
    },
    /// Steuerung über mehrere Anschlüsse mit konstanter Spannung.
    KonstanteSpannung {
        /// Die Anschlüsse.
        geschwindigkeit: NonEmpty<OutputAnschluss>,
        /// Der letzte eingestellte Wert.
        letzter_wert: u8,
        /// Der Anschluss mit Überspannung zum Umdrehen der Fahrtrichtung.
        umdrehen: OutputAnschluss,
    },
}

impl Display for Mittelleiter {
    fn fmt(&self, formatter: &mut Formatter<'_>) -> fmt::Result {
        match self {
            Mittelleiter::Pwm { pin, letzter_wert: _, polarität } => {
                write!(formatter, "Pwm({}, {polarität})", pin.pin())
            },
            Mittelleiter::KonstanteSpannung { geschwindigkeit, letzter_wert: _, umdrehen } => {
                formatter.write_str("KonstanteSpannung(")?;
                let mut first = true;
                for anschluss in geschwindigkeit.iter() {
                    if first {
                        first = false;
                    } else {
                        formatter.write_str(", ")?;
                    }
                    write!(formatter, "{anschluss}")?;
                }
                write!(formatter, "-{umdrehen})")
            },
        }
    }
}

/// Serialisierbare Repräsentation eines [`Mittelleiters`](Mittelleiter).
#[derive(Debug, Clone, PartialEq, Eq, Hash, Serialize, Deserialize)]
pub enum MittelleiterSerialisiert {
    /// Steuerung über ein Pwm-Signal.
    Pwm {
        /// Der [`Pwm-Pin`](pwm::Pin).
        pin: pwm::Serialisiert,
        /// Die Polarität des Pwm-Signals.
        polarität: Polarität,
    },
    /// Steuerung über mehrere Anschlüsse mit konstanter Spannung.
    KonstanteSpannung {
        /// Die Anschlüsse.
        geschwindigkeit: NonEmpty<OutputSerialisiert>,
        /// Der Anschluss mit Überspannung zum Umdrehen der Fahrtrichtung.
        umdrehen: OutputSerialisiert,
    },
}

impl Default for MittelleiterSerialisiert {
    fn default() -> Self {
        MittelleiterSerialisiert::Pwm {
            pin: pwm::Serialisiert::default(),
            polarität: Polarität::default(),
        }
    }
}

impl Display for MittelleiterSerialisiert {
    fn fmt(&self, formatter: &mut Formatter<'_>) -> fmt::Result {
        match self {
            MittelleiterSerialisiert::Pwm { pin, polarität } => {
                write!(formatter, "Pwm({}, {polarität})", pin.0)
            },
            MittelleiterSerialisiert::KonstanteSpannung { geschwindigkeit, umdrehen } => {
                formatter.write_str("KonstanteSpannung(")?;
                let mut first = true;
                for anschluss in geschwindigkeit.iter() {
                    if first {
                        first = false;
                    } else {
                        formatter.write_str(", ")?;
                    }
                    write!(formatter, "{anschluss}")?;
                }
                write!(formatter, "-{umdrehen})")
            },
        }
    }
}

impl Serialisiere<MittelleiterSerialisiert> for Mittelleiter {
    fn serialisiere(&self) -> MittelleiterSerialisiert {
        match self {
            Mittelleiter::Pwm { pin, letzter_wert: _, polarität } => {
                MittelleiterSerialisiert::Pwm { pin: pin.serialisiere(), polarität: *polarität }
            },
            Mittelleiter::KonstanteSpannung { geschwindigkeit, letzter_wert: _, umdrehen } => {
                MittelleiterSerialisiert::KonstanteSpannung {
                    geschwindigkeit: geschwindigkeit.serialisiere(),
                    umdrehen: umdrehen.serialisiere(),
                }
            },
        }
    }

    fn anschlüsse(self) -> Anschlüsse {
        match self {
            Mittelleiter::Pwm { pin, letzter_wert: _, polarität: _ } => pin.anschlüsse(),
            Mittelleiter::KonstanteSpannung { geschwindigkeit, letzter_wert: _, umdrehen } => {
                let mut anschlüsse = geschwindigkeit.anschlüsse();
                anschlüsse.anhängen(umdrehen.anschlüsse());
                anschlüsse
            },
        }
    }
}

impl Reserviere<Mittelleiter> for MittelleiterSerialisiert {
    type MoveArg = ();
    type MutRefArg = ();
    type RefArg = ();

    fn reserviere(
        self,
        lager: &mut Lager,
        anschlüsse: Anschlüsse,
        move_arg: Self::MoveArg,
        ref_arg: &Self::RefArg,
        mut_ref_arg: &mut Self::MutRefArg,
    ) -> Ergebnis<Mittelleiter> {
        match self {
            MittelleiterSerialisiert::Pwm { pin: serialisiert, polarität } => serialisiert
                .reserviere(lager, anschlüsse, move_arg, ref_arg, mut_ref_arg)
                .konvertiere(|pin| Mittelleiter::Pwm { pin, letzter_wert: 0, polarität }),
            MittelleiterSerialisiert::KonstanteSpannung { geschwindigkeit, umdrehen } => {
                let geschwindigkeit =
                    geschwindigkeit.reserviere(lager, anschlüsse, move_arg, ref_arg, mut_ref_arg);
                geschwindigkeit.reserviere_ebenfalls_mit(
                    lager,
                    umdrehen,
                    move_arg,
                    ref_arg,
                    mut_ref_arg,
                    |geschwindigkeit, umdrehen| Mittelleiter::KonstanteSpannung {
                        geschwindigkeit,
                        letzter_wert: 0,
                        umdrehen,
                    },
                    |_| None,
                )
            },
        }
    }
}

impl Mittelleiter {
    /// Einstellen der Geschwindigkeit.
    fn geschwindigkeit(
        &mut self,
        wert: u8,
        pwm_frequenz: NichtNegativ,
        verhältnis_fahrspannung_überspannung: NullBisEins,
    ) -> Result<(), Fehler> {
        match self {
            Mittelleiter::Pwm { pin, letzter_wert, polarität } => geschwindigkeit_pwm(
                pin,
                letzter_wert,
                wert,
                pwm_frequenz,
                verhältnis_fahrspannung_überspannung,
                *polarität,
            )
            .map_err(Fehler::from),
            Mittelleiter::KonstanteSpannung { geschwindigkeit, letzter_wert, umdrehen: _ } => {
                geschwindigkeit_ks(geschwindigkeit, letzter_wert, wert)
            },
        }
    }

    /// Die aktuell eingestellte Geschwindigkeit.
    fn aktuelle_geschwindigkeit(&self) -> u8 {
        match self {
            Mittelleiter::Pwm { letzter_wert, pin: _, polarität: _ }
            | Mittelleiter::KonstanteSpannung { letzter_wert, geschwindigkeit: _, umdrehen: _ } => {
                *letzter_wert
            },
        }
    }

    /// Lege die Umdreh-Spannung an. Die Wartezeit übernimmt der Geräte-Task.
    ///
    /// # Errors
    /// Gibt einen Fehler zurück, wenn der Ausgang nicht aktiviert werden kann.
    pub fn umdrehen_aktivieren(
        &mut self,
        pwm_frequenz: NichtNegativ,
        verhältnis_fahrspannung_überspannung: NullBisEins,
    ) -> Result<(), Fehler> {
        match self {
            Mittelleiter::Pwm { pin, letzter_wert: _, polarität } => pin
                .aktiviere_mit_konfiguration(pwm::Konfiguration {
                    polarität: *polarität,
                    zeit: pwm::Zeit { frequenz: pwm_frequenz, betriebszyklus: NullBisEins::MAX },
                })
                .map_err(Fehler::from),
            Mittelleiter::KonstanteSpannung { umdrehen, geschwindigkeit: _, letzter_wert: _ } => {
                let _ = verhältnis_fahrspannung_überspannung;
                umdrehen.einstellen(Fließend::Fließend).map_err(Fehler::from)
            },
        }
    }

    /// Schalte die Umdreh-Spannung ab.
    ///
    /// # Errors
    /// Gibt einen Fehler zurück, wenn der Ausgang nicht deaktiviert werden kann.
    pub fn umdrehen_deaktivieren(&mut self) -> Result<(), Fehler> {
        match self {
            Mittelleiter::Pwm { pin, letzter_wert: _, polarität: _ } => {
                pin.deaktiviere().map_err(Fehler::from)
            },
            Mittelleiter::KonstanteSpannung { umdrehen, geschwindigkeit: _, letzter_wert: _ } => {
                umdrehen.einstellen(Fließend::Gesperrt).map_err(Fehler::from)
            },
        }
    }

    /// Die aktuell eingestellte Fahrtrichtung, falls bekannt.
    const fn aktuelle_fahrtrichtung() -> Option<Fahrtrichtung> {
        None
    }

    /// Wie viele Anschlüsse zum einstellen der Geschwindigkeit wurden konfiguriert?
    #[must_use]
    pub fn ks_länge(&self) -> Option<usize> {
        match self {
            Mittelleiter::Pwm { pin: _, letzter_wert: _, polarität: _ } => None,
            Mittelleiter::KonstanteSpannung { geschwindigkeit, letzter_wert: _, umdrehen: _ } => {
                Some(geschwindigkeit.len())
            },
        }
    }
}

/// Antrieb über Spannungsunterschied zwischen linker und rechter Schiene.
#[derive(Debug)]
pub enum Zweileiter {
    /// Steuerung über ein Pwm-Signal.
    Pwm {
        /// Der [`Pwm-Pin`](pwm::Pin).
        geschwindigkeit: pwm::Pin,
        /// Der letzte eingestellte Wert.
        letzter_wert: u8,
        /// Die Polarität des Pwm-Signals.
        polarität: Polarität,
        /// Anschluss zur Steuerung der Fahrtrichtung.
        fahrtrichtung: OutputAnschluss,
    },
    /// Steuerung über mehrere Anschlüsse mit konstanter Spannung.
    KonstanteSpannung {
        /// Die Anschlüsse.
        geschwindigkeit: NonEmpty<OutputAnschluss>,
        /// Der letzte eingestellte Wert.
        letzter_wert: u8,
        /// Anschluss zur Steuerung der Fahrtrichtung.
        fahrtrichtung: OutputAnschluss,
    },
}

impl Display for Zweileiter {
    fn fmt(&self, formatter: &mut Formatter<'_>) -> fmt::Result {
        match self {
            Zweileiter::Pwm { geschwindigkeit, letzter_wert: _, polarität, fahrtrichtung } => {
                write!(formatter, "Pwm({}, {polarität}-{fahrtrichtung})", geschwindigkeit.pin())
            },
            Zweileiter::KonstanteSpannung { geschwindigkeit, letzter_wert: _, fahrtrichtung } => {
                formatter.write_str("KonstanteSpannung(")?;
                let mut first = true;
                for anschluss in geschwindigkeit.iter() {
                    if first {
                        first = false;
                    } else {
                        formatter.write_str(", ")?;
                    }
                    write!(formatter, "{anschluss}")?;
                }
                write!(formatter, "-{fahrtrichtung})")
            },
        }
    }
}

impl Zweileiter {
    /// Einstellen der Geschwindigkeit.
    fn geschwindigkeit(
        &mut self,
        wert: u8,
        pwm_frequenz: NichtNegativ,
        PhantomData: PhantomData<NullBisEins>,
    ) -> Result<(), Fehler> {
        match self {
            Zweileiter::Pwm { geschwindigkeit, letzter_wert, polarität, fahrtrichtung: _ } => {
                geschwindigkeit_pwm(
                    geschwindigkeit,
                    letzter_wert,
                    wert,
                    pwm_frequenz,
                    NullBisEins::MAX,
                    *polarität,
                )
                .map_err(Fehler::from)
            },
            Zweileiter::KonstanteSpannung { geschwindigkeit, letzter_wert, fahrtrichtung: _ } => {
                geschwindigkeit_ks(geschwindigkeit, letzter_wert, wert)
            },
        }
    }

    /// Die aktuell eingestellte Geschwindigkeit.
    fn aktuelle_geschwindigkeit(&self) -> u8 {
        match self {
            Zweileiter::Pwm {
                letzter_wert,
                geschwindigkeit: _,
                polarität: _,
                fahrtrichtung: _,
            }
            | Zweileiter::KonstanteSpannung {
                letzter_wert,
                geschwindigkeit: _,
                fahrtrichtung: _,
            } => *letzter_wert,
        }
    }

    /// Schalte die Fahrtrichtung um. Die Anhaltezeit übernimmt der Geräte-Task.
    ///
    /// # Errors
    /// Gibt einen Fehler zurück, wenn der Richtungsanschluss nicht geschaltet werden kann.
    pub fn fahrtrichtung_umschalten(&mut self) -> Result<(), Fehler> {
        self.fahrtrichtung_anschluss_mut().umschalten().map_err(Fehler::from)
    }

    /// Stelle die angegebene Fahrtrichtung ein.
    ///
    /// # Errors
    /// Gibt einen Fehler zurück, wenn der Richtungsanschluss nicht geschaltet werden kann.
    pub fn fahrtrichtung_einstellen(
        &mut self,
        neue_fahrtrichtung: Fahrtrichtung,
    ) -> Result<(), Fehler> {
        self.fahrtrichtung_anschluss_mut()
            .einstellen(neue_fahrtrichtung.into())
            .map_err(Fehler::from)
    }

    /// Gib den Anschluss zur Steuerung der Fahrtrichtung zurück.
    fn fahrtrichtung_anschluss_mut(&mut self) -> &mut OutputAnschluss {
        match self {
            Zweileiter::Pwm {
                fahrtrichtung,
                geschwindigkeit: _,
                letzter_wert: _,
                polarität: _,
            }
            | Zweileiter::KonstanteSpannung {
                fahrtrichtung,
                geschwindigkeit: _,
                letzter_wert: _,
            } => fahrtrichtung,
        }
    }

    /// Die aktuell eingestellte Fahrtrichtung, falls bekannt.
    fn aktuelle_fahrtrichtung(&self) -> Fahrtrichtung {
        let anschluss = match self {
            Zweileiter::Pwm {
                fahrtrichtung,
                geschwindigkeit: _,
                letzter_wert: _,
                polarität: _,
            }
            | Zweileiter::KonstanteSpannung {
                fahrtrichtung,
                geschwindigkeit: _,
                letzter_wert: _,
            } => fahrtrichtung,
        };
        anschluss.fließend().into()
    }
}

impl Zweileiter {
    /// Wie viele Anschlüsse zum einstellen der Geschwindigkeit wurden konfiguriert?
    #[must_use]
    pub fn ks_länge(&self) -> Option<usize> {
        match self {
            Zweileiter::Pwm {
                geschwindigkeit: _,
                letzter_wert: _,
                polarität: _,
                fahrtrichtung: _,
            } => None,
            Zweileiter::KonstanteSpannung {
                geschwindigkeit,
                letzter_wert: _,
                fahrtrichtung: _,
            } => Some(geschwindigkeit.len()),
        }
    }
}

/// Serialisierbare Repräsentation eines [`Zweileiters`](Zweileiter).
#[derive(Debug, Clone, PartialEq, Eq, Hash, Serialize, Deserialize)]
pub enum ZweileiterSerialisiert {
    /// Steuerung über ein Pwm-Signal.
    Pwm {
        /// Der [`Pwm-Pin`](pwm::Pin).
        geschwindigkeit: pwm::Serialisiert,
        /// Die Polarität des Pwm-Signals.
        polarität: Polarität,
        /// Anschluss zur Steuerung der Fahrtrichtung.
        fahrtrichtung: OutputSerialisiert,
    },
    /// Steuerung über mehrere Anschlüsse mit konstanter Spannung.
    KonstanteSpannung {
        /// Die Anschlüsse.
        geschwindigkeit: NonEmpty<OutputSerialisiert>,
        /// Anschluss zur Steuerung der Fahrtrichtung.
        fahrtrichtung: OutputSerialisiert,
    },
}

impl Default for ZweileiterSerialisiert {
    fn default() -> Self {
        ZweileiterSerialisiert::Pwm {
            geschwindigkeit: pwm::Serialisiert::default(),
            polarität: Polarität::default(),
            fahrtrichtung: OutputSerialisiert::default(),
        }
    }
}

impl Display for ZweileiterSerialisiert {
    fn fmt(&self, formatter: &mut Formatter<'_>) -> fmt::Result {
        match self {
            ZweileiterSerialisiert::Pwm { geschwindigkeit, polarität, fahrtrichtung } => {
                write!(formatter, "Pwm({}, {polarität}-{fahrtrichtung})", geschwindigkeit.0)
            },
            ZweileiterSerialisiert::KonstanteSpannung { geschwindigkeit, fahrtrichtung } => {
                formatter.write_str("KonstanteSpannung(")?;
                let mut first = true;
                for anschluss in geschwindigkeit.iter() {
                    if first {
                        first = false;
                    } else {
                        formatter.write_str(", ")?;
                    }
                    write!(formatter, "{anschluss}")?;
                }
                write!(formatter, "-{fahrtrichtung})")
            },
        }
    }
}

impl Serialisiere<ZweileiterSerialisiert> for Zweileiter {
    fn serialisiere(&self) -> ZweileiterSerialisiert {
        match self {
            Zweileiter::Pwm { geschwindigkeit, letzter_wert: _, polarität, fahrtrichtung } => {
                ZweileiterSerialisiert::Pwm {
                    geschwindigkeit: geschwindigkeit.serialisiere(),
                    polarität: *polarität,
                    fahrtrichtung: fahrtrichtung.serialisiere(),
                }
            },
            Zweileiter::KonstanteSpannung { geschwindigkeit, letzter_wert: _, fahrtrichtung } => {
                ZweileiterSerialisiert::KonstanteSpannung {
                    geschwindigkeit: geschwindigkeit.serialisiere(),
                    fahrtrichtung: fahrtrichtung.serialisiere(),
                }
            },
        }
    }

    fn anschlüsse(self) -> Anschlüsse {
        match self {
            Zweileiter::Pwm { geschwindigkeit, letzter_wert: _, polarität: _, fahrtrichtung } => {
                let mut anschlüsse = geschwindigkeit.anschlüsse();
                anschlüsse.anhängen(fahrtrichtung.anschlüsse());
                anschlüsse
            },
            Zweileiter::KonstanteSpannung { geschwindigkeit, letzter_wert: _, fahrtrichtung } => {
                let mut anschlüsse = geschwindigkeit.anschlüsse();
                anschlüsse.anhängen(fahrtrichtung.anschlüsse());
                anschlüsse
            },
        }
    }
}

impl Reserviere<Zweileiter> for ZweileiterSerialisiert {
    type MoveArg = ();
    type MutRefArg = ();
    type RefArg = ();

    fn reserviere(
        self,
        lager: &mut Lager,
        anschlüsse: Anschlüsse,
        move_arg: Self::MoveArg,
        ref_arg: &Self::RefArg,
        mut_ref_arg: &mut Self::MutRefArg,
    ) -> Ergebnis<Zweileiter> {
        match self {
            ZweileiterSerialisiert::Pwm { geschwindigkeit, polarität, fahrtrichtung } => {
                let geschwindigkeit =
                    geschwindigkeit.reserviere(lager, anschlüsse, move_arg, ref_arg, mut_ref_arg);
                geschwindigkeit.reserviere_ebenfalls_mit(
                    lager,
                    fahrtrichtung,
                    move_arg,
                    ref_arg,
                    mut_ref_arg,
                    |geschwindigkeit, fahrtrichtung| Zweileiter::Pwm {
                        geschwindigkeit,
                        letzter_wert: 0,
                        polarität,
                        fahrtrichtung,
                    },
                    |_| None,
                )
            },
            ZweileiterSerialisiert::KonstanteSpannung { geschwindigkeit, fahrtrichtung } => {
                let geschwindigkeit =
                    geschwindigkeit.reserviere(lager, anschlüsse, move_arg, ref_arg, mut_ref_arg);
                geschwindigkeit.reserviere_ebenfalls_mit(
                    lager,
                    fahrtrichtung,
                    move_arg,
                    ref_arg,
                    mut_ref_arg,
                    |geschwindigkeit, fahrtrichtung| Zweileiter::KonstanteSpannung {
                        geschwindigkeit,
                        letzter_wert: 0,
                        fahrtrichtung,
                    },
                    |_| None,
                )
            },
        }
    }
}

/// Die Fahrtrichtung für Züge auf den zugehörigen Gleisen.
#[derive(Debug, PartialEq, Eq, Clone, Copy, Serialize, Deserialize)]
pub enum Fahrtrichtung {
    /// Fahren mit Triebwagen vorne.
    Vorwärts,
    /// Fahren mit Triebwagen hinten.
    Rückwärts,
}

impl From<Fahrtrichtung> for Fließend {
    fn from(fahrtrichtung: Fahrtrichtung) -> Self {
        match fahrtrichtung {
            Fahrtrichtung::Vorwärts => Fließend::Fließend,
            Fahrtrichtung::Rückwärts => Fließend::Gesperrt,
        }
    }
}

impl From<Fließend> for Fahrtrichtung {
    fn from(fließend: Fließend) -> Self {
        match fließend {
            Fließend::Fließend => Fahrtrichtung::Vorwärts,
            Fließend::Gesperrt => Fahrtrichtung::Rückwärts,
        }
    }
}

impl Display for Fahrtrichtung {
    fn fmt(&self, formatter: &mut Formatter<'_>) -> fmt::Result {
        write!(
            formatter,
            "{}",
            match self {
                Fahrtrichtung::Vorwärts => "Vorwärts",
                Fahrtrichtung::Rückwärts => "Rückwärts",
            }
        )
    }
}

/// Mögliche Fehler beim einstellen der Geschwindigkeit oder Fahrtrichtung.
#[derive(Debug, zugkontrolle_macros::From)]
pub enum Fehler {
    /// Fehler bei Interaktion mit einem [`Anschluss`](OutputAnschluss).
    Anschluss(zugkontrolle_anschluss::Fehler),
    /// Fehler bei Interaktion mit einem [`Pwm-Pin`](pwm::Pin).
    Pwm(pwm::Fehler),
    /// Zu wenige Anschlüsse für die gewünschte Geschwindigkeit.
    ZuWenigAnschlüsse {
        /// Die gewünschte Geschwindigkeit.
        geschwindigkeit: u8,
        /// Die Anzahl konfigurierter Anschlüsse.
        vorhanden: usize,
    },
}
