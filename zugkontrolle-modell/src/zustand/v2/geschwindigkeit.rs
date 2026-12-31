//! Serialisierbare Darstellung einer [`Geschwindigkeit`] in Version 2.

use std::collections::HashMap;

use serde::Deserialize;
use zugkontrolle_anschluss::{pin::pwm, polarität::Polarität};
use zugkontrolle_gleis::steuerung::geschwindigkeit::{
    Mittelleiter, MittelleiterSerialisiert as AktuellMittelleiter, Name as AktuellName, Zweileiter,
    ZweileiterSerialisiert as AktuellZweileiter,
};

use zugkontrolle_gleis::zugtyp::Zugtyp;

use crate::zustand::{
    v2::anschluss::OutputSerialisiert,
    v3,
    v4::geschwindigkeit::{self as v4, BekannterLeiter},
    v6::ZugtypSerialisiert,
};

/// Ein unterstützter Leiter mit über Namen identifizierten Zugtypen.
pub(crate) trait BekannterZugtyp: BekannterLeiter {
    /// Serialisierbare Repräsentation in Version 2.
    type V2;

    /// Erzeuge einen Zugtyp mit der entsprechenden Leiter-Art anhand seines Namens.
    fn bekannter_zugtyp(name: &str) -> Option<v3::zugtyp::ZugtypSerialisiert<Self>>;
}

impl BekannterZugtyp for Mittelleiter {
    type V2 = MittelleiterSerialisiert;

    fn bekannter_zugtyp(name: &str) -> Option<v3::zugtyp::ZugtypSerialisiert<Self>> {
        (name == "Märklin")
            .then(|| ZugtypSerialisiert::from(Zugtyp::märklin()).v4_mittelleiter().v3())
    }
}

impl BekannterZugtyp for Zweileiter {
    type V2 = ZweileiterSerialisiert;

    fn bekannter_zugtyp(name: &str) -> Option<v3::zugtyp::ZugtypSerialisiert<Self>> {
        (name == "Lego").then(|| ZugtypSerialisiert::from(Zugtyp::lego()).v4_zweileiter().v3())
    }
}

/// Nicht-leerer Vektor.
///
/// Explizit definiert, anstelle [`nonempty::NonEmpty`],
/// damit die [`Deserialize`]-Implementierung übereinstimmt.
#[derive(Debug, Deserialize)]
pub(in crate::zustand::v2) struct NonEmpty<T> {
    /// Das erste Element.
    head: T,
    /// Alle folgenden Elemente.
    tail: Vec<T>,
}

/// Serialisierbare Repräsentation eines [`Mittelleiters`](AktuellMittelleiter).
#[derive(Debug, Deserialize)]
pub struct MittelleiterSerialisiert(MittelleiterSerialisiertEnum);

/// Serialisierbare Repräsentation eines [`Mittelleiters`](AktuellMittelleiter).
#[derive(Debug, Deserialize)]
pub(in crate::zustand::v2) enum MittelleiterSerialisiertEnum {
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
        /// Der letzte eingestellte Wert.
        #[expect(dead_code, reason = "Nicht relevant für neu geladene Geschwindigkeit.")]
        letzter_wert: usize,
        /// Der Anschluss mit Überspannung zum Umdrehen der Fahrtrichtung.
        umdrehen: OutputSerialisiert,
    },
}

impl From<MittelleiterSerialisiert> for AktuellMittelleiter {
    fn from(input: MittelleiterSerialisiert) -> Self {
        match input.0 {
            MittelleiterSerialisiertEnum::Pwm { pin, polarität } => {
                AktuellMittelleiter::Pwm { pin, polarität }
            },
            MittelleiterSerialisiertEnum::KonstanteSpannung {
                geschwindigkeit: NonEmpty { head, tail },
                letzter_wert: _,
                umdrehen,
            } => AktuellMittelleiter::KonstanteSpannung {
                geschwindigkeit: nonempty::NonEmpty {
                    head: head.into(),
                    tail: tail.into_iter().map(Into::into).collect(),
                },
                umdrehen: umdrehen.into(),
            },
        }
    }
}

/// Serialisierbare Repräsentation eines [`Zweileiters`](AktuellZweileiter).
#[derive(Debug, Deserialize)]
pub struct ZweileiterSerialisiert(ZweileiterSerialisiertEnum);

/// Serialisierbare Repräsentation eines [`Zweileiters`](AktuellZweileiter).
#[derive(Debug, Deserialize)]
pub(in crate::zustand::v2) enum ZweileiterSerialisiertEnum {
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
        /// Der letzte eingestellte Wert.
        #[expect(dead_code, reason = "Nicht relevant für geladene Geschwindigkeit.")]
        letzter_wert: usize,
        /// Anschluss zur Steuerung der Fahrtrichtung.
        fahrtrichtung: OutputSerialisiert,
    },
}

impl From<ZweileiterSerialisiert> for AktuellZweileiter {
    fn from(input: ZweileiterSerialisiert) -> Self {
        match input.0 {
            ZweileiterSerialisiertEnum::Pwm { geschwindigkeit, polarität, fahrtrichtung } => {
                AktuellZweileiter::Pwm {
                    geschwindigkeit,
                    polarität,
                    fahrtrichtung: fahrtrichtung.into(),
                }
            },
            ZweileiterSerialisiertEnum::KonstanteSpannung {
                geschwindigkeit: NonEmpty { head, tail },
                letzter_wert: _,
                fahrtrichtung,
            } => AktuellZweileiter::KonstanteSpannung {
                geschwindigkeit: nonempty::NonEmpty {
                    head: head.into(),
                    tail: tail.into_iter().map(Into::into).collect(),
                },
                fahrtrichtung: fahrtrichtung.into(),
            },
        }
    }
}

/// Serialisierbare Repräsentation einer Geschwindigkeit.
#[derive(Debug, Deserialize)]
pub struct GeschwindigkeitSerialisiert<LeiterV2> {
    /// Der Leiter der Geschwindigkeit.
    leiter: LeiterV2,
}

impl<LeiterV2, LeiterSerialisiert> From<GeschwindigkeitSerialisiert<LeiterV2>>
    for v4::GeschwindigkeitSerialisiert<LeiterSerialisiert>
where
    LeiterV2: Into<LeiterSerialisiert>,
{
    fn from(input: GeschwindigkeitSerialisiert<LeiterV2>) -> Self {
        v4::GeschwindigkeitSerialisiert { leiter: input.leiter.into() }
    }
}

/// Geschwindigkeiten mit ihrem Namen.
pub type GeschwindigkeitMapSerialisiert<LeiterV2> =
    HashMap<Name, GeschwindigkeitSerialisiert<LeiterV2>>;

/// Name einer [`Geschwindigkeit`](GeschwindigkeitSerialisiert).
#[derive(Debug, Clone, PartialEq, Eq, PartialOrd, Ord, Hash, Deserialize)]
pub struct Name(pub String);

impl From<Name> for AktuellName {
    fn from(wert: Name) -> Self {
        AktuellName(wert.0)
    }
}

#[cfg(test)]
mod test {
    use bincode_next::{
        config::legacy,
        serde::{decode_from_slice, encode_to_vec},
    };
    use nonempty::NonEmpty;
    use serde::Serialize;
    use zugkontrolle_anschluss::{OutputSerialisiert, pin::pwm, polarität::Polarität};
    use zugkontrolle_gleis::steuerung::geschwindigkeit::{
        MittelleiterSerialisiert as AktuellMittelleiter,
        ZweileiterSerialisiert as AktuellZweileiter,
    };

    use crate::zustand::v2::geschwindigkeit::{
        GeschwindigkeitSerialisiert, MittelleiterSerialisiert, ZweileiterSerialisiert,
    };
    use crate::zustand::v4::geschwindigkeit as v4;

    /// V2-Darstellung eines nicht-leeren Vektors.
    #[derive(Serialize)]
    struct BisherigeAnschlüsse {
        /// Erster Anschluss.
        head: OutputSerialisiert,
        /// Weitere Anschlüsse.
        tail: Vec<OutputSerialisiert>,
    }

    /// Die V2-Varianten einer Mittelleitersteuerung.
    #[derive(Serialize)]
    enum BisherigerMittelleiter {
        /// Pwm-Steuerung.
        Pwm {
            /// Pwm-Pin.
            pin: pwm::Serialisiert,
            /// Polarität des Pwm-Signals.
            polarität: Polarität,
        },
        /// Steuerung mit konstanter Spannung.
        KonstanteSpannung {
            /// Anschlüsse der Geschwindigkeit.
            geschwindigkeit: BisherigeAnschlüsse,
            /// Historischer Geschwindigkeitswert.
            letzter_wert: usize,
            /// Anschluss der Überspannung.
            umdrehen: OutputSerialisiert,
        },
    }

    /// Die V2-Varianten einer Zweileitersteuerung.
    #[derive(Serialize)]
    enum BisherigerZweileiter {
        /// Pwm-Steuerung.
        Pwm {
            /// Pwm-Pin.
            geschwindigkeit: pwm::Serialisiert,
            /// Polarität des Pwm-Signals.
            polarität: Polarität,
            /// Anschluss für die Fahrtrichtung.
            fahrtrichtung: OutputSerialisiert,
        },
        /// Steuerung mit konstanter Spannung.
        KonstanteSpannung {
            /// Anschlüsse der Geschwindigkeit.
            geschwindigkeit: BisherigeAnschlüsse,
            /// Historischer Geschwindigkeitswert.
            letzter_wert: usize,
            /// Anschluss für die Fahrtrichtung.
            fahrtrichtung: OutputSerialisiert,
        },
    }

    /// Bisherige gespeicherte Geschwindigkeit.
    #[derive(Serialize)]
    struct BisherigeGeschwindigkeit<T> {
        /// Die Leitersteuerung.
        leiter: T,
    }

    /// Ein gespeicherter GPIO-Ausgang.
    fn pin(pin: u8) -> OutputSerialisiert {
        OutputSerialisiert::Pin { pin, polarität: Polarität::default() }
    }

    /// Erzeuge zwei historische Geschwindigkeitsanschlüsse.
    fn anschlüsse() -> BisherigeAnschlüsse {
        BisherigeAnschlüsse { head: pin(5), tail: vec![pin(6)] }
    }

    #[test]
    fn v2_mittelleiter_lädt_beide_steuerungsarten() {
        let optionen = legacy().with_fixed_int_encoding();
        let fälle = [
            (
                BisherigerMittelleiter::Pwm {
                    pin: pwm::Serialisiert(12),
                    polarität: Polarität::default(),
                },
                AktuellMittelleiter::Pwm {
                    pin: pwm::Serialisiert(12),
                    polarität: Polarität::default(),
                },
            ),
            (
                BisherigerMittelleiter::KonstanteSpannung {
                    geschwindigkeit: anschlüsse(),
                    letzter_wert: 42,
                    umdrehen: pin(7),
                },
                AktuellMittelleiter::KonstanteSpannung {
                    geschwindigkeit: NonEmpty { head: pin(5), tail: vec![pin(6)] },
                    umdrehen: pin(7),
                },
            ),
        ];
        for (alt, erwartet) in fälle {
            let bytes = encode_to_vec(BisherigeGeschwindigkeit { leiter: alt }, optionen)
                .expect("V2-Mittelleiter speichern");
            let (gelesen, länge): (GeschwindigkeitSerialisiert<MittelleiterSerialisiert>, usize) =
                decode_from_slice(&bytes, optionen).expect("V2-Mittelleiter laden");
            assert_eq!(länge, bytes.len());
            let aktuell = v4::GeschwindigkeitSerialisiert::<AktuellMittelleiter>::from(gelesen);
            assert_eq!(aktuell.leiter, erwartet);
        }
    }

    #[test]
    fn v2_zweileiter_lädt_beide_steuerungsarten() {
        let optionen = legacy().with_fixed_int_encoding();
        let fälle = [
            (
                BisherigerZweileiter::Pwm {
                    geschwindigkeit: pwm::Serialisiert(12),
                    polarität: Polarität::default(),
                    fahrtrichtung: pin(7),
                },
                AktuellZweileiter::Pwm {
                    geschwindigkeit: pwm::Serialisiert(12),
                    polarität: Polarität::default(),
                    fahrtrichtung: pin(7),
                },
            ),
            (
                BisherigerZweileiter::KonstanteSpannung {
                    geschwindigkeit: anschlüsse(),
                    letzter_wert: 42,
                    fahrtrichtung: pin(7),
                },
                AktuellZweileiter::KonstanteSpannung {
                    geschwindigkeit: NonEmpty { head: pin(5), tail: vec![pin(6)] },
                    fahrtrichtung: pin(7),
                },
            ),
        ];
        for (alt, erwartet) in fälle {
            let bytes = encode_to_vec(BisherigeGeschwindigkeit { leiter: alt }, optionen)
                .expect("V2-Zweileiter speichern");
            let (gelesen, länge): (GeschwindigkeitSerialisiert<ZweileiterSerialisiert>, usize) =
                decode_from_slice(&bytes, optionen).expect("V2-Zweileiter laden");
            assert_eq!(länge, bytes.len());
            let aktuell = v4::GeschwindigkeitSerialisiert::<AktuellZweileiter>::from(gelesen);
            assert_eq!(aktuell.leiter, erwartet);
        }
    }
}
