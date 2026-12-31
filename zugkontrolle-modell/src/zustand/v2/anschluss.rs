//! Serialisierbare Darstellung von Anschlüssen in Version 2.

use serde::Deserialize;
use zugkontrolle_anschluss::{
    InputSerialisiert as V4_InputSerialisiert, OutputSerialisiert as V4_OutputSerialisiert,
    level::Level,
    pcf8574::{self, I2cBus},
    polarität::Polarität,
    trigger::Trigger,
};
use zugkontrolle_gleis::steuerung::kontakt;
use zugkontrolle_util::eingeschränkt::kleiner_8;

/// Beschreibung eines [`anschluss::pcf85747::Pcf8574`].
#[derive(Debug, Clone, Copy, Deserialize)]
pub struct Pcf8574Beschreibung {
    /// Anliegendes [`Level`] an das `A0` Adress-Bit.
    a0: Level,
    /// Anliegendes [`Level`] an das `A1` Adress-Bit.
    a1: Level,
    /// Anliegendes [`Level`] an das `A2` Adress-Bit.
    a2: Level,
    /// Variante des [`anschluss::pcf85747::Pcf8574`], beeinflusst die I2C-Adresse.
    variante: pcf8574::Variante,
}

impl From<Pcf8574Beschreibung> for pcf8574::Beschreibung {
    fn from(Pcf8574Beschreibung { a0, a1, a2, variante }: Pcf8574Beschreibung) -> Self {
        pcf8574::Beschreibung { i2c_bus: I2cBus::I2c0_1, a0, a1, a2, variante }
    }
}

/// Serialisierbare Informationen eines [`OutputAnschlusses`](OutputAnschluss).
#[derive(Debug, Clone, Copy, Deserialize)]
pub enum OutputSerialisiert {
    /// Ein [`Pin`](output::Pin).
    Pin {
        /// Die GPIO-Zahl.
        pin: u8,
        /// Die [`Polarität`] des Anschlusses.
        polarität: Polarität,
    },
    /// Ein [`Pcf8574-Port`](pcf8574::OutputPort).
    Pcf8574Port {
        /// Die Beschreibung des Pcf8574.
        beschreibung: Pcf8574Beschreibung,
        /// Der verwendete Port.
        port: kleiner_8,
        /// Die [`Polarität`] des Anschlusses.
        polarität: Polarität,
    },
}

impl From<OutputSerialisiert> for zugkontrolle_anschluss::OutputSerialisiert {
    fn from(input: OutputSerialisiert) -> Self {
        match input {
            OutputSerialisiert::Pin { pin, polarität } => {
                V4_OutputSerialisiert::Pin { pin, polarität }
            },
            OutputSerialisiert::Pcf8574Port { beschreibung, port, polarität } => {
                V4_OutputSerialisiert::Pcf8574Port {
                    beschreibung: beschreibung.into(),
                    port,
                    polarität,
                }
            },
        }
    }
}

/// Serialisierbare Informationen eines [`InputAnschlusses`](InputAnschluss).
#[derive(Debug, Clone, Copy, Deserialize)]
pub enum InputSerialisiert {
    /// Ein [`Pin`](input::Pin).
    Pin {
        /// Die GPIO-Zahl.
        pin: u8,
    },
    /// Ein [`Pcf8574-Port`](pcf8574::InputPort).
    Pcf8574Port {
        /// Die Beschreibung des Pcf8574.
        beschreibung: Pcf8574Beschreibung,
        /// Der verwendete Port.
        port: kleiner_8,
        /// Der konfigurierte Interrupt-Pin des Pcf8574.
        interrupt: Option<u8>,
    },
}

impl From<InputSerialisiert> for zugkontrolle_anschluss::InputSerialisiert {
    fn from(input: InputSerialisiert) -> Self {
        match input {
            InputSerialisiert::Pin { pin } => V4_InputSerialisiert::Pin { pin },
            InputSerialisiert::Pcf8574Port { beschreibung, port, interrupt } => {
                V4_InputSerialisiert::Pcf8574Port {
                    beschreibung: beschreibung.into(),
                    port,
                    interrupt,
                }
            },
        }
    }
}

/// Serialisierte Variante eines [`Kontaktes`](Kontakt).
#[derive(Debug, Deserialize)]
pub struct KontaktSerialisiert {
    /// Der Name des Kontaktes.
    name: kontakt::Name,
    /// Der Anschluss des Kontaktes.
    anschluss: InputSerialisiert,
    /// Wann wird der Kontakt ausgelöst.
    trigger: Trigger,
}

impl From<KontaktSerialisiert> for kontakt::KontaktSerialisiert {
    fn from(input: KontaktSerialisiert) -> Self {
        let KontaktSerialisiert { name, anschluss, trigger } = input;
        kontakt::KontaktSerialisiert { name, anschluss: anschluss.into(), trigger }
    }
}

#[cfg(test)]
mod test {
    use bincode_next::{
        config::legacy,
        serde::{decode_from_slice, encode_to_vec},
    };
    use serde::Serialize;
    use zugkontrolle_anschluss::{
        InputSerialisiert as NeuerEingang, OutputSerialisiert as NeuerAusgang,
        level::Level,
        pcf8574::{Beschreibung, I2cBus, Variante},
        polarität::Polarität,
        trigger::Trigger,
    };
    use zugkontrolle_gleis::steuerung::kontakt;
    use zugkontrolle_util::eingeschränkt::kleiner_8;

    use crate::zustand::v2::anschluss::{
        InputSerialisiert, KontaktSerialisiert, OutputSerialisiert,
    };

    /// V2-Reihenfolge der PCF8574-Adressbits und der Variante.
    #[derive(Serialize)]
    struct BisherigerPcf {
        /// Erstes Adressbit.
        a0: Level,
        /// Zweites Adressbit.
        a1: Level,
        /// Drittes Adressbit.
        a2: Level,
        /// Chip-Variante.
        variante: Variante,
    }

    /// V2-Ausgangsanschlüsse in der bisherigen Variantenreihenfolge.
    #[derive(Serialize)]
    enum BisherigerAusgang {
        /// GPIO-Ausgang.
        Pin { pin: u8, polarität: Polarität },
        /// PCF8574-Ausgang.
        Pcf8574Port { beschreibung: BisherigerPcf, port: kleiner_8, polarität: Polarität },
    }

    /// V2-Eingangsanschlüsse in der bisherigen Variantenreihenfolge.
    #[derive(Serialize)]
    enum BisherigerEingang {
        /// GPIO-Eingang.
        Pin { pin: u8 },
        /// PCF8574-Eingang.
        Pcf8574Port { beschreibung: BisherigerPcf, port: kleiner_8, interrupt: Option<u8> },
    }

    /// Bisherige Darstellung eines Kontakts.
    #[derive(Serialize)]
    struct BisherigerKontakt {
        /// Name des Kontakts.
        name: kontakt::Name,
        /// Der Eingangsanschluss.
        anschluss: BisherigerEingang,
        /// Der Interrupt-Trigger.
        trigger: Trigger,
    }

    /// Erzeuge ein PCF8574-Beispiel ohne Bus-Angabe wie in V2.
    fn bisheriger_pcf() -> BisherigerPcf {
        BisherigerPcf { a0: Level::High, a1: Level::Low, a2: Level::High, variante: Variante::A }
    }

    /// Erzeuge die entsprechende aktuelle PCF8574-Beschreibung.
    fn aktuelle_beschreibung() -> Beschreibung {
        Beschreibung {
            i2c_bus: I2cBus::I2c0_1,
            a0: Level::High,
            a1: Level::Low,
            a2: Level::High,
            variante: Variante::A,
        }
    }

    #[test]
    fn v2_ausgänge_werden_ohne_formatänderung_konvertiert() {
        let optionen = legacy().with_fixed_int_encoding();
        let fälle = [
            (
                BisherigerAusgang::Pin { pin: 5, polarität: Polarität::default() },
                NeuerAusgang::Pin { pin: 5, polarität: Polarität::default() },
            ),
            (
                BisherigerAusgang::Pcf8574Port {
                    beschreibung: bisheriger_pcf(),
                    port: kleiner_8::MIN,
                    polarität: Polarität::default(),
                },
                NeuerAusgang::Pcf8574Port {
                    beschreibung: aktuelle_beschreibung(),
                    port: kleiner_8::MIN,
                    polarität: Polarität::default(),
                },
            ),
        ];
        for (alt, erwartet) in fälle {
            let bytes = encode_to_vec(&alt, optionen).expect("V2-Ausgang speichern");
            let (gelesen, länge): (OutputSerialisiert, usize) =
                decode_from_slice(&bytes, optionen).expect("V2-Ausgang laden");
            assert_eq!(länge, bytes.len());
            assert_eq!(NeuerAusgang::from(gelesen), erwartet);
        }
    }

    #[test]
    fn v2_eingänge_und_kontakte_werden_konvertiert() {
        let optionen = legacy().with_fixed_int_encoding();
        let fälle = [
            (BisherigerEingang::Pin { pin: 8 }, NeuerEingang::Pin { pin: 8 }),
            (
                BisherigerEingang::Pcf8574Port {
                    beschreibung: bisheriger_pcf(),
                    port: kleiner_8::MAX,
                    interrupt: Some(12),
                },
                NeuerEingang::Pcf8574Port {
                    beschreibung: aktuelle_beschreibung(),
                    port: kleiner_8::MAX,
                    interrupt: Some(12),
                },
            ),
        ];
        for (alt, erwartet) in fälle {
            let bisher = BisherigerKontakt {
                name: kontakt::Name("Kontakt".to_owned()),
                anschluss: alt,
                trigger: Trigger::RisingEdge,
            };
            let bytes = encode_to_vec(&bisher, optionen).expect("V2-Kontakt speichern");
            let (gelesen, länge): (KontaktSerialisiert, usize) =
                decode_from_slice(&bytes, optionen).expect("V2-Kontakt laden");
            assert_eq!(länge, bytes.len());
            let aktuell = kontakt::KontaktSerialisiert::from(gelesen);
            assert_eq!(aktuell.name, bisher.name);
            assert_eq!(aktuell.anschluss, erwartet);
            assert_eq!(aktuell.trigger, bisher.trigger);
        }
        let bytes = encode_to_vec(BisherigerEingang::Pin { pin: 3 }, optionen)
            .expect("V2-Eingang speichern");
        let (gelesen, länge): (InputSerialisiert, usize) =
            decode_from_slice(&bytes, optionen).expect("V2-Eingang laden");
        assert_eq!(länge, bytes.len());
        assert_eq!(NeuerEingang::from(gelesen), NeuerEingang::Pin { pin: 3 });
    }
}
