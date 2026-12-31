//! Format-Erkennung und Migration gespeicherter Zustände.

use std::io;

use bincode_next::{
    config::{
        BincodeLegacyFormat, Configuration, FingerprintDisabled, Fixint, LittleEndian, LsbFirst,
        NoLimit, SkipBitPacking, legacy,
    },
    error,
    serde::decode_from_slice,
};
use serde::{Deserialize, de::DeserializeOwned};
use zugkontrolle_anschluss::{
    pcf8574,
    pin::{self, input},
};
use zugkontrolle_gleis::{
    id::AnyDefinitionId,
    steuerung::{
        geschwindigkeit::{
            self, Mittelleiter, MittelleiterSerialisiert, Zweileiter, ZweileiterSerialisiert,
        },
        plan, streckenabschnitt,
    },
};
use zugkontrolle_id::eindeutig::KeineIdVerfügbar;

use crate::zustand::{
    v2::{geschwindigkeit::BekannterZugtyp, konvertieren as v2},
    v3::konvertieren as v3,
    v4::{self, geschwindigkeit as v4_geschwindigkeit, plan::PlanKonvertierenFehler},
    v6::ZustandSerialisiert,
    zugtyp::ZugtypDeserialisierenFehler,
};

/// Bincode-Optionen für das bestehende Speicherformat.
pub const BINCODE_OPTIONS: Configuration<
    LittleEndian,
    Fixint,
    NoLimit,
    SkipBitPacking,
    LsbFirst,
    FingerprintDisabled,
    BincodeLegacyFormat,
> = legacy().with_fixed_int_encoding();

/// Fehler beim Deserialisieren mit bincode.
#[derive(Debug)]
pub enum DecodeError {
    /// Fehler beim Deserialisieren.
    Decode(error::DecodeError),
    /// Nicht alle Bytes wurden gelesen.
    TrailingBytes(usize),
}

impl From<error::DecodeError> for DecodeError {
    fn from(value: error::DecodeError) -> Self {
        DecodeError::Decode(value)
    }
}

/// Fehler, der beim Laden einer Anlage auftreten kann.
#[derive(Debug, zugkontrolle_macros::From)]
pub enum LadenFehler {
    /// Ein IO-Fehler.
    IO(io::Error),
    /// Fehler beim Reservieren eines Anschlusses.
    Anschluss(zugkontrolle_anschluss::Fehler),
    /// Fehler beim Rekonstruieren des Zugtyps.
    ZugtypDeserialisieren(ZugtypDeserialisierenFehler),
    /// Fehler beim Deserialisieren gespeicherter Daten.
    BincodeDeserialisieren {
        /// Fehler beim aktuellen Speicherformat.
        aktuell: DecodeError,
        /// Fehler beim älteren Mittelleiter-Format.
        mittelleiter: V4DeserialisierenFehler,
        /// Fehler beim älteren Zweileiter-Format.
        zweileiter: V4DeserialisierenFehler,
    },
    /// Fehler beim Konvertieren eines älteren Plans.
    PlanKonvertieren(PlanKonvertierenFehler),
    /// Ein Plan referenziert eine unbekannte Steuerung.
    UnbekannteReferenz {
        /// Der Name des Plans.
        plan: plan::Name,
        /// Die unbekannte Referenz.
        referenz: UnbekannteReferenz,
    },
    /// Ein Gleis mit unbekannter Definitions-ID.
    UnbekannteDefinition {
        /// Die ID ohne zugehörigen Eintrag im Zugtyp.
        id: AnyDefinitionId,
    },
}

/// Eine unbekannte Steuerung wird referenziert.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum UnbekannteReferenz {
    /// Eine unbekannte Geschwindigkeit.
    Geschwindigkeit(geschwindigkeit::Name),
    /// Ein unbekannter Streckenabschnitt.
    Streckenabschnitt(streckenabschnitt::Name),
    /// Ein unbekanntes Gleis.
    Gleis {
        /// Die Art des Gleises.
        art: &'static str,
        /// Die gespeicherte ID des Gleises.
        id: zugkontrolle_id::Repräsentation,
    },
}

impl From<DeserialisierenFehler> for LadenFehler {
    fn from(fehler: DeserialisierenFehler) -> Self {
        match fehler {
            DeserialisierenFehler::PlanKonvertieren(fehler) => {
                LadenFehler::PlanKonvertieren(fehler)
            },
            DeserialisierenFehler::BincodeDeserialisieren { aktuell, mittelleiter, zweileiter } => {
                LadenFehler::BincodeDeserialisieren { aktuell, mittelleiter, zweileiter }
            },
        }
    }
}

impl From<input::Fehler> for LadenFehler {
    fn from(fehler: input::Fehler) -> Self {
        LadenFehler::Anschluss(fehler.into())
    }
}

impl From<pcf8574::Fehler> for LadenFehler {
    fn from(fehler: pcf8574::Fehler) -> Self {
        LadenFehler::Anschluss(fehler.into())
    }
}

impl From<pin::ReservierenFehler> for LadenFehler {
    fn from(fehler: pin::ReservierenFehler) -> Self {
        LadenFehler::Anschluss(fehler.into())
    }
}

impl From<KeineIdVerfügbar> for LadenFehler {
    fn from(fehler: KeineIdVerfügbar) -> Self {
        LadenFehler::Anschluss(fehler.into())
    }
}

/// Fehler beim Erkennen oder Migrieren eines gespeicherten Zustands.
#[derive(Debug)]
pub enum DeserialisierenFehler {
    /// Fehler beim Konvertieren eines Plans aus einem älteren Speicherformat.
    PlanKonvertieren(PlanKonvertierenFehler),
    /// Kein unterstütztes Speicherformat konnte deserialisiert werden.
    BincodeDeserialisieren {
        /// Fehler beim Deserialisieren nach aktuellem Speicherformat.
        aktuell: DecodeError,
        /// Fehler beim Deserialisieren nach älterem Mittelleiter-Format.
        mittelleiter: V4DeserialisierenFehler,
        /// Fehler beim Deserialisieren nach älterem Zweileiter-Format.
        zweileiter: V4DeserialisierenFehler,
    },
}

/// Fehler beim Deserialisieren eines gespeicherten Zustands im v4- oder älteren Format.
#[derive(Debug)]
pub enum V4DeserialisierenFehler {
    /// Der in einer v2-Datei gespeicherte Zugtyp wird nicht unterstützt.
    UnbekannterZugtyp {
        /// Der gespeicherte Zugtyp.
        zugtyp: String,
        /// Der Name des aktuellen Leiters.
        leiter: &'static str,
    },
    /// Die Datei konnte in keinem der älteren Formate gelesen werden.
    BincodeDeserialisieren {
        /// Fehler beim Deserialisieren nach Version-4 Speicherformat.
        v4: DecodeError,
        /// Fehler beim Deserialisieren nach Version-3 Speicherformat.
        v3: DecodeError,
        /// Fehler beim Deserialisieren nach Version-2 Speicherformat.
        v2: DecodeError,
    },
}

/// Deserialisiere einen gespeicherten Zustand und migriere ältere Formate.
///
/// # Errors
/// Gibt einen Fehler zurück, wenn das Format unbekannt oder ein Plan nicht konvertierbar ist.
pub fn deserialisiere_zustand(
    slice: &[u8],
) -> Result<(ZustandSerialisiert, Vec<KeineIdVerfügbar>), DeserialisierenFehler> {
    let mut id_fehler = Vec::new();
    let zustand = deserialize(slice).or_else(
        #[expect(clippy::result_large_err, reason = "Viele Fehlerquellen.")]
        |aktuell| match deserialisiere_v4::<Mittelleiter, MittelleiterSerialisiert>(
            slice,
            &mut id_fehler,
        ) {
            Ok(mittelleiter) => ZustandSerialisiert::try_from(mittelleiter)
                .map_err(DeserialisierenFehler::PlanKonvertieren),
            Err(mittelleiter) => {
                match deserialisiere_v4::<Zweileiter, ZweileiterSerialisiert>(slice, &mut id_fehler)
                {
                    Ok(zweileiter) => ZustandSerialisiert::try_from(zweileiter)
                        .map_err(DeserialisierenFehler::PlanKonvertieren),
                    Err(zweileiter) => Err(DeserialisierenFehler::BincodeDeserialisieren {
                        aktuell,
                        mittelleiter,
                        zweileiter,
                    }),
                }
            },
        },
    )?;
    Ok((zustand, id_fehler))
}

/// Deserialisiere einen beliebigen Typ aus einem Slice und lehne restliche Bytes ab.
fn deserialize<T: DeserializeOwned>(slice: &[u8]) -> Result<T, DecodeError> {
    let (decoded, bytes): (T, usize) = decode_from_slice(slice, BINCODE_OPTIONS)?;
    #[expect(clippy::arithmetic_side_effects, reason = "bytes at maximum length of the slice")]
    let trailing_bytes = slice.len() - bytes;
    if trailing_bytes > 0 { Err(DecodeError::TrailingBytes(trailing_bytes)) } else { Ok(decoded) }
}

/// Deserialisiere ein v4- oder älteres Speicherformat.
fn deserialisiere_v4<L, S>(
    slice: &[u8],
    id_fehler: &mut Vec<KeineIdVerfügbar>,
) -> Result<v4::ZustandSerialisiert<L, S>, V4DeserialisierenFehler>
where
    L: 'static + v4_geschwindigkeit::Leiter + BekannterZugtyp,
    for<'de> <L as v4_geschwindigkeit::Leiter>::VerhältnisFahrspannungÜberspannung:
        Deserialize<'de>,
    for<'de> <L as v4_geschwindigkeit::Leiter>::UmdrehenZeit: Deserialize<'de>,
    for<'de> <L as v4_geschwindigkeit::Leiter>::Fahrtrichtung: Deserialize<'de>,
    for<'de> <L as BekannterZugtyp>::V2: Deserialize<'de>,
    for<'de> S: From<<L as BekannterZugtyp>::V2> + Deserialize<'de>,
{
    match deserialize::<v4::ZustandSerialisiert<L, S>>(slice) {
        Ok(v4) => Ok(v4),
        Err(v4) => match deserialize::<v3::ZustandSerialisiert<L, S>>(slice) {
            Ok(v3) => Ok(v3.v4(id_fehler)),
            Err(v3) => match deserialize::<v2::GleiseVecs<<L as BekannterZugtyp>::V2>>(slice) {
                Ok(v2) => match v3::ZustandSerialisiert::try_from(v2) {
                    Ok(v3_from_v2) => Ok(v3_from_v2.v4(id_fehler)),
                    Err(fehler) => Err(fehler),
                },
                Err(v2) => Err(V4DeserialisierenFehler::BincodeDeserialisieren { v4, v3, v2 }),
            },
        },
    }
}

#[cfg(test)]
mod test {
    use std::{fs, path::Path};

    use crate::zustand::de_serialisieren::{DeserialisierenFehler, deserialisiere_zustand};

    #[test]
    fn ungültiges_speicherformat_wird_abgelehnt() {
        let ergebnis = deserialisiere_zustand(&[]);
        assert!(matches!(
            ergebnis,
            Err(DeserialisierenFehler::BincodeDeserialisieren {
                aktuell: _,
                mittelleiter: _,
                zweileiter: _,
            })
        ));
    }

    #[test]
    fn beispiel_zug_dateien_lassen_sich_deserialisieren() {
        let beispiel_pfad = Path::new(env!("CARGO_MANIFEST_DIR")).join("src/zustand/test-data");
        let einträge = fs::read_dir(&beispiel_pfad).expect("Beispielverzeichnis lesbar");
        let mut anzahl: usize = 0;
        for eintrag in einträge {
            let pfad = eintrag.expect("Verzeichniseintrag lesbar").path();
            if pfad.extension().is_some_and(|endung| endung == "zug") {
                let bytes = fs::read(&pfad).expect("Beispiel-Zustandsdatei lesbar");
                let ergebnis = deserialisiere_zustand(&bytes);
                assert!(ergebnis.is_ok(), "{}: {ergebnis:?}", pfad.display());
                anzahl = anzahl.saturating_add(1);
            }
        }
        assert_eq!(anzahl, 5, "Die Testdaten für v2, v3, v4, v6 und v6-Lego werden erwartet.");
    }
}
