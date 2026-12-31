//! Format-Erkennung und Migration gespeicherter Zustände.

use std::{collections::HashMap, fs, io, path::Path};

use bincode_next::serde::encode_into_std_write;
use bincode_next::{
    config::{
        BincodeLegacyFormat, Configuration, FingerprintDisabled, Fixint, LittleEndian, LsbFirst,
        NoLimit, SkipBitPacking, legacy,
    },
    error,
    serde::decode_from_slice,
};
use nonempty::NonEmpty;
use rstar::primitives::{GeomWithData, Rectangle};
use serde::{Deserialize, de::DeserializeOwned};
use zugkontrolle_anschluss::{
    Lager,
    de_serialisieren::{Anschlüsse, Ergebnis, Reserviere, Serialisiere},
    pcf8574,
    pin::{self, input},
    polarität::Fließend,
};
use zugkontrolle_gleis::{
    id::{AnyDefinitionId, AnyGleisDefinitionId, DefinitionId},
    steuerung::{
        aktualisieren::MitSteuerung,
        geschwindigkeit::{
            self, Mittelleiter, MittelleiterSerialisiert, Zweileiter, ZweileiterSerialisiert,
        },
        plan::{self, IdsSerialisieren, Übersetzen as _},
        status::{GeschwindigkeitStatus, StreckenabschnittStatus},
        streckenabschnitt,
    },
    zugtyp::{DefinitionMap, Zugtyp},
};
use zugkontrolle_id::{GleisId, eindeutig::KeineIdVerfügbar};
use zugkontrolle_typen::{Zeichnen, mm::Spurweite};

use crate::zustand::{
    Anlage, GleisMap, GleisSerialisiert, GleiseDaten, RStern, RSternEintrag,
    ids::{IdMaps, IdÜbersetzer},
    v2::{geschwindigkeit::BekannterZugtyp, konvertieren as v2},
    v3::konvertieren as v3,
    v4::GleiseDatenSerialisiert,
    v4::{self, geschwindigkeit as v4_geschwindigkeit, plan::PlanKonvertierenFehler},
    v6::{ZugtypSerialisiert, ZustandSerialisiert},
    zugtyp::{ZugtypDeserialisierenFehler, reserviere_zugtyp},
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

// Laufzeit-Reservierung und Serialisierung der Anlage.
impl GleiseDaten {
    /// Erzeuge eine Serialisierbare Repräsentation.
    fn serialisiere(&self) -> GleiseDatenSerialisiert {
        /// Konvertiere die [`GleisMaps`](GleisMap) in ihre serialisierbare Repräsentation.
        macro_rules! konvertiere_maps {
            ($($map:ident),* $(,)?) => {
                GleiseDatenSerialisiert {
                    $($map: self.$map.iter().map(
                        |(id, (gleis, _rectangle))| (
                            id.repräsentation(),
                            GleisSerialisiert {
                                definition: gleis.definition.repräsentation(),
                                steuerung: gleis.steuerung.serialisiere(),
                                position: gleis.position.clone(),
                                streckenabschnitt: gleis.streckenabschnitt.clone(),
                            }
                        ))
                        .collect()
                    ),*
                }
            };
        }
        konvertiere_maps! {
            geraden,
            kurven,
            weichen,
            dreiwege_weichen,
            kurven_weichen,
            s_kurven_weichen,
            kreuzungen,
        }
    }
}

#[expect(clippy::too_many_arguments, reason = "Alle Argumente benötigt.")]
/// Reserviere die Anschlüsse für alle Gleise.
#[must_use]
fn reserviere_anschlüsse<T, S, Ss>(
    lager: &mut Lager,
    serialisiert: impl IntoIterator<Item = (zugkontrolle_id::Repräsentation, GleisSerialisiert<T>)>,
    spurweite: Spurweite,
    definitionen: &DefinitionMap<T>,
    anschlüsse: Anschlüsse,
    laden_fehler: &mut Vec<LadenFehler>,
    bekannte_ids: &mut HashMap<zugkontrolle_id::Repräsentation, GleisId<T>>,
    bekannte_definition_ids: &HashMap<zugkontrolle_id::Repräsentation, DefinitionId<T>>,
) -> (GleisMap<T>, Vec<RSternEintrag>, Anschlüsse)
where
    T: 'static + MitSteuerung<Steuerung = Option<S>, Serialisiert = Option<Ss>>,
    S: Serialisiere<Ss>,
    Ss: Reserviere<S, MoveArg = (), RefArg = (), MutRefArg = ()>,
    <T as MitSteuerung>::SelfUnit: Zeichnen<()>,
    AnyDefinitionId: From<DefinitionId<T>>,
    AnyGleisDefinitionId: From<(GleisId<T>, DefinitionId<T>)>,
{
    use Ergebnis::{Fehler, Wert, WertMitWarnungen};
    serialisiert.into_iter().fold(
        (GleisMap::new(), Vec::new(), anschlüsse),
        |(mut gleise, mut rstern_elemente, anschlüsse), (gespeicherte_id, gleis_serialisiert)| {
            let id = match bekannte_ids.get(&gespeicherte_id) {
                Some(id) => id.clone(),
                None => match GleisId::neu() {
                    Ok(id) => id,
                    Err(fehler) => {
                        laden_fehler.push(fehler.into());
                        return (gleise, rstern_elemente, anschlüsse);
                    },
                },
            };
            let (gleis, anschlüsse) = match gleis_serialisiert.reserviere(
                lager,
                anschlüsse,
                (),
                bekannte_definition_ids,
                &mut (),
            ) {
                Wert { anschluss, anschlüsse } => (anschluss, anschlüsse),
                WertMitWarnungen { anschluss, fehler, anschlüsse } => {
                    laden_fehler.extend(fehler.into_iter().map(LadenFehler::from));
                    (anschluss, anschlüsse)
                },
                Fehler { fehler, anschlüsse } => {
                    laden_fehler.extend(fehler.into_iter().map(LadenFehler::from));
                    return (gleise, rstern_elemente, anschlüsse);
                },
            };
            let Some(definition) = definitionen.get(&gleis.definition) else {
                laden_fehler
                    .push(LadenFehler::UnbekannteDefinition { id: gleis.definition.into() });
                return (gleise, rstern_elemente, anschlüsse);
            };
            // Bekannte Id sichern
            let _ = bekannte_ids.insert(gespeicherte_id, id.clone());
            // Rstern-Elemente (rectangle, id, position) sichern
            let rectangle =
                Rectangle::from(definition.rechteck_an_position(&(), spurweite, &gleis.position));
            rstern_elemente.push(GeomWithData::new(
                rectangle,
                (
                    AnyGleisDefinitionId::from((id.clone(), gleis.definition.clone())),
                    gleis.position.clone(),
                ),
            ));
            // Akkumulator aktualisieren
            let _ = gleise.insert(id, (gleis, rectangle));

            (gleise, rstern_elemente, anschlüsse)
        },
    )
}

/// Reserviere alle benötigten Anschlüsse der gespeicherten Gleise.
#[must_use]
fn reserviere_gleise(
    serialisiert: GleiseDatenSerialisiert,
    zugtyp: &Zugtyp,
    lager: &mut Lager,
    anschlüsse: Anschlüsse,
    bekannte_ids: &mut IdMaps,
    laden_fehler: &mut Vec<LadenFehler>,
) -> (GleiseDaten, Anschlüsse) {
    let GleiseDatenSerialisiert {
        geraden,
        kurven,
        weichen,
        dreiwege_weichen,
        kurven_weichen,
        s_kurven_weichen,
        kreuzungen,
    } = serialisiert;
    let mut rstern_elemente = Vec::new();

    /// Reserviere die Anschlüsse der jeweiligen für alle `$gleise` mit dem `$steuerung`-Ident.
    macro_rules! reserviere_anschlüsse {
            ($anschlüsse: ident => $($gleise: ident),* $(,)?) => {$(
                let ($gleise, neue_rstern_elemente, $anschlüsse) = reserviere_anschlüsse(
                    lager,
                    $gleise,
                    zugtyp.spurweite,
                    &zugtyp.$gleise,
                    $anschlüsse,
                    laden_fehler,
                    &mut bekannte_ids.$gleise,
                    bekannte_ids.definitionen.$gleise(),
                );
                rstern_elemente.extend(neue_rstern_elemente);
            )*};
        }

    reserviere_anschlüsse!(
        anschlüsse =>
        geraden,
        kurven,
        weichen,
        dreiwege_weichen,
        kurven_weichen,
        s_kurven_weichen,
        kreuzungen,
    );

    let daten = GleiseDaten {
        geraden,
        kurven,
        weichen,
        dreiwege_weichen,
        kurven_weichen,
        s_kurven_weichen,
        kreuzungen,
        rstern: RStern::bulk_load(rstern_elemente),
    };

    (daten, anschlüsse)
}

/// Fehler beim Schreiben einer Anlage-Datei.
#[derive(Debug, zugkontrolle_macros::From)]
pub enum SpeicherFehler {
    /// Ein Fehler beim Schreiben oder Öffnen der Datei.
    IO(io::Error),
    /// Ein Fehler beim Encodieren der Anlage.
    Bincode(error::EncodeError),
}

impl Anlage {
    /// Erzeuge eine Serialisierbare Repräsentation.
    #[must_use]
    pub fn serialisiere(&self) -> ZustandSerialisiert {
        let Anlage {
            zugtyp,
            geschwindigkeiten,
            streckenabschnitte,
            gleise,
            pläne,
            weichen_status: _,
            kontakt_status: _,
        } = self;
        let geschwindigkeiten = geschwindigkeiten
            .iter()
            .map(|(name, status)| (name.clone(), status.serialisiert.clone()))
            .collect();
        let streckenabschnitte = streckenabschnitte
            .iter()
            .map(|(name, (status, geschwindigkeit))| {
                (name.clone(), (status.serialisiert.clone(), geschwindigkeit.clone()))
            })
            .collect();
        let pläne = pläne
            .iter()
            .map(|(name, plan)| (name.clone(), IdsSerialisieren::plan(plan.clone())))
            .collect();
        ZustandSerialisiert {
            zugtyp: ZugtypSerialisiert::from(zugtyp),
            geschwindigkeiten,
            streckenabschnitte,
            gleise: gleise.serialisiere(),
            pläne,
        }
    }

    /// Speicher diese Anlage in einer `.zug`-Datei.
    ///
    /// # Errors
    /// Die Datei kann nicht geschrieben oder die Daten nicht encodiert werden.
    pub fn speichern(&self, pfad: impl AsRef<Path>) -> Result<(), SpeicherFehler> {
        let serialisiert = self.serialisiere();
        let mut file = fs::File::create(pfad)?;
        let _bytes = encode_into_std_write(serialisiert, &mut file, BINCODE_OPTIONS)?;
        Ok(())
    }

    /// Lade eine Anlage aus einer `.zug`-Datei und reserviere Anschlüsse.
    ///
    /// # Errors
    /// Datei-, Format-, Zugtyp-, Reservierungs- oder Planfehler werden gesammelt zurückgegeben.
    pub fn laden(
        pfad: impl AsRef<Path>,
        lager: &mut Lager,
    ) -> Result<(Self, Vec<LadenFehler>), NonEmpty<LadenFehler>> {
        let content =
            fs::read(pfad).map_err(|fehler| NonEmpty::singleton(LadenFehler::from(fehler)))?;
        let (zustand_serialisiert, id_fehler) = deserialisiere_zustand(&content)
            .map_err(|fehler| NonEmpty::singleton(LadenFehler::from(fehler)))?;
        let (anlage, reservieren_fehler) =
            reserviere_anlage(zustand_serialisiert, lager, Anschlüsse::default())
                .map_err(|fehler| NonEmpty::singleton(LadenFehler::from(fehler)))?;
        let fehler = id_fehler
            .into_iter()
            .map(LadenFehler::from)
            .chain(reservieren_fehler)
            .collect::<Vec<_>>();
        Ok((anlage, fehler))
    }
}

/// Erzeuge die Anlage aus den serialisierten Daten.
/// Reserviere Anschlüsse und rekonstruiere eine Anlage aus dem serialisierten Zustand.
///
/// # Errors
/// Es kann ein unbekannter Zugtyp oder eine nicht verfügbare ID auftreten.
pub fn reserviere_anlage(
    zustand_serialisiert: ZustandSerialisiert,
    lager: &mut Lager,
    anschlüsse: Anschlüsse,
) -> Result<(Anlage, Vec<LadenFehler>), ZugtypDeserialisierenFehler> {
    let ZustandSerialisiert { zugtyp, geschwindigkeiten, streckenabschnitte, gleise, pläne } =
        zustand_serialisiert;

    let (zugtyp, bekannte_definition_ids) = reserviere_zugtyp(zugtyp)?;

    let mut bekannte_ids = IdMaps { definitionen: bekannte_definition_ids, ..IdMaps::default() };

    let mut laden_fehler: Vec<LadenFehler> = Vec::new();

    let geschwindigkeiten = geschwindigkeiten
        .into_iter()
        .map(|(name, serialisiert)| (name, GeschwindigkeitStatus::neu(serialisiert, 0, None)))
        .collect::<HashMap<_, _>>();
    let streckenabschnitte = streckenabschnitte
        .into_iter()
        .map(|(name, (serialisiert, geschwindigkeit))| {
            (
                name,
                (StreckenabschnittStatus::neu(serialisiert, Fließend::Gesperrt), geschwindigkeit),
            )
        })
        .collect::<HashMap<_, _>>();
    let (gleise, _anschlüsse) =
        reserviere_gleise(gleise, &zugtyp, lager, anschlüsse, &mut bekannte_ids, &mut laden_fehler);
    let mut übersetzer = IdÜbersetzer {
        ids: &bekannte_ids,
        geschwindigkeiten: &geschwindigkeiten,
        streckenabschnitte: &streckenabschnitte,
    };
    let pläne = pläne.into_iter().fold(HashMap::new(), |mut acc_pläne, (name, plan)| {
        let plan = match übersetzer.übersetze_plan(plan) {
            Ok(plan) => plan,
            Err(referenz) => {
                laden_fehler.push(LadenFehler::UnbekannteReferenz { plan: name, referenz });
                return acc_pläne;
            },
        };
        // Name ist eindeutig, da die serialisierte Struktur ebenfalls eine HashMap war.
        let _ = acc_pläne.insert(name, plan);
        acc_pläne
    });

    let zustand = Anlage {
        zugtyp,
        geschwindigkeiten,
        streckenabschnitte,
        weichen_status: HashMap::new(),
        kontakt_status: HashMap::new(),
        gleise,
        pläne,
    };
    Ok((zustand, laden_fehler))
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
