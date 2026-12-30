//! [Nachricht] und zugehörige Hilfsgrößen für das [Ausführen](crate::ausführen) der
//! [`Anwendung`](iced::Application).

use std::{convert::identity, fmt::Debug, time::Instant};

use iced::Task;
use zugkontrolle_anschluss::OutputSerialisiert;
use zugkontrolle_gleis::{
    gerade::GeradeUnit,
    id::{
        AnyDefinitionId, AnyDefinitionIdSteuerung, AnyId, AnyIdSteuerungSerialisiert, mit_any_id,
    },
    kreuzung::KreuzungUnit,
    kurve::KurveUnit,
    steuerung::{
        aktualisieren::Aktualisieren,
        geschwindigkeit::{GeschwindigkeitSerialisiert, Name as GeschwindigkeitName},
        plan::{
            AktionGeschwindigkeit, AktionStreckenabschnitt, AnyAktionSchalten, LaufzeitIds, PlanIds,
        },
        streckenabschnitt::{Name as StreckenabschnittName, StreckenabschnittSerialisiert},
    },
    weiche::{
        dreiwege::{DreiwegeWeiche, DreiwegeWeicheUnit},
        gerade::WeicheUnit,
        kurve::{KurvenWeiche, KurvenWeicheUnit},
        s_kurve::SKurvenWeicheUnit,
    },
};
use zugkontrolle_gleise::{
    self, Modus, knopf,
    nachricht::{Nachricht as GleiseNachricht, ZustandAktualisieren},
};
use zugkontrolle_id::GleisId;
use zugkontrolle_modell::Ereignis;
use zugkontrolle_typen::{
    farbe::Farbe, klick_quelle::KlickQuelle, skalar::Skalar, vektor::Vektor, winkel::Winkel,
};
use zugkontrolle_widget::{
    auswahl::{
        AuswahlZustand, DreiwegeWeicheNachricht, KontaktId, KurvenWeicheNachricht, WeicheNachricht,
        WeichenId,
    },
    bewegen, geschwindigkeit, kontakt, lizenzen, speichern_laden, streckenabschnitt,
    style::Thema,
    weiche,
};

use crate::{MessageBox, zugtyp_wechsel::ZugtypNachricht};

/// Ein beliebiges Gleis ohne Anschlüsse.
#[derive(Debug, Clone, zugkontrolle_macros::From)]
pub enum AnyGleisUnit {
    /// Eine [`Gerade`](gleis::Gerade).
    GeradeUnit(GeradeUnit),
    /// Eine [`Kurve`](gleis::Kurve).
    KurveUnit(KurveUnit),
    /// Eine [`Weiche`].
    WeicheUnit(WeicheUnit),
    /// Eine [`DreiwegeWeiche`].
    DreiwegeWeicheUnit(DreiwegeWeicheUnit),
    /// Eine [`KurvenWeiche`].
    KurvenWeicheUnit(KurvenWeicheUnit),
    /// Eine [`SKurvenWeiche`].
    SKurvenWeicheUnit(SKurvenWeicheUnit),
    /// Eine [`Kreuzung`].
    KreuzungUnit(KreuzungUnit),
}

/// Klonbare Nachricht, für Verwendung z.B. mit [`Button`](iced::widget::Button).
#[derive(Debug, Clone)]
pub(crate) enum NachrichtClone {
    /// Ein neues Gleis hinzufügen.
    Gleis {
        /// Das neue Gleis.
        definition_steuerung: AnyDefinitionIdSteuerung,
        /// Wie wurde das Gleis angeklickt.
        klick_quelle: KlickQuelle,
        /// Auf welcher Höhe wurde es ins Bild gezogen.
        klick_höhe: Skalar,
    },
    /// Ändere den Skalierung-Faktor der Anzeige.
    Skalieren(Skalar),
    /// Eine Aktion einer [Geschwindigkeit](crate::steuerung::geschwindigkeit::Geschwindigkeit)
    /// im [`Fahren`](Modus::Fahren)-Modus.
    AktionGeschwindigkeit(AktionGeschwindigkeit<GeschwindigkeitName>),
    /// Wechsle den aktuellen Modus.
    Modus(Modus),
    /// Ändere das aktuelle Anzeige-[`Thema`].
    Thema(Thema),
    /// Wechsle den Zugtyp.
    Zugtyp(ZugtypNachricht),
    /// Aktualisiere das Auswahl-Modal.
    AuswahlModal(Option<AuswahlZustand>),
    /// Aktualisiere die [`MessageBox`].
    MessageBox(Option<MessageBox>),
}

impl From<NachrichtClone> for Nachricht {
    fn from(nachricht_clone: NachrichtClone) -> Self {
        match nachricht_clone {
            NachrichtClone::Gleis { definition_steuerung, klick_quelle, klick_höhe } => {
                Nachricht::Gleis { definition_steuerung, klick_quelle, klick_höhe }
            },
            NachrichtClone::Skalieren(skalieren) => Nachricht::Skalieren(skalieren),
            NachrichtClone::AktionGeschwindigkeit(aktion) => {
                Nachricht::AktionGeschwindigkeit(aktion)
            },
            NachrichtClone::Modus(modus) => Nachricht::Modus(modus),
            NachrichtClone::Thema(thema) => Nachricht::Thema(thema),
            NachrichtClone::Zugtyp(nachricht) => Nachricht::Zugtyp(nachricht),
            NachrichtClone::AuswahlModal(auswahl_zustand) => {
                Nachricht::AuswahlFenster(auswahl_zustand)
            },
            NachrichtClone::MessageBox(message_box) => Nachricht::MessageBox(message_box),
        }
    }
}

impl<T> knopf::Nachricht<T> for NachrichtClone
where
    T: Clone + Into<AnyDefinitionId>,
{
    fn nachricht(
        definition: &T,
        klick_quelle: KlickQuelle,
        klick_position: Vektor,
    ) -> NachrichtClone {
        /// Hilfs-Makro für die Verwendung mit [`mit_any_id`].
        macro_rules! erhalte_nachricht {
            ($id:expr) => {
                AnyDefinitionIdSteuerung::from(($id, None))
            };
        }
        let any_id = definition.clone().into();
        NachrichtClone::Gleis {
            definition_steuerung: mit_any_id!({}, [AnyDefinitionId => id] any_id => erhalte_nachricht!()),
            klick_quelle,
            klick_höhe: klick_position.y,
        }
    }
}

/// Eine Nachricht, die beim [Ausführen](crate::ausführen) der [`Anwendung`](iced::Application)
/// auftreten kann.
#[derive(Debug)]
pub enum Nachricht {
    /// Ein neues Gleis hinzufügen.
    Gleis {
        /// Das neue Gleis.
        definition_steuerung: AnyDefinitionIdSteuerung,
        /// Wie wurde das Gleis angeklickt.
        klick_quelle: KlickQuelle,
        /// Auf welcher Höhe wurde es ins Bild gezogen.
        klick_höhe: Skalar,
    },
    /// Wechsle den aktuellen Modus.
    Modus(Modus),
    /// Wechsle den Zugtyp.
    Zugtyp(ZugtypNachricht),
    /// Eine Nachricht des Widget zum Bewegen des angezeigten Bereichs.
    Bewegen(bewegen::Nachricht),
    /// Tick für Bewegen des angezeigten Bereichs.
    BewegungAusführen,
    /// Ändere die linke obere Ecke des angezeigten Bereichs.
    Position(Vektor),
    /// Ändere den Winkel des angezeigten Bereichs.
    Winkel(Winkel),
    /// Ändere den Skalierung-Faktor der Anzeige.
    Skalieren(Skalar),
    /// Wähle den aktuellen
    /// [`Streckenabschnitt`](crate::steuerung::streckenabschnitt::Streckenabschnitt).
    WähleStreckenabschnitt(Option<(StreckenabschnittName, Farbe)>),
    /// Hinzufügen eines neuen
    /// [`Streckenabschnittes`](crate::steuerung::streckenabschnitt::Streckenabschnitt).
    HinzufügenStreckenabschnitt(
        /// Der Name der assoziierten
        /// [`Geschwindigkeit`](crate::steuerung::geschwindigkeit::Geschwindigkeit).
        Option<GeschwindigkeitName>,
        /// Der Name des neuen
        /// [`Streckenabschnittes`](crate::steuerung::streckenabschnitt::Streckenabschnitt).
        StreckenabschnittName,
        /// Die Farbe, mit der Gleise eingefärbt werden sollen.
        Farbe,
        /// Der verwendete [`OutputAnschluss`](crate::anschluss::OutputAnschluss).
        OutputSerialisiert,
    ),
    /// Antwort auf das Reservieren eines Streckenabschnitts.
    StreckenabschnittHinzufügenAbgeschlossen {
        /// Name des Streckenabschnitts.
        name: StreckenabschnittName,
        /// Angeforderte Konfiguration.
        serialisiert: StreckenabschnittSerialisiert,
        /// Zugeordnete Geschwindigkeit.
        geschwindigkeit: Option<GeschwindigkeitName>,
        /// Initialstatus oder Reservierungsfehler.
        ergebnis: Result<zugkontrolle_modell::Status, String>,
    },
    /// Lösche einen [`Streckenabschnitt`](crate::steuerung::streckenabschnitt::Streckenabschnitt).
    LöscheStreckenabschnitt(StreckenabschnittName),
    /// Setze den [`Streckenabschnitt`](crate::steuerung::streckenabschnitt::Streckenabschnitt) des
    /// spezifizierten Gleises, sofern es über
    /// [`StreckenabschnittFestlegen`](Nachricht::StreckenabschnittFestlegen) aktiviert wurde.
    SetzeStreckenabschnitt(AnyId),
    /// Einstellen, ob bei Klick auf ein Gleis der
    /// [`Streckenabschnitt`](crate::steuerung::streckenabschnitt::Streckenabschnitt)
    /// auf den aktuellen gesetzt werden soll
    /// (beeinflusst Reaktion auf [`SetzeStreckenabschnitt`](Nachricht::SetzeStreckenabschnitt)).
    StreckenabschnittFestlegen(bool),
    /// Zeige einen Datei-Dialog zum Speichern oder Laden.
    ZeigeDateiDialog(speichern_laden::ZeigeDateiDialog),
    /// Speichern im übergebenen Pfad.
    Speichern(String),
    /// Setze die Farbe des Speichern-Knopfes zurück,
    /// sofern die Zeit mit der letzten Speichern-Zeit übereinstimmt.
    EntferneSpeichernFarbe(Instant),
    /// Laden aus dem übergebenen Pfad.
    Laden(String),
    /// Modell-Thread hat das Reservieren der geladenen Hardware beendet.
    LadenAbgeschlossen {
        /// Pfad der geladenen Datei.
        pfad: String,
        /// Initialstatus oder Fehler aus dem Modell-Thread.
        ergebnis: Result<zugkontrolle_modell::LadenErgebnis, String>,
    },
    /// Eine Aktion einer [Geschwindigkeit](crate::steuerung::geschwindigkeit::Geschwindigkeit) im
    /// [`Fahren`](Modus::Fahren)-Modus.
    AktionGeschwindigkeit(AktionGeschwindigkeit<GeschwindigkeitName>),
    /// Hinzufügen einer neuen
    /// [`Geschwindigkeit`](crate::steuerung::geschwindigkeit::Geschwindigkeit).
    HinzufügenGeschwindigkeit(GeschwindigkeitName, GeschwindigkeitSerialisiert),
    /// Antwort auf das Reservieren einer Geschwindigkeit.
    GeschwindigkeitHinzufügenAbgeschlossen {
        /// Name der Geschwindigkeit.
        name: GeschwindigkeitName,
        /// Angeforderte Konfiguration.
        serialisiert: GeschwindigkeitSerialisiert,
        /// Initialstatus oder Reservierungsfehler.
        ergebnis: Result<zugkontrolle_modell::Status, String>,
    },
    /// Löschen einer [`Geschwindigkeit`](crate::steuerung::geschwindigkeit::Geschwindigkeit).
    LöscheGeschwindigkeit(GeschwindigkeitName),
    /// Anpassen der Anschlüsse eines Gleises.
    AnschlüsseAnpassen(AnyIdSteuerungSerialisiert),
    /// Antwort des Modell-Threads auf das Anpassen einer Gleissteuerung.
    GleisSteuerungAbgeschlossen {
        /// Die angepasste Gleissteuerung.
        gleis: AnyIdSteuerungSerialisiert,
        /// Initialstatus oder Reservierungsfehler.
        ergebnis: Result<Option<zugkontrolle_modell::Status>, String>,
    },
    /// Ein Gleis mit [`Streckenabschnitt`](crate::steuerung::Streckenabschnitt) ohne spezielle
    /// Aktion wurde im [`Fahren`](Modus::Fahren)-Modus angeklickt.
    StreckenabschnittUmschalten(AktionStreckenabschnitt<StreckenabschnittName>),
    /// Ein [Weiche](steuerung::Weiche) wurde im [`Fahren`](Modus::Fahren)-Modus angeklickt.
    WeicheSchalten(
        AnyAktionSchalten<
            <LaufzeitIds as PlanIds>::GeradeWeiche,
            <LaufzeitIds as PlanIds>::KurvenWeiche,
            <LaufzeitIds as PlanIds>::DreiwegeWeiche,
        >,
    ),
    /// Eine GUI-Nachricht für Änderungen des Zustandes des [`Gleise`](crate::gleise::Gleise)-Typs.
    ///
    /// Notwendig, weil die [`update`](iced::widget::canvas::Program::update)-Methode keinen `&mut
    /// self`-Zugriff erlaubt und auf den Zustand auch von außerhalb der GUI-Funktionen zugegriffen
    /// werden soll ([`State`](iced::widget::canvas::Program::State) dadurch nicht möglich).
    GleiseZustandAktualisieren(ZustandAktualisieren),
    /// Ändere das aktuelle Anzeige-[`Thema`].
    Thema(Thema),
    /// Aktualisiere das Auswahl-Modal.
    AuswahlFenster(Option<AuswahlZustand>),
    /// Aktualisiere die [`MessageBox`].
    MessageBox(Option<MessageBox>),
    /// Eine Zustandsänderung aus dem Modell-Thread.
    Modell(Ereignis),
    /// Signalisiert eine asynchrone Änderung und aktualisiert bei Bedarf das Canvas.
    AsyncAktualisieren {
        /// Soll das Canvas der [`Gleise`](zugkontrolle_gleise::Gleise)-Struktur neu gezeichnet
        /// werden.
        gleise_neuzeichnen: bool,
    },
}

impl From<GleiseNachricht> for Nachricht {
    fn from(nachricht: GleiseNachricht) -> Self {
        match nachricht {
            GleiseNachricht::SetzeStreckenabschnitt(any_id) => {
                Nachricht::SetzeStreckenabschnitt(any_id)
            },
            GleiseNachricht::StreckenabschnittUmschalten(aktion) => {
                Nachricht::StreckenabschnittUmschalten(aktion)
            },
            GleiseNachricht::WeicheSchalten(aktion) => Nachricht::WeicheSchalten(aktion),
            GleiseNachricht::AnschlüsseAnpassen(gleis_steuerung) => match gleis_steuerung {
                AnyIdSteuerungSerialisiert::Gerade(id, startwert) => {
                    let hat_steuerung = startwert.is_some();
                    Nachricht::AuswahlFenster(Some(AuswahlZustand::Kontakt(
                        KontaktId::Gerade(id),
                        startwert,
                        hat_steuerung,
                    )))
                },
                AnyIdSteuerungSerialisiert::Kurve(id, startwert) => {
                    let hat_steuerung = startwert.is_some();
                    Nachricht::AuswahlFenster(Some(AuswahlZustand::Kontakt(
                        KontaktId::Kurve(id),
                        startwert,
                        hat_steuerung,
                    )))
                },
                AnyIdSteuerungSerialisiert::Weiche(id, startwert) => {
                    let hat_steuerung = startwert.is_some();
                    Nachricht::AuswahlFenster(Some(AuswahlZustand::Weiche(
                        WeichenId::Gerade(id),
                        startwert,
                        hat_steuerung,
                    )))
                },
                AnyIdSteuerungSerialisiert::KurvenWeiche(id, startwert) => {
                    let hat_steuerung = startwert.is_some();
                    Nachricht::AuswahlFenster(Some(AuswahlZustand::KurvenWeiche(
                        id,
                        startwert,
                        hat_steuerung,
                    )))
                },
                AnyIdSteuerungSerialisiert::DreiwegeWeiche(id, startwert) => {
                    let hat_steuerung = startwert.is_some();
                    Nachricht::AuswahlFenster(Some(AuswahlZustand::DreiwegeWeiche(
                        id,
                        startwert,
                        hat_steuerung,
                    )))
                },
                AnyIdSteuerungSerialisiert::SKurvenWeiche(id, startwert) => {
                    let hat_steuerung = startwert.is_some();
                    Nachricht::AuswahlFenster(Some(AuswahlZustand::Weiche(
                        WeichenId::SKurve(id),
                        startwert,
                        hat_steuerung,
                    )))
                },
                AnyIdSteuerungSerialisiert::Kreuzung(id, startwert) => {
                    let hat_steuerung = startwert.is_some();
                    Nachricht::AuswahlFenster(Some(AuswahlZustand::Weiche(
                        WeichenId::Kreuzung(id),
                        startwert,
                        hat_steuerung,
                    )))
                },
            },
            GleiseNachricht::ZustandAktualisieren(nachricht) => {
                Nachricht::GleiseZustandAktualisieren(nachricht)
            },
        }
    }
}

impl From<Ereignis> for Nachricht {
    fn from(ereignis: Ereignis) -> Self {
        Nachricht::Modell(ereignis)
    }
}

impl From<Aktualisieren> for Nachricht {
    fn from(_value: Aktualisieren) -> Self {
        Nachricht::AsyncAktualisieren { gleise_neuzeichnen: true }
    }
}

impl From<streckenabschnitt::AnzeigeNachricht> for Nachricht {
    fn from(nachricht: streckenabschnitt::AnzeigeNachricht) -> Self {
        match nachricht {
            streckenabschnitt::AnzeigeNachricht::Festlegen(festlegen) => {
                Nachricht::StreckenabschnittFestlegen(festlegen)
            },
            streckenabschnitt::AnzeigeNachricht::ZeigeOverlay => {
                Nachricht::AuswahlFenster(Some(AuswahlZustand::Streckenabschnitt(None)))
            },
        }
    }
}

impl From<streckenabschnitt::AuswahlNachricht> for Nachricht {
    fn from(nachricht: streckenabschnitt::AuswahlNachricht) -> Self {
        use streckenabschnitt::AuswahlNachricht::{Hinzufügen, Lösche, Schließe, Wähle};
        match nachricht {
            Schließe => Nachricht::AuswahlFenster(None),
            Wähle(wahl) => Nachricht::WähleStreckenabschnitt(wahl),
            Hinzufügen(geschwindigkeit, name, farbe, output) => {
                Nachricht::HinzufügenStreckenabschnitt(geschwindigkeit, name, farbe, output)
            },
            Lösche(name) => Nachricht::LöscheStreckenabschnitt(name),
        }
    }
}

impl From<geschwindigkeit::AuswahlNachricht> for Nachricht {
    fn from(nachricht: geschwindigkeit::AuswahlNachricht) -> Self {
        use geschwindigkeit::AuswahlNachricht::{Hinzufügen, Löschen, Schließen};
        match nachricht {
            Schließen => Nachricht::AuswahlFenster(None),
            Hinzufügen(name, geschwindigkeit) => {
                Nachricht::HinzufügenGeschwindigkeit(name, geschwindigkeit)
            },
            Löschen(name) => Nachricht::LöscheGeschwindigkeit(name),
        }
    }
}
impl From<(kontakt::Nachricht, KontaktId)> for Nachricht {
    fn from((nachricht, weichen_id): (kontakt::Nachricht, KontaktId)) -> Self {
        use kontakt::Nachricht::{Festlegen, Schließen};
        match nachricht {
            Festlegen(steuerung) => Nachricht::AnschlüsseAnpassen(match weichen_id {
                KontaktId::Gerade(id) => AnyIdSteuerungSerialisiert::Gerade(id, steuerung),
                KontaktId::Kurve(id) => AnyIdSteuerungSerialisiert::Kurve(id, steuerung),
            }),
            Schließen => Nachricht::AuswahlFenster(None),
        }
    }
}

impl From<(WeicheNachricht, WeichenId)> for Nachricht {
    fn from((nachricht, weichen_id): (WeicheNachricht, WeichenId)) -> Self {
        use weiche::Nachricht::{Festlegen, Schließen};
        match nachricht {
            Festlegen(steuerung) => Nachricht::AnschlüsseAnpassen(match weichen_id {
                WeichenId::Gerade(id) => AnyIdSteuerungSerialisiert::Weiche(id, steuerung),
                WeichenId::SKurve(id) => AnyIdSteuerungSerialisiert::SKurvenWeiche(id, steuerung),
                WeichenId::Kreuzung(id) => AnyIdSteuerungSerialisiert::Kreuzung(id, steuerung),
            }),
            Schließen => Nachricht::AuswahlFenster(None),
        }
    }
}

impl From<(DreiwegeWeicheNachricht, GleisId<DreiwegeWeiche>)> for Nachricht {
    fn from((nachricht, gleis_id): (DreiwegeWeicheNachricht, GleisId<DreiwegeWeiche>)) -> Self {
        use weiche::Nachricht::{Festlegen, Schließen};
        match nachricht {
            Festlegen(steuerung) => Nachricht::AnschlüsseAnpassen(
                AnyIdSteuerungSerialisiert::DreiwegeWeiche(gleis_id, steuerung),
            ),
            Schließen => Nachricht::AuswahlFenster(None),
        }
    }
}

impl From<(KurvenWeicheNachricht, GleisId<KurvenWeiche>)> for Nachricht {
    fn from((nachricht, gleis_id): (KurvenWeicheNachricht, GleisId<KurvenWeiche>)) -> Self {
        use weiche::Nachricht::{Festlegen, Schließen};
        match nachricht {
            Festlegen(steuerung) => Nachricht::AnschlüsseAnpassen(
                AnyIdSteuerungSerialisiert::KurvenWeiche(gleis_id, steuerung),
            ),
            Schließen => Nachricht::AuswahlFenster(None),
        }
    }
}

impl From<lizenzen::Nachricht> for Nachricht {
    fn from(nachricht: lizenzen::Nachricht) -> Self {
        use lizenzen::Nachricht::Schließen;
        match nachricht {
            Schließen => Nachricht::AuswahlFenster(None),
        }
    }
}

impl Nachricht {
    /// Konvertiere eine Nachricht in ein [`Task`].
    pub(crate) fn als_task(self) -> Task<Nachricht> {
        Task::perform(async { identity(self) }, identity)
    }
}
