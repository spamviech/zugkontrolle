//! Wechsel des [`Zugtyps`](Zugtyp) zur Laufzeit.

use iced::{
    Element, Renderer, Task,
    widget::{Button, Row, Text},
};
use zugkontrolle_argumente::ZugtypArgument;
use zugkontrolle_gleis::zugtyp::Zugtyp;
use zugkontrolle_modell::LadenDaten;
use zugkontrolle_widget::{speichern_laden, style::thema::Thema};

use crate::{
    MessageBox, Zugkontrolle,
    nachricht::{Nachricht, NachrichtClone},
};

/// Nachrichten zum Wechseln des [`Zugtyps`](Zugtyp).
#[derive(Debug, Clone)]
pub enum ZugtypNachricht {
    /// Ein Zugtyp wurde ausgewählt.
    Wählen(ZugtypArgument),
    /// Behalte den aktuellen Zugtyp.
    Abbrechen,
    /// Wechsel den Zugtyp und entferne alles, ohne zu speichern.
    Leeren(ZugtypArgument),
    /// Zeige den Dialog zum Speichern vor dem Wechsel.
    Speichern(ZugtypArgument),
    /// Das Speichern vor dem Wechsel wurde abgebrochen.
    SpeichernAbgebrochen(ZugtypArgument),
    /// Ein Pfad zum Speichern vor dem Wechsel wurde gewählt.
    Gespeichert(ZugtypArgument, String),
}

/// Die eingebaute Definition für einen [`ZugtypArgument`].
fn definition(zugtyp: ZugtypArgument) -> &'static Zugtyp {
    match zugtyp {
        ZugtypArgument::Märklin => Zugtyp::märklin(),
        ZugtypArgument::Lego => Zugtyp::lego(),
    }
}

/// Der zu einem (möglicherweise geladenen) [`Zugtyp`] gehörende [`ZugtypArgument`].
pub(crate) fn zugtyp_argument(zugtyp: &Zugtyp) -> Option<ZugtypArgument> {
    [ZugtypArgument::Märklin, ZugtypArgument::Lego]
        .into_iter()
        .find(|argument| definition(*argument).name == zugtyp.name)
}

/// Die Abfrage, was beim Wechsel mit dem aktuellen Zustand passieren soll.
pub(crate) fn bestätigung<'t>(
    aktuell: &str,
    neu: ZugtypArgument,
) -> Element<'t, NachrichtClone, Thema, Renderer> {
    let knopf = |beschriftung: &'static str, nachricht| {
        Button::new(Text::new(beschriftung)).on_press(NachrichtClone::Zugtyp(nachricht))
    };
    let knöpfe = Row::new()
        .push(knopf("Speichern & leeren", ZugtypNachricht::Speichern(neu)))
        .push(knopf("Leeren ohne Speichern", ZugtypNachricht::Leeren(neu)))
        .push(knopf("Abbrechen", ZugtypNachricht::Abbrechen))
        .spacing(5);
    Element::new(
        iced_aw::Card::new(
            Text::new(format!("Zugtyp wechseln: {aktuell} → {neu}")),
            Text::new(
                "Gleise verschiedener Zugtypen passen nicht zusammen.\n\
                 Gleise, Geschwindigkeiten, Streckenabschnitte und Pläne werden entfernt.",
            ),
        )
        .foot(knöpfe)
        .on_close(NachrichtClone::Zugtyp(ZugtypNachricht::Abbrechen))
        .width(iced::Length::Fixed(500.)),
    )
}

impl Zugkontrolle {
    /// Verarbeite eine [`ZugtypNachricht`].
    pub(crate) fn zugtyp_nachricht(&mut self, nachricht: ZugtypNachricht) -> Task<Nachricht> {
        match nachricht {
            ZugtypNachricht::Wählen(neu) => {
                if zugtyp_argument(self.gleise.zugtyp()) == Some(neu) {
                    Task::none()
                } else if self.gleise.ist_leer() {
                    self.zugtyp_wechseln(neu)
                } else {
                    self.zugtyp_wechsel = Some(neu);
                    Task::none()
                }
            },
            ZugtypNachricht::Abbrechen => {
                self.zugtyp_wechsel = None;
                Task::none()
            },
            ZugtypNachricht::Leeren(neu) => self.zugtyp_wechseln(neu),
            ZugtypNachricht::Speichern(neu) => {
                self.zugtyp_wechsel = None;
                let dialog = speichern_laden::speichern_dialog(&self.aktueller_pfad);
                Task::perform(dialog.0, move |ergebnis| match ergebnis {
                    speichern_laden::Nachricht::Speichern(datei) => {
                        Nachricht::Zugtyp(ZugtypNachricht::Gespeichert(
                            neu,
                            datei.path().to_str().unwrap_or_default().to_owned(),
                        ))
                    },
                    speichern_laden::Nachricht::Laden(_)
                    | speichern_laden::Nachricht::Abgebrochen => {
                        Nachricht::Zugtyp(ZugtypNachricht::SpeichernAbgebrochen(neu))
                    },
                })
            },
            ZugtypNachricht::SpeichernAbgebrochen(neu) => {
                self.zugtyp_wechsel = Some(neu);
                Task::none()
            },
            ZugtypNachricht::Gespeichert(neu, pfad) => {
                let speichern = self.speichern(pfad);
                if matches!(self.speichern_gefärbt, Some((true, _zeit))) {
                    Task::batch([speichern, self.zugtyp_wechseln(neu)])
                } else {
                    self.zugtyp_wechsel = Some(neu);
                    speichern
                }
            },
        }
    }

    /// Wechsel den Zugtyp, entferne den aktuellen Zustand und gebe die Hardware frei.
    fn zugtyp_wechseln(&mut self, neu: ZugtypArgument) -> Task<Nachricht> {
        let zugtyp = definition(neu);
        let pfad = format!("{}.zug", zugtyp.name);
        self.gleise.setze_zugtyp(zugtyp.clone());
        self.zugtyp_wechsel = None;
        self.streckenabschnitt_aktuell = None;
        self.auswahl_zustand = None;
        self.aktueller_pfad.clone_from(&pfad);

        let (empfänger, antwort) = zugkontrolle_modell::Antwort::neu();
        let befehl = zugkontrolle_modell::Befehl::Laden { daten: LadenDaten::default(), antwort };
        if let Err(fehler) = self.modell.try_send(befehl) {
            self.aktualisiere_message_box(Some(MessageBox {
                titel: "Zugtyp wechseln".to_owned(),
                nachricht: format!("Modell-Thread nicht erreichbar: {fehler:?}"),
            }));
            return Task::none();
        }
        Task::perform(
            async move {
                empfänger.recv().await.map_err(|fehler| {
                    format!("Antwort des Modell-Threads fehlgeschlagen: {fehler:?}")
                })
            },
            move |ergebnis| Nachricht::LadenAbgeschlossen { pfad, ergebnis },
        )
    }
}
