//! Methoden für die [update](iced::Application::update)-Methode des [`iced::Application`]-Traits.

use std::{
    convert::identity,
    time::{Duration, Instant},
};

use async_io::Timer;
use iced::Task;
use itertools::Itertools as _;
use zugkontrolle_anschluss::{OutputSerialisiert, polarität::Fließend};
use zugkontrolle_gleis::{
    id::{AnyDefinitionIdSteuerung, AnyId, AnyIdSteuerungSerialisiert, mit_any_id},
    steuerung::{
        geschwindigkeit::{self, GeschwindigkeitSerialisiert},
        plan::{AktionMitIds, Einstellungen},
        status::{GeschwindigkeitStatus, StreckenabschnittStatus},
        streckenabschnitt::{self, Streckenabschnitt, StreckenabschnittSerialisiert},
    },
};
use zugkontrolle_gleise::nachricht::ZustandAktualisieren;
use zugkontrolle_modell::{LadenFehlschlag, LadenSteuerung};
use zugkontrolle_typen::{farbe::Farbe, klick_quelle::KlickQuelle, skalar::Skalar, vektor::Vektor};
use zugkontrolle_widget::{auswahl::AuswahlZustand, bewegen::Bewegung, style::thema::Thema};

use crate::{MessageBox, Nachricht, Zugkontrolle};

#[cfg(test)]
mod test;

impl Nachricht {
    /// Gebe die Nachricht zurück, nachdem mindestens `dauer` vergangen ist.
    async fn nach_sleep(self, dauer: Duration) -> Self {
        let _ = Timer::after(dauer).await;
        self
    }

    /// Erzeuge ein [`Task`], dass die Nachricht nach erst weitergibt, wenn mindestens `dauer`
    /// vergangen ist.
    fn als_sleep_task(self, dauer: Duration) -> Task<Nachricht> {
        Task::perform(self.nach_sleep(dauer), identity)
    }
}

impl Zugkontrolle {
    /// Verarbeite ein Ereignis des Modell-Threads.
    pub(crate) fn modell_ereignis(&mut self, ereignis: zugkontrolle_modell::Ereignis) {
        match ereignis {
            zugkontrolle_modell::Ereignis::Fehler { titel, nachricht } => {
                self.aktualisiere_message_box(Some(MessageBox { titel, nachricht }));
            },
            ereignis @ (zugkontrolle_modell::Ereignis::Geändert(_)
            | zugkontrolle_modell::Ereignis::Status(_)
            | zugkontrolle_modell::Ereignis::AusführungBeendet {
                id: _,
                ergebnis: _,
            }) => {
                self.gleise.modell_ereignis(&ereignis);
            },
        }
    }

    /// Aktualisiere die angezeigte [`MessageBox`].
    ///
    /// Normalerweise für eine Fehlermeldung verwendet.
    pub fn aktualisiere_message_box(&mut self, message_box: Option<MessageBox>) {
        if let Some(MessageBox { titel, nachricht }) = &message_box {
            // TODO set log-level dynamically as an argument?
            log::info!("{titel}\n{nachricht}");
        }
        self.message_box = message_box;
    }

    /// Aktualisiere das angezeigte [Auswahl-Fenster](AuswahlZustand), z.B. zum anpassen der
    /// Anschlüsse eines Gleises.
    pub fn aktualisiere_auswahlzustand(&mut self, auswahl_zustand: Option<AuswahlZustand>) {
        self.auswahl_zustand = auswahl_zustand;
    }

    /// Sende eine Id-basierte Aktion an den Modell-Thread.
    pub fn modell_aktion_ausführen(&mut self, aktion: AktionMitIds) {
        let einstellungen = Einstellungen::from(self.gleise.zugtyp());
        let id = zugkontrolle_modell::AusführungsId(Self::nächste_ausführungs_id());
        let befehl = zugkontrolle_modell::Befehl::AktionAusführen { id, aktion, einstellungen };
        if let Err(fehler) = self.modell.try_send(befehl) {
            self.aktualisiere_message_box(Some(MessageBox {
                titel: "Aktion ausführen".to_owned(),
                nachricht: format!("Modell-Thread nicht erreichbar: {fehler:?}"),
            }));
        }
    }

    /// Erzeuge eine fortlaufende Kennung für eine neue Ausführung.
    fn nächste_ausführungs_id() -> u64 {
        use std::sync::atomic::{AtomicU64, Ordering};
        static NÄCHSTE_ID: AtomicU64 = AtomicU64::new(1);
        // wraps to 0 when the current value is u64::MAX
        NÄCHSTE_ID.fetch_add(1, Ordering::Relaxed)
    }

    /// Wähle den aktuellen [`Streckenabschnitt`].
    pub fn streckenabschnitt_wählen(
        &mut self,
        streckenabschnitt: Option<(streckenabschnitt::Name, Farbe)>,
    ) {
        self.streckenabschnitt_aktuell = streckenabschnitt;
    }

    /// Füge einen Streckenabschnitt hinzu oder passe ihn über den Modell-Thread an.
    pub fn streckenabschnitt_hinzufügen(
        &mut self,
        geschwindigkeit: Option<geschwindigkeit::Name>,
        name: &streckenabschnitt::Name,
        farbe: Farbe,
        anschluss_definition: OutputSerialisiert,
    ) -> Task<Nachricht> {
        let serialisiert = Streckenabschnitt::neu_serialisiert(farbe, anschluss_definition);
        let (empfänger, antwort) = zugkontrolle_modell::Antwort::neu();
        if let Err(fehler) =
            self.modell.try_send(zugkontrolle_modell::Befehl::StreckenabschnittHinzufügen {
                name: name.clone(),
                serialisiert: serialisiert.clone(),
                geschwindigkeit: geschwindigkeit.clone(),
                antwort,
            })
        {
            self.aktualisiere_message_box(Some(MessageBox {
                titel: format!("Streckenabschnitt {} hinzufügen", name.0),
                nachricht: format!("Modell-Thread nicht erreichbar: {fehler:?}"),
            }));
            return Task::none();
        }
        let name = name.clone();
        Task::perform(async move { empfänger.recv().await }, move |ergebnis| {
            let ergebnis = ergebnis
                .map_err(|fehler| format!("Antwort des Modell-Threads fehlgeschlagen: {fehler:?}"))
                .and_then(|ergebnis| ergebnis);
            Nachricht::StreckenabschnittHinzufügenAbgeschlossen {
                name,
                serialisiert,
                geschwindigkeit,
                ergebnis,
            }
        })
    }

    /// Übernehme einen Streckenabschnitt erst nach erfolgreicher Reservierung.
    pub fn streckenabschnitt_hinzufügen_abgeschlossen(
        &mut self,
        name: streckenabschnitt::Name,
        serialisiert: StreckenabschnittSerialisiert,
        geschwindigkeit: Option<geschwindigkeit::Name>,
        ergebnis: Result<zugkontrolle_modell::Status, String>,
    ) {
        match ergebnis {
            Ok(modell_status) => {
                let farbe = serialisiert.farbe();
                self.aktualisiere_auswahlzustand(Some(AuswahlZustand::Streckenabschnitt(Some((
                    name.clone(),
                    serialisiert.clone(),
                    geschwindigkeit.clone(),
                )))));
                let status = StreckenabschnittStatus::neu(serialisiert, Fließend::Gesperrt);
                self.streckenabschnitt_aktuell = Some((name.clone(), farbe));
                let name_text = name.0.clone();
                let ersetzt =
                    self.gleise.streckenabschnitt_hinzufügen(name, status, geschwindigkeit);
                self.gleise.modell_ereignis(&zugkontrolle_modell::Ereignis::Status(modell_status));
                if ersetzt.is_some() {
                    self.aktualisiere_message_box(Some(MessageBox {
                        titel: format!("Streckenabschnitt {name_text} anpassen"),
                        nachricht: format!("Streckenabschnitt {name_text} angepasst."),
                    }));
                }
            },
            Err(fehler) => self.aktualisiere_message_box(Some(MessageBox {
                titel: format!("Streckenabschnitt {} hinzufügen", name.0),
                nachricht: fehler,
            })),
        }
    }

    /// Entferne einen Streckenabschnitt im Modell und in der GUI-Kopie.
    pub fn streckenabschnitt_löschen(
        &mut self,
        name: &streckenabschnitt::Name,
    ) -> Task<Nachricht> {
        if self
            .streckenabschnitt_aktuell
            .as_ref()
            .is_some_and(|(aktuell_name, _farbe)| aktuell_name == name)
        {
            self.streckenabschnitt_aktuell = None;
        }
        if let Err(fehler) = self.gleise.streckenabschnitt_entfernen(name) {
            return Task::perform(async move { fehler }, |fehler| {
                Nachricht::MessageBox(Some(MessageBox {
                    titel: "Streckenabschnitt entfernen".to_owned(),
                    nachricht: format!("{fehler:?}"),
                }))
            });
        }
        let (empfänger, antwort) = zugkontrolle_modell::Antwort::neu();
        if let Err(fehler) =
            self.modell.try_send(zugkontrolle_modell::Befehl::StreckenabschnittEntfernen {
                name: name.clone(),
                antwort,
            })
        {
            return Task::perform(async move { fehler }, |fehler| {
                Nachricht::MessageBox(Some(MessageBox {
                    titel: "Streckenabschnitt entfernen".to_owned(),
                    nachricht: format!("Modell-Thread nicht erreichbar: {fehler:?}"),
                }))
            });
        }
        let titel = format!("Streckenabschnitt {} entfernen", name.0);
        Task::perform(async move { empfänger.recv().await }, move |ergebnis| match ergebnis {
            Ok(Ok(())) => Nachricht::AsyncAktualisieren { gleise_neuzeichnen: true },
            Ok(Err(fehler)) => Nachricht::MessageBox(Some(MessageBox { titel, nachricht: fehler })),
            Err(fehler) => Nachricht::MessageBox(Some(MessageBox {
                titel,
                nachricht: format!("Antwort des Modell-Threads fehlgeschlagen: {fehler:?}"),
            })),
        })
    }

    /// Ändere den [`Streckenabschnitt`] für ein Gleis zum aktuellen Streckenabschnitt,
    /// falls es nicht mit
    /// [`streckenabschnitt_festlegen`](Zugkontrolle::streckenabschnitt_festlegen) deaktiviert
    /// wurde.
    pub fn gleis_setzte_streckenabschnitt(&mut self, any_id: AnyId) {
        if self.streckenabschnitt_aktuell_festlegen
            && let Err(fehler) = self.gleise.setze_streckenabschnitt(
                any_id,
                self.streckenabschnitt_aktuell
                    .as_ref()
                    .map(|(streckenabschnitt_name, _farbe)| streckenabschnitt_name.clone()),
            )
        {
            self.aktualisiere_message_box(Some(MessageBox {
                titel: String::from("Gleis entfernt"),
                nachricht: format!(
                    "Versuch den Streckenabschnitt für ein entferntes Gleis zu setzen: {fehler:?}"
                ),
            }));
        }
    }

    /// Einstellen ob anklicken eines Gleises dessen [`Streckenabschnitt`] zum
    /// aktuellen Streckenabschnitt ändern soll.
    pub fn streckenabschnitt_festlegen(&mut self, festlegen: bool) {
        self.streckenabschnitt_aktuell_festlegen = festlegen;
    }

    /// Setze die Farbe des Speichern-Knopfes zurück.
    pub fn entferne_speichern_farbe(&mut self, nachricht_zeit: Instant) {
        if let Some((_gefärbt, färbe_zeit)) = self.speichern_gefärbt
            && nachricht_zeit == färbe_zeit
        {
            self.speichern_gefärbt = None;
        }
    }

    /// Beende die Bewegung des Pivot-Punktes.
    pub fn bewegung_beenden(&mut self) {
        self.bewegung = None;
    }

    /// Setze den Pivot-Punkt auf den (0,0) zurück.
    pub fn bewegung_zurücksetzen(&mut self) {
        self.gleise.setze_pivot(Vektor::null_vektor());
    }

    /// Erzwinge ein neuzeichnen des Canvas.
    pub fn gleise_neuzeichnen(&mut self) {
        self.gleise.erzwinge_neuzeichnen();
    }

    /// Setze das aktuelle Anzeige-[`Thema`].
    pub fn setze_thema(&mut self, thema: Thema) {
        self.thema = thema;
    }
}

/// Erzeuge die Bestätigung für die neue Steuerung eines Gleises.
fn gleis_steuerung_bestätigung(gleis: &AnyIdSteuerungSerialisiert) -> Option<MessageBox> {
    let art = match gleis {
        AnyIdSteuerungSerialisiert::Gerade(_, _) | AnyIdSteuerungSerialisiert::Kurve(_, _) => {
            "Kontakt"
        },
        AnyIdSteuerungSerialisiert::Weiche(_, _)
        | AnyIdSteuerungSerialisiert::DreiwegeWeiche(_, _)
        | AnyIdSteuerungSerialisiert::KurvenWeiche(_, _)
        | AnyIdSteuerungSerialisiert::SKurvenWeiche(_, _)
        | AnyIdSteuerungSerialisiert::Kreuzung(_, _) => "Weiche",
    };
    macro_rules! bestätigung {
        ($_id:expr, $steuerung:expr) => {
            $steuerung.as_ref().map(|steuerung| {
                let name = &steuerung.name.0;
                MessageBox {
                    titel: format!("{art} {name} anpassen"),
                    nachricht: format!("{art} {name} angepasst."),
                }
            })
        };
    }
    mit_any_id!({}, [AnyIdSteuerungSerialisiert => id, steuerung] gleis => bestätigung!())
}

impl Zugkontrolle {
    /// Füge ein neues Gleis an der gewünschten Höhe hinzu.
    pub fn gleis_hinzufügen(
        &mut self,
        definition_steuerung: AnyDefinitionIdSteuerung,
        klick_quelle: KlickQuelle,
        klick_höhe: Skalar,
    ) {
        let streckenabschnitt = self
            .streckenabschnitt_aktuell
            .as_ref()
            .map(|(streckenabschnitt_name, _farbe)| streckenabschnitt_name.clone());
        let winkel = self.gleise.winkel();
        if let Err(fehler) = self.gleise.hinzufügen_gehalten_bei_maus(
            definition_steuerung,
            klick_quelle,
            Vektor { x: Skalar(0.), y: klick_höhe }.rotiert(&winkel),
            streckenabschnitt,
            false,
        ) {
            self.aktualisiere_message_box(Some(MessageBox {
                titel: String::from("Fehler beim Gleis hinzufügen!"),
                nachricht: format!("{fehler:?}"),
            }));
        }
    }

    /// Passe eine Gleissteuerung über den Modell-Thread an.
    pub fn anschlüsse_anpassen(&mut self, gleis: AnyIdSteuerungSerialisiert) -> Task<Nachricht> {
        let (empfänger, antwort) = zugkontrolle_modell::Antwort::neu();
        if let Err(fehler) = self
            .modell
            .try_send(zugkontrolle_modell::Befehl::GleisSteuerung { gleis: gleis.clone(), antwort })
        {
            self.aktualisiere_message_box(Some(MessageBox {
                titel: "Anschlüsse anpassen!".to_owned(),
                nachricht: format!("Modell-Thread nicht erreichbar: {fehler:?}"),
            }));
            return Task::none();
        }
        Task::perform(async move { empfänger.recv().await }, move |ergebnis| {
            let ergebnis = ergebnis
                .map_err(|fehler| format!("Antwort des Modell-Threads fehlgeschlagen: {fehler:?}"))
                .and_then(|ergebnis| ergebnis);
            Nachricht::GleisSteuerungAbgeschlossen { gleis, ergebnis }
        })
    }

    /// Aktualisiere die GUI-Kopie nach erfolgreicher Reservierung im Modell.
    pub fn gleis_steuerung_abgeschlossen(
        &mut self,
        gleis: AnyIdSteuerungSerialisiert,
        ergebnis: Result<Option<zugkontrolle_modell::Status>, String>,
    ) {
        match ergebnis {
            Ok(status) => {
                let bestätigung = if matches!(self.gleise.hat_steuerung(gleis.id()), Ok(true)) {
                    gleis_steuerung_bestätigung(&gleis)
                } else {
                    None
                };
                if let Err(fehler) = self.gleise.steuerung_kopie_aktualisieren(gleis) {
                    self.aktualisiere_message_box(Some(MessageBox {
                        titel: "Gleis entfernt!".to_owned(),
                        nachricht: format!("Anschlüsse für entferntes Gleis: {fehler:?}"),
                    }));
                    return;
                }
                self.aktualisiere_auswahlzustand(None);
                if let Some(status) = status {
                    self.gleise.modell_ereignis(&zugkontrolle_modell::Ereignis::Status(status));
                }
                if let Some(bestätigung) = bestätigung {
                    self.aktualisiere_message_box(Some(bestätigung));
                }
            },
            Err(fehler) => self.aktualisiere_message_box(Some(MessageBox {
                titel: "Anschlüsse anpassen!".to_owned(),
                nachricht: fehler,
            })),
        }
    }
}

impl Zugkontrolle {
    /// Entferne eine Geschwindigkeit aus Modell und GUI-Kopie.
    pub fn geschwindigkeit_entfernen(&mut self, name: &geschwindigkeit::Name) -> Task<Nachricht> {
        if let Err(fehler) = self.gleise.geschwindigkeit_entfernen(name) {
            self.aktualisiere_message_box(Some(MessageBox {
                titel: String::from("Geschwindigkeit entfernen"),
                nachricht: format!("{fehler:?}"),
            }));
            return Task::none();
        }
        let (empfänger, antwort) = zugkontrolle_modell::Antwort::neu();
        if let Err(fehler) =
            self.modell.try_send(zugkontrolle_modell::Befehl::GeschwindigkeitEntfernen {
                name: name.clone(),
                antwort,
            })
        {
            self.aktualisiere_message_box(Some(MessageBox {
                titel: String::from("Geschwindigkeit entfernen"),
                nachricht: format!("Modell-Thread nicht erreichbar: {fehler:?}"),
            }));
            return Task::none();
        }
        let titel = format!("Geschwindigkeit {} entfernen", name.0);
        Task::perform(async move { empfänger.recv().await }, move |ergebnis| match ergebnis {
            Ok(Ok(())) => Nachricht::AsyncAktualisieren { gleise_neuzeichnen: true },
            Ok(Err(fehler)) => Nachricht::MessageBox(Some(MessageBox { titel, nachricht: fehler })),
            Err(fehler) => Nachricht::MessageBox(Some(MessageBox {
                titel,
                nachricht: format!("Antwort des Modell-Threads fehlgeschlagen: {fehler:?}"),
            })),
        })
    }
}

impl Zugkontrolle {
    /// Füge eine Geschwindigkeit hinzu oder passe sie im Modell an.
    pub fn geschwindigkeit_hinzufügen(
        &mut self,
        name: geschwindigkeit::Name,
        geschwindigkeit: GeschwindigkeitSerialisiert,
    ) -> Task<Nachricht> {
        let titel = format!("Geschwindigkeit {} hinzufügen", name.0);
        let (empfänger, antwort) = zugkontrolle_modell::Antwort::neu();
        if let Err(fehler) =
            self.modell.try_send(zugkontrolle_modell::Befehl::GeschwindigkeitHinzufügen {
                name: name.clone(),
                serialisiert: geschwindigkeit.clone(),
                antwort,
            })
        {
            self.aktualisiere_message_box(Some(MessageBox {
                titel,
                nachricht: format!("Modell-Thread nicht erreichbar: {fehler:?}"),
            }));
            return Task::none();
        }
        Task::perform(async move { empfänger.recv().await }, move |ergebnis| {
            let ergebnis = ergebnis
                .map_err(|fehler| format!("Antwort des Modell-Threads fehlgeschlagen: {fehler:?}"))
                .and_then(|ergebnis| ergebnis);
            Nachricht::GeschwindigkeitHinzufügenAbgeschlossen {
                name,
                serialisiert: geschwindigkeit,
                ergebnis,
            }
        })
    }

    /// Übernehme eine Geschwindigkeit erst nach erfolgreicher Reservierung.
    pub fn geschwindigkeit_hinzufügen_abgeschlossen(
        &mut self,
        name: geschwindigkeit::Name,
        serialisiert: GeschwindigkeitSerialisiert,
        ergebnis: Result<zugkontrolle_modell::Status, String>,
    ) {
        match ergebnis {
            Ok(modell_status) => {
                self.aktualisiere_auswahlzustand(Some(AuswahlZustand::Geschwindigkeit(Some((
                    name.clone(),
                    serialisiert.clone(),
                )))));
                let status = GeschwindigkeitStatus::neu(serialisiert, 0, None);
                let name_text = name.0.clone();
                let ersetzt = self.gleise.geschwindigkeit_hinzufügen(name, status);
                self.gleise.modell_ereignis(&zugkontrolle_modell::Ereignis::Status(modell_status));
                if let Some(bisher) = ersetzt {
                    self.aktualisiere_message_box(Some(MessageBox {
                        titel: format!("Geschwindigkeit {name_text} anpassen"),
                        nachricht: format!(
                            "Geschwindigkeit {name_text} angepasst: {}",
                            bisher.serialisiert
                        ),
                    }));
                }
            },
            Err(fehler) => self.aktualisiere_message_box(Some(MessageBox {
                titel: format!("Geschwindigkeit {} hinzufügen", name.0),
                nachricht: fehler,
            })),
        }
    }
}

impl Zugkontrolle {
    /// Beginne eine kontinuierliche Bewegung des Pivot-Punktes.
    pub fn bewegung_starten(&mut self, bewegung: Bewegung) -> Task<Nachricht> {
        self.bewegung = Some(bewegung);
        Nachricht::BewegungAusführen.als_sleep_task(Duration::from_millis(20))
    }

    /// Tick für eine Bewegung des Pivot-Punktes.
    pub fn bewegung_ausführen(&mut self) -> Option<Task<Nachricht>> {
        if let Some(bewegung) = self.bewegung {
            self.bewegung = Some(bewegung);
            self.gleise.bewege_pivot(
                #[expect(
                    clippy::arithmetic_side_effects,
                    reason = "Wie f32: Schlimmstenfalls wird ein NaN-Wert erzeugt"
                )]
                bewegung
                    .vektor(Skalar(1.) / self.gleise.skalierfaktor())
                    .rotiert(&(-self.gleise.pivot().winkel)),
            );
            Some(Nachricht::BewegungAusführen.als_sleep_task(Duration::from_millis(20)))
        } else {
            None
        }
    }
}

impl Zugkontrolle {
    /// Aktualisiere den Zustand des [Gleise]-Typs, ausgehend von Nachrichten aus seiner
    /// [`update`](Gleise::update)-Methode.
    pub fn gleise_zustand_aktualisieren(&mut self, nachricht: ZustandAktualisieren) {
        if let Err(fehler) = self.gleise.zustand_aktualisieren(nachricht) {
            self.aktualisiere_message_box(Some(MessageBox {
                titel: String::from("Interner Applikations-Fehler."),
                nachricht: format!("{fehler:?}"),
            }));
        }
    }
}

impl Zugkontrolle {
    /// Speicher den aktuellen Zustand in einer Datei.
    pub fn speichern(&mut self, pfad: String) -> Task<Nachricht> {
        let ergebnis = self.gleise.speichern(&pfad);
        let speicher_zeit = Instant::now();
        self.speichern_gefärbt = Some((ergebnis.is_ok(), speicher_zeit));
        if let Err(fehler) = ergebnis {
            self.aktualisiere_message_box(Some(MessageBox {
                titel: format!("Fehler beim Speichern in '{pfad}'."),
                nachricht: format!("{fehler:?}"),
            }));
        }
        self.aktueller_pfad = pfad;
        Nachricht::EntferneSpeichernFarbe(speicher_zeit).als_sleep_task(Duration::from_secs(2))
    }
}

impl Zugkontrolle {
    /// Lade einen neuen GUI-Zustand und übergebe die Hardware-Beschreibungen an das Modell.
    pub fn laden(&mut self, pfad: String) -> Task<Nachricht> {
        let lade_ergebnis = self.gleise.laden(&mut self.lager.write(), &pfad);
        self.streckenabschnitt_aktuell = None;
        self.aktueller_pfad.clone_from(&pfad);
        if let Err(fehler) = lade_ergebnis {
            self.aktualisiere_message_box(Some(MessageBox {
                titel: format!("Fehler beim Laden von '{pfad}'."),
                nachricht: format!("{fehler:?}"),
            }));
            return Task::none();
        }

        let daten = self.gleise.laden_daten();
        let (empfänger, antwort) = zugkontrolle_modell::Antwort::neu();
        if let Err(fehler) =
            self.modell.try_send(zugkontrolle_modell::Befehl::Laden { daten, antwort })
        {
            self.aktualisiere_message_box(Some(MessageBox {
                titel: format!("Fehler beim Laden von '{pfad}'."),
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

    /// Entferne eine nicht reservierbare Steuerung aus der GUI-Kopie.
    fn entferne_fehlgeschlagene_steuerung(&mut self, fehlschlag: &LadenFehlschlag) {
        let LadenFehlschlag { steuerung, meldung: _ } = fehlschlag;
        // Wurde die Steuerung zwischenzeitlich entfernt ist nichts mehr zu tun.
        match steuerung {
            LadenSteuerung::Geschwindigkeit(name) => {
                let _ = self.gleise.geschwindigkeit_entfernen(name);
            },
            LadenSteuerung::Streckenabschnitt(name) => {
                let _ = self.gleise.streckenabschnitt_entfernen(name);
            },
            LadenSteuerung::Gleis(id) => {
                let _ = self.gleise.steuerung_entfernen(id.clone());
            },
        }
        self.gleise.erzwinge_neuzeichnen();
    }

    /// Übernehme die vom Modell gemeldeten Statuswerte nach dem Laden.
    pub fn laden_abgeschlossen(
        &mut self,
        pfad: &str,
        ergebnis: Result<zugkontrolle_modell::LadenErgebnis, String>,
    ) {
        match ergebnis {
            Ok(ergebnis) => {
                for status in ergebnis.status {
                    self.gleise.modell_ereignis(&zugkontrolle_modell::Ereignis::Status(status));
                }
                if !ergebnis.fehler.is_empty() {
                    for fehlschlag in &ergebnis.fehler {
                        self.entferne_fehlgeschlagene_steuerung(fehlschlag);
                    }
                    self.aktualisiere_message_box(Some(MessageBox {
                        titel: format!("Fehler beim Laden von '{pfad}'."),
                        nachricht: ergebnis
                            .fehler
                            .into_iter()
                            .map(|fehlschlag| fehlschlag.meldung)
                            .join("\n"),
                    }));
                }
            },
            Err(fehler) => self.aktualisiere_message_box(Some(MessageBox {
                titel: format!("Fehler beim Laden von '{pfad}'."),
                nachricht: fehler,
            })),
        }
    }
}
