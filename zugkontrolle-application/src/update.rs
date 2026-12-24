//! Methoden für die [update](iced::Application::update)-Methode des [`iced::Application`]-Traits.

use std::{
    convert::identity,
    fmt::{Debug, Write as _},
    thread,
    time::{Duration, Instant},
};

use async_io::Timer;
use iced::Task;
use log::error;
use nonempty::NonEmpty;
use zugkontrolle_anschluss::{
    OutputSerialisiert,
    de_serialisieren::{Anschlüsse, Ergebnis, Reserviere as _, Serialisiere as _},
    polarität::Fließend,
};
use zugkontrolle_gleis::{
    id::{AnyDefinitionIdSteuerung, AnyId, AnyIdSteuerungSerialisiert},
    steuerung::{
        geschwindigkeit::{self, GeschwindigkeitSerialisiert},
        plan::{Ausführen, Einstellungen},
        streckenabschnitt::{self, Streckenabschnitt},
    },
};
use zugkontrolle_gleise::{
    self, daten::SteuerungAktualisierenFehler, nachricht::ZustandAktualisieren,
};
use zugkontrolle_typen::{farbe::Farbe, klick_quelle::KlickQuelle, skalar::Skalar, vektor::Vektor};
use zugkontrolle_widget::{auswahl::AuswahlZustand, bewegen::Bewegung, style::thema::Thema};

use crate::{MessageBox, Nachricht, Zugkontrolle};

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

    /// Führe eine Aktion aus.
    pub fn aktion_ausführen<Aktion: Ausführen + Debug>(&mut self, mut aktion: Aktion)
    where
        <Aktion as Ausführen>::Fehler: Debug,
    {
        let einstellungen = Einstellungen::from(self.gleise.zugtyp());
        if let Err(fehler) = aktion.ausführen(einstellungen) {
            self.aktualisiere_message_box(Some(MessageBox {
                titel: format!("{aktion:?}"),
                nachricht: format!("{fehler:?}"),
            }));
        }
    }

    /// Führe eine Aktion asynchron aus, ohne auf das Ergebnis zu warten.
    pub fn async_aktion_ausführen<Aktion: Ausführen + Debug + Send>(
        &mut self,
        mut aktion: Aktion,
        aktualisieren: Option<Nachricht>,
    ) {
        let join_handle =
            aktion.async_ausführen(Einstellungen::from(self.gleise.zugtyp()), self.sender.clone());
        if let Some(aktualisieren) = aktualisieren {
            let sender = self.sender.clone();
            let _join_handle = thread::spawn(move || {
                // Warte darauf, dass die Aktion beendet wurde
                let _panic = join_handle.join();
                // Initialisiere ein Update des Widgets.
                let _ = sender.send(aktualisieren);
            });
        }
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
        self.aktualisiere_auswahlzustand(Some(AuswahlZustand::Streckenabschnitt(Some((
            name.clone(),
            serialisiert.clone(),
            geschwindigkeit.clone(),
        )))));
        let status = zugkontrolle_gleis::steuerung::status::StreckenabschnittStatus::neu(
            serialisiert.clone(),
            Fließend::Gesperrt,
        );
        self.streckenabschnitt_aktuell = Some((name.clone(), farbe));
        let _ersetzt = self.gleise.streckenabschnitt_hinzufügen(
            name.clone(),
            status,
            geschwindigkeit.clone(),
        );

        let (empfänger, antwort) = zugkontrolle_modell::Antwort::neu();
        if let Err(fehler) =
            self.modell.try_send(zugkontrolle_modell::Befehl::StreckenabschnittHinzufügen {
                name: name.clone(),
                serialisiert,
                geschwindigkeit,
                antwort,
            })
        {
            self.aktualisiere_message_box(Some(MessageBox {
                titel: format!("Streckenabschnitt {} hinzufügen", name.0),
                nachricht: format!("Modell-Thread nicht erreichbar: {fehler:?}"),
            }));
            return Task::none();
        }
        let titel = format!("Streckenabschnitt {} hinzufügen", name.0);
        Task::perform(empfänger.recv(), move |antwort| match antwort {
            Ok(Ok(status)) => Nachricht::Modell(zugkontrolle_modell::Ereignis::Status(status)),
            Ok(Err(fehler)) => Nachricht::MessageBox(Some(MessageBox { titel, nachricht: fehler })),
            Err(fehler) => Nachricht::MessageBox(Some(MessageBox {
                titel,
                nachricht: format!("Antwort des Modell-Threads fehlgeschlagen: {fehler:?}"),
            })),
        })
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
        Task::perform(empfänger.recv(), move |antwort| match antwort {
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

    /// Passe die Anschlüsse für ein Gleis an.
    pub fn anschlüsse_anpassen(&mut self, anschlüsse_anpassen: AnyIdSteuerungSerialisiert) {
        use SteuerungAktualisierenFehler::{GleisNichtGefunden, Reservieren};
        let mut fehlermeldung = None;
        let mut auswahlzustand_verstecken = false;
        match self.gleise.anschlüsse_anpassen(&mut self.lager.write(), anschlüsse_anpassen) {
            Ok(()) => {
                auswahlzustand_verstecken = true;
            },
            Err(aktualisieren_fehler) => match *aktualisieren_fehler {
                Reservieren { fehler: NonEmpty { head, tail }, wiederherstellen_fehler } => {
                    let titel = "Anschlüsse anpassen!".to_owned();
                    let mut nachricht = format!("{head}\n");
                    for fehler in tail {
                        writeln!(nachricht, "- {fehler}")
                            .expect("write! auf einem String fehlgeschlagen!");
                    }
                    if let Some((w_fehler, anschlüsse)) = wiederherstellen_fehler {
                        writeln!(nachricht, "\nFehler beim wiederherstellen der Anschlüsse:")
                            .expect("write! auf einem String fehlgeschlagen!");
                        for fehler in w_fehler {
                            writeln!(nachricht, "- {fehler}")
                                .expect("write! auf einem String fehlgeschlagen!");
                        }
                        write!(nachricht, "{anschlüsse}")
                            .expect("write! auf einem String fehlgeschlagen!");
                    }
                    fehlermeldung = Some((titel, nachricht));
                },
                GleisNichtGefunden(id) => {
                    fehlermeldung = Some((
                        "Gleis entfernt!".to_owned(),
                        format!("Anschlüsse anpassen für ein entferntes Gleis: {id:?}"),
                    ));
                },
                SteuerungAktualisierenFehler::ReservierenWarnung(NonEmpty { head, tail }) => {
                    auswahlzustand_verstecken = true;
                    let titel = "Anschlüsse anpassen!".to_owned();
                    let mut nachricht = format!("{head}\n");
                    for fehler in tail {
                        writeln!(nachricht, "- {fehler}")
                            .expect("write! auf einem String fehlgeschlagen!");
                    }
                    fehlermeldung = Some((titel, nachricht));
                },
            },
        }
        if let Some((titel, nachricht)) = fehlermeldung {
            self.aktualisiere_message_box(Some(MessageBox { titel, nachricht }));
        }
        if auswahlzustand_verstecken {
            self.aktualisiere_auswahlzustand(None);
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
        Task::perform(empfänger.recv(), move |antwort| match antwort {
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
        self.aktualisiere_auswahlzustand(Some(AuswahlZustand::Geschwindigkeit(Some((
            name.clone(),
            geschwindigkeit.clone(),
        )))));
        let status = zugkontrolle_gleis::steuerung::status::GeschwindigkeitStatus::neu(
            geschwindigkeit.clone(),
            0,
            None,
        );
        let _ersetzt = self.gleise.geschwindigkeit_hinzufügen(name.clone(), status);
        let (empfänger, antwort) = zugkontrolle_modell::Antwort::neu();
        if let Err(fehler) =
            self.modell.try_send(zugkontrolle_modell::Befehl::GeschwindigkeitHinzufügen {
                name: name.clone(),
                serialisiert: geschwindigkeit,
                antwort,
            })
        {
            self.aktualisiere_message_box(Some(MessageBox {
                titel: format!("Geschwindigkeit {} hinzufügen", name.0),
                nachricht: format!("Modell-Thread nicht erreichbar: {fehler:?}"),
            }));
            return Task::none();
        }
        let titel = format!("Geschwindigkeit {} hinzufügen", name.0);
        Task::perform(empfänger.recv(), move |antwort| match antwort {
            Ok(Ok(status)) => Nachricht::Modell(zugkontrolle_modell::Ereignis::Status(status)),
            Ok(Err(fehler)) => Nachricht::MessageBox(Some(MessageBox { titel, nachricht: fehler })),
            Err(fehler) => Nachricht::MessageBox(Some(MessageBox {
                titel,
                nachricht: format!("Antwort des Modell-Threads fehlgeschlagen: {fehler:?}"),
            })),
        })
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
        self.aktueller_pfad = pfad.clone();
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

    /// Übernehme die vom Modell gemeldeten Statuswerte nach dem Laden.
    pub fn laden_abgeschlossen(
        &mut self,
        pfad: String,
        ergebnis: Result<zugkontrolle_modell::LadenErgebnis, String>,
    ) {
        match ergebnis {
            Ok(ergebnis) => {
                for status in ergebnis.status {
                    self.gleise.modell_ereignis(zugkontrolle_modell::Ereignis::Status(status));
                }
                if !ergebnis.fehler.is_empty() {
                    self.aktualisiere_message_box(Some(MessageBox {
                        titel: format!("Fehler beim Laden von '{pfad}'."),
                        nachricht: ergebnis.fehler.join("\n"),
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
