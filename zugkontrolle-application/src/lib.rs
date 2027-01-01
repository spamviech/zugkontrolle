//! [`Application`](iced::Application) für die Gleis-Anzeige.

use std::{fmt::Debug, sync::Arc, time::Instant};

use flexi_logger::FlexiLoggerError;
use iced::{Element, Renderer, Settings, Size, Subscription, Task, window};
use iced_futures::subscription;
use parking_lot::RwLock;
use smol::channel;
use zugkontrolle_anschluss::{InitFehler, Lager};
use zugkontrolle_argumente::{Argumente, I2cSettings, ZugtypArgument};
use zugkontrolle_gleis::steuerung::{
    plan::AktionEnum, streckenabschnitt::Name as StreckenabschnittName,
};
use zugkontrolle_gleis::zugtyp::Zugtyp;
use zugkontrolle_gleise::Gleise;
use zugkontrolle_modell::{Modell, ModellHandle};
use zugkontrolle_typen::{canvas::Position, farbe::Farbe, vektor::Vektor};
use zugkontrolle_widget::{
    auswahl::AuswahlZustand,
    bewegen::{self, Bewegen, Bewegung},
    drehen::Drehen,
    fonts, speichern_laden,
    style::{self, thema::Thema},
};

use crate::{empfänger::Empfänger, icon::icon, nachricht::Nachricht};

#[path = "empfänger.rs"]
pub mod empfänger;
pub mod icon;
pub mod nachricht;
pub mod update;
pub mod view;
pub mod zugtyp_wechsel;

/// Anzeige einer Meldung.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct MessageBox {
    /// Titel der [`MessageBox`].
    titel: String,
    /// Nachricht der [`MessageBox`].
    nachricht: String,
}

/// Die Anwendung inklusive des GUI.
#[derive(Debug)]
pub struct Zugkontrolle {
    /// Alle Gleise, Streckenabschnitte, und Geschwindigkeiten.
    gleise: Gleise<Nachricht>,
    /// Modell-Thread, der sämtliche Hardware-Geräte besitzt.
    modell: ModellHandle,
    /// Noch verfügbare Anschlüsse für den bestandskompatiblen Ladepfad.
    lager: Arc<RwLock<Lager>>,
    /// Der Stil für verwendete [`Scrollable-Widgets`](iced::widget::Scrollable).
    scrollable_style: style::sammlung::Sammlung,
    /// Aktivierte [`I2C-Busse`](crate::anschluss::pcf8574::I2cBus).
    i2c_settings: I2cSettings,
    /// Der aktuell aktivierte Streckenabschnitt.
    streckenabschnitt_aktuell: Option<(StreckenabschnittName, Farbe)>,
    /// Führt das anklicken eines Gleises zum setzen des
    /// [`Streckenabschnittes`](crate::steuerung::streckenabschnitt::Streckenabschnitt)?
    streckenabschnitt_aktuell_festlegen: bool,
    /// Zustand für Anzeigen des Widgets für die Positions-Steuerung des [`Gleise`]-canvas.
    bewegen: Bewegen,
    /// Zustand für Anzeigen des Widgets für die Rotation-Steuerung des [`Gleise`]-canvas.
    drehen: Drehen,
    /// Das aktuelle Anzeige-[`Thema`].
    thema: Thema,
    /// Der initiale Pfad des SpeichernLaden-Widgets.
    aktueller_pfad: String,
    /// Zeigt der Speichern-Knopf aktuell an, dass er gedrückt wurde.
    speichern_gefärbt: Option<(bool, Instant)>,
    /// Wie wird der [`Gleise`]-Canvas aktuell bewegt.
    bewegung: Option<Bewegung>,
    /// Der aktuelle Zustand des [`Auswahl-Widgets`](AuswahlZustand).
    auswahl_zustand: Option<AuswahlZustand>,
    /// Der aktuelle Zustand des [`Mitteilungs-Widgets`](MessageBox).
    message_box: Option<MessageBox>,
    /// Gewünschter Zugtyp, solange das Entfernen des aktuellen Zustands noch bestätigt werden
    /// muss.
    zugtyp_wechsel: Option<ZugtypArgument>,
    /// Empfänger für asynchrone [Nachrichten](Nachricht), die über einen [`Kanal`](channel)
    /// gesendet werden.
    empfänger: Empfänger<Nachricht>,
}

/// Bei der [`Ausführung`](ausführen) potentiell auftretende Fehler.
#[derive(Debug, zugkontrolle_macros::From)]
pub enum Fehler {
    /// Ein Fehler beim anzeigen des GUIs.
    Iced(iced::Error),
    /// Ein Fehler beim starten des Loggers.
    FlexiLogger(FlexiLoggerError),
    /// Ein Fehler beim Initialisieren der Pins und I2C-Busse.
    Anschluss(InitFehler),
}

/// Wandle das Ergebnis des Dateidialogs in eine Anwendungsnachricht um.
fn datei_dialog_task(dialog: speichern_laden::ZeigeDateiDialog) -> Task<Nachricht> {
    Task::perform(dialog.0, |nachricht| match nachricht {
        speichern_laden::Nachricht::Speichern(file_handle) => {
            Nachricht::Speichern(file_handle.path().to_str().unwrap_or_default().to_owned())
        },
        speichern_laden::Nachricht::Laden(file_handle) => {
            Nachricht::Laden(file_handle.path().to_str().unwrap_or_default().to_owned())
        },
        speichern_laden::Nachricht::Abgebrochen => {
            Nachricht::AsyncAktualisieren { gleise_neuzeichnen: false }
        },
    })
}

impl Zugkontrolle {
    /// Erzeuge eine [`iced::Application`], konfiguriert für die [`Zugkontrolle`]-Logik.
    pub fn application(
        argumente: Argumente,
        lager: Arc<RwLock<Lager>>,
        zugtyp: &Zugtyp,
    ) -> iced::Application<impl iced::Program<State = Self, Message = Nachricht, Theme = Thema>>
    {
        iced::application(
            move || Zugkontrolle::new(argumente.clone(), Arc::clone(&lager), zugtyp.clone()),
            Zugkontrolle::update,
            Zugkontrolle::view,
        )
        .title(Zugkontrolle::title)
        .theme(Zugkontrolle::theme)
        .subscription(Zugkontrolle::subscription)
        .settings(Settings {
            default_font: fonts::REGULAR,
            fonts: fonts::benötigte_font_bytes(),
            ..Settings::default()
        })
        .window(window::Settings {
            size: Size { width: 800., height: 480. },
            icon: icon(),
            ..window::Settings::default()
        })
        .centered()
    }

    /// Initializes the [`Application`] with the flags provided to
    /// [`run`] as part of the [`Settings`].
    ///
    /// Here is where you should return the initial state of your app.
    ///
    /// Additionally, you can return a [`Command`] if you need to perform some
    /// async action in the background on startup. This is useful if you want to
    /// load state from a file, perform an initial HTTP request, etc.
    ///
    /// [`run`]: Self::run
    pub fn new(
        argumente: Argumente,
        lager: Arc<RwLock<Lager>>,
        zugtyp: Zugtyp,
    ) -> (Self, Task<Nachricht>) {
        let Argumente {
            pfad,
            modus,
            thema,
            zoom,
            x,
            y,
            winkel,
            i2c_settings,
            zugtyp: _,
            verbose: _,
            log_datei: _,
        } = argumente;

        let lade_zustand: Task<Nachricht>;
        let initialer_pfad: String;
        if let Some(pfad) = pfad {
            lade_zustand = Nachricht::Laden(pfad.clone()).als_task();
            initialer_pfad = pfad.clone();
        } else {
            lade_zustand = Task::none();
            initialer_pfad = {
                let mut standard_pfad = zugtyp.name.clone();
                standard_pfad.push_str(".zug");
                standard_pfad
            };
        }

        let (sender, receiver) = channel::unbounded();

        let gleise = Gleise::neu(
            zugtyp.clone(),
            modus.into(),
            Position { punkt: Vektor { x, y }, winkel },
            zoom,
            sender.clone(),
        );

        let modell = Modell::starten(Arc::clone(&lager), zugtyp, sender);

        let zugkontrolle = Zugkontrolle {
            gleise,
            modell,
            lager,
            scrollable_style: style::sammlung::Sammlung::neu(10.),
            i2c_settings,
            streckenabschnitt_aktuell: None,
            streckenabschnitt_aktuell_festlegen: false,
            bewegen: Bewegen::neu(),
            drehen: Drehen::neu(),
            thema: thema.into(),
            aktueller_pfad: initialer_pfad,
            speichern_gefärbt: None,
            bewegung: None,
            auswahl_zustand: None,
            message_box: None,
            zugtyp_wechsel: None,
            empfänger: Empfänger::neu(receiver, ()),
        };

        (zugkontrolle, lade_zustand)
    }

    /// Returns the current title of the [`Application`].
    ///
    /// This title can be dynamic! The runtime will automatically update the
    /// title of your application when necessary.
    pub fn title(&self) -> String {
        format!("Zugkontrolle {}", env!("zugkontrolle_version"))
    }

    /// Handles a __message__ and updates the state of the [`Application`].
    ///
    /// This is where you define your __update logic__. All the __messages__,
    /// produced by either user interactions or commands, will be handled by
    /// this method.
    ///
    /// Any [`Command`] returned will be executed immediately in the background.
    pub fn update(&mut self, message: Nachricht) -> Task<Nachricht> {
        let mut command = Task::none();

        match message {
            Nachricht::Gleis { definition_steuerung, klick_quelle, klick_höhe } => {
                self.gleis_hinzufügen(definition_steuerung, klick_quelle, klick_höhe);
            },
            Nachricht::Modus(modus) => self.gleise.moduswechsel(modus),
            Nachricht::Zugtyp(nachricht) => command = self.zugtyp_nachricht(nachricht),
            Nachricht::Bewegen(bewegen::Nachricht::StarteBewegung(bewegung)) => {
                command = self.bewegung_starten(bewegung);
            },
            Nachricht::Bewegen(bewegen::Nachricht::BeendeBewegung) => self.bewegung_beenden(),
            Nachricht::Bewegen(bewegen::Nachricht::Zurücksetzen) => self.bewegung_zurücksetzen(),
            Nachricht::BewegungAusführen => {
                if let Some(cmd) = self.bewegung_ausführen() {
                    command = cmd;
                }
            },
            Nachricht::Position(position) => self.gleise.setze_pivot(position),
            Nachricht::Winkel(winkel) => self.gleise.setze_winkel(winkel),
            Nachricht::Skalieren(skalieren) => self.gleise.setze_skalierfaktor(skalieren),
            Nachricht::WähleStreckenabschnitt(aktuell) => self.streckenabschnitt_wählen(aktuell),
            Nachricht::HinzufügenStreckenabschnitt(
                geschwindigkeit,
                name,
                farbe,
                anschluss_definition,
            ) => {
                command = self.streckenabschnitt_hinzufügen(
                    geschwindigkeit,
                    &name,
                    farbe,
                    anschluss_definition,
                );
            },
            Nachricht::StreckenabschnittHinzufügenAbgeschlossen {
                name,
                serialisiert,
                geschwindigkeit,
                ergebnis,
            } => self.streckenabschnitt_hinzufügen_abgeschlossen(
                name,
                serialisiert,
                geschwindigkeit,
                ergebnis,
            ),
            Nachricht::LöscheStreckenabschnitt(streckenabschnitt_name) => {
                command = self.streckenabschnitt_löschen(&streckenabschnitt_name);
            },
            Nachricht::SetzeStreckenabschnitt(id) => self.gleis_setzte_streckenabschnitt(id),
            Nachricht::StreckenabschnittFestlegen(festlegen) => {
                self.streckenabschnitt_festlegen(festlegen);
            },
            Nachricht::ZeigeDateiDialog(dialog) => command = datei_dialog_task(dialog),
            Nachricht::Speichern(pfad) => command = self.speichern(pfad),
            Nachricht::EntferneSpeichernFarbe(zeit) => self.entferne_speichern_farbe(zeit),
            Nachricht::Laden(pfad) => command = self.laden(pfad),
            Nachricht::LadenAbgeschlossen { pfad, ergebnis } => {
                self.laden_abgeschlossen(&pfad, ergebnis);
            },
            Nachricht::AktionGeschwindigkeit(aktion) => {
                self.modell_aktion_ausführen(AktionEnum::Geschwindigkeit(aktion));
            },
            Nachricht::HinzufügenGeschwindigkeit(name, geschwindigkeit_save) => {
                command = self.geschwindigkeit_hinzufügen(name, geschwindigkeit_save);
            },
            Nachricht::GeschwindigkeitHinzufügenAbgeschlossen { name, serialisiert, ergebnis } => {
                self.geschwindigkeit_hinzufügen_abgeschlossen(name, serialisiert, ergebnis);
            },
            Nachricht::LöscheGeschwindigkeit(name) => {
                command = self.geschwindigkeit_entfernen(&name);
            },
            Nachricht::AnschlüsseAnpassen(anschlüsse_anpassen) => {
                command = self.anschlüsse_anpassen(anschlüsse_anpassen);
            },
            Nachricht::GleisSteuerungAbgeschlossen { gleis, ergebnis } => {
                self.gleis_steuerung_abgeschlossen(gleis, ergebnis);
            },
            Nachricht::StreckenabschnittUmschalten(aktion) => {
                self.modell_aktion_ausführen(AktionEnum::Streckenabschnitt(aktion));
            },
            Nachricht::WeicheSchalten(aktion) => {
                self.modell_aktion_ausführen(AktionEnum::Schalten(aktion));
            },
            Nachricht::GleiseZustandAktualisieren(nachricht) => {
                self.gleise_zustand_aktualisieren(nachricht);
            },
            Nachricht::Modell(ereignis) => self.modell_ereignis(ereignis),
            Nachricht::Thema(thema) => self.setze_thema(thema),
            Nachricht::AuswahlFenster(auswahl_zustand) => {
                self.aktualisiere_auswahlzustand(auswahl_zustand);
            },
            Nachricht::MessageBox(message_box) => self.aktualisiere_message_box(message_box),
            Nachricht::AsyncAktualisieren { gleise_neuzeichnen } => {
                if gleise_neuzeichnen {
                    self.gleise_neuzeichnen();
                }
            },
        }

        command
    }

    /// Returns the widgets to display in the [`Application`].
    ///
    /// These widgets can produce __messages__ based on user interaction.
    pub fn view(&self) -> Element<'_, Nachricht, Thema, Renderer> {
        self.view_impl()
    }

    /// Returns the current [`Theme`] of the [`Application`].
    ///
    /// [`Theme`]: Self::Theme
    pub fn theme(&self) -> Thema {
        self.thema
    }

    /// Returns the event [`Subscription`] for the current state of the
    /// application.
    ///
    /// A [`Subscription`] will be kept alive as long as you keep returning it,
    /// and the __messages__ produced will be handled by
    /// [`update`](#tymethod.update).
    ///
    /// By default, this method returns an empty [`Subscription`].
    pub fn subscription(&self) -> Subscription<Nachricht> {
        subscription::from_recipe(self.empfänger.clone())
    }
}
