//! Verwalten und Anzeige der Gleis-Definitionen auf einem [`Canvas`](iced::widget::canvas::Canvas).

use std::{collections::HashMap, fmt::Debug, io, mem, time::Instant};

use bincode_next::error::EncodeError;
use iced::{
    Rectangle, Renderer,
    mouse::{self, Cursor},
    widget::{
        Action,
        canvas::{Event, Geometry, Program},
    },
};
use nonempty::NonEmpty;
use smol::channel::Sender;
use zugkontrolle_argumente::ModusArgument;
use zugkontrolle_gleis::{
    steuerung::{
        aktualisieren::Aktualisieren,
        geschwindigkeit,
        status::{GeschwindigkeitStatus, StreckenabschnittStatus},
        streckenabschnitt,
    },
    zugtyp::Zugtyp,
};
use zugkontrolle_modell::{
    Ereignis, LadenDaten,
    zustand::{Anlage, GeschwindigkeitEntferntFehler, StreckenabschnittEntferntFehler},
};
use zugkontrolle_typen::{
    canvas::{Cache, Position},
    klick_quelle::KlickQuelle,
    mm::Spurweite,
    skalar::Skalar,
    vektor::Vektor,
    winkel::Winkel,
};

use crate::{
    nachricht::{Gehalten, Nachricht},
    util::berechne_canvas_position,
};

pub mod daten;
pub mod draw;
#[path = "hinzufügen_entfernen.rs"]
pub mod hinzufügen_entfernen;
pub mod knopf;
pub mod nachricht;
pub mod update;
pub(crate) mod util;

#[zugkontrolle_macros::erstelle_enum(pub, Modus)]
/// Aktueller Modus von [`Gleise`].
#[derive(Debug)]
enum ModusDaten {
    /// Im Bauen-Modus können Gleise hinzugefügt, bewegt, angepasst und bewegt werden.
    Bauen {
        /// Alle aktuell gehaltenen Gleise.
        gehalten: HashMap<KlickQuelle, Gehalten>,
        /// Der letzte verarbeitete Klick. Wird zum Erkennen von Doppel-Klicks verwendet.
        letzter_klick: Option<(KlickQuelle, Instant)>,
    },
    /// Im Fahren-Modus werden die mit den Gleisen assoziierten Aktionen durchgeführt.
    Fahren,
}

impl ModusDaten {
    /// Erzeuge neue [`ModusDaten`] für den gewünschten [`Modus`].
    #[must_use]
    fn neu(modus: Modus) -> Self {
        match modus {
            Modus::Bauen => ModusDaten::Bauen { gehalten: HashMap::new(), letzter_klick: None },
            Modus::Fahren => ModusDaten::Fahren,
        }
    }
}

impl From<ModusArgument> for Modus {
    fn from(value: ModusArgument) -> Self {
        match value {
            ModusArgument::Bauen => Modus::Bauen,
            ModusArgument::Fahren => Modus::Fahren,
        }
    }
}

/// Verwalten und Anzeige aller Gleise.
#[derive(zugkontrolle_macros::Debug)]
pub struct Gleise<AktualisierenNachricht> {
    /// Der [`Cache`] für die Canvas-Anzeige aller Gleise.
    canvas: Cache,
    /// Der Pivot-Punkt wird links oben auf dem Canvas angezeigt.
    pivot: Position,
    /// Wie groß werden die Gleise angezeigt.
    skalieren: Skalar,
    /// Alle Gleise, Streckenabschnitte, Geschwindigkeiten, Pläne, sowie der verwendete Zugtyp.
    zustand: Anlage,
    /// Die letzte bekannte Position des Mauszeigers.
    letzte_maus_position: Vektor,
    /// Die letzte bekannte Größe des Canvas.
    letzte_canvas_größe: Vektor,
    /// Der aktuelle Modus und zugehörige Zustandsdaten.
    modus: ModusDaten,
    /// Sender zum schicken einer `AktualisierenNachricht`.
    /// Zwinge `iced` dazu, die `draw`-Methode erneut aufzurufen,
    /// z.B. nach asynchronen Zustandsänderungen.
    sender: Sender<AktualisierenNachricht>,
}

impl<AktualisierenNachricht> Gleise<AktualisierenNachricht> {
    /// Erstelle ein neues, leeres [`Gleise`]-struct.
    #[must_use]
    /// Der Nachrichtenkanal sollte unbegrenzt sein, da Aktualisierungen nicht blockierend gesendet
    /// werden.
    pub fn neu(
        zugtyp: Zugtyp,
        modus: Modus,
        pivot: Position,
        skalieren: Skalar,
        sender: Sender<AktualisierenNachricht>,
    ) -> Self {
        Gleise {
            canvas: Cache::neu(),
            pivot,
            skalieren,
            zustand: Anlage::neu(zugtyp),
            letzte_maus_position: Vektor::null_vektor(),
            letzte_canvas_größe: Vektor::null_vektor(),
            modus: ModusDaten::neu(modus),
            sender,
        }
    }

    /// Erzeuge die Hardware-Beschreibungen des aktuellen GUI-Zustands für den Modell-Thread.
    #[must_use]
    pub fn laden_daten(&self) -> LadenDaten {
        self.zustand.laden_daten()
    }

    /// Verarbeite ein Ereignis aus dem Modell-Thread und erzwinge nötiges Neuzeichnen.
    pub fn modell_ereignis(&mut self, ereignis: &Ereignis) {
        match ereignis {
            Ereignis::Status(_) => self.zustand.modell_status(ereignis),
            Ereignis::Geändert(änderung) => {
                if let Err(fehler) = self.zustand.anwenden(änderung.clone()) {
                    log::error!(
                        "Modelländerung konnte nicht auf die GUI-Kopie angewendet werden: {fehler}"
                    );
                }
            },
            Ereignis::Fehler { titel: _, nachricht: _ }
            | Ereignis::AusführungBeendet { id: _, ergebnis: _ } => {},
        }
        self.erzwinge_neuzeichnen();
    }

    /// Erzwinge ein neuzeichnen des Canvas.
    pub fn erzwinge_neuzeichnen(&mut self) {
        self.canvas.leeren();
    }

    /// Aktueller Modus.
    pub fn modus(&self) -> Modus {
        match self.modus {
            ModusDaten::Bauen { gehalten: _, letzter_klick: _ } => Modus::Bauen,
            ModusDaten::Fahren => Modus::Fahren,
        }
    }

    /// Wechsel den aktuellen Modus zu `modus`.
    pub fn moduswechsel(&mut self, modus: Modus) {
        self.modus = ModusDaten::neu(modus);
    }

    /// Gibt es ein zur [`KlickQuelle`] gehörendes gehaltenes Gleis.
    pub fn hat_gehaltenes_gleis(&self, klick_quelle: KlickQuelle) -> bool {
        match &self.modus {
            ModusDaten::Bauen { gehalten, letzter_klick: _ } => {
                gehalten.contains_key(&klick_quelle)
            },
            ModusDaten::Fahren => false,
        }
    }

    /// Aktuelle Pivot-Punkt und Dreh-Winkel.
    pub fn pivot(&self) -> &Position {
        &self.pivot
    }

    /// Bewege aktuellen Pivot-Punkt nach `pivot`.
    pub fn setze_pivot(&mut self, pivot: Vektor) {
        self.pivot.punkt = pivot;
        self.canvas.leeren();
    }

    /// Bewege aktuellen Pivot-Punkt um `bewegung`.
    pub fn bewege_pivot(&mut self, bewegung: Vektor) {
        #[expect(
            clippy::arithmetic_side_effects,
            reason = "Wie f32: Schlimmstenfalls kommt es zu Genauigkeits-Problemen."
        )]
        {
            self.pivot.punkt += bewegung;
        }
        self.canvas.leeren();
    }

    /// Der [`Winkel`] für die aktuelle Darstellung.
    pub fn winkel(&mut self) -> Winkel {
        self.pivot.winkel
    }

    /// Setze den `winkel` für die aktuelle Darstellung.
    pub fn setze_winkel(&mut self, winkel: Winkel) {
        self.pivot.winkel = winkel;
        self.canvas.leeren();
    }

    /// Drehe die aktuelle Darstellung um `winkel`.
    pub fn drehen(&mut self, winkel: Winkel) {
        #[expect(
            clippy::arithmetic_side_effects,
            reason = "Wie f32: Schlimmstenfalls kommt es zu Genauigkeits-Problemen."
        )]
        {
            self.pivot.winkel += winkel;
        }
        self.canvas.leeren();
    }

    /// Aktueller Skalierfaktor zur Darstellung.
    pub fn skalierfaktor(&self) -> Skalar {
        self.skalieren
    }

    /// Setze den aktueller Skalierfaktor zur Darstellung.
    pub fn setze_skalierfaktor(&mut self, skalieren: Skalar) {
        self.skalieren = skalieren;
        self.canvas.leeren();
    }

    /// Multipliziere die aktuelle Darstellung mit `skalieren`.
    pub fn skalieren(&mut self, skalieren: Skalar) {
        #[expect(
            clippy::arithmetic_side_effects,
            reason = "Wie f32: Schlimmstenfalls kommt es zu Genauigkeits-Problemen."
        )]
        {
            self.skalieren *= skalieren;
        }
        self.canvas.leeren();
    }

    /// Füge einen Streckenabschnitt hinzu.
    /// Ein vorher gespeicherter Streckenabschnitt mit identischem Namen wird zurückgegeben.
    pub fn streckenabschnitt_hinzufügen(
        &mut self,
        name: streckenabschnitt::Name,
        streckenabschnitt: StreckenabschnittStatus,
        geschwindigkeit: Option<geschwindigkeit::Name>,
    ) -> Option<(StreckenabschnittStatus, Option<geschwindigkeit::Name>)> {
        self.zustand.streckenabschnitt_hinzufügen(name, streckenabschnitt, geschwindigkeit)
    }

    /// Erhalte eine Referenz auf einen Streckenabschnitt (falls vorhanden).
    ///
    /// ## Errors
    ///
    /// Kein Streckenabschnitt mit `name` gefunden.
    pub fn streckenabschnitt<'s>(
        &'s self,
        name: &streckenabschnitt::Name,
    ) -> Result<&'s StreckenabschnittStatus, StreckenabschnittEntferntFehler> {
        self.zustand.streckenabschnitt_status(name)
    }

    /// Erhalte eine veränderliche Referenz auf einen Streckenabschnitt (falls vorhanden).
    ///
    /// ## Errors
    ///
    /// Kein Streckenabschnitt mit `name` gefunden.
    pub fn streckenabschnitt_mut<'s>(
        &'s mut self,
        name: &streckenabschnitt::Name,
    ) -> Result<&'s mut StreckenabschnittStatus, StreckenabschnittEntferntFehler> {
        self.zustand.streckenabschnitt_mut(name).map(|(status, _steuerung)| status)
    }

    /// Entferne einen Streckenabschnitt.
    /// Falls er vorhanden war wird er zurückgegeben.
    /// Schlägt fehl, wenn noch Gleise den Streckenabschnitt zugeordnet waren.
    ///
    /// ## Errors
    ///
    /// Kein Streckenabschnitt mit `name` gefunden.
    pub fn streckenabschnitt_entfernen(
        &mut self,
        name: &streckenabschnitt::Name,
    ) -> Result<StreckenabschnittStatus, StreckenabschnittEntferntFehler> {
        self.zustand.streckenabschnitt_entfernen(name).map(|(status, _geschwindigkeit)| status)
    }

    /// Alle aktuell bekannten Streckenabschnitte.
    pub fn aus_allen_streckenabschnitten<T, C>(
        &self,
        funktion: impl for<'s> Fn(&'s streckenabschnitt::Name, &'s StreckenabschnittStatus) -> T,
    ) -> C
    where
        C: FromIterator<T>,
    {
        self.zustand
            .streckenabschnitt_status_map()
            .iter()
            .map(|(name, (status, _geschwindigkeit))| funktion(name, status))
            .collect()
    }

    /// Füge eine Geschwindigkeit hinzu.
    /// Eine vorher gespeicherte Geschwindigkeit mit identischem Namen wird zurückgegeben.
    /// Assoziierte Streckenabschnitte (und Gleise) werden nicht verändert.
    pub fn geschwindigkeit_hinzufügen(
        &mut self,
        name: geschwindigkeit::Name,
        status: GeschwindigkeitStatus,
    ) -> Option<GeschwindigkeitStatus> {
        self.zustand.geschwindigkeit_hinzufügen(name, status)
    }

    /// Erhalte eine Referenz auf einen Streckenabschnitt (falls vorhanden).
    ///
    /// ## Errors
    ///
    /// Keine Geschwindigkeit mit `name` gefunden.
    pub fn geschwindigkeit<'s>(
        &'s self,
        name: &geschwindigkeit::Name,
    ) -> Result<&'s GeschwindigkeitStatus, GeschwindigkeitEntferntFehler> {
        self.zustand.geschwindigkeit_status(name)
    }

    /// Erhalte eine veränderliche Referenz auf einen Streckenabschnitt (falls vorhanden).
    ///
    /// ## Errors
    ///
    /// Keine Geschwindigkeit mit `name` gefunden.
    pub fn geschwindigkeit_mut<'s>(
        &'s mut self,
        name: &geschwindigkeit::Name,
    ) -> Result<&'s mut GeschwindigkeitStatus, GeschwindigkeitEntferntFehler> {
        self.zustand.geschwindigkeit_mut(name)
    }

    /// Entferne eine Geschwindigkeit.
    /// Falls sie vorhanden war wird sie zurückgegeben.
    /// Schlägt fehl, wenn noch assoziierten Streckenabschnitte vorhanden waren.
    ///
    /// ## Errors
    ///
    /// Keine Geschwindigkeit mit `name` gefunden.
    pub fn geschwindigkeit_entfernen(
        &mut self,
        name: &geschwindigkeit::Name,
    ) -> Result<GeschwindigkeitStatus, GeschwindigkeitEntferntFehler> {
        self.zustand.geschwindigkeit_entfernen(name)
    }

    /// Alle aktuell bekannten Geschwindigkeiten.
    pub fn mit_allen_geschwindigkeiten(
        &self,
        mut funktion: impl FnMut(&geschwindigkeit::Name, &GeschwindigkeitStatus),
    ) {
        self.zustand
            .geschwindigkeits_status()
            .iter()
            .for_each(|(name, status)| funktion(name, status));
    }

    /// Alle aktuell bekannten Geschwindigkeiten.
    pub fn aus_allen_geschwindigkeiten<T, C>(
        &self,
        mut funktion: impl FnMut(&geschwindigkeit::Name, &GeschwindigkeitStatus) -> T,
    ) -> C
    where
        C: FromIterator<T>,
    {
        self.zustand
            .geschwindigkeits_status()
            .iter()
            .map(|(name, status)| funktion(name, status))
            .collect()
    }

    /// Verwendeter Zugtyp.
    pub fn zugtyp(&self) -> &Zugtyp {
        self.zustand.zugtyp()
    }

    /// Gibt es weder Gleise, Geschwindigkeiten, Streckenabschnitte, noch Pläne.
    #[must_use]
    pub fn ist_leer(&self) -> bool {
        self.zustand.ist_leer()
    }

    /// Verwende einen neuen `zugtyp`.
    ///
    /// Dabei werden alle Gleise, Geschwindigkeiten, Streckenabschnitte und Pläne entfernt.
    /// Die Hardware des Modell-Threads muss separat freigegeben werden.
    pub fn setze_zugtyp(&mut self, zugtyp: Zugtyp) {
        self.zustand = Anlage::neu(zugtyp);
        self.moduswechsel(self.modus());
        self.erzwinge_neuzeichnen();
    }

    /// Spurweite des verwendeten Zugtyps.
    pub fn spurweite(&self) -> Spurweite {
        self.zugtyp().spurweite
    }
}

impl<AktualisierenNachricht> Gleise<AktualisierenNachricht> {
    /// Assoziiere einen Streckenabschnitt mit einer Geschwindigkeit.
    /// Schlägt fehl, wenn der Streckenabschnitt nicht gefunden wurde.
    ///
    /// ## Errors
    ///
    /// Kein Streckenabschnitt mit `name` gefunden.
    pub fn streckenabschnitt_assoziiere_geschwindigkeit(
        &mut self,
        name: &streckenabschnitt::Name,
        mut geschwindigkeit: Option<geschwindigkeit::Name>,
    ) -> Result<Option<geschwindigkeit::Name>, StreckenabschnittEntferntFehler> {
        let (_streckenabschnitt, bisherige_geschwindigkeit) =
            self.zustand.streckenabschnitt_mut(name)?;
        mem::swap(bisherige_geschwindigkeit, &mut geschwindigkeit);
        Ok(geschwindigkeit)
    }
}

impl<AktualisierenNachricht, Thema> Program<NonEmpty<Nachricht>, Thema, Renderer>
    for Gleise<AktualisierenNachricht>
where
    AktualisierenNachricht: 'static + From<Aktualisieren> + Send,
    Thema: Clone + Into<u8> + PartialEq + knopf::Catalog,
    u8: TryInto<Thema>,
{
    type State = ();

    fn draw(
        &self,
        state: &Self::State,
        renderer: &Renderer,
        theme: &Thema,
        bounds: Rectangle,
        cursor: Cursor,
    ) -> Vec<Geometry> {
        self.draw_impl(state, renderer, theme, bounds, cursor)
    }

    fn update(
        &self,
        state: &mut Self::State,
        event: &Event,
        bounds: Rectangle,
        cursor: Cursor,
    ) -> Option<Action<NonEmpty<Nachricht>>> {
        self.update_impl(state, event, bounds, cursor)
    }

    fn mouse_interaction(
        &self,
        _state: &Self::State,
        bounds: Rectangle,
        cursor: Cursor,
    ) -> mouse::Interaction {
        match &self.modus {
            ModusDaten::Bauen { gehalten, letzter_klick: _ }
                if gehalten.contains_key(&KlickQuelle::Maus) && cursor.is_over(bounds) =>
            {
                mouse::Interaction::Grabbing
            },
            ModusDaten::Bauen { gehalten: _, letzter_klick: _ } | ModusDaten::Fahren => {
                let mut interaction = mouse::Interaction::default();
                if cursor.is_over(bounds)
                    && let Some(canvas_pos) =
                        berechne_canvas_position(&bounds, &cursor, &self.pivot, self.skalieren)
                    && self.zustand.gleis_an_position(canvas_pos).is_some()
                {
                    interaction = match &self.modus {
                        ModusDaten::Bauen { gehalten: _, letzter_klick: _ } => {
                            mouse::Interaction::Grab
                        },
                        ModusDaten::Fahren => mouse::Interaction::Pointer,
                    };
                }
                interaction
            },
        }
    }
}

/// Fehler, die bei Interaktion mit den [`Gleisen`](Gleise) auftreten können.
#[derive(Debug, zugkontrolle_macros::From)]
pub enum Fehler {
    /// Ein IO-Fehler.
    IO(io::Error),
    /// Fehler beim Serialisieren (speichern) der Gleise.
    BincodeSerialisieren(EncodeError),
    /// Ein Fehler bei Interaktion mit einem [`Anschluss`](anschluss::Anschluss).
    Anschluss(zugkontrolle_anschluss::Fehler),
}
