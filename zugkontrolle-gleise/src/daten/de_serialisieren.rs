//! Übergangs-Delegation für Laden und Speichern des GUI-Zustands.

use std::path::Path;

use nonempty::NonEmpty;
use zugkontrolle_anschluss::Lager;
use zugkontrolle_modell::zustand::{
    Anlage,
    de_serialisieren::{LadenFehler, SpeicherFehler},
};

use crate::{Fehler, Gleise};

impl<AktualisierenNachricht> Gleise<AktualisierenNachricht> {
    /// Speicher die aktuelle GUI-Anlage in einer Datei.
    ///
    /// # Errors
    /// Die Datei kann nicht geschrieben oder encodiert werden.
    pub fn speichern(&self, pfad: impl AsRef<Path>) -> Result<(), Fehler> {
        self.zustand.speichern(pfad).map_err(|fehler| match fehler {
            SpeicherFehler::IO(fehler) => Fehler::IO(fehler),
            SpeicherFehler::Bincode(fehler) => Fehler::BincodeSerialisieren(fehler),
        })
    }

    /// Lade eine Anlage in den GUI-Zustand.
    ///
    /// # Errors
    /// Datei-, Format- oder Anschlussreservierungsfehler werden gesammelt zurückgegeben.
    pub fn laden(
        &mut self,
        lager: &mut Lager,
        pfad: impl AsRef<Path>,
    ) -> Result<(), NonEmpty<LadenFehler>> {
        self.erzwinge_neuzeichnen();
        let (anlage, fehler) = Anlage::laden(pfad, lager)?;
        self.zustand = anlage;
        if let Some(fehler) = NonEmpty::collect(fehler) { Err(fehler) } else { Ok(()) }
    }
}
