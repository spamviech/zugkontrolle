//! Kontakt, der über einen Anschluss ausgelesen werden kann.

use either::Either;
use log::error;
use nonempty::NonEmpty;
use serde::{Deserialize, Serialize};
use smol::channel;
use zugkontrolle_anschluss::{
    Fehler, InputAnschluss, InputSerialisiert, Lager,
    de_serialisieren::{Anschlüsse, Ergebnis, Reserviere, Serialisiere},
    level::Level,
    trigger::Trigger,
};
use zugkontrolle_typen::MitName;

/// Name eines [`Kontaktes`](Kontakt).
#[derive(Debug, Clone, PartialEq, Eq, PartialOrd, Ord, Hash, Serialize, Deserialize)]
pub struct Name(pub String);

/// Ein `Kontakt` erlaubt warten auf ein bestimmtes [`Trigger`]-Ereignis.
#[derive(Debug)]
pub struct Kontakt {
    /// Der Name des Kontaktes.
    name: Name,
    /// Wann wird der Kontakt ausgelöst.
    trigger: Trigger,
    /// Die letzte bekannte [Level] eines [`Kontaktes`](Kontakt).
    letztes_level: Option<Level>,
    /// Der Anschluss des Kontaktes.
    anschluss: Either<InputAnschluss, InputSerialisiert>,
}

/// Entferne den Anschluss aus dem Either und ersetzte ihn durch seine serialisierbare
/// Repräsentation.
fn entferne_anschluss<T: Serialisiere<S>, S: Clone>(either: &mut Either<T, S>) -> Either<T, S> {
    let serialisiert = serialisiere_anschluss(either);
    #[expect(clippy::absolute_paths, reason = "std::mem::replace soll offensichtlich sein.")]
    std::mem::replace(either, Either::Right(serialisiert))
}

/// Erhalte eine serialisierbare Repräsentation des Anschlusses.
fn serialisiere_anschluss<T: Serialisiere<S>, S: Clone>(either: &Either<T, S>) -> S {
    match either {
        Either::Left(anschluss) => anschluss.serialisiere(),
        Either::Right(serialisiert) => serialisiert.clone(),
    }
}

/// Setzte den Interrupt-Pin eines Anschlusses zurück.
fn interrupt_zurücksetzen(anschluss: &mut InputAnschluss, kontakt_name: &Name) {
    if let Err(fehler) = anschluss.lösche_async_interrupt() {
        error!(
            "Fehler beim zurücksetzten des interrupts bei Kontakt {}: {fehler:?}",
            kontakt_name.0
        );
    }
}

impl Drop for Kontakt {
    fn drop(&mut self) {
        if let Either::Left(anschluss) = &mut self.anschluss {
            interrupt_zurücksetzen(anschluss, &self.name);
        }
    }
}

impl Kontakt {
    /// Erzeuge einen neuen Kontakt.
    ///
    /// ## Errors
    ///
    /// Fehler beim setzen des async Interrupt callbacks.
    ///
    /// ## Panics
    ///
    /// Programmierfehler, die zu verletzten Invarianten führen.
    pub fn neu(
        name: Name,
        mut anschluss: InputAnschluss,
        trigger: Trigger,
        letztes_level: Option<Level>,
        sender: channel::Sender<Level>,
    ) -> Result<Self, (Fehler, InputAnschluss)> {
        let set_async_interrupt_result =
            anschluss.setze_async_interrupt(Trigger::Both, move |event| {
                let Some(neues_level) = event.trigger.neues_level() else {
                    return;
                };
                if let Err(fehler) = sender.try_send(neues_level) {
                    log::error!(
                        "Kontakt-Event konnte nicht an den Modell-Task gesendet werden: {fehler:?}"
                    );
                }
            });

        match set_async_interrupt_result {
            Ok(()) => {
                Ok(Kontakt { name, trigger, letztes_level, anschluss: Either::Left(anschluss) })
            },
            Err(fehler) => Err((fehler, anschluss)),
        }
    }

    /// Der Name des Kontaktes.
    #[must_use]
    #[expect(clippy::same_name_method, reason = "Im Gegensatz zu MitName kein Optional notwendig.")]
    pub fn name(&self) -> &Name {
        &self.name
    }

    /// Aktualisiere den zuletzt bekannten Kontakt-Level.
    pub fn setze_level(&mut self, level: Option<Level>) {
        self.letztes_level = level;
    }

    /// Wann wird der Kontakt ausgelöst.
    #[must_use]
    pub fn trigger(&self) -> Trigger {
        self.trigger
    }
}

impl MitName for Kontakt {
    fn name(&self) -> Option<&str> {
        Some(self.name.0.as_str())
    }
}

#[expect(
    clippy::module_name_repetitions,
    reason = "Folge der Konvention TypName->TypNameSerialisiert"
)]
/// Serialisierbare Variante eines [`Kontaktes`](Kontakt).
#[derive(Debug, Clone, PartialEq, Eq, Hash, Serialize, Deserialize)]
pub struct KontaktSerialisiert {
    /// Der Name des Kontaktes.
    pub name: Name,
    /// Der Anschluss des Kontaktes.
    pub anschluss: InputSerialisiert,
    /// Wann wird der Kontakt ausgelöst.
    pub trigger: Trigger,
}

/// GUI-Kopie einer Kontaktsteuerung samt zuletzt gemeldetem Pegel.
#[derive(Debug, Clone, PartialEq, Eq, Default)]
pub struct KontaktAnzeige {
    /// Serialisierte Konfiguration des Kontakts, falls vorhanden.
    pub kontakt: Option<KontaktSerialisiert>,
    /// Zuletzt vom Modell gemeldeter Pegel.
    pub level: Option<Level>,
}

impl KontaktAnzeige {
    /// Erzeuge eine Anzeige-Kopie.
    #[must_use]
    pub fn neu(kontakt: Option<KontaktSerialisiert>, level: Option<Level>) -> Self {
        Self { kontakt, level }
    }
}

impl MitName for KontaktAnzeige {
    fn name(&self) -> Option<&str> {
        self.kontakt.as_ref().map(|kontakt| kontakt.name.0.as_str())
    }
}

impl Serialisiere<KontaktSerialisiert> for KontaktAnzeige {
    fn serialisiere(&self) -> KontaktSerialisiert {
        self.kontakt.clone().expect("KontaktAnzeige hält keine Serialisierung ohne Steuerung")
    }

    fn anschlüsse(self) -> Anschlüsse {
        Anschlüsse::default()
    }
}

impl Reserviere<KontaktAnzeige> for KontaktSerialisiert {
    type MoveArg = ();
    type MutRefArg = ();
    type RefArg = ();

    fn reserviere(
        self,
        _lager: &mut Lager,
        anschlüsse: Anschlüsse,
        _move_arg: Self::MoveArg,
        _ref_arg: &Self::RefArg,
        _mut_ref_arg: &mut Self::MutRefArg,
    ) -> Ergebnis<KontaktAnzeige> {
        Ergebnis::Wert { anschluss: KontaktAnzeige::neu(Some(self), None), anschlüsse }
    }
}

impl KontaktSerialisiert {
    /// Erstelle einen neuen [`KontaktSerialisiert`].
    #[must_use]
    pub fn neu(name: Name, anschluss: InputSerialisiert, trigger: Trigger) -> Self {
        KontaktSerialisiert { name, anschluss, trigger }
    }
}

impl Serialisiere<KontaktSerialisiert> for Kontakt {
    fn serialisiere(&self) -> KontaktSerialisiert {
        KontaktSerialisiert {
            name: self.name.clone(),
            anschluss: serialisiere_anschluss(&self.anschluss),
            trigger: self.trigger,
        }
    }

    fn anschlüsse(mut self) -> Anschlüsse {
        if let Either::Left(mut anschluss) = entferne_anschluss(&mut self.anschluss) {
            interrupt_zurücksetzen(&mut anschluss, &self.name);
            anschluss.anschlüsse()
        } else {
            Anschlüsse::default()
        }
    }
}

impl Reserviere<Kontakt> for KontaktSerialisiert {
    type MoveArg = channel::Sender<Level>;
    type MutRefArg = ();
    type RefArg = ();

    fn reserviere(
        self,
        lager: &mut Lager,
        anschlüsse: Anschlüsse,
        move_arg: Self::MoveArg,
        ref_arg: &Self::RefArg,
        mut_ref_arg: &mut Self::MutRefArg,
    ) -> Ergebnis<Kontakt> {
        use Ergebnis::{Fehler, Wert, WertMitWarnungen};
        let (mut anschluss, fehler, mut anschlüsse) =
            match self.anschluss.reserviere(lager, anschlüsse, (), ref_arg, mut_ref_arg) {
                Wert { anschluss, anschlüsse } => (anschluss, None, anschlüsse),
                WertMitWarnungen { anschluss, fehler, anschlüsse } => {
                    (anschluss, Some(fehler), anschlüsse)
                },
                Fehler { fehler, anschlüsse } => return Fehler { fehler, anschlüsse },
            };
        let letztes_level = anschluss.lese().ok();
        match (Kontakt::neu(self.name, anschluss, self.trigger, letztes_level, move_arg), fehler) {
            (Ok(anschluss), None) => Wert { anschluss, anschlüsse },
            (Ok(anschluss), Some(fehler)) => WertMitWarnungen { anschluss, fehler, anschlüsse },
            (Err((kontakt_fehler, anschluss)), fehler) => {
                anschlüsse.input_anschlüsse.push(anschluss);
                let fehler = if let Some(mut fehler) = fehler {
                    fehler.push(kontakt_fehler);
                    fehler
                } else {
                    NonEmpty::singleton(kontakt_fehler)
                };
                Fehler { fehler, anschlüsse }
            },
        }
    }
}

impl MitName for KontaktSerialisiert {
    fn name(&self) -> Option<&str> {
        Some(self.name.0.as_str())
    }
}

#[expect(clippy::module_name_repetitions, reason = "Wird nicht qualifiziert verwendet.")]
/// Trait für Typen mit einem [`Kontakt`].
pub trait MitKontakt {
    /// Erhalte das aktuelle [Level] und den gewählten [`Trigger`].
    fn aktuelles_level_und_trigger(&self) -> Option<(Option<Level>, Trigger)>;
}

impl MitKontakt for () {
    fn aktuelles_level_und_trigger(&self) -> Option<(Option<Level>, Trigger)> {
        None
    }
}

impl<T: MitKontakt> MitKontakt for Option<T> {
    fn aktuelles_level_und_trigger(&self) -> Option<(Option<Level>, Trigger)> {
        self.as_ref().and_then(MitKontakt::aktuelles_level_und_trigger)
    }
}

impl MitKontakt for Kontakt {
    fn aktuelles_level_und_trigger(&self) -> Option<(Option<Level>, Trigger)> {
        Some((self.letztes_level, self.trigger))
    }
}

impl MitKontakt for KontaktAnzeige {
    fn aktuelles_level_und_trigger(&self) -> Option<(Option<Level>, Trigger)> {
        self.kontakt.as_ref().map(|kontakt| (self.level, kontakt.trigger))
    }
}
