//! Schaltbare Gleise.

use serde::{Deserialize, Serialize};
use std::{fmt::Debug, hash::Hash, mem, time::Duration};
use zugkontrolle_anschluss::{
    Fehler, Lager, OutputAnschluss,
    de_serialisieren::{self, Anschlüsse, Reserviere, Serialisiere},
    polarität::Fließend,
};
use zugkontrolle_typen::{MitName, nachschlagen::Nachschlagen};

/// Name einer [`Weiche`].
#[derive(Debug, Clone, PartialEq, Eq, PartialOrd, Ord, Hash, Serialize, Deserialize)]
pub struct Name(pub String);

impl<R, A> MitName for Weiche<R, A> {
    fn name(&self) -> Option<&str> {
        Some(self.name.0.as_str())
    }
}

// inklusive Kreuzung
/// [`Name`], aktuelle Richtung und Anschlüsse einer Weiche.
#[derive(Debug)]
pub struct Weiche<Richtung, Anschlüsse> {
    /// Der Name der Weiche.
    name: Name,
    /// Die aktuelle und eventuell weitere Richtungen einer [`Weiche`].
    richtung: Richtung,
    /// Die Anschlüsse der Weiche.
    anschlüsse: Anschlüsse,
}

impl<Richtung, Anschlüsse> Weiche<Richtung, Anschlüsse> {
    /// Erstelle eine neue [`Weichen-Steuerung`](Weiche).
    pub fn neu(name: Name, richtung: Richtung, anschlüsse: Anschlüsse) -> Self {
        Weiche { name, richtung, anschlüsse }
    }
}

impl<Richtung: Clone, Anschlüsse> Weiche<Richtung, Anschlüsse> {
    /// Erhalte die aktuelle Richtung einer [`Weiche`].
    #[must_use]
    pub fn richtung(&self) -> Richtung {
        self.richtung.clone()
    }
}

impl<Richtung, Anschlüsse> Weiche<Richtung, Anschlüsse> {
    /// Erhalte einen Teil der aktuellen Richtung einer [`Weiche`].
    pub fn richtung_ausschnitt<T: Clone>(&self, formatter: impl FnOnce(&Richtung) -> &T) -> T {
        formatter(&self.richtung).clone()
    }
}

/// Notwendige Information zum ermitteln der nächsten Richtung einer Weiche.
pub trait Steuerung<R>: MitRichtung<R> {
    /// Notwendige Information zum zurücksetzen bei Schalt-Fehler.
    type Zurücksetzen;

    /// Einstellen einer neuen Richtung.
    fn einstellen(&mut self, neue_richtung: R) -> Self::Zurücksetzen;

    /// Zurücksetzen nach einem Schalt-Fehler.
    fn zurücksetzen(&mut self, zurücksetzen: Self::Zurücksetzen);
}

impl<R: MitRichtung<R>> Steuerung<R> for R {
    type Zurücksetzen = R;

    fn einstellen(&mut self, neue_richtung: R) -> Self::Zurücksetzen {
        mem::replace(self, neue_richtung)
    }

    fn zurücksetzen(&mut self, zurücksetzen: Self::Zurücksetzen) {
        *self = zurücksetzen;
    }
}

impl<T, Anschlüsse> Weiche<T, Anschlüsse> {
    /// Schalte eine `Weiche` auf die übergebene `Richtung`.
    ///
    /// ## Errors
    ///
    /// Ansteuerung eines [`Anschlusses`](crate::anschluss::Anschluss) schlug fehl.
    pub fn schalten<Richtung>(
        &mut self,
        richtung: Richtung,
        schalten_zeit: Duration,
    ) -> Result<(), Fehler>
    where
        T: Steuerung<Richtung>,
        Richtung: Clone,
        Anschlüsse: Nachschlagen<Richtung, OutputAnschluss>,
    {
        let zurücksetzen = self.schalten_start(richtung.clone())?;
        std::thread::sleep(schalten_zeit);
        self.schalten_ende(&richtung, zurücksetzen)
    }

    /// Setze die neue Richtung und aktiviere den zugehörigen Anschluss.
    pub fn schalten_start<Richtung>(
        &mut self,
        neue_richtung: Richtung,
    ) -> Result<T::Zurücksetzen, Fehler>
    where
        T: Steuerung<Richtung>,
        Richtung: Clone,
        Anschlüsse: Nachschlagen<Richtung, OutputAnschluss>,
    {
        let zurücksetzen = self.richtung.einstellen(neue_richtung.clone());
        if let Err(fehler) =
            self.anschlüsse.erhalte_mut(&neue_richtung).einstellen(Fließend::Fließend)
        {
            self.richtung.zurücksetzen(zurücksetzen);
            return Err(fehler);
        }
        Ok(zurücksetzen)
    }

    /// Deaktiviere den Anschluss für die aktuelle Richtung.
    pub fn schalten_ende<Richtung>(
        &mut self,
        richtung: &Richtung,
        zurücksetzen: T::Zurücksetzen,
    ) -> Result<(), Fehler>
    where
        T: Steuerung<Richtung>,
        Richtung: Clone,
        Anschlüsse: Nachschlagen<Richtung, OutputAnschluss>,
    {
        if let Err(fehler) = self.anschlüsse.erhalte_mut(richtung).einstellen(Fließend::Gesperrt)
        {
            self.richtung.zurücksetzen(zurücksetzen);
            return Err(fehler);
        }
        Ok(())
    }
}

#[expect(clippy::module_name_repetitions, reason = "Folge Konvention TypName->TypNameSerialisiert")]
/// Serialisierbare Repräsentation der Steuerung einer [`Weiche`].
#[derive(Debug, Clone, PartialEq, Eq, Hash, Serialize, Deserialize)]
pub struct WeicheSerialisiert<Richtung, Anschlüsse> {
    /// Der Name der Weiche.
    pub name: Name,
    /// Die aktuelle und eventuell weitere Richtungen einer [`Weiche`].
    pub richtung: Richtung,
    /// Die Anschlüsse der Weiche.
    pub anschlüsse: Anschlüsse,
}

impl<Richtung, Anschlüsse> WeicheSerialisiert<Richtung, Anschlüsse> {
    /// Erstelle eine neue [`WeicheSerialisiert`].
    pub fn neu(name: Name, richtung: Richtung, anschlüsse: Anschlüsse) -> Self {
        WeicheSerialisiert { name, richtung, anschlüsse }
    }
}

impl<Richtung, T, S> Serialisiere<WeicheSerialisiert<Richtung, S>> for Weiche<Richtung, T>
where
    Richtung: Clone,
    T: Serialisiere<S>,
{
    fn serialisiere(&self) -> WeicheSerialisiert<Richtung, S> {
        WeicheSerialisiert {
            name: self.name.clone(),
            richtung: self.richtung.clone(),
            anschlüsse: self.anschlüsse.serialisiere(),
        }
    }

    fn anschlüsse(self) -> Anschlüsse {
        self.anschlüsse.anschlüsse()
    }
}

impl<Richtung, R, S> Reserviere<Weiche<Richtung, R>> for WeicheSerialisiert<Richtung, S>
where
    R: Serialisiere<S>,
    S: Reserviere<R, MoveArg = (), RefArg = (), MutRefArg = ()>,
{
    type MoveArg = ();
    type MutRefArg = ();
    type RefArg = ();

    fn reserviere(
        self,
        lager: &mut Lager,
        anschlüsse: Anschlüsse,
        _move_arg: Self::MoveArg,
        ref_arg: &Self::RefArg,
        mut_ref_arg: &mut Self::MutRefArg,
    ) -> de_serialisieren::Ergebnis<Weiche<Richtung, R>> {
        let WeicheSerialisiert { name, richtung, anschlüsse: serialisiert } = self;
        serialisiert
            .reserviere(lager, anschlüsse, (), ref_arg, mut_ref_arg)
            .konvertiere(|anschlüsse| Weiche::neu(name, richtung, anschlüsse))
    }
}

/// Trait für Typen mit einer aktuellen Richtung.
pub trait MitRichtung<Richtung> {
    /// Erhalte die aktuelle Richtung.
    fn aktuelle_richtung(&self) -> Option<Richtung>;
}

impl<R> MitRichtung<R> for () {
    fn aktuelle_richtung(&self) -> Option<R> {
        None
    }
}

impl<R, T: MitRichtung<R>> MitRichtung<R> for Option<T> {
    fn aktuelle_richtung(&self) -> Option<R> {
        self.as_ref().and_then(MitRichtung::aktuelle_richtung)
    }
}

impl<R, T: Clone + MitRichtung<R>, A> MitRichtung<R> for Weiche<T, A> {
    fn aktuelle_richtung(&self) -> Option<R> {
        self.richtung().aktuelle_richtung()
    }
}
