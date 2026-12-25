//! Anzeige-Kopien der Steuerungen, die im GUI-Thread gehalten werden.

use crate::{
    gerade, kreuzung, kurve,
    steuerung::{
        self,
        kontakt::{KontaktAnzeige, KontaktSerialisiert},
    },
    weiche,
};

/// Es gab eine Änderung, die Anzeige muss aktualisiert werden.
#[derive(Debug, Clone, Copy)]
pub struct Aktualisieren;

/// Enthält eine Steuerung, die auf dem Canvas angezeigt wird.
pub trait MitSteuerung {
    /// Self mit `()` als Steuerung.
    type SelfUnit;
    /// Die Steuerung für das Gleis.
    type Steuerung;
    /// Die serialisierte Steuerung für das Gleis.
    type Serialisiert;

    /// Erzeuge eine Referenz auf die Steuerung.
    fn steuerung(&self) -> &Self::Steuerung;

    /// Konvertiere eine serialisierte Steuerung in die GUI-Kopie.
    fn kopie_von_serialisiert(serialisiert: &Self::Serialisiert) -> Self::Steuerung;

    /// Serialisiere die GUI-Kopie.
    fn serialisiere_kopie(steuerung: &Self::Steuerung) -> Self::Serialisiert;
}

/// Serialisierbare Darstellung der Steuerung einer Weiche.
type OptionWeicheSerialisiert<Richtung, AnschlüsseSerialisiert> =
    Option<steuerung::weiche::WeicheSerialisiert<Richtung, AnschlüsseSerialisiert>>;

/// Spezialisierung von [`impl_mit_steuerung`] für Weichen.
macro_rules! impl_mit_steuerung_weiche {
    ($($pfad: ident)::*, $type: ident $(,)?) => {
        impl MitSteuerung for $($pfad::)* $type {
            type SelfUnit = $($pfad::)* $type <()>;
            type Steuerung = OptionWeicheSerialisiert<$($pfad ::)* Richtung, $($pfad ::)* RichtungAnschlüsseSerialisiert>;
            type Serialisiert = OptionWeicheSerialisiert<$($pfad ::)* Richtung, $($pfad ::)* RichtungAnschlüsseSerialisiert>;

            fn steuerung(&self) -> &Self::Steuerung {
                &self.steuerung
            }

            fn kopie_von_serialisiert(serialisiert: &Self::Serialisiert) -> Self::Steuerung {
                serialisiert.clone()
            }

            fn serialisiere_kopie(steuerung: &Self::Steuerung) -> Self::Serialisiert {
                steuerung.clone()
            }
        }
    }
}

impl MitSteuerung for gerade::Gerade {
    type SelfUnit = gerade::Gerade<()>;
    type Serialisiert = Option<KontaktSerialisiert>;
    type Steuerung = Option<KontaktAnzeige>;

    fn steuerung(&self) -> &Self::Steuerung {
        &self.kontakt
    }

    fn kopie_von_serialisiert(serialisiert: &Self::Serialisiert) -> Self::Steuerung {
        serialisiert.as_ref().map(|kontakt| KontaktAnzeige::neu(Some(kontakt.clone()), None))
    }

    fn serialisiere_kopie(steuerung: &Self::Steuerung) -> Self::Serialisiert {
        let kontakt = steuerung.as_ref()?;
        kontakt.kontakt.clone()
    }
}

impl MitSteuerung for kurve::Kurve {
    type SelfUnit = kurve::Kurve<()>;
    type Serialisiert = Option<KontaktSerialisiert>;
    type Steuerung = Option<KontaktAnzeige>;

    fn steuerung(&self) -> &Self::Steuerung {
        &self.kontakt
    }

    fn kopie_von_serialisiert(serialisiert: &Self::Serialisiert) -> Self::Steuerung {
        serialisiert.as_ref().map(|kontakt| KontaktAnzeige::neu(Some(kontakt.clone()), None))
    }

    fn serialisiere_kopie(steuerung: &Self::Steuerung) -> Self::Serialisiert {
        let kontakt = steuerung.as_ref()?;
        kontakt.kontakt.clone()
    }
}

impl_mit_steuerung_weiche! {weiche::gerade, Weiche}
impl MitSteuerung for weiche::dreiwege::DreiwegeWeiche {
    type SelfUnit = weiche::dreiwege::DreiwegeWeiche<()>;
    type Serialisiert = Self::Steuerung;
    type Steuerung = OptionWeicheSerialisiert<
        weiche::dreiwege::RichtungInformation,
        weiche::dreiwege::RichtungAnschlüsseSerialisiert,
    >;

    fn steuerung(&self) -> &Self::Steuerung {
        &self.steuerung
    }

    fn kopie_von_serialisiert(serialisiert: &Self::Serialisiert) -> Self::Steuerung {
        serialisiert.clone()
    }

    fn serialisiere_kopie(steuerung: &Self::Steuerung) -> Self::Serialisiert {
        steuerung.clone()
    }
}
impl_mit_steuerung_weiche! {weiche::kurve, KurvenWeiche}
impl_mit_steuerung_weiche! {weiche::s_kurve, SKurvenWeiche}
impl_mit_steuerung_weiche! {kreuzung, Kreuzung}
