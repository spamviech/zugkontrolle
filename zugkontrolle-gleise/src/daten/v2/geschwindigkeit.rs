//! Bekannte Zugtypen für die Migration gespeicherter Version-2-Anlagen.

use zugkontrolle_gleis::{
    steuerung::geschwindigkeit::{Mittelleiter, Zweileiter},
    zugtyp::Zugtyp,
};
use zugkontrolle_modell::zustand::{
    v2::geschwindigkeit::{MittelleiterSerialisiert, ZweileiterSerialisiert},
    v4::geschwindigkeit::BekannterLeiter,
};

use crate::daten::{v3, v6::ZugtypSerialisiert};

/// Ein unterstützter Leiter mit über Namen identifizierten Zugtypen.
pub trait BekannterZugtyp: BekannterLeiter {
    /// Serialisierbare Repräsentation in Version 2.
    type V2;

    /// Erzeuge einen Zugtyp mit der entsprechenden Leiter-Art anhand seines Namens.
    fn bekannter_zugtyp(name: &str) -> Option<v3::zugtyp::ZugtypSerialisiert<Self>>;
}

impl BekannterZugtyp for Mittelleiter {
    type V2 = MittelleiterSerialisiert;

    fn bekannter_zugtyp(name: &str) -> Option<v3::zugtyp::ZugtypSerialisiert<Self>> {
        (name == "Märklin")
            .then(|| ZugtypSerialisiert::from(Zugtyp::märklin()).v4_mittelleiter().v3())
    }
}

impl BekannterZugtyp for Zweileiter {
    type V2 = ZweileiterSerialisiert;

    fn bekannter_zugtyp(name: &str) -> Option<v3::zugtyp::ZugtypSerialisiert<Self>> {
        (name == "Lego").then(|| ZugtypSerialisiert::from(Zugtyp::lego()).v4_zweileiter().v3())
    }
}
