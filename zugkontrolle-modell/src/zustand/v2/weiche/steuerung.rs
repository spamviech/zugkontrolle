//! Serialisierter Name einer Weichensteuerung in Version 2.

use serde::Deserialize;
use zugkontrolle_gleis::steuerung::weiche as v4;

/// Name einer Weiche.
#[derive(Debug, Clone, PartialEq, Eq, PartialOrd, Ord, Hash, Deserialize)]
pub struct Name(pub String);

impl From<Name> for v4::Name {
    fn from(wert: Name) -> Self {
        v4::Name(wert.0)
    }
}
