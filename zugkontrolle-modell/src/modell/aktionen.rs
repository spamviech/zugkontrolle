//! Ausführung von Aktionen und Plänen über die Geräte-Queues.

use std::time::Duration;

use zugkontrolle_gleis::weiche::{
    dreiwege::Richtung as DreiwegeRichtung, gerade::Richtung as GeradeRichtung,
    kurve::Richtung as KurvenRichtung,
};

use super::{
    AktionEnum, AktionGeschwindigkeit, AktionMitIds, AktionSchalten, AktionStreckenabschnitt,
    AktionWarten, AktionsFehler, Antwort, AnyAktionSchalten, AnyId, Einstellungen, Fließend,
    Future, GeradeWeicheId, GeschwindigkeitBefehl, GeschwindigkeitName, KontaktBefehl, KontaktId,
    LaufzeitIds, Pin, PlanEnum, PlanIds, RegistryHandle, Sender, StreckenabschnittBefehl,
    StreckenabschnittName, Timer, WeicheBefehl, WeicheSender,
};

/// Ergebnis eines Plans mit dem Index der fehlgeschlagenen Aktion.
type PlanErgebnis = Result<(), (usize, AktionsFehler)>;

/// Sende einen Geräte-Befehl und warte auf seine Antwort.
async fn befehl_senden<T>(
    sender: &Sender<T>,
    erzeuge_befehl: impl FnOnce(Antwort<Result<(), String>>) -> T,
) -> Result<(), AktionsFehler> {
    let (empfänger, antwort) = Antwort::neu();
    sender
        .send(erzeuge_befehl(antwort))
        .await
        .map_err(|_fehler| AktionsFehler::Gerät("Geräte-Task wurde beendet".to_owned()))?;
    empfänger
        .recv()
        .await
        .map_err(|_fehler| AktionsFehler::Gerät("Geräte-Task hat nicht geantwortet".to_owned()))?
        .map_err(AktionsFehler::Gerät)
}

/// Führe eine Geschwindigkeitsaktion auf dem benannten Gerät aus.
async fn geschwindigkeit_aktion_ausführen(
    aktion: AktionGeschwindigkeit<GeschwindigkeitName>,
    einstellungen: Einstellungen,
    registry: &RegistryHandle,
) -> Result<(), AktionsFehler> {
    let name = match &aktion {
        AktionGeschwindigkeit::Geschwindigkeit { geschwindigkeit, wert: _ }
        | AktionGeschwindigkeit::Umdrehen { geschwindigkeit }
        | AktionGeschwindigkeit::Fahrtrichtung { geschwindigkeit, fahrtrichtung: _ } => {
            geschwindigkeit
        },
    };
    let name = name.clone();
    let sender = registry
        .with(move |registry| registry.geschwindigkeiten.get(&name).cloned())
        .await
        .unwrap_or_default()
        .ok_or(AktionsFehler::NameUnbekannt)?;
    match aktion {
        AktionGeschwindigkeit::Geschwindigkeit { wert, geschwindigkeit: _ } => {
            befehl_senden(&sender, |antwort| GeschwindigkeitBefehl::Setzen {
                wert,
                einstellungen,
                antwort,
            })
            .await
        },
        AktionGeschwindigkeit::Umdrehen { geschwindigkeit: _ } => {
            befehl_senden(&sender, |antwort| GeschwindigkeitBefehl::Umdrehen {
                einstellungen,
                antwort,
            })
            .await
        },
        AktionGeschwindigkeit::Fahrtrichtung { fahrtrichtung, geschwindigkeit: _ } => {
            befehl_senden(&sender, |antwort| GeschwindigkeitBefehl::Fahrtrichtung {
                neu: fahrtrichtung,
                einstellungen,
                antwort,
            })
            .await
        },
    }
}

/// Schalte den Stromzustand des benannten Streckenabschnitts.
async fn streckenabschnitt_aktion_ausführen(
    aktion: AktionStreckenabschnitt<StreckenabschnittName>,
    registry: &RegistryHandle,
) -> Result<(), AktionsFehler> {
    let AktionStreckenabschnitt::Strom { streckenabschnitt, fließend } = aktion;
    let sender = registry
        .with(move |registry| registry.streckenabschnitte.get(&streckenabschnitt).cloned())
        .await
        .unwrap_or_default()
        .ok_or(AktionsFehler::NameUnbekannt)?;
    befehl_senden(&sender, |antwort| StreckenabschnittBefehl::Strom {
        fließend: fließend == Fließend::Fließend,
        antwort,
    })
    .await
}

/// Schalte eine gerade Weiche in die gewünschte Richtung.
async fn gerade_weiche_aktion_ausführen(
    id: AnyId,
    richtung: GeradeRichtung,
    schalten_zeit: Duration,
    registry: &RegistryHandle,
) -> Result<(), AktionsFehler> {
    let sender = registry
        .with(move |registry| match registry.weichen.get(&id) {
            Some(WeicheSender::Gerade(sender)) => Some(sender.clone()),
            _ => None,
        })
        .await
        .unwrap_or_default()
        .ok_or(AktionsFehler::GleisNichtGefunden)?;
    befehl_senden(&sender, |antwort| WeicheBefehl::Schalten { richtung, schalten_zeit, antwort })
        .await
}

/// Schalte eine Kurvenweiche in die gewünschte Richtung.
async fn kurven_weiche_aktion_ausführen(
    id: AnyId,
    richtung: KurvenRichtung,
    schalten_zeit: Duration,
    registry: &RegistryHandle,
) -> Result<(), AktionsFehler> {
    let sender = registry
        .with(move |registry| match registry.weichen.get(&id) {
            Some(WeicheSender::Kurve(sender)) => Some(sender.clone()),
            _ => None,
        })
        .await
        .unwrap_or_default()
        .ok_or(AktionsFehler::GleisNichtGefunden)?;
    befehl_senden(&sender, |antwort| WeicheBefehl::Schalten { richtung, schalten_zeit, antwort })
        .await
}

/// Schalte eine Dreiwegeweiche in die gewünschte Richtung.
async fn dreiwege_weiche_aktion_ausführen(
    id: AnyId,
    richtung: DreiwegeRichtung,
    schalten_zeit: Duration,
    registry: &RegistryHandle,
) -> Result<(), AktionsFehler> {
    let sender = registry
        .with(move |registry| match registry.weichen.get(&id) {
            Some(WeicheSender::Dreiwege(sender)) => Some(sender.clone()),
            _ => None,
        })
        .await
        .unwrap_or_default()
        .ok_or(AktionsFehler::GleisNichtGefunden)?;
    befehl_senden(&sender, |antwort| WeicheBefehl::Schalten { richtung, schalten_zeit, antwort })
        .await
}

/// Leite eine Schaltaktion an den passenden Weichentyp weiter.
async fn weiche_aktion_ausführen(
    aktion: AnyAktionSchalten<
        <LaufzeitIds as PlanIds>::GeradeWeiche,
        <LaufzeitIds as PlanIds>::KurvenWeiche,
        <LaufzeitIds as PlanIds>::DreiwegeWeiche,
    >,
    schalten_zeit: Duration,
    registry: &RegistryHandle,
) -> Result<(), AktionsFehler> {
    match aktion {
        AnyAktionSchalten::SchalteGerade(AktionSchalten { weiche, richtung }) => {
            let id = match weiche {
                GeradeWeicheId::Weiche(id) => AnyId::from(id),
                GeradeWeicheId::SKurvenWeiche(id) => AnyId::from(id),
                GeradeWeicheId::Kreuzung(id) => AnyId::from(id),
            };
            gerade_weiche_aktion_ausführen(id, richtung, schalten_zeit, registry).await
        },
        AnyAktionSchalten::SchalteKurve(AktionSchalten { weiche, richtung }) => {
            kurven_weiche_aktion_ausführen(AnyId::from(weiche), richtung, schalten_zeit, registry)
                .await
        },
        AnyAktionSchalten::SchalteDreiwege(AktionSchalten { weiche, richtung }) => {
            dreiwege_weiche_aktion_ausführen(
                AnyId::from(weiche),
                richtung,
                schalten_zeit,
                registry,
            )
            .await
        },
    }
}

/// Warte auf einen Kontakt oder für eine vorgegebene Dauer.
async fn warten_aktion_ausführen(
    aktion: AktionWarten<<LaufzeitIds as PlanIds>::Kontakt>,
    registry: &RegistryHandle,
) -> Result<(), AktionsFehler> {
    match aktion {
        AktionWarten::WartenAuf { kontakt } => {
            let id = match kontakt {
                KontaktId::Gerade(id) => AnyId::from(id),
                KontaktId::Kurve(id) => AnyId::from(id),
            };
            let sender = registry
                .with(move |registry| registry.kontakte.get(&id).cloned())
                .await
                .unwrap_or_default()
                .ok_or(AktionsFehler::GleisNichtGefunden)?;
            let (empfänger, antwort) = Antwort::neu();
            sender.send(KontaktBefehl::Warten { antwort }).await.map_err(|_fehler| {
                AktionsFehler::Gerät("Kontakt-Task wurde beendet".to_owned())
            })?;
            empfänger.recv().await.map(|_| ()).map_err(|_fehler| {
                AktionsFehler::Gerät("Kontakt-Task hat nicht geantwortet".to_owned())
            })
        },
        AktionWarten::WartenFür { zeit } => {
            let _ = Timer::after(zeit).await;
            Ok(())
        },
    }
}

/// Führe eine Aktion über die registrierten Geräte-Queues aus.
pub(super) async fn aktion_ausführen(
    aktion: AktionMitIds,
    einstellungen: Einstellungen,
    registry: RegistryHandle,
) -> Result<(), AktionsFehler> {
    match aktion {
        AktionEnum::Geschwindigkeit(aktion) => {
            geschwindigkeit_aktion_ausführen(aktion, einstellungen, &registry).await
        },
        AktionEnum::Streckenabschnitt(aktion) => {
            streckenabschnitt_aktion_ausführen(aktion, &registry).await
        },
        AktionEnum::Schalten(aktion) => {
            weiche_aktion_ausführen(aktion, einstellungen.schalten_zeit, &registry).await
        },
        AktionEnum::Warten(aktion) => warten_aktion_ausführen(aktion, &registry).await,
        AktionEnum::Ausführen(plan) => {
            plan_ausführen(plan, einstellungen, registry).await.map_err(|(index, fehler)| {
                AktionsFehler::Gerät(format!("Aktion {index}: {fehler:?}"))
            })
        },
    }
}

/// Führe einen Plan sequentiell aus, optional in einer Endlosschleife.
pub(super) fn plan_ausführen(
    plan: PlanEnum<AktionMitIds>,
    einstellungen: Einstellungen,
    registry: RegistryHandle,
) -> Pin<Box<dyn Future<Output = PlanErgebnis>>> {
    Box::pin(async move {
        let PlanEnum { aktionen, endlosschleife } = plan;
        let mut erste_runde = true;
        while erste_runde || endlosschleife {
            erste_runde = false;
            for (index, aktion) in aktionen.iter().cloned().enumerate() {
                aktion_ausführen(aktion, einstellungen.clone(), registry.clone())
                    .await
                    .map_err(|fehler| (index, fehler))?;
            }
        }
        Ok(())
    })
}

#[cfg(test)]
#[path = "aktionen/test.rs"]
mod test;
