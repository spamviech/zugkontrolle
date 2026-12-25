---
date: 2026-11-21T10:14:17+00:00
git_commit: 7b2c67b2279827e4f0f5146392d0392f8123422a
branch: development
topic: "Id-basierte Pläne und Modell-Thread für alle Hardware-Zugriffe"
tags: [plan, modell, steuerung, Arc-Mutex, smol, GleisId, v6]
status: draft
---

# Id-basierte Pläne und Modell-Thread Implementation Plan

## Overview

1. Pläne/Aktionen referenzieren Steuerungen nur noch über Ids (`geschwindigkeit::Name`,
   `streckenabschnitt::Name`, `GleisId`); v6-Format wird direkt angepasst.
2. Ein **Modell-Thread** (smol `LocalExecutor`) besitzt alle Hardware (`Geschwindigkeit`,
   `Streckenabschnitt`, `Weiche`, `Kontakt`). Jedes Gerät gehört genau einem **Geräte-Task (Actor)** mit eigener
   Befehls-Queue; dieser führt komplette mehrstufige Aktionen (Umdrehen, Schalten, ..) per `async/await` inklusive
   `Timer`-Wartezeiten sequentiell aus (FIFO). Pläne sind eigene Tasks, die Befehle an Geräte-Queues senden und auf die
   Antworten warten. Es gibt keine Locks.
   Der GUI-Thread hält nur noch eine **Kopie** (serialisierte Repräsentation + Status), die der
   Modell-Thread per Ereignissen über den bekannten Channel aktualisiert.
   Damit entfallen `Arc<Mutex<..>>` in den Steuerungen und `aktualisieren::Steuerung<T>`.

Grundlage: `docs/agents/research/2026-11-21-plan-ausfuehren-arc-mutex.md`
(ersetzt `docs/agents/plans/2026-11-21-id-basierte-plan-aktionen.md`).

## Current State Analysis

- Aktionen/Pläne (`zugkontrolle-gleis/src/steuerung/plan.rs`) halten Handles (`Arc<Mutex<..>>`) und
  laufen in pro Aktion gestarteten Threads (`async_ausführen!`). `AktionEnum<G, S, Sch, W>` und
  `PlanEnum<A>` sind bereits generisch; `AktionStreckenabschnitt<S>`, `AktionSchalten<W, R>`,
  `AktionWarten<K>` ebenfalls, `AktionGeschwindigkeit` entsteht über ein Makro.
- Mehrstufige Abläufe: Makros `umdrehen_mittelleiter!`/`fahrtrichtung_zweileiter!`
  (`geschwindigkeit.rs:179-240`), `Weiche::schalten_aux` (`weiche.rs`).
- `Weiche`/`Kontakt` liegen in `Gleis<T>` in `GleiseDaten` im `Zustand` (`gleise/src/daten.rs:463`).
  `draw`/Widgets lesen Live-Zustand: `Weiche::richtung()` (`MitRichtung`), `Streckenabschnitt::fließend()`
  (`daten.rs:1310`), `Kontakt` Level (`MitKontakt`), `Geschwindigkeit::aktuelle_geschwindigkeit/fahrtrichtung`
  (`widget/src/geschwindigkeit.rs:83-84`).
- Existierende `*Serialisiert`-Typen reichen nicht für die Anzeige: `Mittelleiter::serialisiere` verwirft `letzter_wert`,
  `StreckenabschnittSerialisiert` hat kein `fließend`, `KontaktSerialisiert` keinen Level
  (`WeicheSerialisiert` enthält `richtung`).
- Synchrone Lebenszyklus-Abläufe in `Zugkontrolle` (`application/src/update.rs`): `geschwindigkeit_hinzufügen/entfernen`,
  `streckenabschnitt_hinzufügen/löschen`, `anschlüsse_anpassen` (`:298`), `laden` (`:514`), `speichern` (`:497`) – alle
  mit `self.lager.write()` bzw. aus dem Live-Zustand. `Lager` wird in `src/main.rs:51` als `Arc<RwLock<Lager>>` erzeugt.
- Reservieren/Anpassen mit Wiederherstellen: `Zustand::steuerung_aktualisieren` (`daten.rs:950-1010`),
  `SteuerungAktualisierenFehler` (`daten.rs:924`).
- `zugkontrolle-anschluss` ohne Feature `raspi` verändert keine echten Pins (testbar auf Dev-Rechnern).
- `smol 2.0.2` wird bereits über iced (`features = ["smol"]`, `Cargo.toml:368`) kompiliert; `async-io` ist direkte Abhängigkeit
  von `zugkontrolle-application`.
- Kein bestehender Aufrufer von `Plan::ausführen`.

## Desired End State

- `PlanMitIds`/`AktionMitIds` (Laufzeit, `GleisId`) und `PlanSerialisiert`/`AktionSerialisiert` (`Repräsentation`) ohne Handles.
- `zugkontrolle_gleis::modell`: `Modell::starten(lager, sender) -> ModellHandle`. GUI sendet `Befehl`, Modell sendet `Ereignis`
  (als `Nachricht` über den bestehenden `Sender`). Aktionen/Pläne laufen im Modell-Thread, abbrechbar.
- `Zustand` (GUI) enthält nur Beschreibung + Status; Speichern benötigt keine Hardware; Zeichnen/Widgets lesen die Kopie.
- Keine `Arc<Mutex<..>>` und keine Locks (auch kein async-Mutex) in oder um `Weiche`, `Geschwindigkeit`, `Streckenabschnitt`, `Kontakt`; `aktualisieren::Steuerung<T>`,
  `Aktualisieren`/`SomeAktualisierenSender`-Pfad für Steuerungen, `SteuerungMaps`, `async_ausführen!` und handle-basierte
  `Aktion`/`Plan` existieren nicht mehr.

## What We're NOT Doing

- Keine Änderung an `pcf8574` (`Arc<Mutex<Pcf8574>>`) und `Empfänger`; `Arc<RwLock<Lager>>` bleibt an der Application-Grenze (nur synchron im Modell genutzt).
- Kein neues Format (v7), kein neuer Id-Typ.
- Kein Plan-Editor/Start-UI für Pläne (kein Aufrufer vorhanden); Ausführung nur über `Befehl::PlanAusführen`.
- Kein Multi-Thread-Executor; kein Austausch von iced's Runtime.
- Keine Änderung des Timings/der Reihenfolge der Abläufe.

## Architecture and Code Reuse

```
 GUI-Thread (iced)                                   Modell-Thread (smol LocalExecutor)
 ───────────────────────                             ───────────────────────────────────
 Zustand = Beschreibung + Status (Kopie)             Dispatcher: Registry (nur Sender) + Lager (synchron)
   draw / Widgets / speichern lesen Kopie              Geschwindigkeit/Streckenabschnitt: Name → Sender<..Befehl>
 update(Nachricht):                                    Weiche/Kontakt: GleisId → Sender<..Befehl>
   Klick/Widget → Befehl ───────────────────────────►  Geräte-Task je Gerät: besitzt `&mut Gerät`,
   Nachricht::Modell(Ereignis) ◄───────────────────      liest Queue, führt Aktionen mit Timer/await aus
     Kopie aktualisieren + neu zeichnen                Aktions-/Plan-Task: sendet ..Befehl, wartet auf Antwort
                                                       Interrupt-Callback → Queue des Kontakt-Tasks
```

- Wiederverwenden: `Einstellungen`, `Serialisiere`/`Reserviere` (laufen jetzt im Modell), `Nachschlagen`, `IdMaps`/`bekannte_ids`,
  `GleisId::repräsentation`, `AnyId`/`mit_any_id!`, Nachrichten-Brücke `From<..> for Nachricht`, `LadenFehler`,
  Wiederherstellen-Logik aus `steuerung_aktualisieren`.
- Kanäle: `smol::channel::unbounded` GUI→Modell (`try_send` nie blockierend; auch aus dem Interrupt-Callback nutzbar),
  Modell→GUI über `std::sync::mpsc::Sender<Nachricht>` (`Empfänger` unverändert). Antworten auf Anfragen über
  `smol::channel::bounded(1)` (`Antwort<T>`), GUI wartet per `Task::perform`.
- Gleichzeitigkeit über Queues statt Locks: jedes Gerät gehört einem Geräte-Task (`smol::channel::unbounded`, Besitz per `&mut`).
  Eine Aktion läuft vollständig im Geräte-Task (inkl. `Timer`); weitere Befehle für dasselbe Gerät warten in der Queue (FIFO, entspricht der
  heutigen Serialisierung über den Mutex). Verschiedene Geräte laufen verschachtelt. Geräte-Tasks warten nie auf andere Geräte-Tasks
  (kein Deadlock möglich); Pläne warten sequentiell auf je eine Antwort.
- Abbrechen ist sicher: ein Plan-/Aktions-Task kann jederzeit gedroppt werden; ein bereits laufender Geräte-Befehl wird vom Geräte-Task zu
  Ende geführt (Pins werden wieder freigegeben, z.B. Weiche `Gesperrt`). Noch nicht gestartete Befehle werden übersprungen, wenn der
  Antwort-Channel geschlossen ist (`antwort.is_closed()` beim Entnehmen aus der Queue).
- Geteilter Zustand im Modell-Thread: Registry (`Rc<RefCell<..>>`, nur `Sender`) und `Lager` (`Arc<RwLock<Lager>>` bleibt an der Application-Grenze,
  da die iced-Closure es klont); beide werden nur synchron (nie über ein `await`) benutzt. Keine Locks um Geräte.
- Ids: Enums generisch über den Id-Typ: `GeradeWeicheId<W, S, K>` (Weiche | SKurvenWeiche | Kreuzung), `KurvenWeicheId<I>`,
  `DreiwegeWeicheId<I>`, `KontaktId<G, K>` (Gerade | Kurve); Laufzeit mit `GleisId<..>`, serialisiert mit `Repräsentation`.

Dateien (Auswahl):
- `Cargo.toml` - `smol` als workspace-dependency; `zugkontrolle-gleis/Cargo.toml` nutzt sie
- `zugkontrolle-gleis/src`
  - `modell.rs` (+ Untermodule) - **neu**: `Befehl`, `Ereignis`, `Status`, `ModellHandle`, Modell-Schleife, Geräte-Registries, async Abläufe
  - `steuerung/plan.rs` - `PlanMitIds`/`AktionMitIds`/Serialisiert, Id-Enums; handle-basierte `Aktion`/`Plan`/`Ausführen` entfallen
  - `steuerung/{geschwindigkeit,streckenabschnitt,weiche,kontakt}.rs` - mutex-frei, `&mut`-Methoden für Teilschritte
  - `steuerung/aktualisieren.rs` - `Steuerung<T>` entfernt; `MitSteuerung` ohne `sender`
  - `steuerung/status.rs` (oder in `modell`) - `GeschwindigkeitStatus`, `StreckenabschnittStatus`, `KontaktAnzeige`; `MitRichtung`/`MitKontakt` für Anzeige-Typen
- `zugkontrolle-gleise/src` - `daten.rs`, `daten/de_serialisieren.rs`, `daten/v6.rs`, `daten/v4/plan.rs`, `update.rs`, `hinzufügen_entfernen.rs`, `lib.rs`, `draw.rs`
- `zugkontrolle-application/src` - `lib.rs`, `update.rs`, `nachricht.rs`, `view.rs`; `src/main.rs` (Lager an Modell)
- `zugkontrolle-widget/src/{geschwindigkeit,weiche,kontakt}.rs` - Anzeige aus Kopie, `AktionGeschwindigkeit` mit Name

### Protokoll (Skizze)

```rust
enum Befehl {
    // Lebenszyklus (mit Antwort; läuft als eigener Task im Modell, nutzt `Entnehmen` der Geräte-Tasks)
    GeschwindigkeitHinzufügen { name, serialisiert: GeschwindigkeitSerialisiert, antwort: Antwort<Result<GeschwindigkeitStatus, ..>> },
    GeschwindigkeitEntfernen  { name, antwort },
    StreckenabschnittHinzufügen / StreckenabschnittEntfernen { name, .., antwort },
    GleisSteuerung { gleis: AnyId, steuerung: Option<AnyIdSteuerungSerialisiert>, antwort: Antwort<Result<Status, Box<SteuerungAktualisierenFehler>>> },
    Laden { geschwindigkeiten, streckenabschnitte, gleis_steuerungen, antwort: Antwort<LadenErgebnis> },
    // Betrieb
    AktionAusführen { id: AusführungsId, aktion: AktionMitIds, einstellungen: Einstellungen },
    PlanAusführen   { id: AusführungsId, plan: PlanMitIds,   einstellungen: Einstellungen },
    Abbrechen(AusführungsId),
}
// Befehle an Geräte-Tasks (je Gerät ein enum; `antwort: Antwort<Result<(), Fehler>>`)
enum GeschwindigkeitBefehl { Setzen{wert, einstellungen, antwort}, Umdrehen{einstellungen, antwort},
                             Fahrtrichtung{neu, einstellungen, antwort}, Entnehmen{antwort: Antwort<Geschwindigkeit>} }
enum StreckenabschnittBefehl { Strom{fließend, antwort}, Entnehmen{..} }
enum WeicheBefehl<R> { Schalten{richtung: R, schalten_zeit, antwort}, Entnehmen{..} }   // je Richtungs-Typ
enum KontaktBefehl { Warten{antwort: Antwort<Level>}, Ausgelöst(Level) /* aus Interrupt-Callback */, Entnehmen{..} }
enum Ereignis {                                               // Nachricht::Modell(Ereignis)
    Status(Status),                                           // Geschwindigkeit{name,wert,fahrtrichtung} | Strom{name,fließend}
                                                              // | Weiche{id,richtung} (je Art) | KontaktLevel{id,level}
    AusführungBeendet { id: AusführungsId, ergebnis: Result<(), AusführungsFehler> },  // inkl. Aktions-Index
}
```

Abläufe (jeweils im Task des betroffenen Geräts, sequentiell in dessen Queue):

| Aktion | Ablauf |
|---|---|
| Geschwindigkeit setzen | `gerät.geschwindigkeit(wert, ..)`, Status-Ereignis |
| Umdrehen/Fahrtrichtung Mittelleiter | Geschwindigkeit 0 → `Timer(stopp_zeit)` → Umdrehen an → `Timer(umdrehen_zeit)` → aus; Status nach jedem Teilschritt |
| Umdrehen/Fahrtrichtung Zweileiter | Geschwindigkeit 0 → `Timer(stopp_zeit)` → Fahrtrichtung umschalten/einstellen |
| Strom | `streckenabschnitt.strom(f)`, Status |
| Weiche schalten | Richtung setzen + Pin `Fließend` (Fehler ⇒ Richtung zurücksetzen) → `Timer(schalten_zeit)` → Pin `Gesperrt` (Fehler ⇒ zurücksetzen); Status nach Richtungswechsel |
| Warten auf Kontakt | Plan-Task sendet `KontaktBefehl::Warten` und wartet auf die Antwort; der Kontakt-Task blockiert nie (Waiter-Liste), `Ausgelöst(level)` aus dem Callback aktualisiert Status und beantwortet Waiter gemäß `trigger` |
| Warten für | `Timer(zeit)` |
| Plan / einzelne Aktion | eigener Task: Aktionen sequentiell (Befehl senden, Antwort abwarten), `endlosschleife`, verschachtelte Pläne, `WartenFür` als `Timer`; Abbruch beim ersten Fehler mit Index; `Abbrechen` droppt den Task (siehe Abbrechen-Sicherheit) |

## Performance Considerations

- Hardware-Aufrufe blockieren kurz im Modell-Thread (wie heute im Worker-Thread); alle Wartezeiten sind `Timer`-Awaits, daher
  verschachtelt und ohne Thread pro Aktion. Ein hängender I²C-Aufruf würde alle Aktionen aufhalten (bewusst akzeptiert).
- Pro Aktion ein Queue-Roundtrip (µs) innerhalb des Modell-Threads; kein Thread-Wechsel.
- Status-Ereignisse pro Änderung (Pwm/Strom/Richtung/Level): klein, Kopie im GUI wird direkt überschrieben.
- Klick-Umschalten berechnet die neue Richtung aus der GUI-Kopie; ein zweiter Klick vor Eintreffen des Status-Ereignisses
  kann auf veraltetem Stand beruhen (Latenz µs–ms, akzeptiert).

## Migration Notes

- v6 ist unveröffentlicht und wird direkt geändert (`ChangeLog.md` "Unreleased changes" ergänzen).
- Gespeicherte Pläne: `Repräsentation` für Weiche/Kontakt, `Name` für Geschwindigkeit/Streckenabschnitt. Nicht auflösbare
  Referenzen beim Laden ⇒ `LadenFehler`, Plan wird übersprungen. Gleis entfernt ⇒ Ausführung liefert `GleisNichtGefunden` (Abbruch mit Index).
- Laden ist zweistufig: Datei lesen/konvertieren/Ids vergeben im GUI (rein), danach `Befehl::Laden` an das Modell; der neue
  Zustand wird nach der Antwort übernommen, Steuerungen mit fehlgeschlagener Reservierung werden aus der Kopie entfernt und als
  `LadenFehler` gemeldet.
- Reihenfolge Lebenszyklus ↔ Aktionen: Lebenszyklus-Befehle laufen als eigene Tasks (blockieren den Dispatcher nicht, auch wenn sie auf eine
  laufende Aktion warten müssen). Die GUI übernimmt eine neue Steuerung erst nach der Antwort in die Kopie; erst danach sind Klicks/Aktionen
  für diese Id möglich. Ein Befehl für eine inzwischen entnommene/nicht registrierte Id liefert `GleisNichtGefunden`/`NameUnbekannt`.
- Beim Beenden: `ModellHandle` droppen ⇒ Befehls-Channel schließt ⇒ Dispatcher endet, alle Geräte-Queues werden geschlossen ⇒ Geräte-Tasks enden und droppen ihr Gerät
  (Pins/Interrupts werden freigegeben).

---

## Phase 1: Id-basierte Pläne und Speicherformat

Dependencies: keine.

Pläne bestehen aus Ids und werden mit stabilen Schlüsseln gespeichert. Die Ausführung bleibt vorerst handle-basiert; `Plan`s
werden bei Bedarf über `Zustand::verknüpfe` aus `PlanMitIds` erzeugt. Keine Verhaltensänderung für den Benutzer.

**Tasks**:
- [x] `plan.rs`: `AktionGeschwindigkeit` über Typ-Parameter für den Geschwindigkeits-Verweis generalisieren (Makro `erstelle_aktion_geschwindigkeit!`).
- [x] `plan.rs`: Id-Enums `GeradeWeicheId`, `KurvenWeicheId`, `DreiwegeWeicheId`, `KontaktId` (generisch über Id-Typ) und Aliase
  `AktionMitIds`/`PlanMitIds` (Laufzeit) sowie `AktionSerialisiert`/`PlanSerialisiert` (serialisiert); handle-basierte `Aktion`/`Plan`
  behalten ihren Namen für die Ausführung.
- [x] `plan.rs`: `SteuerungMaps`, `PlanSerialisiert::deserialisiere`, `UnbekannteAnschlüsse` ersetzen durch Fehlertyp für unbekannte Ids/Namen.
- [x] `gleise/daten.rs`: `Zustand::pläne: HashMap<plan::Name, PlanMitIds>`; `Zustand::verknüpfe(&PlanMitIds, sender) -> Result<Plan, VerknüpfenFehler>`
  (Name→Handle in `geschwindigkeiten`/`streckenabschnitte`, `GleisId`→Handle über `mit_any_id!`).
- [x] `gleise/daten/de_serialisieren.rs`: Pläne mit `IdMaps` (`Repräsentation → GleisId`) deserialisieren, beim Speichern `repräsentation()` schreiben; `SteuerungMaps`-Befüllung entfernen.
- [x] `gleise/daten/v6.rs` + `v4/plan.rs`: v4→v6 Plankonvertierung in die `TryFrom` für `ZustandSerialisiert` verlegen; Weiche/Kontakt: Gleis suchen, dessen serialisierte Steuerung
  (ohne `richtung`) dem alten Schlüssel entspricht; Streckenabschnitt/Geschwindigkeit: alten Anschluss-Schlüssel auf `Name` abbilden; Fehler als `LadenFehler`.
- [x] `ChangeLog.md`, Modul-Docs aktualisieren.

**Automated Verification**:
- [x] `plan::test::plan_id_serde_roundtrip` (Unit): `PlanSerialisiert` ⇄ serde.
- [x] `de_serialisieren::test::plan_roundtrip_ids` (Unit): speichern → laden, Ids zeigen auf dieselben Gleise/Namen.
- [x] `de_serialisieren::test::plan_unbekannte_id_ladefehler` (Unit): unbekannte Referenz ⇒ `LadenFehler`, Plan übersprungen.
- [x] `v6::test::v4_plan_zu_ids` (Unit): Weiche, Kontakt, Streckenabschnitt, Geschwindigkeit; unbekannter Schlüssel ⇒ Fehler.
- [x] `daten::test::verknüpfe_findet_handles` (Unit): `verknüpfe` liefert ausführbaren `Plan`; entfernte Gleise/Namen ⇒ Fehler.
- [x] `cargo fmt --check`, `cargo clippy --workspace --all-targets`, `cargo test --workspace` passes.

**Manual Verification**: omitted (keine benutzersichtbare Änderung; Speichern/Laden wird in Phase 2 geprüft).

---

## Phase 2: Modell-Thread besitzt die Hardware

Dependencies: **Phase 1**.

Alle Hardware-Zugriffe und mehrstufigen Aktionen wandern in den Modell-Thread; der GUI-Thread arbeitet auf Beschreibung + Status.
Umsetzungsreihenfolge: **A → B → C → (D und E, parallel möglich) → F**. B muss vor C abgeschlossen sein, da die Modell-Abläufe die mutex-freien `&mut`-Gerätemethoden und Kontakt-Queue benötigen. F folgt auf C, D und E, da Anwendung und Klicks die ausführbaren Modellbefehle, GUI-Statuskopien und Modell-Lebenszyklus voraussetzen. Zwischenstände der Task-Gruppen müssen nicht jeweils workspace-lauffähig sein; Phase 2 ist erst mit F lauffähig.

**Tasks**:
- [x] **A – Fundament**: `smol` als workspace-dependency; `zugkontrolle-gleis/src/modell.rs` mit `Befehl`, `Ereignis`, `Status`, `Antwort<T>`,
  `AusführungsId`, `ModellHandle` (`try_send`, Drop beendet), `Modell::starten(lager: Arc<RwLock<Lager>>, sender)`: eigener `std::thread`, `LocalExecutor` +
  `smol::future::block_on`, Dispatcher-Schleife, Registry (`Rc<RefCell<..>>` mit `Sender`s je Gerätetyp), Task-Tabelle für `Abbrechen`;
  Geräte-Befehls-enums (`GeschwindigkeitBefehl`, `StreckenabschnittBefehl`, `WeicheBefehl<R>`, `KontaktBefehl`) und Geräte-Task-Schleifen
  (`recv` → `antwort.is_closed()` prüfen → Befehl ausführen → antworten).
- [x] **B – Geräte mutex-frei**: `Geschwindigkeit { leiter }`, `Streckenabschnitt { anschluss }`, `Weiche { richtung, anschlüsse, zurücksetzen }` ohne `Arc<Mutex>`
  und ohne `Clone`; Teilschritt-Methoden (`geschwindigkeit`, Umdrehen-Teilschritte, `fahrtrichtung_*`, `strom`, `schalten_start/ende`);
  Makros `umdrehen_mittelleiter!`/`fahrtrichtung_zweileiter!`, `async_*`, `AsyncAktion`, `Weiche::async_schalten/schalten_aux`, `Arc::try_unwrap`-Workarounds entfernen.
  `Kontakt`: Callback sendet `KontaktBefehl::Ausgelöst(level)` an die eigene Queue (Sender wird beim Erzeugen übergeben; Channel vor dem Spawn des Tasks anlegen),
  `senders`/`letztes_level`/`anschluss` ohne Mutex, `registriere_trigger_*`/`warte_auf_trigger` entfernen; Waiter-Liste im Kontakt-Task;
  `Reserviere`-`MoveArg` ohne `SomeAktualisierenSender`. Das Anlegen der Kontakt-Queue, Spawn des Kontakt-Tasks und die Lebenszyklus-Aufrufer, die den Sender liefern, werden in E umgesetzt.
- [x] **C – Async-Abläufe** (nach B): Geräte-Task-Abläufe gemäß Tabelle als `async fn` (Geschwindigkeit setzen/Umdrehen/Fahrtrichtung, Strom, Weiche schalten, Kontakt warten);
  Aktions-/Plan-Task (`async fn`: Befehl senden + Antwort, verschachtelter Plan, `endlosschleife`, `WartenFür`, Abbruch mit Aktions-Index);
  Status-Ereignisse nach jedem Teilschritt; `AusführungBeendet` am Ende.
- [x] **D – GUI-Kopie** (nach B; parallel zu E möglich): `MitSteuerung`-Typen auf Anzeige-Typen umstellen (`Option<WeicheSerialisiert<..>>`, `KontaktAnzeige`, `GeschwindigkeitStatus`, `StreckenabschnittStatus`);
  `MitRichtung`/`MitKontakt` für Anzeige-Typen; `Zustand`/`Gleis<T>` halten Kopie; `Gleise::{streckenabschnitt, geschwindigkeit, ..}`-Zugriffe und `draw` lesen die Kopie;
  `Nachricht::Modell(Ereignis)` aktualisiert die Kopie und löst Neuzeichnen aus.
- [x] **E – Lebenszyklus** (nach B; parallel zu D möglich): `Geschwindigkeit/Streckenabschnitt hinzufügen/entfernen`, `anschlüsse_anpassen`/`steuerung_aktualisieren` als Tasks im Modell:
  - Separate Modell-Laufzeit in neues Workspace-Crate `zugkontrolle-modell` extrahiert; `zugkontrolle-gleis` besitzt keine Modell-Protocol-/Thread-Abhängigkeit.
  altes Gerät per `Entnehmen` zurückholen, `Lager` synchron nutzen (Reservieren + Wiederherstellen, `SteuerungAktualisierenFehler` nach `modell`), neuen Geräte-Task spawnen, Registry aktualisieren,
  Gleis entfernen (`Befehl::GleisSteuerung{None}`), `laden` zweistufig (siehe Migration Notes), `speichern` aus der Kopie; Antworten per `Task::perform`.
- [x] **F – Anwendung/Klicks** (nach C, D und E): `Zugkontrolle` hält `ModellHandle`; `aktion_ausführen`/`async_aktion_ausführen` und das `lager`-Feld entfallen; Klicks (`gleise/update.rs`) und Widget (`AktionGeschwindigkeit` mit `Name`)
  senden `Befehl::AktionAusführen` mit Ids; `src/main.rs` übergibt `Lager` an das Modell; `AsyncNachricht`/`Aktualisieren`-Pfad für Steuerungen entfernen
  (Kontakt-Level läuft über `Status`); `aktualisieren::Steuerung<T>` löschen, `MitSteuerung::steuerung_mut` ohne `sender`; handle-basierte `Aktion`/`Plan`/`Ausführen`/`async_ausführen!` und `Zustand::verknüpfe` löschen.
- [x] Docs (Modul-Docs `modell`, `plan`), `ChangeLog.md` aktualisieren.

## Post-processing Cleanup (after the current plan)

- [x] Get rid of the `RefCell` in the modell-thread. Use a design based on messages instead.
- [x] Replace the temporary `String` representation of Weichen-Richtungen in
  `modell::Status::Weiche` and `steuerung::status::WeicheStatus`.
  - Use type-correct direction enums instead of `format!("{richtung:?}")` and string matching.
  - Separate status variants or add a typed Weichen-status enum if required by the
    different direction types (`Gerade`, `Kurve`, `Dreiwege`, `SKurve`, `Kreuzung`).
  - Update `weiche_task`, `modell_status`/`status_weiche`, tests, and any GUI lookup code.
- [x] Remove the TODO comment at `WeicheStatus.richtung` and replace remaining string-based
  direction comparisons in the status path.
- [x] Check for other uses of this pattern.
- [x] Remove the extra thread from Empfänger:
    Implement Stream by storing the smol::channel::Receiver and polling recv() directly. Its receiver provides a proper Future, so it integrates with iced's
 executor and requires no extra thread.
    The remaining concern is that many code paths currently expose Sender<Nachricht> as std channels; these would need to use smol::channel::Sender consistently.
    That is feasible, and it is the cleaner lock-free asynchronous bridge.
- [x] Add a unit test that verifies Weichen-status directions preserve the typed enum value
  without string conversion.
- [x] Remove the remaining handle-based plan execution and update paths (including
  the `Ausführen` trait, `async_ausführen!`, and `aktualisieren::Steuerung<T>`); simplify or remove
  `aktualisieren.rs` as needed, and verify the legacy symbols are absent with `rg`.
- [x] Run `cargo fmt --check`, `cargo clippy --workspace --all-targets`, and
  `cargo test --workspace` after the cleanup.
- [-] Fix remaining cargo and clippy warnings.

**Automated Verification** (Modell-Tests mit `smol::future::block_on`, Build ohne `raspi`):
- [x] `modell::test::umdrehen_mittelleiter_reihenfolge_und_status` (Unit): Geschwindigkeit 0 → Wartezeit ≥ `stopp_zeit` → Umdrehen an → ≥ `umdrehen_zeit` → aus; Status-Ereignisse in Reihenfolge.
- [x] `modell::test::fahrtrichtung_zweileiter` (Unit).
- [x] `modell::test::weiche_schalten_start_sleep_ende` (Unit): Richtung gesetzt, Pin `Fließend`, ≥ `schalten_zeit`, Pin `Gesperrt`.
- [x] `modell::test::weiche_fehler_setzt_richtung_zurück` (Unit).
- [x] `modell::test::strom_status` (Unit).
- [x] `modell::test::warten_auf_kontakt_trigger` (Unit): `Ausgelöst(level)` beantwortet Waiter nur bei passendem `trigger`; Kontakt-Task blockiert dabei nicht.
- [x] `modell::test::abbrechen_während_weiche_schalten_gibt_pin_frei` (Unit): Plan-Task wird während `schalten_zeit` gedroppt, Pin endet `Gesperrt`.
- [x] `modell::test::abgebrochene_befehle_werden_übersprungen` (Unit): geschlossene Antwort ⇒ Befehl wird nicht ausgeführt.
- [x] `modell::test::entnehmen_wartet_auf_laufende_aktion` (Unit): `Entnehmen` wird nach in der Queue liegenden Befehlen bedient.
- [x] `modell::test::plan_abbruch_bei_fehler_mit_index`, `plan_endlosschleife_abbrechen`, `plan_verschachtelt` (Unit).
- [x] `modell::test::gerät_fifo_queue` (Unit): zwei Aktionen auf demselben Gerät laufen nacheinander (FIFO), verschiedene Geräte verschachtelt.
- [x] `modell::test::gleis_entfernt_fehler` (Unit): Aktion auf entferntes Gleis ⇒ `GleisNichtGefunden`.
- [x] `modell::test::steuerung_anpassen_wiederherstellen` (Unit): Reservieren schlägt fehl ⇒ alter Zustand wiederhergestellt.
- [x] `modell::test::beenden_gibt_hardware_frei` (Unit): `ModellHandle` droppen beendet den Thread.
- [x] `gleise::test::status_ereignis_aktualisiert_kopie` (Unit); `gleise::test::speichern_laden_roundtrip_mit_kopie` (Unit).
- [x] `rg "Arc<Mutex|smol::lock|async_lock" zugkontrolle-gleis/src zugkontrolle-gleise/src` findet keine Vorkommen; `rg "aktualisieren::Steuerung|SteuerungMaps|async_ausführen!"` findet nichts.
- [x] `cargo fmt --check` passes.
- [ ] `cargo clippy --workspace --all-targets` and `cargo test --workspace` complete successfully (both commands timed out during workspace-wide checks; all library unit tests passed via `cargo test --workspace --lib`).

**Manual Verification**:
- [ ] Fahren-Modus: Geschwindigkeit, Umdrehen, Fahrtrichtung bedienen; Anzeige folgt dem Status, GUI bleibt bedienbar.
  1. Geschwindigkeit mit Anschlüssen anlegen, Streckenabschnitt zuordnen.
  2. Regler, "Umdrehen" und Fahrtrichtung bedienen; Anschlüsse/Anzeige beobachten.
- [ ] Weiche anklicken: schaltet, Richtungsanzeige aktualisiert sich; Streckenabschnitt per Klick umschalten; Kontakt auslösen aktualisiert die Level-Anzeige.
- [ ] Anschlüsse eines Gleises anpassen (inkl. absichtlich belegter Pin ⇒ Fehlermeldung, alter Zustand bleibt).
- [ ] Speichern, Anwendung neu starten, Laden: Anzeige/Pläne/Anschlüsse wie zuvor; Datei mit belegtem Pin liefert Ladefehler.
- [ ] Alte (v4-)Datei mit Plan laden: Plan wird übernommen.
- [ ] Beenden der Anwendung gibt die Pins frei (kein Hängen).

---

## References

- Research: `docs/agents/research/2026-11-21-plan-ausfuehren-arc-mutex.md`
- `zugkontrolle-gleis/src/steuerung/{plan,geschwindigkeit,weiche,kontakt,streckenabschnitt,aktualisieren}.rs`
- `zugkontrolle-gleise/src/daten.rs:177-187,463,924-1010`, `daten/de_serialisieren.rs:150,186,646-724`, `daten/v6.rs:49-98`, `update.rs:80-170`
- `zugkontrolle-application/src/{lib.rs,update.rs:68-97,298,497,514,nachricht.rs}`, `src/main.rs:51`
- `zugkontrolle-widget/src/geschwindigkeit.rs:75-140`
