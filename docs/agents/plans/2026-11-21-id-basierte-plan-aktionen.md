---
date: 2026-11-21T10:14:17+00:00
git_commit: 7b2c67b2279827e4f0f5146392d0392f8123422a
branch: development
topic: "Id-basierte Plan-Aktionen mit Schritt-Nachrichten (Entfernen von Arc<Mutex<..>>)"
tags: [plan, steuerung, plan-aktionen, Arc-Mutex, channel, GleisId, v6]
status: superseded (siehe 2026-11-21-modell-thread-id-basierte-aktionen.md)
---

# Id-basierte Plan-Aktionen Implementation Plan

## Overview

Plan- und GUI-Aktionen (`Aktion*`) halten keine geklonten Hardware-Handles mehr, sondern Ids
(`geschwindigkeit::Name`, `streckenabschnitt::Name`, `GleisId`). Der Ausführungs-Thread behält
Reihenfolge und alle `sleep`/Warte-Logik, sendet aber nur einzelne Hardware-**Schritte**
(`Schritt`) über den bereits bekannten Channel an `Zugkontrolle::update`. `update` führt jeden
Schritt sofort (nicht blockierend) gegen den `Zustand` aus und antwortet über einen mitgesendeten
Reply-Channel. Dadurch benötigen `Weiche`, `Geschwindigkeit` und `Streckenabschnitt` kein
`Arc<Mutex<..>>` mehr, und `aktualisieren::Steuerung<T>` entfällt.

Grundlage: `docs/agents/research/2026-11-21-plan-ausfuehren-arc-mutex.md`.

## Current State Analysis

- `Aktion*` in `zugkontrolle-gleis/src/steuerung/plan.rs` halten Handles (`Geschwindigkeit`,
  `Steuerung<Streckenabschnitt|Weiche|Kontakt>`); `Ausführen::ausführen`/`async_ausführen`
  führen Hardware-Operationen im (Worker-)Thread über `Arc<Mutex<..>>` aus (`async_ausführen!`-Makro).
- Sequenzen mit `sleep` stecken in Makros in `geschwindigkeit.rs` (`umdrehen_mittelleiter!`,
  `fahrtrichtung_zweileiter!`) und `Weiche::schalten_aux` (`weiche.rs`).
- GUI-Aktionen: `Nachricht::{AktionGeschwindigkeit, StreckenabschnittUmschalten, WeicheSchalten}`
  → `Zugkontrolle::aktion_ausführen`/`async_aktion_ausführen` (`application/src/update.rs:68-97`).
  Die Aktionen werden in `gleise/src/update.rs:80-170` (Klick) und `widget/src/geschwindigkeit.rs`
  (Widget) mit Handle-Klonen erzeugt.
- Pläne werden mit `SteuerungMaps` (Map `*Serialisiert` → Handle) deserialisiert
  (`plan.rs`, `gleise/src/daten/de_serialisieren.rs:331,646-724`); v4→v6-Konvertierung in
  `gleise/src/daten/v6.rs:49-98`, `daten/v4/plan.rs`.
- `Weiche`/`Kontakt` liegen in `Gleis<T>` in `GleiseDaten` (`HashMap<GleisId<T>, (Gleis<T>, Rectangle)>`,
  `gleise/src/daten.rs:463`) und damit bereits im `Zustand`.
- Kein bestehender Aufrufer von `Plan::ausführen` (nur Einzel-Aktionen und Serialisierung).

## Desired End State

- Aktionen/Pläne enthalten nur Ids; sie sind ohne Zustand/Handles konstruierbar und serialisierbar.
- `Aktion::ausführen(einstellungen, &Sender<Nachricht>) `/`async_ausführen` sind der einzige Weg,
  Aktionen (GUI und Plan) auszuführen. Der Thread sendet `Schritt`-Nachrichten, wartet auf die
  Antwort jedes Schrittes und bricht beim ersten Fehler mit Aktions-Index ab (wie heute).
- `Zugkontrolle::update` führt `Schritt` sofort gegen `Zustand` aus, antwortet, und löst ein
  Neuzeichnen aus.
- `Weiche`, `Geschwindigkeit`, `Streckenabschnitt` ohne `Arc<Mutex<..>>`; `Kontakt` behält seine
  internen Mutex-Felder für den Interrupt-Callback.
- `aktualisieren::Steuerung<T>` und `SteuerungMaps` existieren nicht mehr.
- Gespeicherte Pläne (v6, direkt angepasst) referenzieren `geschwindigkeit::Name`,
  `streckenabschnitt::Name` und Gleis-`Repräsentation`; v4-Dateien werden beim Laden konvertiert.

## What We're NOT Doing

- Keine Änderung an `pcf8574` (`Arc<Mutex<Pcf8574>>`) und `Empfänger` (`Arc<Mutex<Receiver>>`).
- Kein neues Speicherformat (v7); v6 wird direkt angepasst.
- Kein neuer Id-Typ; es werden `Name`s und `GleisId` verwendet.
- Keine GUI zum Starten/Editieren von Plänen (kein Aufrufer vorhanden).
- Kein Entfernen der Mutex-Felder in `Kontakt` (Callback läuft in anderem Thread).
- Keine Änderung des Ablaufs/Timings der Aktionen (Sleeps bleiben im Thread).

## Architecture and Code Reuse

```
 Thread (Plan / GUI-Aktion)                 GUI-Thread
 ──────────────────────────                 ──────────────────────────────
 Aktion::ausführen(einst, sender)
   sleep/Reihenfolge/Schleifen
   sender.send(Schritt{.., antwort: tx}) ──► Zugkontrolle::update(Schritt)
   rx.recv()  ◄────────────────────────────   gleise.schritt_ausführen(..)  (Zustand, &mut)
   (Fehler ⇒ Abbruch + Aktions-Index)         tx.send(Result)  + Neuzeichnen
```

- Wiederverwenden: `AsyncNachricht` als Brücke `plan.rs` → `Nachricht` (neue Variante
  `Schritt(Schritt)`); `Einstellungen`; Konvention `X`/`XSerialisiert`; `IdMaps`/`bekannte_ids`
  beim Laden (`de_serialisieren.rs:186`); `GleisId::repräsentation`; `AnyId`/`mit_any_id!`.
- Id-Enums (generisch über den Id-Typ, damit Laufzeit-/Serialisiert-Variante geteilt werden):
  - `GeradeWeicheId<W, S, K>` = `Weiche(W) | SKurvenWeiche(S) | Kreuzung(K)` (alle `gerade::Richtung`);
    Laufzeit: `GleisId<..>`, serialisiert: `Repräsentation`.
  - `KurvenWeicheId<I>`, `DreiwegeWeicheId<I>` (je ein Gleis-Typ).
  - `KontaktId<G, K>` = `Gerade(G) | Kurve(K)`.

- `zugkontrolle-gleis/src/steuerung`
  - `plan.rs` - `Aktion*` mit Ids, `Schritt`-Typen, Sequenzierung, `SteuerungMaps`/`Steuerung<>`-Nutzung entfernen
    - `AsyncNachricht::Schritt(Schritt)`
    - `enum Schritt { Geschwindigkeit(GeschwindigkeitSchritt), Streckenabschnitt{..}, Weiche(WeicheSchritt), KontaktTrigger{..} }`
  - `geschwindigkeit.rs` - `Geschwindigkeit` ohne Mutex; Teilschritt-Methoden statt Makros mit `sleep`
  - `streckenabschnitt.rs` - ohne Mutex
  - `weiche.rs` - ohne Mutex; `schalten_start`/`schalten_ende`
  - `kontakt.rs` - unverändert bis auf `Steuerung<..>`-Entfernung bei `letztes_level`
  - `aktualisieren.rs` - `Steuerung<T>` entfernen, `MitSteuerung` ohne `sender`
- `zugkontrolle-gleise/src`
  - `daten.rs` - `Zustand::schritt_ausführen`
  - `daten/de_serialisieren.rs`, `daten/v6.rs`, `daten/v4/plan.rs` - Id-basierte Pläne
  - `update.rs`, `nachricht.rs` - Klick-Aktionen mit Ids
- `zugkontrolle-application/src` - `update.rs`/`lib.rs`/`nachricht.rs`: `Schritt`-Handler, `aktion_ausführen` + `async_aktion_ausführen` → ein Spawn-Helper
- `zugkontrolle-widget/src/geschwindigkeit.rs` - `AktionGeschwindigkeit` mit `Name`

### Schritt-Granularität (Option C)

| Aktion | Schritte (Thread sendet, wartet auf Antwort; `sleep` dazwischen im Thread) |
|---|---|
| Geschwindigkeit setzen | `Setzen{name, wert, pwm_frequenz, verhältnis}` |
| Umdrehen/Fahrtrichtung, Mittelleiter | `Setzen{0}` → antwortet `LeiterVariante` → `sleep(stopp_zeit)` → `UmdrehenAn` → `sleep(umdrehen_zeit)` → `UmdrehenAus` |
| Umdrehen/Fahrtrichtung, Zweileiter | `Setzen{0}` → `sleep(stopp_zeit)` → `FahrtrichtungUmschalten` bzw. `FahrtrichtungEinstellen(f)` |
| Strom | `Strom{name, fließend}` |
| Weiche schalten | `WeicheStart{id, richtung}` (Richtung setzen, Pin `Fließend`; bei Fehler Richtung zurücksetzen) → `sleep(schalten_zeit)` → `WeicheEnde{id, richtung}` (Pin `Gesperrt`; bei Fehler Richtung zurücksetzen) |
| Warten auf Kontakt | `KontaktTriggerRegistrieren{id, antwort: Sender<Result<Receiver<Level>, Fehler>>}` → Thread blockiert auf `recv` |
| Warten für | nur `sleep` im Thread |

Zweileiter-/Mittelleiter-Unterscheidung: Der erste Schritt (`Setzen{0}`) antwortet mit `LeiterVariante`.
`Weiche`: Zum Zurücksetzen bei Fehler muss `Zustand` die vorherige Richtung kennen; `WeicheStart` speichert
sie (`Steuerung::einstellen` liefert `Zurücksetzen`) in `Weiche` (z.B. `Option<T::Zurücksetzen>`), `WeicheEnde` verwendet sie.

## Performance Considerations

- Jeder Schritt ist ein Channel-Roundtrip (µs); Pin-Operationen in `update` sind nicht blockierend,
  alle `sleep`s bleiben im Worker-Thread, die GUI blockiert nicht.
- `update` muss Schritte zügig abarbeiten; der Worker blockiert auf die Antwort, daher ist ein Schritt, der
  `update` blockiert, zu vermeiden (nur kurze Pin-/Pwm-Aufrufe).

## Migration Notes

- v6 wird direkt angepasst (Plan-Aktionen speichern Namen/Repräsentationen). `ChangeLog.md` ("Unreleased changes")
  um Hinweis ergänzen (v6 ist unveröffentlicht, daher kein weiteres Format).
- Dangling Ids: wird ein Gleis entfernt, auf das ein Plan zeigt, liefert der Schritt
  `GleisNichtGefunden`-Fehler (Abbruch mit Aktions-Index). Beim Laden werden nicht auflösbare Referenzen als
  `LadenFehler` (analog `UnbekannteAnschlüsse`) gemeldet, der Plan wird übersprungen.
- Gleis ohne Steuerung (`Option<Weiche>`/`Option<Kontakt>` = `None`): Schritt liefert Fehler.

## Phase 1: Schritt-Nachrichten + Geschwindigkeit und Streckenabschnitt per Name

Dependencies: keine.

Schritt-Infrastruktur und `update`-Ausführung einführen; `Geschwindigkeit` und `Streckenabschnitt`
werden mutex-frei und in Aktionen/Plänen per `Name` referenziert. Weiche/Kontakt-Aktionen behalten
vorübergehend ihre Handles (und `Steuerung<..>`).

Hinweis: Die Weiche-/Kontakt-Aktionen implementieren den neuen `Ausführen`-Trait in Phase 1 weiterhin über ihre
Handles im Thread (der `sender` wird nur für `AsyncNachricht::Aktualisieren`/`Fehler` genutzt); Phase 2 ersetzt das.

**Tasks**:
- [ ] `plan.rs`: `Schritt`-Typen für Geschwindigkeit (`Setzen`, `UmdrehenAn`, `UmdrehenAus`, `FahrtrichtungUmschalten`,
  `FahrtrichtungEinstellen`) und `Strom` mit Reply-`Sender<Result<_, Fehler>>`; `AsyncNachricht::Schritt(Schritt)`.
- [ ] `plan.rs`: `AktionGeschwindigkeit`/`AktionStreckenabschnitt` mit `geschwindigkeit::Name`/`streckenabschnitt::Name`
  (Serialisiert = gleiche Typen, keine Anschlüsse mehr); `deserialisiere` entfällt für diese Aktionen.
- [ ] `plan.rs`: `Ausführen`-Trait so ändern, dass `ausführen(&mut self, Einstellungen, &Sender<Nachricht>)` Schritte sendet und auf
  Antworten wartet; Sequenzierung (Umdrehen/Fahrtrichtung/Strom/Setzen) hier statt in `geschwindigkeit.rs`-Makros; `async_ausführen!`
  bleibt nur als Thread-Spawn + Fehler-Weiterleitung. `async_ausführen` sendet bei Fehler weiterhin `AsyncNachricht::Fehler`.
- [ ] `geschwindigkeit.rs`: `Geschwindigkeit { leiter: Leiter }` ohne `Arc<Mutex>`; `&mut self`-Methoden für die Teilschritte
  (`geschwindigkeit`, `umdrehen_an/aus`, `fahrtrichtung_*`); Makros `umdrehen_mittelleiter!`/`fahrtrichtung_zweileiter!`,
  `async_*_aux` und `AsyncAktion` entfernen; `Serialisiere::anschlüsse` ohne `Arc::try_unwrap`; `Clone` entfernen.
- [ ] `streckenabschnitt.rs`: `Streckenabschnitt` ohne `Arc<Mutex<OutputAnschluss>>` (Default-Typparameter anpassen);
  `lock_anschluss` → direkte Referenz; `anschlüsse(self)` ohne `try_unwrap`.
- [ ] `gleise/daten.rs`: `Zustand::schritt_ausführen(Schritt, &Einstellungen) -> ...` für Geschwindigkeit/Strom (Lookup in
  `geschwindigkeiten`/`streckenabschnitte` per Name, Fehler `GeschwindigkeitEntferntFehler`/`StreckenabschnittEntferntFehler`);
  `Gleise` öffentliche Methode darauf.
- [ ] `gleise` Anpassungen, wo `Geschwindigkeit`/`Streckenabschnitt` geklont wurden (`hinzufügen_entfernen.rs`, `update.rs`, `daten.rs`, `draw`).
- [ ] `application/src/update.rs`: `aktion_ausführen` + `async_aktion_ausführen` → ein Helper `aktion_starten` (spawnt Thread mit
  `sender.clone()`); `Nachricht::Schritt(Schritt)`-Handler ruft `gleise.schritt_ausführen`, zeigt Fehler nicht selbst an (Fehler geht
  an den Thread), löst `gleise_neuzeichnen` aus; `Nachricht`-Konvertierung `From<AsyncNachricht>`.
- [ ] `gleise/src/update.rs`: Streckenabschnitt-Klick erzeugt `AktionStreckenabschnitt::Strom{name, fließend}` aus dem im Gleis gespeicherten Namen.
- [ ] `widget/src/geschwindigkeit.rs` + `application/src/view.rs`: `AktionGeschwindigkeit` mit Namen.
- [ ] Serialisierung: v6-Plan-Typen (`AktionGeschwindigkeitSerialisiert`, `AktionStreckenabschnittSerialisiert`) auf Namen; v4→v6-Konvertierung
  mappt alten Anschluss-Key über `streckenabschnitte`/`geschwindigkeiten` des Zustands auf den Namen (Konvertierung in `TryFrom` für
  `ZustandSerialisiert`, wo beide Maps verfügbar sind); Fehler als `LadenFehler`.
- [ ] `ChangeLog.md`, Modul-Docs von `plan.rs` aktualisieren.

**Automated Verification**:
- [ ] `plan::test::umdrehen_mittelleiter_reihenfolge` (Unit): Mock-Executor beantwortet Schritte; Reihenfolge `Setzen{0}` → `UmdrehenAn` → `UmdrehenAus` mit Wartezeiten >= `stopp_zeit`/`umdrehen_zeit`.
- [ ] `plan::test::fahrtrichtung_zweileiter_reihenfolge` (Unit): `Setzen{0}` → `FahrtrichtungEinstellen`.
- [ ] `plan::test::abbruch_bei_fehler_mit_index` (Unit): Antwort `Err` bricht den Plan ab, `Fehler.aktion == i`.
- [ ] `plan::test::endlosschleife_wiederholt` (Unit): Plan mit `endlosschleife` wiederholt, Abbruch durch gedroppten Empfänger/Fehler.
- [ ] `daten::test::schritt_unbekannter_name` (Unit): unbekannter `Name` → Fehler.
- [ ] `v6::test::v4_plan_streckenabschnitt_zu_name` (Unit): v4-Plan wird auf Namen gemappt; unbekannter Anschluss → `LadenFehler`.
- [ ] `v6::test::plan_roundtrip_geschwindigkeit_streckenabschnitt` (Unit): Serialisieren/Deserialisieren.
- [ ] `cargo +nightly fmt --check`, `cargo clippy --workspace --all-targets`, `cargo test --workspace` passes.

**Manual Verification**:
- [ ] Speed-Widget im Fahren-Modus: Geschwindigkeit einstellen, Umdrehen, Fahrtrichtung wählen; GUI bleibt während Umdrehen bedienbar.
  1. Anwendung im Fahren-Modus starten, Geschwindigkeit mit Anschlüssen anlegen.
  2. Schieberegler, "Umdrehen" und Fahrtrichtung bedienen, Anschlüsse/Anzeige beobachten.
- [ ] Streckenabschnitt per Klick auf Gleis umschalten; Anzeige aktualisiert sich.

---

## Phase 2: Weiche und Kontakt per GleisId

Dependencies: **Phase 1**.

`AktionSchalten` und `AktionWarten::WartenAuf` referenzieren Gleise per `GleisId`; `Weiche` wird mutex-frei; Pläne
werden mit Gleis-`Repräsentation` gespeichert; `SteuerungMaps` entfällt.

**Tasks**:
- [ ] `plan.rs`/`id`: Id-Enums `GeradeWeicheId`, `KurvenWeicheId`, `DreiwegeWeicheId`, `KontaktId` (generisch über Id-Typ; Alias für
  Laufzeit (`GleisId`) und Serialisiert (`Repräsentation`)).
- [ ] `plan.rs`: `AnyAktionSchalten`/`AktionSchalten` und `AktionWarten` mit Ids statt `Steuerung<..>`; Schritte `WeicheStart`, `WeicheEnde`,
  `KontaktTriggerRegistrieren`; Sequenzierung (Start → `sleep(schalten_zeit)` → Ende) im Thread; Trait-Bounds (`Nachschlagen`, `Send`) entfallen.
- [ ] `weiche.rs`: `Weiche { name, richtung: Richtung, anschlüsse: Anschlüsse, zurücksetzen: Option<..> }` ohne `Arc<Mutex>`;
  `schalten_start`/`schalten_ende` (Fehlerbehandlung mit Zurücksetzen wie `schalten_aux`); `async_schalten`, `schalten_aux` entfernen;
  `richtung()`/`richtung_ausschnitt()` ohne Lock; `Serialisiere::anschlüsse` ohne `try_unwrap`; `Clone` entfernen.
- [ ] `kontakt.rs`: `registriere_trigger_channel` bleibt; `warte_auf_trigger` im Plan nicht mehr aufgerufen (Methode entfernen, falls ungenutzt).
- [ ] `gleise/daten.rs`: `Zustand::schritt_ausführen` für Weiche/Kontakt: Lookup via `mit_any_id!` in `GleiseDaten`, Fehler `GleisNichtGefunden`
  / "Gleis hat keine Steuerung".
- [ ] `gleise/update.rs`: Klick auf Weiche erzeugt `AktionSchalten{gleis_id, richtung}` (5 Weichenarten) statt Handle-Klone.
- [ ] `gleise/daten/de_serialisieren.rs`: `SteuerungMaps` und deren Befüllung entfernen; Pläne mit `IdMaps` (`Repräsentation → GleisId`)
  deserialisieren; Serialisieren schreibt `gleis_id.repräsentation()`.
- [ ] `plan.rs`: `PlanSerialisiert::deserialisiere`, `UnbekannteAnschlüsse` → Fehlertyp für unbekannte Ids/Namen.
- [ ] `v6.rs`/`v4/plan.rs`: v4→v6 für Weiche/Kontakt: sucht in `GleiseDaten` das Gleis, dessen serialisierte Steuerung (ohne `richtung`)
  dem v4-Key entspricht, und setzt dessen `Repräsentation`; Fehlerfall als `LadenFehler`.
- [ ] `application`: `Nachricht::WeicheSchalten`/`StreckenabschnittUmschalten`-Pfade auf `aktion_starten` (bereits aus Phase 1).
- [ ] `ChangeLog.md`, Docs aktualisieren.

**Automated Verification**:
- [ ] `plan::test::weiche_start_sleep_ende` (Unit): Mock sieht `WeicheStart`, ≥ `schalten_zeit`, `WeicheEnde`.
- [ ] `plan::test::weiche_start_fehler_kein_ende` (Unit): Fehler bei Start ⇒ kein `WeicheEnde`, Abbruch mit Index.
- [ ] `plan::test::warten_auf_kontakt_registriert_und_wartet` (Unit): Mock antwortet mit `Receiver`, Thread wartet bis `Level` gesendet.
- [ ] `daten::test::weiche_schalten_setzt_richtung` (Unit): `schritt_ausführen` setzt/ändert Richtung; Fehler setzt zurück.
- [ ] `daten::test::schritt_gleis_ohne_steuerung_oder_entfernt` (Unit): Fehler bei `None`/entferntem Gleis.
- [ ] `de_serialisieren::test::plan_roundtrip_gleis_ids` (Unit): Plan mit Weiche/Kontakt → speichern → laden → Ids zeigen auf dieselben Gleise.
- [ ] `v6::test::v4_plan_weiche_kontakt_zu_gleis_id` (Unit): Konvertierung; unbekannter Key → `LadenFehler`.
- [ ] `cargo +nightly fmt --check`, `cargo clippy --workspace --all-targets`, `cargo test --workspace` passes.

**Manual Verification**:
- [ ] Weiche im Fahren-Modus anklicken: schaltet (Pin kurz `Fließend`), Anzeige der Richtung aktualisiert sich, GUI bleibt bedienbar.
  1. Weiche mit Anschlüssen platzieren.
  2. Im Fahren-Modus anklicken, Richtungsanzeige und Anschluss beobachten.
- [ ] Speichern, neu laden: Plan mit Weiche/Kontakt/Streckenabschnitt wird geladen, keine Ladefehler.
- [ ] Alte (v4-)Speicherdatei mit Plan laden: Plan wird übernommen.

---

## Phase 3: `aktualisieren::Steuerung<T>` entfernen

Dependencies: **Phase 1**, **Phase 2**.

Die verbleibende Neuzeichnen-Auslösung über `Steuerung<T>::as_mut` entfällt; `update` löst direkt aus.

**Tasks**:
- [ ] `aktualisieren.rs`: `Steuerung<T>`, `SomeAktualisierenSender`-Nutzung für Steuerung entfernen; `MitSteuerung::steuerung_mut(&mut self)`
  ohne `sender`-Parameter (liefert `&mut Self::Steuerung`); `impl_mit_steuerung!` anpassen; ungenutzte Hilfen löschen
  (`konvertiere`, `konsumiere`, `nur_some`, `take`, `insert`, … falls ungenutzt).
- [ ] `kontakt.rs`: `letztes_level` ohne `Steuerung<Option<Level>>`-Wrapper (Callback sendet `Aktualisieren` weiterhin explizit);
  `Reserviere<Kontakt>`-`MoveArg` bleibt `SomeAktualisierenSender` für den Callback.
- [ ] `weiche.rs`/`Reserviere`: `MoveArg`-Sender für `Steuerung` entfernen.
- [ ] `gleise/*` (`update.rs`, `hinzufügen_entfernen.rs`, `daten.rs`, `de_serialisieren.rs`, `draw.rs`): Aufrufe von `steuerung_mut(sender)` anpassen;
  Neuzeichnen nach Mutation (`gleise_neuzeichnen`) explizit.
- [ ] `application`: `From<Aktualisieren> for Nachricht` bleibt nur, wo noch benötigt (Kontakt-Callback).
- [ ] Docs/`ChangeLog.md` aktualisieren.

**Automated Verification**:
- [ ] `cargo +nightly fmt --check`, `cargo clippy --workspace --all-targets`, `cargo test --workspace` passes.
- [ ] `rg "aktualisieren::Steuerung|SteuerungMaps|Arc<Mutex" zugkontrolle-gleis/src/steuerung zugkontrolle-gleise/src` zeigt nur noch `Kontakt`-Felder.
- [ ] `gleise::test::mutation_loest_neuzeichnen_aus` (Unit): Mutation über `schritt_ausführen` ⇒ Neuzeichnen angefordert (Aufrufer-Seite).

**Manual Verification**:
- [ ] Kontakt auslösen (bzw. simulieren): Anzeige des Kontakt-Levels aktualisiert sich; Weichen/Geschwindigkeit/Strom wie in Phase 1/2.

---

## References

- Research: `docs/agents/research/2026-11-21-plan-ausfuehren-arc-mutex.md`
- `zugkontrolle-gleis/src/steuerung/plan.rs` (Aktionen, `Ausführen`, `async_ausführen!`)
- `zugkontrolle-gleis/src/steuerung/geschwindigkeit.rs:179-240` (Umdrehen-/Fahrtrichtung-Makros)
- `zugkontrolle-gleis/src/steuerung/weiche.rs:125-225` (`schalten_aux`, `async_schalten`)
- `zugkontrolle-gleise/src/daten/de_serialisieren.rs:150,186,646-724` (Id-Serialisierung, `IdMaps`)
- `zugkontrolle-gleise/src/daten/v6.rs:49-98`, `daten/v4/plan.rs` (Konvertierung)
- `zugkontrolle-gleise/src/update.rs:80-170` (Klick-Aktionen)
- `zugkontrolle-application/src/update.rs:68-97` (`aktion_ausführen`)
