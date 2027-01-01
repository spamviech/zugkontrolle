---
date: 2026-12-31T00:29:17+00:00
git_commit: 59c1e639e2cf6921394e23020fffb6920f0d3108
branch: development
topic: "Vollständiger Anlagen-Zustand im Modell-Thread"
tags: [plan, modell, gleise, application, serialisierung]
status: draft
---

# Vollständiger Anlagen-Zustand im Modell-Thread Implementation Plan

## Overview

Der Modell-Thread besitzt neben der Hardware die vollständige Anlage (Zugtyp, Gleise,
Geschwindigkeiten, Streckenabschnitte, Zuordnungen, Pläne) und liest/schreibt die `.zug`-Dateien.
Die GUI hält eine Kopie zum Zeichnen und für Klicks, die nur durch Nachrichten des Modells
verändert wird.

## Current State Analysis

- `zugkontrolle-gleise/src/daten.rs`: `Zustand`/`GleiseDaten` vermischen Daten, Geometrie
  (`RStern`, `einraste_position`) und Zeichnen (iced `Frame`, `knopf`).
- `daten/{de_serialisieren,v2,v3,v4,v6}.rs` importieren kein iced; `speichern`/`laden` sind
  Methoden von `Gleise` (`de_serialisieren.rs:756`).
- `zugkontrolle-gleise` hängt von `zugkontrolle-modell` ab, nicht umgekehrt.
- Das Modell kennt nur Geräte (`Registry`); die Zuordnung Streckenabschnitt → Geschwindigkeit
  wird verworfen (`lebenszyklus.rs`, `laden`).
- Antworten kommen je Befehl über `Antwort` + `Task::perform`, Status über `gui_sender`;
  die Reihenfolge zwischen beiden ist nicht garantiert.
- Lebenszyklus-Befehle laufen als unabhängige Tasks und können sich überlappen
  (`modell_schleife`).
- Geräte-Tasks senden Status direkt an die GUI; nur die GUI-Kopie merkt sich z.B. die
  Weichenrichtung, die gespeichert wird.
- Gehaltene Gleise werden beim Ziehen direkt im `Zustand` bewegt (`gehalten_bewegen`), neue
  Gleise sofort mit Id angelegt (`hinzufügen_gehalten_bei_maus`).

## Desired End State

- `zugkontrolle_modell::zustand::Anlage` ist der einzige maßgebliche Zustand.
- Laden (und Zugtyp-Wechsel) sendet einen vollständigen Schnappschuss, jede andere Änderung
  ein Delta (`Änderung`).
- Modell und GUI wenden Deltas mit derselben Funktion `Anlage::anwenden` an.
- Ein gehaltenes Gleis existiert nur in der GUI; erst beim Loslassen wird ein Befehl gesendet
  (neue Position, Hinzufügen oder Entfernen).
- Nicht reservierbare Steuerungen werden beim Laden entfernt, bereits im Modell.
- Das Speicherformat ist unverändert.

## What We're NOT Doing

- Kein neues Speicherformat, keine Änderung an `v2`, `v3`, `v4`, `v6`.
- Keine zweite Oberfläche, Fernsteuerung, Headless-Betrieb, Undo oder Plan-Editor.
- Pivot, Zoom, Winkel, Modus, Thema, gewählter Streckenabschnitt und gehaltenes Gleis bleiben
  in der GUI.
- Kein Entfernen von Plänen mit Verweisen auf entfernte Steuerungen (Verhalten wie bisher).

## Architecture and Code Reuse

```
 GUI (iced)                                Modell-Thread / Executor
 ──────────                                ────────────────────────
 Gleise { kopie: Anlage, ... }             Modell-Eigentümer-Task
                                             besitzt `mut Anlage`
   Befehl ───────────────────────────────► Dispatcher ─► Änderungs-Task (FIFO)
                                             ▲                  │ Hardware-Operation
                                             │                  │ Ergebnis / Anfrage
                                             ├──────────────────┘
                                             │ Gerätestatus und Ausführungsabschluss
                                             │ aus Geräte-/Aktions-Tasks
                                             │
                                      ein interner Modell-Nachrichtenkanal
                                             │
   kopie = Schnappschuss      ◄──────────────┤ Ereignis::Geladen(Box<Anlage>)
   kopie.anwenden(Änderung)   ◄──────────────┤ Ereignis::Geändert(Änderung)
   Status / Fehler            ◄──────────────┘ Ereignis::Status / Ereignis::Fehler
                                   ein geordneter GUI-Kanal (gui_sender)
```

Entscheidungen:
- **Ein Eigentümer:** Ein Modell-Eigentümer-Task besitzt die `Anlage` unmittelbar als
  `mut Anlage`. Kein `Rc<RefCell<Anlage>>`, kein Mutex und keine veränderlichen Referenzen auf
  die Anlage außerhalb dieses Tasks. Status, Änderungsanfragen und vollständiger Ersatz der
  Anlage erreichen ihn über einen internen, typisierten Nachrichtenkanal.
- **Serielle Änderungen:** Ein separater Änderungs-Task verarbeitet Lebenszyklusbefehle FIFO und
  führt asynchrone Hardware-Operationen aus. Er liest bzw. verändert die Anlage ausschließlich
  über Nachrichten an den Eigentümer. Während der Änderungs-Task auf Geräte, Registry oder
  Eigentümer-Antworten wartet, müssen Eigentümer und Dispatcher Status, Registry-Anfragen,
  Aktionen und Abbrüche weiter verarbeiten; kein Task darf auf eine Antwort warten, die nur er
  selbst bearbeiten kann.
- **Commit durch den Eigentümer:** Nach erfolgreicher Hardware-Operation übermittelt der
  Änderungs-Task das Delta samt Antwortkanal. Der Eigentümer wendet es mit `Anlage::anwenden`
  an, sendet erst danach `Ereignis::Geändert` und bestätigt anschließend den Commit. Fehler
  werden ohne Delta gemeldet; ein geschlossener Nachrichten- oder Antwortkanal darf nicht als
  erfolgreicher Commit behandelt werden. Laden und Zugtyp-Wechsel ersetzen die Anlage ebenfalls
  nur im Eigentümer-Task.
- **Status über das Modell:** Geräte-Tasks schicken Status an den Eigentümer, der ihn zuerst auf
  die aktuelle Anlage anwendet und danach weiterleitet. Aktionsabschlüsse und Abbrüche laufen
  ebenfalls über diesen Kanal. Für aufeinanderfolgende Nachrichten eines Senders bleibt deren
  Reihenfolge erhalten; bei gleichzeitigen Sendern gilt die Reihenfolge des Kanaleingangs.
  Status alter Gerätegenerationen dürfen nach Entfernen, Ersetzen oder Laden nicht auf neue
  Steuerungen mit gleichem Namen wirken. Status einer neuen Generation dürfen nicht vor dem
  zugehörigen Commit übernommen werden; Generationen oder eine gleichwertige Barriere müssen
  beide Fälle abdecken.
- **Ein GUI-Kanal** für Schnappschüsse, Deltas, Status, Fehler und Ausführungsabschlüsse: Nur
  der Eigentümer sendet diese Ereignisse in seiner Verarbeitungsreihenfolge. Beim Laden und
  Zugtyp-Wechsel muss der Schnappschuss vor allen zugehörigen späteren Status- und
  Änderungsereignissen ankommen.
- **Zugtyp-Wechsel** ersetzt die ganze Anlage und wird wie Laden als Schnappschuss gesendet.
- **Wiederverwendung:** `IdMaps`, `ZustandSerialisiert`, `einraste_position`, `laden`,
  `hardware_entnehmen`, `LadenFehler`.
- **API-Bruch:** Verschobene Typen und Module werden direkt aus dem Modell-Crate verwendet;
  Kompatibilitäts-Re-exports und -Typaliase sind nicht erforderlich.

Dateien:
- `zugkontrolle-modell`
  - `Cargo.toml` - `bincode-next`, `serde`, `rstar`, `thiserror`, `zugkontrolle-macros`
  - `src/zustand.rs`, `src/zustand/*` - **neu**: `Anlage`, `GleiseDaten`, `Änderung`, Dateiformate
  - `src/lib.rs`, `src/lebenszyklus.rs` - `Befehl`, `Ereignis`, Änderungs-Task
- `zugkontrolle-gleise`
  - `src/daten.rs` - entfällt bzw. wird zu `src/zeichnen.rs` (nur Darstellung)
  - `src/{lib,update,draw,hinzufügen_entfernen,nachricht}.rs` - Kopie und lokales Ziehen
- `zugkontrolle-application/src/{lib,update,nachricht,zugtyp_wechsel}.rs` - Befehle statt
  direkter Änderungen
- `zugkontrolle-widget/src/{auswahl,streckenabschnitt}.rs` - lesender Zugriff auf die Kopie

## Performance Considerations

- Deltas vermeiden Kopien der Anlage; nur Laden und Zugtyp-Wechsel übertragen sie ganz
  (`RTree` und Maps werden verschoben bzw. einmal geklont).
- Ziehen bleibt ohne Roundtrip; Einrasten rechnet auf der GUI-Kopie.
- Beim Loslassen darf das Gleis nicht kurz an die alte Position springen: die GUI zeigt die
  gesendete Position, bis das zugehörige Delta oder ein Fehler eintrifft.

## Migration Notes

Keine Datenmigration. Bestehende Dateien (u.a. `bin/*.zug`) müssen unverändert laden.

## Phase 1: Zustand und Dateiformate ins Modell-Crate verschieben

Reiner Umbau ohne Verhaltensänderung.

**Tasks**:
- [x] `zugkontrolle-modell/Cargo.toml`: benötigte Abhängigkeiten ergänzen
- [x] `zugkontrolle-modell/src/zustand.rs`: `Zustand` (als `Anlage`), `Gleis`, `GleiseDaten`,
  Geometrie und Fehlertypen aus `daten.rs` verschieben
  - [x] RStern und Einrastgeometrie ins Modell verschieben
  - [x] Gleis-Datentyp und serialisierte Darstellung ins Modell verschieben
  - [x] `AnyGleis` ins Modell verschieben
- [-] `zugkontrolle-modell/src/zustand/`: `de_serialisieren`, `v2`, `v3`, `v4`, `v6` samt Tests
  verschieben
  - [x] v4-Geschwindigkeitsformate ins Modell verschieben
  - [x] Historische Weichenorientierung ins Modell verschieben
  - [x] v3-Geraden und -Kurven ins Modell verschieben
  - [x] v3-Weichen und zugehörigen historischen Namen ins Modell verschieben
  - [x] v3-Kreuzungen und historische Kreuzungsvariante ins Modell verschieben
  - [x] v2-Anschlussbeschreibungen und Konvertierungen ins Modell verschieben
  - [x] v2-Gleis- und Streckenabschnittsdefinitionen ins Modell verschieben
  - [x] v2-Geschwindigkeitsdaten ins Modell verschieben
  - [x] Serialisierte v4-Gleissammlung ins Modell verschieben
  - [x] v4-Pläne und Referenzübersetzung ins Modell verschieben
  - [x] Serialisierte v3- und v4-Zugtypen samt Konvertierungen ins Modell verschieben
  - [x] Serialisierten v4-Gesamtzustand ins Modell verschieben
  - [x] Serialisierten v3-Gesamtzustand und v3-zu-v4-Migration ins Modell verschieben
  - [x] Serialisierte v6-Typen und v4-zu-v6-Migration ins Modell verschieben
  - [x] v2-Gesamtzustand, Zugtyp-Erkennung und v2-zu-v3-Migration ins Modell verschieben
  - [x] Format-Erkennung, Migration und Fixtures ins Modell verschieben
  - [x] Übergangsweise öffentliche interne Migrations-APIs einschränken
- [x] `de_serialisieren.rs`: `speichern`/`laden` als Methoden von `Anlage` ohne `Gleise` und
  GUI-Sender; `Gleise` delegiert
  - [x] Ungenutzten GUI-Sender aus den Lade-Hilfsfunktionen entfernen
  - [x] Format-Erkennung und Migration vom GUI-Ladepfad trennen
  - [x] Zugtyp-Rekonstruktion und Definitions-ID-Zuordnung ins Modell verschieben
  - [x] Ladefehler und Referenzfehler ins Modell verschieben
  - [x] Gleis-ID-Zuordnung und Planübersetzung ins Modell verschieben
  - [x] Laufzeit-Reservierung und `Anlage::speichern`/`Anlage::laden` ins Modell verschieben
- [x] `zugkontrolle-gleise/src/zeichnen.rs`: Zeichen-Funktionen als freie Funktionen bzw.
  Extension-Trait; dafür nur die nötigen lesenden Zugriffe in `Anlage` öffentlich machen
  - [x] Zeichenlogik zunächst innerhalb des Gleise-Crates vom Zustand trennen
  - [x] Zeichenmethode für den Zustand als lokalen Extension-Trait bereitstellen
- [x] `AGENTS.md`: Repository-Aufbau und Pfad der Serialisierung anpassen

**Automated Verification**:
- [x] Alle verschobenen Serialisierungs- und Zustandstests laufen unverändert
- [x] Neuer Test: alle `.zug`-Fixtures in `zugkontrolle-modell/src/zustand/test-data/` lassen sich deserialisieren
- [x] `cargo fmt --all -- --check`, `cargo test --workspace --no-fail-fast --all-targets`,
  `cargo clippy --workspace --all-targets -- --deny warnings`

---

## Phase 2: Modell besitzt Geschwindigkeiten und Streckenabschnitte

Dependencies: **Phase 1**

Geschwindigkeiten, Streckenabschnitte und ihre Zuordnung gehören dem Modell; die GUI ändert sie
nur noch über Deltas. Übergangsweise liest die GUI weiterhin die Datei und übergibt diese Teile
mit `Befehl::Laden`.

**Tasks**:
- [x] `zustand.rs`: `Änderung` (hinzufügen/entfernen beider Arten inkl. Zuordnung) und
  `Anlage::anwenden`
- [x] `lib.rs`: `Ereignis::Geändert(Änderung)` und `Ereignis::Fehler { titel, nachricht }`
- [-] `lebenszyklus.rs`: serieller Änderungs-Task; Status der Geräte-Tasks erst in die `Anlage`
  übernehmen, dann weiterleiten
  - [x] Lebenszyklusbefehle FIFO in eigenem Task ausführen
  - [x] Anfangs leere Modellanlage mit dem Start-Zugtyp initialisieren und Gerätestatus über sie weiterleiten
  - [x] Reihenfolge von Gerätestatus und Aktionsabschluss über den Modellkanal testen
  - [-] Eigentümer-Task mit eigener `mut Anlage` und typisiertem Kanal für Status, Deltas,
    Leseanfragen und Anlagenersatz einführen
    - [x] Bestehendes `Rc<RefCell<Anlage>>` entfernen; Ereignis-Task besitzt die Anlage direkt
  - [-] FIFO-Änderungs-Task über Nachrichten und Antwortkanäle an den Eigentümer anbinden;
    Validierung, Hardware-Ergebnis, Anwenden und GUI-Ereignis in der oben beschriebenen
    Reihenfolge behandeln. Dispatcher und Eigentümer während Hardware-Wartezeiten reaktionsfähig
    halten
  - [ ] Gerätestatus mit Gerätegeneration oder gleichwertiger Barriere gegen verspätete Status
    nach Ersetzen/Entfernen/Laden und gegen Status vor dem zugehörigen Commit absichern
  - [ ] Alle GUI-Modellereignisse ausschließlich vom Eigentümer über den gemeinsamen GUI-Kanal
    senden; geschlossene interne Kanäle und fehlgeschlagene Commits als Fehler behandeln
  - [ ] Bestehende Status-Tests auf Nachrichten und beobachtbare Antworten umstellen; keinen
    gemeinsamen veränderlichen Anlagenzugriff für Tests einführen
- [-] `lebenszyklus.rs`: Zuordnung speichern; Entfernen löst Zuordnungen und Gleis-Verweise
  - [x] Gemeinsame Entfernungs-Deltas auf Zuordnungen und Gleis-Verweise testen
  - [x] Fehlgeschlagene Entfernungs-Deltas verändern keine bestehenden Verweise
- [ ] `application/src/update.rs`: `*_hinzufügen`/`*_entfernen` senden nur noch Befehle; die
  `…Abgeschlossen`-Nachrichten entfallen
- [ ] `application`: Erfolgs-/Ersetzt-Meldungen und `aktualisiere_auswahlzustand` aus dem Delta
  ableiten
- [ ] `ChangeLog.md`: Eintrag unter "Unreleased changes"

**Automated Verification**:
- [ ] `änderung_nur_nach_erfolgreicher_reservierung` (Modell)
- [x] Unbekannte Anlagenänderungen werden als Fehler gemeldet (Modell)
- [ ] `entfernen_löst_zuordnungen` (Modell)
- [ ] `befehle_werden_in_reihenfolge_ausgeführt` (Modell)
- [ ] `kopie_entspricht_modell_nach_deltas` (Unit)
- [ ] `status_und_änderung_werden_vom_eigentümer_geordnet`: Status und Deltas werden vor der
  GUI-Meldung auf dieselbe Anlage angewendet; ein fehlgeschlagenes Anwenden sendet kein Delta
- [ ] `status_alter_generation_wird_verworfen`: verspäteter Status nach Entfernen, Ersetzen und
  Laden verändert weder die neue Anlage noch die GUI; Status der neuen Generation folgt dem Commit
- [ ] `eigentümer_bleibt_während_hardware_reaktionsfähig`: Registry-Anfrage, Status und Abbruch
  werden während einer blockierten Hardware-Operation verarbeitet, ohne Deadlock
- [ ] `geschlossener_modellkanal_meldet_fehler`: eine fehlgeschlagene Anfrage oder Bestätigung
  wird nicht als erfolgreicher Commit behandelt
- [ ] Bestehende Anwendungstests angepasst; fmt/test/clippy wie in Phase 1

**Manual Verification**:
- [ ] Geschwindigkeit und Streckenabschnitt anlegen, anpassen, entfernen
- [ ] Belegten Anschluss wählen: Fehlermeldung, Anzeige unverändert
- [ ] Speichern, neu laden: Zuordnungen sind erhalten

---

## Phase 3: Modell besitzt die Gleise

Dependencies: **Phase 2**

Alle Änderungen am Gleisplan und an den Gleis-Anschlüssen laufen über Befehle. Übergangsweise
übergibt die GUI beim Laden die vollständige `Anlage` an das Modell.

**Tasks**:
- [ ] `zustand.rs`: Deltas `GleisHinzugefügt`, `GleisBewegt`, `GleisEntfernt`,
  `StreckenabschnittGesetzt`, `GleisSteuerung`
- [ ] `lib.rs`/`lebenszyklus.rs`: zugehörige Befehle; Ids vergibt das Modell; Entfernen eines
  Gleises gibt dessen Anschlüsse frei
- [ ] `gleise/src/nachricht.rs`: `Gehalten` enthält Definition, Steuerung, Position und
  optionale `GleisId` (keine Id bei neuem Gleis)
- [ ] `gleise/src/update.rs`, `hinzufügen_entfernen.rs`: Ziehen ändert nur `Gehalten`;
  Loslassen sendet Hinzufügen, Bewegen oder Entfernen (neues Gleis außerhalb: nichts)
- [ ] `gleise/src/draw.rs`: gehaltenes Gleis mit Einrasten aus `Gehalten` zeichnen, Original
  ausblenden
- [ ] `gleise/src/lib.rs`: Delta für ein inzwischen gehaltenes oder entferntes Gleis behandeln
- [ ] `application`: Anschlüsse anpassen und Streckenabschnitt setzen als Befehle

**Automated Verification**:
- [ ] `ziehen_sendet_erst_beim_loslassen`
- [ ] `neues_gleis_außerhalb_losgelassen_sendet_nichts`
- [ ] `loslassen_außerhalb_entfernt_bestehendes_gleis`
- [ ] `entfernen_gibt_anschlüsse_frei` (Modell)
- [ ] `kopie_entspricht_modell_nach_deltas` um Gleis-Deltas erweitert
- [ ] fmt/test/clippy wie in Phase 1

**Manual Verification**:
- [ ] Gleis aus der Seitenleiste ziehen, einrasten, loslassen (Maus und Touch)
- [ ] Bestehendes Gleis verschieben und aus dem Canvas entfernen
- [ ] Doppelklick: Anschlüsse anpassen; Weiche im Fahren-Modus schalten und speichern

---

## Phase 4: Laden, Speichern und Zugtyp im Modell

Dependencies: **Phase 3**

Das Modell liest und schreibt Dateien, die GUI wählt nur Pfade. Übergangs-Code entfällt.

**Tasks**:
- [ ] `lib.rs`: `Befehl::Laden { pfad }`, `Speichern { pfad, antwort }`, `ZugtypWechseln`;
  `Ereignis::Geladen(Box<Anlage>)`; Start-Zugtyp an `Modell::starten` ist bereits in Phase 2
  übergeben
- [ ] `lebenszyklus.rs`: Datei lesen, Anschlüsse reservieren, nicht reservierbare Steuerungen
  aus der `Anlage` entfernen, Schnappschuss und danach Fehlermeldung senden
- [ ] `lebenszyklus.rs`: bei nicht lesbarer Datei bleibt die bisherige Anlage samt Hardware
- [ ] `gleise/src/lib.rs`: Schnappschuss übernehmen, gehaltene Gleise verwerfen
- [ ] `application/src/update.rs`: Speichern-Farbe aus der Antwort; `lager` aus `Zugkontrolle`
  entfernen; `LadenDaten`, `LadenErgebnis`, `LadenFehlschlag`, `steuerung_entfernen` löschen
- [ ] `application/src/zugtyp_wechsel.rs`: erst nach erfolgreicher Speicher-Antwort wechseln,
  sonst Dialog erneut zeigen
- [ ] `ChangeLog.md`: Eintrag ergänzen

**Automated Verification**:
- [ ] `laden_sendet_schnappschuss`
- [ ] `laden_entfernt_nicht_reservierbare_steuerungen` (ins Modell übertragen)
- [ ] `laden_fehlerhafte_datei_behält_zustand`
- [ ] `speichern_und_laden_roundtrip`
- [ ] `zugtyp_wechsel_*` angepasst
- [ ] fmt/test/clippy wie in Phase 1

**Manual Verification**:
- [ ] `cargo run -- --pfad=bin/Lego.zug` mit und ohne verfügbare I2C-Busse
- [ ] Zugtyp wechseln: "Speichern & leeren", Abbruch des Dateidialogs, "Leeren ohne Speichern"
- [ ] Auf dem Raspberry Pi: laden, fahren, Weiche schalten, speichern

---

## References

- Früherer Plan zum Modell-Thread:
  `git show c7d0dacf~1:docs/agents/plans/2026-11-21-modell-thread-id-basierte-aktionen.md`
- `zugkontrolle-gleise/src/daten.rs`, `daten/de_serialisieren.rs`
- `zugkontrolle-modell/src/lib.rs`, `lebenszyklus.rs`
