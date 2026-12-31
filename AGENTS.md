# AGENTS.md

## Projekt

Zugkontrolle ist eine Rust-/Iced-Anwendung zur Steuerung einer Modelleisenbahn über einen Raspberry Pi. Das Repository ist ein Cargo-Workspace mit einer ausführbaren Hauptanwendung und mehreren Bibliotheks-Crates. Viel Code, Dokumentation und Bezeichnungen sind bewusst auf Deutsch.

## Repository-Aufbau

- `src/main.rs`: Einstiegspunkt und Initialisierung der Anwendung.
- `zugkontrolle-application`: Anwendung, Nachrichten, Update-/View-Logik und Empfänger.
- `zugkontrolle-gleise`: GUI-Zustand des Gleisnetzes, Übergangs-Ladepfad und UI-Integration.
- `zugkontrolle-gleis`: Gleisgeometrie, Zugtypen und Steuerungsmodelle.
- `zugkontrolle-anschluss`: GPIO, I²C, PCF8574, Pins und Raspberry-Pi-Abbildung.
- `zugkontrolle-widget`: Wiederverwendbare Iced-Widgets und Styles.
- `zugkontrolle-modell`: Geräte, Aktionen, Lebenszyklus und versionierte Anlagenformate.
- `zugkontrolle-argumente`: Kommandozeilenargumente.
- `zugkontrolle-typen`: Maße, Vektoren, Winkel, Farben und geometrische Typen.
- `zugkontrolle-util`, `zugkontrolle-macros`, `zugkontrolle-id`, `zugkontrolle-lizenzen*`, `zugkontrolle-test-util`: Unterstützende, generierende bzw. Test-Crates.
- `bin/`: Beispielhafte `.zug`-Zustandsdateien.
- `fonts/bootstrap-icons/`: eingebundene/vendorisierte Daten; Änderungen nur bei ausdrücklichem Bedarf.
- `target/`: Build-Artefakte; niemals manuell bearbeiten oder einchecken.

## Arbeitsweise

- Bevor du größere Änderungen planst, lies die betroffenen Crates und deren `Cargo.toml` sowie die direkt aufrufenden Module.
- Halte Änderungen möglichst klein und auf das notwendige Crate beschränkt.
- Bestehende deutsche Bezeichner und Modulnamen beibehalten; keine unnötige Umbenennung oder Übersetzung.
- Keine großen generierten Dateien, Lockfile- oder Dependency-Änderungen ohne Anlass.
- Prüfe vor einem Commit `git diff --stat` und `git diff`, damit keine Build-Artefakte oder fremde Änderungen erfasst werden.

## Rust-Konventionen

- Rust 2024 ist gesetzt; sichere Rust-Patterns verwenden. Unsicheren Code nur dort einsetzen, wo er fachlich notwendig ist.
- Die Workspace-Lints in `Cargo.toml` sind streng. Neue öffentliche und private APIs brauchen dokumentierende Kommentare und ausreichende Tests.
- `rustfmt.toml` ist maßgeblich: `cargo fmt --all` vor Abschluss ausführen.
- Keine neuen Lint-Unterdrückungen einführen, außer die Begründung ist klar und eine entsprechende Unterdrückung ist lokal möglich.
- Bei Fehlern projekttypische Ergebnis-/Fehlerstrukturen verwenden und keine unnötigen `unwrap`/`expect`-Aufrufe ergänzen.
- Tests gehören bei bestehenden Modulen in das lokale `mod test`.
- Mit Ausnahme von Test-Modulen sind module normalerweise public `pub mod`.
- Verwende für neue Module nur ein `#[path = ... ]` wenn absolut notwendig,
    z.B. wegen unicode Zeichen im Modul-Namen.
- Bevorzuge `use crate::...` zu `super::...` imports.

## Serialisierung und Zustände

- Änderungen an `zugkontrolle-modell/src/zustand/` oder am Übergangs-Ladepfad `zugkontrolle-gleise/src/daten/de_serialisieren.rs` können Ladepfade für ältere `.zug`-Versionen betreffen.
- Die `.zug`-Testdateien für die unterstützten Formate liegen in `zugkontrolle-modell/src/zustand/test-data/`.
- Rückwärtskompatibilität beachten: bestehende Versionen `v2`, `v3`, `v4` und `v6` nicht still verändern.
- Neue Serialisierungsfelder standardmäßig kompatibel modellieren und dazu Migrations-/Testszenarien ergänzen.

## Build und Prüfung

Nach Änderungen mindestens ausführen:

```sh
cargo fmt --all -- --check
cargo test --workspace --no-fail-fast --all-targets
cargo clippy --workspace --all-targets -- --deny warnings
```

Für einen schnellen Build:

```sh
cargo build
```

## Raspberry Pi und Cross-Target

- Hardware-spezifischer Code liegt insbesondere in `zugkontrolle-anschluss` und wird über das `raspi`-Feature bzw. bedingte Kompilierung aktiviert.
- Auf Nicht-Raspberry-Systemen keinen direkten GPIO-Zugriff voraussetzen.
- Für Hardware-Builds können Target und Feature so verwendet werden:

```sh
cargo build --features=raspi --target=<target-triple>
```

- Cross-Kommandos richten sich nach `Cross.toml` und den Docker-/Workflow-Konfigurationen. Keine fremde Architektur-Toolchain verändern, wenn kein entsprechender Buildauftrag vorliegt.

## Git-Submodule

Das Repository verwendet Submodule. Bei fehlenden Dateien zunächst `git submodule status` prüfen; nicht eigenmächtig Inhalte in Submodulen ersetzen oder initialisieren, außer der Arbeitsauftrag verlangt es.

## Keine weiteren Annahmen

- Keine Konfiguration oder API aus Dokumentation ableiten, wenn der betroffene Code und die benachbarten Typen existierende Muster vorgeben.
- Bei Hardware-unabhängigen Änderungen zuerst die Default-Feature-Konfiguration testen.
- Vor dem Entfernen oder Verschieben öffentlicher APIs alle Workspace-Aufrufe und Abhängigkeiten suchen.
