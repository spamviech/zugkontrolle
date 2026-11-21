---
date: 2026-11-21T09:40:49+00:00
git_commit: 7b2c67b2279827e4f0f5146392d0392f8123422a
branch: development
topic: "Plan-Implementierung und Arc<Mutex<...>>: Ist-Zustand als Grundlage für id-basierte Aktionen über Channel"
tags: [research, codebase, plan, steuerung, Arc-Mutex, channel, GleisId]
status: complete
---

# Research: Plan-Implementierung und Arc<Mutex<...>>

## Research Question
"To get rid of the Arc<Mutex<...>>, change the plan implementation to be id based. Instead of directly executing actions, send them as messages to the (already known) channel."
(Research only: dokumentiert den Ist-Zustand der betroffenen Stellen.)

## Summary
- Pläne (`Plan` = `PlanEnum<Aktion>`) liegen in `zugkontrolle-gleis/src/steuerung/plan.rs`. Eine `Aktion` hält **geklonte Steuerungs-Handles** (`Geschwindigkeit`, `Streckenabschnitt`, `Weiche`, `Kontakt`), eingepackt in `aktualisieren::Steuerung<T>`. Diese Handles teilen ihren Zustand über `Arc<Mutex<..>>`.
- Ausführen geschieht über den Trait `Ausführen` (`ausführen` blockierend, `async_ausführen` startet `std::thread::spawn` mit geklonter Aktion). Die Aktion führt die Hardware-Operation direkt im Thread aus (Lock auf Mutex, Pin setzen, `sleep`).
- Der "bekannte Channel" ist `std::sync::mpsc::Sender<Nachricht>` (`Zugkontrolle.sender`, bzw. `Gleise.sender: Sender<AktualisierenNachricht>`); Empfang via `Empfänger` (Subscription) → `Zugkontrolle::update`.
- Pläne werden gespeichert/geladen (`Zustand.pläne`), serialisiert über Namen/Anschluss-Serialisierung. Im aktuellen Code gibt es **keinen Aufrufer** von `Plan::ausführen`/`async_ausführen` in application/widget/gleise; nur einzelne Aktionen (`AktionGeschwindigkeit`, `AktionStreckenabschnitt`, `AnyAktionSchalten`) werden über `Nachricht` ausgelöst.
- Eine "id" existiert als `GleisId<T>` (`zugkontrolle-id`), aber nur für Gleise. `Geschwindigkeit`/`Streckenabschnitt` werden nach `Name`, `Weiche`/`Kontakt` nach serialisierten Anschlüssen (`*Serialisiert` als HashMap-Key in `SteuerungMaps`) identifiziert.

```
zugkontrolle-gleis/src/steuerung/
  plan.rs            Plan, Aktion*, Ausführen-Trait, async_ausführen!-Macro, SteuerungMaps
  aktualisieren.rs   Steuerung<T> (AsMut sendet Aktualisieren), MitSteuerung
  weiche.rs          Weiche {richtung: Arc<Mutex<Steuerung<R>>>, anschlüsse: Arc<Mutex<A>>}
  geschwindigkeit.rs Geschwindigkeit {leiter: Arc<Mutex<Leiter>>}
  streckenabschnitt.rs Streckenabschnitt {anschluss: Arc<Mutex<OutputAnschluss>>}
  kontakt.rs         Kontakt {letztes_level, anschluss, senders: Arc<Mutex<..>>}
zugkontrolle-gleise/src/{lib.rs,daten.rs,update.rs,nachricht.rs,daten/de_serialisieren.rs}
zugkontrolle-application/src/{lib.rs,update.rs,nachricht.rs,empfänger.rs}
zugkontrolle-id/src/lib.rs   GleisId<T>
```

## Detailed Findings

### Plan-Datenmodell (`zugkontrolle-gleis/src/steuerung/plan.rs`)
- `PlanEnum<Aktion> { aktionen: Vec<Aktion>, endlosschleife: bool }`; `Plan = PlanEnum<Aktion>`, `PlanSerialisiert = PlanEnum<AktionSerialisiert>` (~l.182-190, 213).
- `AktionEnum<Geschwindigkeit, Streckenabschnitt, Schalten, Warten>` mit Varianten `Geschwindigkeit`, `Streckenabschnitt`, `Schalten`, `Warten`, `Ausführen(PlanEnum<Self>)` (verschachtelter Plan). `Aktion` / `AktionSerialisiert` sind Aliase.
- Aktionen:
  - `AktionGeschwindigkeit` {`Geschwindigkeit{geschwindigkeit, wert}`, `Umdrehen`, `Fahrtrichtung`}; hält `Geschwindigkeit` (Arc<Mutex<Leiter>>-Handle) direkt, nicht in `Steuerung<>`.
  - `AktionStreckenabschnitt<S = Steuerung<Streckenabschnitt>>::Strom{streckenabschnitt, fließend}`.
  - `AnyAktionSchalten<Gerade, Kurve, Dreiwege>` → `AktionSchalten<Weiche, Richtung>{weiche, richtung}` mit `Steuerung<Weiche<..>>`.
  - `AktionWarten<K = Steuerung<Kontakt>>`: `WartenAuf{kontakt}` (blockiert auf `warte_auf_trigger`), `WartenFür{zeit}` (`thread::sleep`).
- Serialisierte Varianten ersetzen Handles durch `GeschwindigkeitSerialisiert`, `StreckenabschnittSerialisiert`, `WeicheSerialisiert<..>`, `KontaktSerialisiert`.
- `Einstellungen` (pwm_frequenz, verhältnis_fahrspannung_überspannung, stopp_zeit, umdrehen_zeit, schalten_zeit) aus `Zugtyp` (`From<Zugtyp>`/`From<&Zugtyp>`).

### Ausführen-Trait
- `Ausführen { type Fehler; fn ausführen(&mut self, Einstellungen) -> Result; fn async_ausführen<Nachricht: From<AsyncNachricht>+Send>(&mut self, Einstellungen, Sender<Nachricht>) -> JoinHandle<()> }` (plan.rs ~l.108-125).
- `Plan::ausführen` iteriert sequentiell über `aktionen` (wiederholt bei `endlosschleife`), Fehler mit Aktions-Index (`Fehler{fehler: AktionFehler, aktion}`).
- `Plan::async_ausführen` / `impl_ausführen_simple!` nutzen das Makro `async_ausführen!` (plan.rs ~l.139-173): klont `self`, `std::thread::spawn`, ruft `funktion(&mut clone, args)`, sendet bei Fehler `AsyncNachricht::Fehler{titel, nachricht}`, sonst `AsyncNachricht::Aktualisieren`. Das Makro wird auch in `weiche.rs` und `geschwindigkeit.rs` verwendet.
- `AsyncNachricht` (`Aktualisieren`, `Fehler{..}`) → `Nachricht` via `From` (application/nachricht.rs ~l.312-336): `Aktualisieren` → `AsyncAktualisieren{gleise_neuzeichnen: true}`, `Fehler` → MessageBox.
- Plan-Ausführung einer verschachtelten Aktion läuft komplett in einem einzigen Thread (async) bzw. im Aufrufer-Thread (sync).

### Arc<Mutex<..>>-Vorkommen (parking_lot::Mutex)
- `weiche.rs:44-46`: `richtung: Arc<Mutex<aktualisieren::Steuerung<Richtung>>>`, `anschlüsse: Arc<Mutex<Anschlüsse>>`. `schalten_aux` (l.~125-175) setzt Richtung unter Lock (löst Lock vor `sleep`), hält `anschlüsse`-Lock über den gesamten Schaltvorgang, setzt bei Fehler zurück. `async_schalten` (l.~178-225) klont beide Arcs in den Thread. `richtung()`/`richtung_ausschnitt()` lesen für das Zeichnen. `Serialisiere::anschlüsse(self)` nutzt `Arc::try_unwrap`; bei weiteren Referenzen werden leere `Anschlüsse` zurückgegeben (Kommentar l.~260).
- `geschwindigkeit.rs:464`: `leiter: Arc<Mutex<Leiter>>`; `async_umdrehen_allgemein_aux(mutex: &Arc<Mutex<Self>>, ..)` (l.345, 417) lockt kurz, gibt vor `sleep`/Pwm-Wechsel frei (Makros `umdrehen_mittelleiter!` etc.).
- `streckenabschnitt.rs:35`: `Streckenabschnitt<Anschluss = Arc<Mutex<OutputAnschluss>>>`; `strom`, `strom_umschalten`, `fließend`, `lock_anschluss()` (`MutexGuard`). `anschlüsse(self)` ebenfalls `Arc::try_unwrap`.
- `kontakt.rs:51-55`: `letztes_level: Arc<Mutex<dyn LetztesLevel>>`, `anschluss: Arc<Mutex<Either<InputAnschluss, InputSerialisiert>>>`, `senders: Arc<Mutex<Vec<SomeLevelSender>>>`; Interrupt-Callback (l.~110-135) schreibt Level, sendet `Aktualisieren`, benachrichtigt `senders`. `Drop` setzt Interrupt zurück.
- Außerhalb des Plan-Bereichs: `anschluss/src/pcf8574.rs` (`Arc<Mutex<Pcf8574>>`, `Arc<Mutex<I2cMitPins>>`), `application/src/empfänger.rs:30` (`Arc<Mutex<Receiver<Nachricht>>>`, damit `Empfänger` `Clone` ist).
- Lesende Zugriffe vom GUI (Zeichnen/Serialisieren) auf diese Handles: `Weiche::richtung()`, `Streckenabschnitt::fließend()`, `Geschwindigkeit::aktuelle_geschwindigkeit/aktuelle_fahrtrichtung`, `serialisiere()`.

### `aktualisieren::Steuerung<T>` (`aktualisieren.rs`)
- Wrapper `{steuerung: T, sender: SomeAktualisierenSender}`; `AsMut` sendet bei jedem Zugriff `Aktualisieren` auf den Channel. `AsRef` ist ohne Nachricht. Aktionen (Streckenabschnitt/Weiche/Kontakt) rufen `.as_mut()` zum Ausführen auf.
- `SomeAktualisierenSender` entsteht aus `(Sender<N>, N::from)` (Makro `erstelle_sender_trait_existential!`, `zugkontrolle-util`).
- `MitSteuerung::steuerung_mut(sender)` liefert `Steuerung<&mut ..>` für Gleise (Gerade/Kurve → `Option<Kontakt>`, Weichen-Gleise → `Option<Weiche>`).

### Deserialisierung von Plänen / Identifikation
- `SteuerungMaps` (plan.rs ~l.255-280): HashMaps `GeschwindigkeitSerialisiert→Geschwindigkeit`, `OutputSerialisiert→Streckenabschnitt`, `Gerade/Dreiwege/KurvenWeicheSerialisiert→Weiche`, `KontaktSerialisiert→Kontakt`.
- `PlanSerialisiert::deserialisiere(&SteuerungMaps, &Sender<N>)` → `AktionSerialisiert::deserialisiere`: sucht Handle per Map, klont es, wickelt in `Steuerung::neu(handle, (sender, N::from))`. Fehler: `UnbekannteAnschlüsse` (`Geschwindigkeit|Streckenabschnitte|Weiche|Kontakt`).
- `gleise/src/daten/de_serialisieren.rs:331,646-724`: `bekannte_steuerungen: &mut SteuerungMaps` wird beim Laden aus Gleisen/Geschwindigkeiten/Streckenabschnitten gefüllt; Pläne werden danach deserialisiert, unbekannte Anschlüsse → Fehler/übersprungen (l.708-721). Ältere Formate: `daten/v2..v6.rs`, `v4/plan.rs` (`FehlendeWeichensteuerung`).
- `Zustand` (`gleise/src/daten.rs:177-187`): `geschwindigkeiten: HashMap<geschwindigkeit::Name, Geschwindigkeit>`, `streckenabschnitte: HashMap<streckenabschnitt::Name, (Streckenabschnitt, ..)>`, `gleise: GleiseDaten`, `pläne: HashMap<plan::Name, Plan>`.
- `GleisId<T>` (`zugkontrolle-id/src/lib.rs:22`): `Arc<Id<T>>`, eindeutige `Repräsentation`, `Eq/Ord/Hash`; nur für Gleise (`AnyId`, `AnyDefinitionId` in `zugkontrolle-gleis/src/id`). Weichen/Kontakte sind dort als Steuerung *im* Gleis (`Option<Weiche>`, `Option<Kontakt>`) gespeichert.

### Channel / Nachrichtenfluss (Application)
- `Zugkontrolle::new` (`application/src/lib.rs`, ~l.145): `let (sender, receiver) = channel();` → `Gleise::neu(.., sender.clone())`, Felder `sender: Sender<Nachricht>`, `empfänger: Empfänger::neu(receiver, ())`. `subscription` liefert den `Empfänger` als Recipe (`empfänger.rs`: `try_recv`, `Poll::Pending` bei leer).
- `Zugkontrolle::update` verarbeitet u.a.:
  - `Nachricht::AktionGeschwindigkeit(AktionGeschwindigkeit)` → `async_aktion_ausführen(aktion, Some(AsyncAktualisieren{false}))`
  - `Nachricht::StreckenabschnittUmschalten(AktionStreckenabschnitt)` → `aktion_ausführen` (synchron im update)
  - `Nachricht::WeicheSchalten(AnyAktionSchalten)` → `async_aktion_ausführen(aktion, None)`
  - `Nachricht::AsyncAktualisieren{gleise_neuzeichnen}` → ggf. `gleise_neuzeichnen()`
- `async_aktion_ausführen` (`application/src/update.rs:82-97`): `aktion.async_ausführen(Einstellungen::from(gleise.zugtyp()), self.sender.clone())`, optional zusätzlicher Thread, der `join`t und dann `aktualisieren` sendet. `aktion_ausführen` (l.68-79) führt synchron aus und zeigt Fehler per `MessageBox`.
- `gleise/src/nachricht.rs` und `gleise/src/update.rs` erzeugen `AktionStreckenabschnitt`/`AnyAktionSchalten` bei Klick im Fahren-Modus (Konvertierung `GleiseNachricht → Nachricht` in `application/src/nachricht.rs` ~l.298-310). `widget/src/geschwindigkeit.rs:38` erzeugt `AktionGeschwindigkeit`.
- Alle `Nachricht`-Typen müssen `From<Aktualisieren>`/`From<AsyncNachricht>` + `Send` sein; `Gleise<AktualisierenNachricht>` ist generisch über den Nachrichtentyp.

## Code References
- `zugkontrolle-gleis/src/steuerung/plan.rs:108-125` - `Ausführen`-Trait
- `zugkontrolle-gleis/src/steuerung/plan.rs:139-173` - `async_ausführen!`-Makro (Thread-spawn)
- `zugkontrolle-gleis/src/steuerung/plan.rs` - `PlanEnum`, `Plan::ausführen`, `AktionEnum`, `Aktion*`, `SteuerungMaps`, `deserialisiere`
- `zugkontrolle-gleis/src/steuerung/weiche.rs:41-47,125-225` - Weiche, `schalten_aux`, `async_schalten`
- `zugkontrolle-gleis/src/steuerung/geschwindigkeit.rs:345,417,462-466` - Arc<Mutex<Leiter>>
- `zugkontrolle-gleis/src/steuerung/streckenabschnitt.rs:35-80` - Streckenabschnitt
- `zugkontrolle-gleis/src/steuerung/kontakt.rs:45-135` - Kontakt, Interrupt-Callback
- `zugkontrolle-gleis/src/steuerung/aktualisieren.rs:23-45` - `Steuerung<T>`
- `zugkontrolle-gleise/src/daten.rs:177-187` - `Zustand`
- `zugkontrolle-gleise/src/daten/de_serialisieren.rs:331,646-724` - Laden, `SteuerungMaps`, Pläne
- `zugkontrolle-application/src/lib.rs:~145-160,232-310` - channel-Erzeugung, `update`
- `zugkontrolle-application/src/update.rs:68-97` - `aktion_ausführen`, `async_aktion_ausführen`
- `zugkontrolle-application/src/nachricht.rs:138-235,312-340` - `Nachricht`, `From<AsyncNachricht>`, `From<Aktualisieren>`
- `zugkontrolle-application/src/empfänger.rs:26-73` - `Empfänger`-Subscription
- `zugkontrolle-id/src/lib.rs:22-72` - `GleisId`

## Architecture Documentation
- Konvention: Laufzeit-Typ + `*Serialisiert`-Typ, `Serialisiere`/`Reserviere`-Traits (`zugkontrolle-anschluss::de_serialisieren`).
- Handles sind günstig klonbar (Arc) und werden in Aktionen, Gleisen und Worker-Threads geteilt; Schutz vor gleichzeitigem Zugriff über `parking_lot::Mutex`; GUI-Lesezugriffe locken kurz.
- Rückmeldung von Worker-Threads an die GUI ausschließlich über `mpsc::Sender<Nachricht>`.
- Identifikation: Namen (`geschwindigkeit::Name`, `streckenabschnitt::Name`, `weiche::Name`, `plan::Name`), serialisierte Anschlüsse als Map-Keys, `GleisId<T>` für Gleise.

## Open Questions
- Welche "id" gemeint ist: `GleisId`-artig (neu für Geschwindigkeit/Streckenabschnitt/Weiche/Kontakt) oder bestehende Namen/`*Serialisiert`-Keys; heute existieren Ids nur für Gleise.
- Wer soll die Plan-Sequenzierung übernehmen (Ablauf-Thread, der Nachrichten sendet, vs. Schritt-für-Schritt im `update`), insbesondere für blockierende Aktionen (`WartenAuf`, `WartenFür`, Schaltzeiten, Umdrehen mit `sleep`) und `endlosschleife`/Fehler-Index-Rückmeldung — aktuell lösen das Threads mit `join`/blockierendem Ausführen.
- Wo der Besitz von `Weiche`/`Streckenabschnitt`/`Geschwindigkeit`/`Kontakt` liegen soll, wenn keine Arc-Handles mehr geteilt werden (heute: `Zustand`-Maps und `GleiseDaten`; Weiche/Kontakt zusätzlich in den Gleisen).
- `Kontakt`-Callback und `Empfänger` (`Arc<Mutex<Receiver>>`) sowie `pcf8574` nutzen Arc<Mutex> aus anderen Gründen; nicht Teil der Plan-Implementierung.
- Kein aktueller Aufrufer von `Plan::ausführen` gefunden (UI zum Starten von Plänen nicht vorhanden).
