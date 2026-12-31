//! [update](iced::widget::canvas::Program::update)-Methode für [`Gleise`].

use std::time::{Duration, Instant};

use either::Either;
use iced::{
    Point, Rectangle, Renderer,
    mouse::{self, Cursor},
    touch::{self, Finger},
    widget::{
        Action,
        canvas::{Event, Program},
    },
};
use log::{debug, error, trace, warn};
use nonempty::{NonEmpty, nonempty};
use zugkontrolle_anschluss::polarität::Fließend;
use zugkontrolle_gleis::{
    id::AnyIdSteuerung,
    steuerung::{
        plan::{AktionSchalten, AktionStreckenabschnitt, AnyAktionSchalten, GeradeWeicheId},
        status::StreckenabschnittStatus,
        streckenabschnitt::Name as StreckenabschnittName,
    },
    weiche,
};
use zugkontrolle_modell::zustand::{Anlage, BewegenFehler, EntfernenFehler, GleisAnPosition};
use zugkontrolle_typen::{canvas::Position, skalar::Skalar, vektor::Vektor, winkel::Winkel};
use zugkontrolle_util::event_status::EventStatus;

use crate::{
    Gleise, KlickQuelle, ModusDaten,
    nachricht::{Gehalten, Nachricht, ZustandAktualisieren, ZustandAktualisierenEnum},
    util::berechne_canvas_position,
};

/// Maximale Zeit, innerhalb der ein zweiter Klick als Doppelklick gewertet wird.
const DOUBLE_CLICK_TIME: Duration = Duration::from_millis(200);

/// Aktion für ein im Modus "Bauen" angeklicktes Gleis.
fn aktion_bauen(
    nachrichten: &mut Vec<Nachricht>,
    gleis_steuerung: AnyIdSteuerung,
    quelle: KlickQuelle,
    now: Instant,
    letzter_klick: Option<&(KlickQuelle, Instant)>,
    halte_position: Vektor,
    winkel: Winkel,
) {
    let diff = letzter_klick
        .as_ref()
        .and_then(|(letzte_quelle, letzte_zeit)| {
            let selbe_klick_art = matches!(
                (letzte_quelle, quelle),
                (KlickQuelle::Maus, KlickQuelle::Maus)
                    | (KlickQuelle::Touch(_), KlickQuelle::Touch(_))
            );
            if selbe_klick_art { now.checked_duration_since(*letzte_zeit) } else { None }
        })
        .unwrap_or(Duration::MAX);
    let gleis_steuerung_serialisiert = gleis_steuerung.serialisiere();
    if diff < DOUBLE_CLICK_TIME {
        nachrichten.push(Nachricht::AnschlüsseAnpassen(gleis_steuerung_serialisiert));
    } else {
        nachrichten.push(Nachricht::from(ZustandAktualisierenEnum::GehaltenAktualisieren(
            quelle,
            Some(Gehalten { gleis_steuerung, halte_position, winkel, bewegt: false }),
        )));
    }
}

/// Aktion für ein im Modus "Fahren" angeklicktes Gleis.
fn aktion_fahren(
    gleis_steuerung: AnyIdSteuerung,
    streckenabschnitt_name: Option<StreckenabschnittName>,
    streckenabschnitt: Option<&StreckenabschnittStatus>,
) -> Option<Nachricht> {
    use zugkontrolle_gleis::id::AnyIdSteuerung::{
        DreiwegeWeiche, Gerade, Kreuzung, Kurve, KurvenWeiche, SKurvenWeiche, Weiche,
    };
    match gleis_steuerung {
        Gerade(_, _) | Kurve(_, _) => {
            let name = streckenabschnitt_name?;
            let status = streckenabschnitt?;
            let fließend = if status.fließend == Fließend::Fließend {
                Fließend::Gesperrt
            } else {
                Fließend::Fließend
            };
            Some(Nachricht::StreckenabschnittUmschalten(AktionStreckenabschnitt::Strom {
                streckenabschnitt: name,
                fließend,
            }))
        },
        Weiche(id, steuerung) => {
            let richtung = match steuerung.as_ref().map(|weiche| weiche.richtung) {
                Some(weiche::gerade::Richtung::Gerade) => weiche::gerade::Richtung::Kurve,
                _ => weiche::gerade::Richtung::Gerade,
            };
            Some(Nachricht::WeicheSchalten(AnyAktionSchalten::SchalteGerade(AktionSchalten {
                weiche: GeradeWeicheId::Weiche(id),
                richtung,
            })))
        },
        SKurvenWeiche(id, steuerung) => {
            let richtung = match steuerung.as_ref().map(|weiche| weiche.richtung) {
                Some(weiche::gerade::Richtung::Gerade) => weiche::gerade::Richtung::Kurve,
                _ => weiche::gerade::Richtung::Gerade,
            };
            Some(Nachricht::WeicheSchalten(AnyAktionSchalten::SchalteGerade(AktionSchalten {
                weiche: GeradeWeicheId::SKurvenWeiche(id),
                richtung,
            })))
        },
        Kreuzung(id, steuerung) => {
            let richtung = match steuerung.as_ref().map(|weiche| weiche.richtung) {
                Some(weiche::gerade::Richtung::Gerade) => weiche::gerade::Richtung::Kurve,
                _ => weiche::gerade::Richtung::Gerade,
            };
            Some(Nachricht::WeicheSchalten(AnyAktionSchalten::SchalteGerade(AktionSchalten {
                weiche: GeradeWeicheId::Kreuzung(id),
                richtung,
            })))
        },
        KurvenWeiche(id, steuerung) => {
            let richtung = match steuerung.as_ref().map(|weiche| weiche.richtung) {
                Some(weiche::kurve::Richtung::Innen) => weiche::kurve::Richtung::Außen,
                _ => weiche::kurve::Richtung::Innen,
            };
            Some(Nachricht::WeicheSchalten(AnyAktionSchalten::SchalteKurve(AktionSchalten {
                weiche: id,
                richtung,
            })))
        },
        DreiwegeWeiche(id, steuerung) => {
            let richtung = match steuerung.as_ref().map(|weiche| weiche.richtung.aktuelle_richtung)
            {
                Some(weiche::dreiwege::Richtung::Gerade) => weiche::dreiwege::Richtung::Links,
                Some(weiche::dreiwege::Richtung::Links) => weiche::dreiwege::Richtung::Rechts,
                _ => weiche::dreiwege::Richtung::Gerade,
            };
            Some(Nachricht::WeicheSchalten(AnyAktionSchalten::SchalteDreiwege(AktionSchalten {
                weiche: id,
                richtung,
            })))
        },
    }
}

/// Führe die Aktion für das Gleis an der Position des `cursor_oder_finger` aus.
fn aktion_gleis_an_position(
    bounds: Rectangle,
    cursor_or_finger: Either<Cursor, (Finger, Point)>,
    modus: &ModusDaten,
    zustand: &Anlage,
    pivot: &Position,
    skalieren: Skalar,
) -> (EventStatus, Vec<Nachricht>) {
    let mut nachrichten = Vec::new();
    let mut status = EventStatus::Ignored;
    let (cursor, aktueller_klick) = match cursor_or_finger {
        Either::Left(cursor) => (cursor, KlickQuelle::Maus),
        Either::Right((finger, position)) => {
            (Cursor::Available(position), KlickQuelle::Touch(finger))
        },
    };
    if cursor.is_over(bounds)
        && let Some(canvas_pos) = berechne_canvas_position(&bounds, &cursor, pivot, skalieren)
    {
        let gleis_an_position = zustand.gleis_an_position(canvas_pos);
        match modus {
            ModusDaten::Bauen { gehalten: _, letzter_klick } => {
                let now = Instant::now();
                nachrichten.push(Nachricht::from(ZustandAktualisierenEnum::LetzterKlick(
                    aktueller_klick,
                    now,
                )));
                if let Some(GleisAnPosition {
                    id_steuerung,
                    position: halte_position,
                    winkel,
                    streckenabschnitt_name: _,
                    streckenabschnitt: _,
                }) = gleis_an_position
                {
                    aktion_bauen(
                        &mut nachrichten,
                        id_steuerung,
                        aktueller_klick,
                        now,
                        letzter_klick.as_ref(),
                        halte_position,
                        winkel,
                    );
                    status = EventStatus::Captured;
                }
            },
            ModusDaten::Fahren => {
                if let Some(GleisAnPosition {
                    id_steuerung,
                    position: _,
                    winkel: _,
                    streckenabschnitt_name,
                    streckenabschnitt,
                }) = gleis_an_position
                {
                    let nachricht =
                        aktion_fahren(id_steuerung, streckenabschnitt_name, streckenabschnitt);

                    if let Some(nachricht) = nachricht {
                        nachrichten.push(nachricht);
                        status = EventStatus::Captured;
                    }
                }
            },
        }
    }
    (status, nachrichten)
}

impl<AktualisierenNachricht> Gleise<AktualisierenNachricht> {
    /// Behandle ein [`mouse::Event::ButtonPressed`]-, oder [`touch::Event::FingerPressed`]-Event.
    fn maus_oder_touch_pressed(
        &self,
        cursor_oder_finger: Either<Cursor, (Finger, Point)>,
        bounds: Rectangle,
        event_status: &mut EventStatus,
        messages: &mut NonEmpty<Nachricht>,
    ) {
        let Gleise {
            zustand,
            pivot,
            skalieren,
            modus,
            sender: _,
            canvas: _,
            letzte_maus_position: _,
            letzte_canvas_größe: _,
        } = self;
        let (status, nachrichten) =
            aktion_gleis_an_position(bounds, cursor_oder_finger, modus, zustand, pivot, *skalieren);
        *event_status = status;
        messages.extend(nachrichten);
    }

    /// Behandle ein [`mouse::Event::ButtonReleased`]-,
    /// oder [`touch::Event::FingerLifted`]/[`touch::Event::FingerLost`]-Event.
    fn maus_oder_touch_released(
        &self,
        cursor_oder_finger: Either<Cursor, (Finger, Point)>,
        bounds: Rectangle,
        event_status: &mut EventStatus,
        messages: &mut NonEmpty<Nachricht>,
    ) {
        let (cursor, quelle) = match cursor_oder_finger {
            Either::Left(cursor) => (cursor, KlickQuelle::Maus),
            Either::Right((finger, position)) => {
                (Cursor::Available(position), KlickQuelle::Touch(finger))
            },
        };
        if let ModusDaten::Bauen { gehalten, letzter_klick: _ } = &self.modus
            && let Some(Gehalten { gleis_steuerung, bewegt, halte_position: _, winkel: _ }) =
                gehalten.get(&quelle)
        {
            let gleis_id = gleis_steuerung.id();
            if *bewegt {
                if !cursor.is_over(bounds) {
                    messages
                        .push(Nachricht::from(ZustandAktualisierenEnum::GleisEntfernen(gleis_id)));
                }
            } else {
                // setze Streckenabschnitt, falls Maus (von ButtonPressed) nicht bewegt
                messages.push(Nachricht::SetzeStreckenabschnitt(gleis_id));
            }
            messages.push(Nachricht::from(ZustandAktualisierenEnum::GehaltenAktualisieren(
                quelle, None,
            )));
            *event_status = EventStatus::Captured;
        }
    }

    /// Behandle ein [`mouse::Event::CursorMoved`]-, oder [`touch::Event::FingerMoved`]-Event.
    fn maus_oder_touch_moved(
        &self,
        cursor_oder_finger: Either<Point, (Finger, Point)>,
        bounds: Rectangle,
        event_status: &mut EventStatus,
        messages: &mut NonEmpty<Nachricht>,
    ) {
        let (position, quelle) = match cursor_oder_finger {
            Either::Left(position) => (position, KlickQuelle::Maus),
            Either::Right((finger, position)) => (position, KlickQuelle::Touch(finger)),
        };
        if let Some(canvas_pos) = berechne_canvas_position(
            &bounds,
            &Cursor::Available(position),
            &self.pivot,
            self.skalieren,
        ) {
            if let KlickQuelle::Maus = quelle {
                messages.push(Nachricht::from(ZustandAktualisierenEnum::LetzteMausPosition(
                    canvas_pos,
                )));
            }
            if let ModusDaten::Bauen { gehalten, letzter_klick: _ } = &self.modus
                && gehalten.contains_key(&quelle)
            {
                messages.push(Nachricht::from(ZustandAktualisierenEnum::GehaltenBewegen(
                    quelle, canvas_pos,
                )));
            }
            *event_status = EventStatus::Captured;
        }
    }

    #[expect(
        clippy::unnecessary_wraps,
        reason = "Event: Kopiere Signatur von [`Program::update`]."
    )]
    /// [update](iced::widget::canvas::Program::update)-Methode für [`Gleise`].
    pub(crate) fn update_impl<Thema>(
        &self,
        _state: &mut <Self as Program<NonEmpty<Nachricht>, Thema, Renderer>>::State,
        event: &Event,
        bounds: Rectangle,
        cursor: Cursor,
    ) -> Option<Action<NonEmpty<Nachricht>>>
    where
        Gleise<AktualisierenNachricht>: Program<NonEmpty<Nachricht>, Thema, Renderer>,
    {
        let mut event_status = EventStatus::Ignored;
        let mut messages =
            nonempty![Nachricht::from(ZustandAktualisierenEnum::LetzteCanvasGröße(Vektor {
                x: Skalar(bounds.width),
                y: Skalar(bounds.height),
            }))];
        match &event {
            Event::Mouse(_) | Event::Touch(_) => trace!("{event:?}"),
            Event::Keyboard(_) | Event::Window(_) | Event::InputMethod(_) => {},
        }
        match event {
            Event::Mouse(mouse::Event::ButtonPressed(mouse::Button::Left)) => self
                .maus_oder_touch_pressed(
                    Either::Left(cursor),
                    bounds,
                    &mut event_status,
                    &mut messages,
                ),
            Event::Touch(touch::Event::FingerPressed { id, position }) => self
                .maus_oder_touch_pressed(
                    Either::Right((*id, *position)),
                    bounds,
                    &mut event_status,
                    &mut messages,
                ),
            Event::Mouse(mouse::Event::ButtonReleased(mouse::Button::Left)) => self
                .maus_oder_touch_released(
                    Either::Left(cursor),
                    bounds,
                    &mut event_status,
                    &mut messages,
                ),
            Event::Touch(
                touch::Event::FingerLifted { id, position }
                | touch::Event::FingerLost { id, position },
            ) => self.maus_oder_touch_released(
                Either::Right((*id, *position)),
                bounds,
                &mut event_status,
                &mut messages,
            ),
            Event::Mouse(mouse::Event::CursorMoved { position }) => self.maus_oder_touch_moved(
                Either::Left(*position),
                bounds,
                &mut event_status,
                &mut messages,
            ),
            Event::Touch(touch::Event::FingerMoved { id, position }) => self.maus_oder_touch_moved(
                Either::Right((*id, *position)),
                bounds,
                &mut event_status,
                &mut messages,
            ),
            Event::Mouse(_) | Event::Keyboard(_) | Event::Window(_) | Event::InputMethod(_) => {},
        }
        let mut action = Action::publish(messages);
        if event_status == EventStatus::Captured {
            self.canvas.leeren();
            action = action.and_capture();
        }
        Some(action)
    }
}

/// Fehler, die bei [`zustand_aktualisieren`](Gleise::zustand_aktualisieren) auftreten können.
#[derive(Debug, Clone, zugkontrolle_macros::From)]
pub enum AktualisierenFehler {
    /// Fehler beim Bewegen eines Gleises.
    BewegenFehler(BewegenFehler),
    /// Fehler beim Entfernen eines Gleises.
    EntfernenFehler(EntfernenFehler),
}

impl<AktualisierenNachricht> Gleise<AktualisierenNachricht> {
    /// Folge-Method für [`update`](Gleise::update), in der die notwendigen
    /// Zustands-Änderungen durchgeführt werden.
    ///
    /// ## Errors
    ///
    /// Fehler beim aktualisieren des Zustandes, z.B. bewegen eines gehaltenen Gleises.
    pub fn zustand_aktualisieren(
        &mut self,
        nachricht: ZustandAktualisieren,
    ) -> Result<(), AktualisierenFehler> {
        match nachricht.zustand_aktualisieren_enum() {
            ZustandAktualisierenEnum::LetzteMausPosition(position) => {
                self.letzte_maus_position = position;
                Ok(())
            },
            ZustandAktualisierenEnum::LetzterKlick(quelle, zeitpunkt) => {
                if let ModusDaten::Bauen { letzter_klick, gehalten: _ } = &mut self.modus {
                    *letzter_klick = Some((quelle, zeitpunkt));
                } else {
                    error!("LetzterKlick-Nachricht im {:?}-Modus!", self.modus);
                }
                Ok(())
            },
            ZustandAktualisierenEnum::LetzteCanvasGröße(größe) => {
                self.letzte_canvas_größe = größe;
                Ok(())
            },
            ZustandAktualisierenEnum::GehaltenAktualisieren(quelle, wert) => {
                if let ModusDaten::Bauen { gehalten, letzter_klick: _ } = &mut self.modus {
                    if let Some(wert) = wert {
                        let bisher = gehalten.insert(quelle, wert);
                        if bisher.is_some() {
                            trace!("Aktualisiere gehaltenes Gleis für {quelle:?}.");
                        } else {
                            debug!("Neues gehaltenes Gleis für {quelle:?}.");
                        }
                    } else {
                        let bisher = gehalten.remove(&quelle);
                        if bisher.is_some() {
                            debug!("Gehaltenes Gleis für {quelle:?} entfernt.");
                        } else {
                            warn!(
                                "Gehaltenes Gleis für {quelle:?} soll entfernt werden, aber ist \
                                 nicht vorhanden!"
                            );
                        }
                    }
                } else {
                    error!("GehaltenAktualisieren-Nachricht im {:?}-Modus!", self.modus);
                }
                Ok(())
            },
            ZustandAktualisierenEnum::GehaltenBewegen(quelle, canvas_pos) => {
                self.gehalten_bewegen(&quelle, canvas_pos)?;
                Ok(())
            },
            ZustandAktualisierenEnum::GleisEntfernen(gleis_id) => {
                let _id = self.entfernen(gleis_id)?;
                Ok(())
            },
        }
    }
}

#[cfg(test)]
mod test {
    use zugkontrolle_anschluss::{OutputSerialisiert, polarität::Polarität};
    use zugkontrolle_gleis::{
        gerade::Gerade, kurve::Kurve, steuerung::streckenabschnitt::StreckenabschnittSerialisiert,
    };
    use zugkontrolle_id::GleisId;
    use zugkontrolle_typen::farbe::Farbe;

    use super::{
        AktionStreckenabschnitt, AnyIdSteuerung, Fließend, Nachricht, StreckenabschnittName,
        StreckenabschnittStatus, aktion_fahren,
    };

    #[test]
    fn gerade_und_kurve_schalten_zugeordneten_streckenabschnitt_um() {
        let gleise = [
            AnyIdSteuerung::Gerade(GleisId::<Gerade>::neu().expect("Geraden-Id"), None),
            AnyIdSteuerung::Kurve(GleisId::<Kurve>::neu().expect("Kurven-Id"), None),
        ];
        let name = StreckenabschnittName("Abschnitt".to_owned());
        let serialisiert = StreckenabschnittSerialisiert::neu_serialisiert(
            Farbe::default(),
            OutputSerialisiert::Pin { pin: 1, polarität: Polarität::Normal },
        );
        for gleis in gleise {
            for (alt, erwartet) in
                [(Fließend::Fließend, Fließend::Gesperrt), (Fließend::Gesperrt, Fließend::Fließend)]
            {
                let status = StreckenabschnittStatus::neu(serialisiert.clone(), alt);
                assert!(matches!(
                    aktion_fahren(gleis.clone(), Some(name.clone()), Some(&status)),
                    Some(Nachricht::StreckenabschnittUmschalten(
                        AktionStreckenabschnitt::Strom { streckenabschnitt, fließend }
                    )) if streckenabschnitt == name && fließend == erwartet
                ));
                assert!(aktion_fahren(gleis.clone(), None, Some(&status)).is_none());
            }
            assert!(aktion_fahren(gleis, Some(name.clone()), None).is_none());
        }
    }
}
