//! Auf channel-Nachricht wartende [`Subscription`](iced::Subscription).

use std::{
    any::TypeId,
    fmt::{self, Debug, Formatter},
    hash::Hash,
    pin::Pin,
    task::{Context, Poll},
};

use iced_futures::futures::stream::Stream;
use iced_futures::{
    BoxStream,
    subscription::{EventStream, Hasher, Recipe},
};
use smol::channel::Receiver;

/// Warte auf eine Nachricht, kann als Ergebnis von
/// [`subscription`](iced::Application::subscription)
/// über [`from_recipe`](iced::Subscription::from_recipe) verwendet werden.
pub struct Empfänger<Nachricht, Id = ()> {
    /// Eine Id für den Empfänger, um unterschiedliche [`Hash`]-Werte zu erhalten.
    id: Id,
    /// Kanal mit eigener Registrierung für ausstehende Stream-Abfragen.
    receiver: Pin<Box<Receiver<Nachricht>>>,
}

impl<Nachricht, Id: Clone> Clone for Empfänger<Nachricht, Id> {
    fn clone(&self) -> Self {
        Empfänger {
            id: self.id.clone(),
            receiver: Box::pin(self.receiver.as_ref().get_ref().clone()),
        }
    }
}

impl<Nachricht, Id: Debug> Debug for Empfänger<Nachricht, Id> {
    fn fmt(&self, formatter: &mut Formatter<'_>) -> fmt::Result {
        formatter
            .debug_struct("Empfänger")
            .field("id", &self.id)
            .field("receiver", &self.receiver)
            .finish()
    }
}

impl<Nachricht, Id> Empfänger<Nachricht, Id> {
    /// Erstelle einen neuen [`Empfänger`].
    pub fn neu(receiver: Receiver<Nachricht>, id: Id) -> Self {
        Empfänger { id, receiver: Box::pin(receiver) }
    }
}

impl<Nachricht, Id> Recipe for Empfänger<Nachricht, Id>
where
    Nachricht: Send + 'static,
    Id: Hash + Unpin + Send + 'static,
{
    type Output = Nachricht;

    fn hash(&self, state: &mut Hasher) {
        TypeId::of::<Id>().hash(state);
        TypeId::of::<Empfänger<Nachricht, Id>>().hash(state);
        self.id.hash(state);
    }

    fn stream(self: Box<Self>, _input: EventStream) -> BoxStream<Self::Output> {
        Box::pin(self)
    }
}

impl<Nachricht, Id: Unpin> Stream for Empfänger<Nachricht, Id> {
    type Item = Nachricht;

    fn poll_next(self: Pin<&mut Self>, cx: &mut Context<'_>) -> Poll<Option<Self::Item>> {
        // Der Receiver bewahrt seinen Listener über Pending hinweg auf. Ein bei jedem
        // poll_next neu erzeugtes recv()-Future würde ihn beim Drop wieder entfernen.
        self.get_mut().receiver.as_mut().poll_next(cx)
    }
}

#[cfg(test)]
mod test {
    use std::sync::{
        Arc,
        atomic::{AtomicUsize, Ordering},
    };
    use std::task::{Wake, Waker};

    use smol::channel;

    use super::*;

    #[derive(Default)]
    struct Aufwecken(AtomicUsize);

    impl Wake for Aufwecken {
        fn wake(self: Arc<Self>) {
            let _ = self.0.fetch_add(1, Ordering::SeqCst);
        }

        fn wake_by_ref(self: &Arc<Self>) {
            let _ = self.0.fetch_add(1, Ordering::SeqCst);
        }
    }

    #[test]
    fn stream_weckt_auf_und_beendet_nach_letzter_nachricht() {
        let (sender, receiver) = channel::unbounded();
        let mut empfänger = Empfänger::neu(receiver, ());
        let aufwecken = Arc::new(Aufwecken::default());
        let waker = Waker::from(Arc::clone(&aufwecken));
        let mut cx = Context::from_waker(&waker);

        assert!(Pin::new(&mut empfänger).poll_next(&mut cx).is_pending());
        sender.try_send(1).expect("Nachricht senden");
        sender.try_send(2).expect("Nachricht senden");
        assert!(aufwecken.0.load(Ordering::SeqCst) > 0);
        drop(sender);
        assert_eq!(Pin::new(&mut empfänger).poll_next(&mut cx), Poll::Ready(Some(1)));
        assert_eq!(Pin::new(&mut empfänger).poll_next(&mut cx), Poll::Ready(Some(2)));
        assert_eq!(Pin::new(&mut empfänger).poll_next(&mut cx), Poll::Ready(None));
    }

    #[test]
    fn aktueller_waker_wird_verwendet() {
        let (sender, receiver) = channel::unbounded();
        let mut empfänger = Empfänger::neu(receiver, ());
        let erster = Arc::new(Aufwecken::default());
        let zweiter = Arc::new(Aufwecken::default());
        let erster_waker = Waker::from(Arc::clone(&erster));
        let zweiter_waker = Waker::from(Arc::clone(&zweiter));
        assert!(
            Pin::new(&mut empfänger)
                .poll_next(&mut Context::from_waker(&erster_waker))
                .is_pending()
        );
        assert!(
            Pin::new(&mut empfänger)
                .poll_next(&mut Context::from_waker(&zweiter_waker))
                .is_pending()
        );
        sender.try_send(1).expect("Nachricht senden");
        assert!(zweiter.0.load(Ordering::SeqCst) > 0);
        assert_eq!(
            Pin::new(&mut empfänger).poll_next(&mut Context::from_waker(&zweiter_waker)),
            Poll::Ready(Some(1))
        );
    }

    #[test]
    fn klone_teilen_den_kanal_und_werden_bei_schliessung_aufgeweckt() {
        let (sender, receiver) = channel::unbounded();
        let mut erster = Empfänger::neu(receiver, ());
        let mut zweiter = erster.clone();
        let aufwecken = Arc::new(Aufwecken::default());
        let waker = Waker::from(Arc::clone(&aufwecken));
        let mut cx = Context::from_waker(&waker);
        sender.try_send(42).expect("Nachricht senden");
        assert_eq!(Pin::new(&mut erster).poll_next(&mut cx), Poll::Ready(Some(42)));
        assert!(Pin::new(&mut zweiter).poll_next(&mut cx).is_pending());
        drop(sender);
        assert!(aufwecken.0.load(Ordering::SeqCst) > 0);
        assert_eq!(Pin::new(&mut zweiter).poll_next(&mut cx), Poll::Ready(None));
    }
}
