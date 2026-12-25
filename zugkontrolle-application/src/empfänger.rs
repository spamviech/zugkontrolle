//! Auf channel-Nachricht wartende [`Subscription`](iced::Subscription).

use std::{
    any::TypeId,
    collections::VecDeque,
    fmt::{Debug, Formatter},
    hash::Hash,
    pin::Pin,
    sync::Arc,
    sync::mpsc::Receiver,
    task::{Context, Poll, Waker},
};

use iced_futures::futures::stream::Stream;
use iced_futures::{
    BoxStream,
    subscription::{EventStream, Hasher, Recipe},
};
use parking_lot::Mutex;

/// Warte auf eine Nachricht, kann als Ergebnis von
/// [`subscription`](iced::Application::subscription)
/// über [`from_recipe`](iced::Subscription::from_recipe) verwendet werden.
pub struct Empfänger<Nachricht, Id = ()> {
    /// Eine Id für den Empfänger, um unterschiedliche [`Hash`]-Werte zu erhalten.
    id: Id,
    /// Bereits empfangene Nachrichten, die auf die Stream-Abfrage warten.
    nachrichten: Arc<Mutex<VecDeque<Nachricht>>>,
    /// Iced-Task, der nach einer neuen Nachricht aufgeweckt werden muss.
    waker: Arc<Mutex<Option<Waker>>>,
}

impl<Nachricht, Id: Clone> Clone for Empfänger<Nachricht, Id> {
    fn clone(&self) -> Self {
        Empfänger {
            id: self.id.clone(),
            nachrichten: Arc::clone(&self.nachrichten),
            waker: Arc::clone(&self.waker),
        }
    }
}

impl<Nachricht, Id: Debug> Debug for Empfänger<Nachricht, Id> {
    fn fmt(&self, formatter: &mut Formatter<'_>) -> std::fmt::Result {
        formatter.debug_struct("Empfänger").field("id", &self.id).finish()
    }
}

impl<Nachricht: Send + 'static, Id> Empfänger<Nachricht, Id> {
    /// Erstelle einen neuen [`Empfänger`].
    pub fn neu(receiver: Receiver<Nachricht>, id: Id) -> Self {
        let nachrichten = Arc::new(Mutex::new(VecDeque::new()));
        let waker = Arc::new(Mutex::new(None::<Waker>));

        let poller_nachrichten = Arc::clone(&nachrichten);
        let poller_waker = Arc::clone(&waker);
        std::thread::Builder::new()
            .name("nachrichten-empfänger".to_owned())
            .spawn(move || {
                while let Ok(nachricht) = receiver.recv() {
                    poller_nachrichten.lock().push_back(nachricht);
                    if let Some(waker) = poller_waker.lock().as_ref() {
                        waker.wake_by_ref();
                    }
                }
            })
            .expect("Nachrichten-Empfänger konnte nicht gestartet werden");

        Empfänger { id, nachrichten, waker }
    }
}

impl<Nachricht, Id> Recipe for Empfänger<Nachricht, Id>
where
    Nachricht: Unpin + Send + 'static,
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

impl<Nachricht: Unpin, Id: Unpin> Stream for Empfänger<Nachricht, Id> {
    type Item = Nachricht;

    fn poll_next(self: Pin<&mut Self>, cx: &mut Context<'_>) -> Poll<Option<Self::Item>> {
        let unpinned = Pin::into_inner(self);
        *unpinned.waker.lock() = Some(cx.waker().clone());

        if let Some(nachricht) = unpinned.nachrichten.lock().pop_front() {
            Poll::Ready(Some(nachricht))
        } else {
            Poll::Pending
        }
    }
}
