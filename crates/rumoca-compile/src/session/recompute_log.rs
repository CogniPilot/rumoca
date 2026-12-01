//! Which compile work actually ran: one event per phase a compile computed,
//! as opposed to reusing a cached artifact.
//!
//! The log is off unless a caller opens a capture with [`capture_recomputes`].
//! A capture belongs to the thread that opened it and to the worker threads
//! the compile hands that capture to, so concurrent compiles in other
//! captures, or outside any capture, never appear in it.

use std::cell::RefCell;
use std::collections::BTreeSet;
use std::sync::{Arc, Mutex, PoisonError};

/// A compile phase whose work the log records.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub enum RecomputePhase {
    /// A workspace document was parsed.
    Parse,
    /// The standard resolved tree was built.
    ResolveStandard,
    /// The strict-compile resolved tree was built.
    ResolveStrict,
    /// A model phase ran for one model: instantiate, typecheck, flatten or
    /// lowering to a DAE.
    Model(super::FailedPhase),
}

/// The unit a phase ran for.
#[derive(Debug, Clone, PartialEq, Eq, PartialOrd, Ord)]
pub enum RecomputeUnit {
    /// One document, by URI.
    File(String),
    /// The whole program: resolve builds one tree for every document.
    Program,
    /// One model, by the name it was requested under.
    Model(String),
}

/// One phase that ran for one unit.
#[derive(Debug, Clone, PartialEq, Eq, PartialOrd, Ord)]
pub struct RecomputeEvent {
    pub phase: RecomputePhase,
    pub unit: RecomputeUnit,
}

impl RecomputeEvent {
    pub fn new(phase: RecomputePhase, unit: RecomputeUnit) -> Self {
        Self { phase, unit }
    }
}

/// The events of one capture, independent of the order they ran in.
pub fn recompute_set(events: &[RecomputeEvent]) -> BTreeSet<RecomputeEvent> {
    events.iter().cloned().collect()
}

/// A capture's shared event list. Worker threads hold clones of it.
pub(crate) type RecomputeCapture = Arc<Mutex<Vec<RecomputeEvent>>>;

thread_local! {
    static CAPTURE: RefCell<Option<RecomputeCapture>> = const { RefCell::new(None) };
}

/// Run `work` with a fresh capture open on this thread and return its result
/// with every recompute event the work recorded, in the order recorded.
pub fn capture_recomputes<R>(work: impl FnOnce() -> R) -> (R, Vec<RecomputeEvent>) {
    let capture = RecomputeCapture::default();
    let result = with_recompute_capture(Some(capture.clone()), work);
    let events = std::mem::take(&mut *capture.lock().unwrap_or_else(PoisonError::into_inner));
    (result, events)
}

/// The capture open on this thread, to hand to a worker thread.
fn current_recompute_capture() -> Option<RecomputeCapture> {
    CAPTURE.with(|slot| slot.borrow().clone())
}

/// Run `work` with `capture` open on this thread, restoring the previous one
/// afterwards, also when `work` unwinds.
fn with_recompute_capture<R>(capture: Option<RecomputeCapture>, work: impl FnOnce() -> R) -> R {
    struct Restore(Option<RecomputeCapture>);
    impl Drop for Restore {
        fn drop(&mut self) {
            let previous = self.0.take();
            CAPTURE.with(|slot| *slot.borrow_mut() = previous);
        }
    }
    let _restore = Restore(CAPTURE.with(|slot| slot.replace(capture)));
    work()
}

/// `work` as a closure that runs inside the capture open on this thread now,
/// on whatever thread later calls it: wrap a parallel iterator's per-item
/// work with it so the items' phases land in the caller's capture.
pub(crate) fn in_current_capture<A, R>(
    work: impl Fn(A) -> R + Sync + Send,
) -> impl Fn(A) -> R + Sync + Send {
    let capture = current_recompute_capture();
    move |item| with_recompute_capture(capture.clone(), || work(item))
}

/// [`in_current_capture`] for `map_with` and `for_each_with`, whose per-item
/// work also takes the iterator's per-thread state. Its callers are the
/// channel-fed parallel compiles, which a single-threaded WASM build has not.
#[cfg(not(target_arch = "wasm32"))]
pub(crate) fn in_current_capture_with<S, A, R>(
    work: impl Fn(&mut S, A) -> R + Sync + Send,
) -> impl Fn(&mut S, A) -> R + Sync + Send {
    let capture = current_recompute_capture();
    move |state, item| with_recompute_capture(capture.clone(), || work(state, item))
}

/// Record that `phase` ran for the unit `unit` builds, if a capture is open.
/// With no capture open this is one thread-local read; `unit` is not called.
pub(super) fn record_recompute(phase: RecomputePhase, unit: impl FnOnce() -> RecomputeUnit) {
    CAPTURE.with(|slot| {
        if let Some(capture) = slot.borrow().as_ref() {
            capture
                .lock()
                .unwrap_or_else(PoisonError::into_inner)
                .push(RecomputeEvent::new(phase, unit()));
        }
    });
}
