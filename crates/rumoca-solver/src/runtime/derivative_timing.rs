//! Scoped observation at the component's derivative execution boundary.
use super::timeout::wall_clock_now;
use serde::{Deserialize, Serialize};
use std::{
    cell::{Cell, RefCell},
    time::Duration,
};

const SAMPLES: usize = 128;

/// Successful whole right-hand-side evaluations on the calling thread.
/// Complete FMI callbacks combine dependency refresh with evaluation and
/// cannot provide an isolated sample. Their counters are kept separate.
#[derive(Debug, Default, Clone, PartialEq, Serialize, Deserialize)]
pub struct DerivativeRhsTiming {
    pub calls: u64,
    pub seconds: f64,
    /// Most recent 128 positive RHS durations in chronological order. Calls
    /// below the platform timer resolution still contribute to `calls`.
    pub samples_ns: Vec<u64>,
    pub fused_calls: u64,
    pub fused_seconds: f64,
}

#[derive(Default)]
struct Recording {
    timing: DerivativeRhsTiming,
    cursor: usize,
}

pub(crate) enum Block {
    Rhs,
    Fused,
}

impl Recording {
    fn add(&mut self, block: Block, elapsed: Duration) {
        let timing = &mut self.timing;
        if matches!(block, Block::Fused) {
            timing.fused_calls += 1;
            timing.fused_seconds += elapsed.as_secs_f64();
            return;
        }
        timing.calls += 1;
        timing.seconds += elapsed.as_secs_f64();
        let ns = u64::try_from(elapsed.as_nanos()).unwrap_or(u64::MAX);
        if ns == 0 {
            return;
        }
        if timing.samples_ns.len() < SAMPLES {
            timing.samples_ns.push(ns);
        } else {
            timing.samples_ns[self.cursor] = ns;
            self.cursor = (self.cursor + 1) % SAMPLES;
        }
    }

    fn finish(mut self) -> DerivativeRhsTiming {
        self.timing.samples_ns.rotate_left(self.cursor);
        self.timing
    }
}

thread_local! {
    // Ordinary calls touch only this flag. Clock reads, sample storage and
    // destruction of its thread-local state are confined to opted-in runs.
    static ENABLED: Cell<bool> = const { Cell::new(false) };
    static RECORDING: RefCell<Recording> = RefCell::default();
}

struct Restore(Option<Recording>);

impl Drop for Restore {
    fn drop(&mut self) {
        ENABLED.set(self.0.is_some());
        RECORDING.set(self.0.take().unwrap_or_default());
    }
}

/// Observe derivative work performed by `run` on this thread. Warm the model
/// before entering this scope. Nested scopes collect independent samples.
/// The computation, result and error handling are unchanged.
pub fn measure_derivative_rhs<T>(run: impl FnOnce() -> T) -> (T, DerivativeRhsTiming) {
    let previous = ENABLED.replace(true);
    let _restore = Restore(previous.then(|| RECORDING.take()));
    let value = run();
    (value, RECORDING.take().finish())
}

#[inline]
pub(crate) fn timed<T, E>(block: Block, run: impl FnOnce() -> Result<T, E>) -> Result<T, E> {
    let start = ENABLED.get().then(wall_clock_now);
    let result = run();
    if let Some(start) = start
        && result.is_ok()
    {
        let elapsed = start.elapsed();
        RECORDING.with_borrow_mut(|record| record.add(block, elapsed));
    }
    result
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn bounded_samples_exclude_fused_calls_and_clock_ties() {
        let mut recording = Recording::default();
        recording.add(Block::Fused, Duration::from_secs(2));
        for n in 0..=150 {
            recording.add(Block::Rhs, Duration::from_nanos(n));
        }
        let result = recording.finish();
        assert_eq!(result.calls, 151);
        assert_eq!(result.fused_calls, 1);
        assert_eq!(result.fused_seconds, 2.);
        assert_eq!(result.samples_ns, (23..=150).collect::<Vec<_>>());
    }

    #[test]
    fn opt_in_is_thread_local_and_restored_on_error_and_unwind() {
        assert!(!ENABLED.get());
        let (_, outer) = measure_derivative_rhs(|| {
            timed(Block::Rhs, || Ok::<_, ()>(())).unwrap();
            let (result, inner) = measure_derivative_rhs(|| {
                timed(Block::Fused, || Ok::<_, ()>(())).unwrap();
                timed(Block::Rhs, || Err::<(), _>("failed"))
            });
            assert_eq!(result, Err("failed"));
            assert_eq!(inner.fused_calls, 1);
            assert_eq!(inner.calls, 0);
            assert!(
                std::panic::catch_unwind(|| measure_derivative_rhs(|| panic!("stop"))).is_err()
            );
            assert!(ENABLED.get());
            assert!(!std::thread::spawn(|| ENABLED.get()).join().unwrap());
        });
        assert_eq!(outer.calls, 1);
        assert_eq!(outer.fused_calls, 0);
        assert!(!ENABLED.get());
    }
}
