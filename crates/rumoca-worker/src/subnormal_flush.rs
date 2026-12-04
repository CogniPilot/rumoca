//! Flushing subnormal values to zero, for the MSL speed gauge's timing-only
//! control run and nothing else. The flush covers the simulation stage only:
//! compiling, lowering, building and initializing run as in the plain run.
//!
//! Some CI runners charge two orders of magnitude more for arithmetic on
//! subnormal values. To tell that host cost from a rumoca slowdown, the gauge
//! times a model a second time with subnormals flushed to zero (FTZ and DAZ)
//! and compares. Flushing changes the trajectory, so a run with it produces no
//! trace and no result anyone reads: the worker accepts its
//! `--flush-subnormals` flag only for a `timing_only` request, and refuses it
//! otherwise.

/// Whether a request runs with subnormals flushed: only when it was asked for
/// and the request is timing-only, on a host that can do it.
pub fn flush_decision(requested: bool, timing_only: bool) -> Result<bool, String> {
    if !requested {
        return Ok(false);
    }
    if !timing_only {
        return Err(
            "--flush-subnormals is accepted only for a timing-only request: flushing \
                    subnormals changes the trajectory, so no trace or result may come from the run"
                .to_string(),
        );
    }
    if cfg!(target_arch = "x86_64") {
        Ok(true)
    } else {
        Err("unavailable: this architecture has no subnormal flush here".to_string())
    }
}

/// Subnormals flushed to zero on this thread until the guard drops, which
/// restores the thread's previous floating-point control state, also when the
/// guarded code panics.
pub struct FlushGuard {
    #[cfg(target_arch = "x86_64")]
    saved: u32,
}

impl FlushGuard {
    /// Flush subnormals on this thread; `None` where it cannot be done.
    pub fn engage() -> Option<Self> {
        #[cfg(target_arch = "x86_64")]
        {
            let saved = mxcsr::update(|value| value | mxcsr::FTZ_DAZ);
            Some(Self { saved })
        }
        #[cfg(not(target_arch = "x86_64"))]
        {
            None
        }
    }
}

impl Drop for FlushGuard {
    fn drop(&mut self) {
        #[cfg(target_arch = "x86_64")]
        {
            let saved = self.saved;
            mxcsr::update(|_| saved);
        }
    }
}

#[cfg(target_arch = "x86_64")]
mod mxcsr {
    /// MXCSR's flush-to-zero (bit 15) and denormals-are-zero (bit 6) flags.
    pub(super) const FTZ_DAZ: u32 = 0x8040;

    /// Replace this thread's MXCSR with `update` of its value, and return the
    /// value it had. The only `unsafe` in this crate.
    #[allow(unsafe_code, deprecated)]
    pub(super) fn update(update: impl FnOnce(u32) -> u32) -> u32 {
        // SAFETY: MXCSR is per-thread SSE control state. Reading it has no
        // effect; writing it changes only how this thread rounds, flushes and
        // traps floating-point results. Callers keep the exception mask bits
        // as they were (they only set or restore FTZ and DAZ), so no trap is
        // enabled, and FlushGuard restores the previous value on drop.
        unsafe {
            let previous = std::arch::x86_64::_mm_getcsr();
            std::arch::x86_64::_mm_setcsr(update(previous));
            previous
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::hint::black_box;

    fn subnormal_product() -> f64 {
        black_box(f64::MIN_POSITIVE * 1e-3) * black_box(0.5)
    }

    #[test]
    fn a_flush_is_accepted_only_for_a_timing_only_request() {
        assert_eq!(flush_decision(false, false), Ok(false));
        assert_eq!(flush_decision(false, true), Ok(false));
        assert!(
            flush_decision(true, false)
                .unwrap_err()
                .contains("accepted only for a timing-only request")
        );
        if cfg!(target_arch = "x86_64") {
            assert_eq!(flush_decision(true, true), Ok(true));
        } else {
            assert!(
                flush_decision(true, true)
                    .unwrap_err()
                    .starts_with("unavailable")
            );
        }
    }

    /// The guard flushes subnormals while it lives and restores the thread's
    /// state when it drops, also when the guarded code panics.
    #[cfg(target_arch = "x86_64")]
    #[test]
    fn the_guard_flushes_while_held_and_restores_on_drop_and_on_panic() {
        assert!(subnormal_product().is_subnormal());
        let before = mxcsr::update(|value| value);
        {
            let _guard = FlushGuard::engage().expect("x86_64 flushes");
            assert_eq!(subnormal_product(), 0.0);
        }
        assert_eq!(mxcsr::update(|value| value), before);
        assert!(subnormal_product().is_subnormal());

        let panicked = std::panic::catch_unwind(|| {
            let _guard = FlushGuard::engage().expect("x86_64 flushes");
            panic!("inside the guard");
        });
        assert!(panicked.is_err());
        assert_eq!(mxcsr::update(|value| value), before);
        assert!(subnormal_product().is_subnormal());
    }
}
