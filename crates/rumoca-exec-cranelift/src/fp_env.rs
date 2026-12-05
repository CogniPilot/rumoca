//! The floating-point environment compiled model code runs in.
//!
//! [`FlushGuard`] sets flush-to-zero and denormals-are-zero (FTZ and DAZ) on
//! the calling thread for as long as it lives. It exists for one caller: the
//! MSL speed gauge's timing-only control run (`rumoca-worker`'s
//! `subnormal_flush`), which times a simulation a second time with subnormal
//! values flushed, to tell a runner's cost for subnormal arithmetic from a
//! rumoca slowdown. Flushing changes the trajectory, so nothing that produces
//! a result may run under it.
//!
//! It lives here because setting MXCSR needs `unsafe` (std has no safe
//! interface), and this crate is the execution boundary where the
//! workspace's architecture review allows it. MXCSR is per-thread state: the
//! guard covers every floating-point operation on its thread, the solver's
//! own arithmetic as well as the compiled kernels'.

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
    /// value it had.
    #[allow(deprecated)]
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

    /// Off x86_64 there is no flush: the control run that would need one is
    /// refused as unavailable before it starts.
    #[cfg(not(target_arch = "x86_64"))]
    #[test]
    fn there_is_no_flush_off_x86_64() {
        assert!(FlushGuard::engage().is_none());
    }

    /// The guard flushes subnormals while it lives and restores the thread's
    /// state when it drops, also when the guarded code panics.
    #[cfg(target_arch = "x86_64")]
    #[test]
    fn the_guard_flushes_while_held_and_restores_on_drop_and_on_panic() {
        let subnormal_product =
            || std::hint::black_box(f64::MIN_POSITIVE * 1e-3) * std::hint::black_box(0.5);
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
