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
//! otherwise. The guard the run is taken under,
//! `rumoca_exec_cranelift::fp_env::FlushGuard`, lives at the execution
//! boundary, where the architecture review allows the one `unsafe` it needs.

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

#[cfg(test)]
mod tests {
    use super::*;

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
}
