//! The process's worker pool: its size, its stacks and when it starts.
//!
//! Every parallel stage of the compiler, and the native code generator, runs on
//! rayon's one global pool. This module is the only place that builds it.

use std::num::NonZeroUsize;
use std::sync::Once;

/// Logical CPUs reserved for the OS, desktop, and foreground tooling on larger
/// hosts.
pub const DEFAULT_RESERVED_CPUS: usize = 4;

/// Stack of each pool thread: deep MSL class hierarchies recurse this far.
const POOL_THREAD_STACK_BYTES: usize = 16 * 1024 * 1024;

static ENSURED: Once = Once::new();

/// The pool had already started, or could not start, so a requested thread
/// count would not be the one in use.
#[derive(Debug, thiserror::Error)]
#[error("cannot start the compiler's worker pool with {threads} thread(s): {source}")]
pub struct WorkerPoolError {
    threads: usize,
    source: rayon::ThreadPoolBuildError,
}

/// Start the pool with exactly `threads` threads, for a program whose caller
/// chose the count (`--jobs`). Call it before any parallel stage: a pool that
/// already exists is an error, because its size cannot change.
pub fn start_worker_pool(threads: NonZeroUsize) -> Result<(), WorkerPoolError> {
    build_pool(threads.get()).map_err(|source| WorkerPoolError {
        threads: threads.get(),
        source,
    })
}

/// Start the pool at its default size unless one exists. A pool the program
/// started itself, here or as the host of this library, is kept.
pub(crate) fn ensure_worker_pool() {
    // Wasm hosts supply their own workers or use Rayon's single-thread fallback.
    // A failed explicit build_global consumes the registry's one initialization.
    if cfg!(target_arch = "wasm32") {
        return;
    }
    ENSURED.call_once(|| {
        let _ = build_pool(default_worker_threads());
    });
}

fn build_pool(threads: usize) -> Result<(), rayon::ThreadPoolBuildError> {
    rayon::ThreadPoolBuilder::new()
        .num_threads(threads)
        .thread_name(|index| format!("rumoca-pool-{index}"))
        .stack_size(POOL_THREAD_STACK_BYTES)
        .build_global()
}

/// Default worker count for a host with `auto_threads` logical CPUs.
///
/// Small CI runners keep all available cores. Larger developer machines reserve
/// fixed headroom so MSL gates and compile-heavy workflows do not monopolize the
/// system.
pub fn default_worker_threads_for(auto_threads: usize) -> usize {
    if auto_threads <= DEFAULT_RESERVED_CPUS {
        auto_threads.max(1)
    } else {
        auto_threads.saturating_sub(DEFAULT_RESERVED_CPUS).max(1)
    }
}

/// Default worker count for the current host: `RAYON_NUM_THREADS` where it is
/// set to a count, as for any rayon pool, otherwise the sizing policy.
fn default_worker_threads() -> usize {
    std::env::var("RAYON_NUM_THREADS")
        .ok()
        .and_then(|value| value.parse::<NonZeroUsize>().ok())
        .or_else(|| {
            std::thread::available_parallelism()
                .ok()
                .and_then(|cores| NonZeroUsize::new(default_worker_threads_for(cores.get())))
        })
        .map_or(1, NonZeroUsize::get)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn a_second_pool_is_refused_by_name() {
        ensure_worker_pool();
        let error = start_worker_pool(NonZeroUsize::MIN).expect_err("a pool exists");
        assert!(
            error
                .to_string()
                .starts_with("cannot start the compiler's worker pool with 1 thread(s): "),
            "{error}"
        );
    }

    #[test]
    fn default_worker_threads_uses_all_cores_on_small_hosts() {
        assert_eq!(default_worker_threads_for(1), 1);
        assert_eq!(default_worker_threads_for(2), 2);
        assert_eq!(default_worker_threads_for(4), 4);
    }

    #[test]
    fn default_worker_threads_reserves_headroom_on_large_hosts() {
        assert_eq!(default_worker_threads_for(8), 4);
        assert_eq!(default_worker_threads_for(32), 28);
    }
}
