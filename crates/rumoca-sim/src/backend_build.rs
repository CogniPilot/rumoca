//! The scope one simulation backend build runs in.

/// The stencil bytes one backend build keeps for reuse within itself; past it
/// the oldest are dropped. HeatExchangerSimulation's whole build keeps 41 MB,
/// and a model worker may use 6 GiB.
#[cfg(not(target_arch = "wasm32"))]
const BUILD_STENCIL_BYTES: std::num::NonZeroUsize = std::num::NonZeroUsize::new(64 << 20).unwrap();

/// Runs `build`, the construction of one simulation backend.
///
/// Where native code is compiled, the build compiles each function body once
/// and reuses it for every later request within the build, or uses the host's
/// cache when one is active. A wasm32 build compiles no native code and runs
/// `build` as it is.
pub(crate) fn within_backend_build<R>(build: impl FnOnce() -> R) -> R {
    #[cfg(not(target_arch = "wasm32"))]
    {
        crate::native_compilation::reuse_within_build(BUILD_STENCIL_BYTES, build)
    }
    #[cfg(target_arch = "wasm32")]
    {
        build()
    }
}
