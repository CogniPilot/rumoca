//! The one way into faer's factorizations and solves.
//!
//! faer's matrix products run hand-written x86-64 kernels (`private-gemm-x86`)
//! that fill the 256- or 512-bit registers and return without `vzeroupper`.
//! The calling convention wants the upper halves cleared before other code
//! runs. On Intel processors with AVX-512 a leftover upper half makes every
//! later 128-bit SSE instruction wait for the register's old value, and it
//! stays that way until something clears it: compiled models ran up to 38
//! times slower. Other processors lose nothing by the clearing.

/// Run `work`, which may leave the upper halves of the vector registers in
/// use, and clear them. The result cannot depend on them: no value crosses a
/// call in an upper half.
pub(super) fn with_wide_registers<R>(work: impl FnOnce() -> R) -> R {
    let result = work();
    clear_upper_halves();
    result
}

#[cfg(all(target_arch = "x86_64", not(kani)))]
fn clear_upper_halves() {
    // The kernels run only where AVX does.
    if let Some(avx) = faer::traits::pulp::core_arch::x86::Avx::try_new() {
        avx._mm256_zeroupper();
    }
}

#[cfg(not(all(target_arch = "x86_64", not(kani))))]
fn clear_upper_halves() {}
