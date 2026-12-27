//! A linear solve leaves no upper half of a vector register in use.
//!
//! The solver owns these solves. The test is here because `xgetbv` reads the
//! register state and has no safe form, and this crate may use `unsafe`.
#![cfg(target_arch = "x86_64")]

use faer::{Accum, Mat, Par, linalg::matmul::matmul};
use rumoca_eval_solve::dense_basis::with_wide_registers;
use rumoca_ir_solve::{MassMatrix, MassMatrixEntry};
use rumoca_solver::{PreparedMassMatrix, sparse_lu::SparseLuSystem};
use std::arch::{asm, x86_64::__cpuid_count};

/// Extended-state components AVX and ZMM_Hi256: the upper halves of registers 0
/// to 15. Registers 16 to 31 (Hi16_ZMM) stay out: no 128-bit SSE instruction
/// reaches them, and neither does `vzeroupper`.
const UPPER_HALVES: u32 = 0b0100_0100;

/// The upper halves in use, or `None` where the processor cannot report them.
fn upper_halves_in_use() -> Option<u32> {
    const REPORTS_STATE_IN_USE: u32 = 1 << 2;
    if !is_x86_feature_detected!("avx") || __cpuid_count(0xd, 1).eax & REPORTS_STATE_IN_USE == 0 {
        return None;
    }
    let state: u32;
    // SAFETY: AVX is detected, so the system enabled XSAVE, and the processor
    // reports `xgetbv` with ECX = 1. The instruction only reads.
    unsafe {
        asm!("xgetbv", in("ecx") 1, out("eax") state, out("edx") _, options(nomem, nostack));
    }
    Some(state & UPPER_HALVES)
}

fn fill_an_upper_half() {
    // SAFETY: every caller has seen AVX through `upper_halves_in_use`.
    unsafe {
        asm!(
            "vcmptrueps ymm15, ymm15, ymm15",
            out("ymm15") _,
            options(nomem, nostack)
        );
    }
}

/// The state after `work`, which starts with every upper half clear.
fn state_after(work: impl FnOnce()) -> Option<u32> {
    with_wide_registers(|| ());
    work();
    upper_halves_in_use()
}

/// Without this the assertions below could pass on a read that sees nothing.
#[test]
fn a_filled_upper_half_is_seen_and_cleared() {
    if upper_halves_in_use().is_none() {
        return;
    }
    assert_ne!(state_after(fill_an_upper_half), Some(0));
    assert_eq!(
        state_after(|| with_wide_registers(fill_an_upper_half)),
        Some(0)
    );
}

/// The kernels that leave them in use serve products from width 17 on.
#[test]
fn a_matrix_product_leaves_no_upper_half_in_use() {
    if upper_halves_in_use().is_none() {
        return;
    }
    for width in [8, 16, 17, 32, 100] {
        let factor = Mat::<f64>::from_fn(width, width, |row, column| (row + 2 * column) as f64);
        let mut product = Mat::<f64>::zeros(width, width);
        let (left, right) = (factor.as_ref(), factor.as_ref());
        let multiply = || matmul(product.as_mut(), Accum::Add, left, right, 1.0, Par::Seq);
        assert_eq!(
            state_after(|| with_wide_registers(multiply)),
            Some(0),
            "product of width {width}"
        );
    }
}

/// A diagonally dominant system over `coordinates`, factored and solved.
fn check(dimension: usize, coordinates: impl Iterator<Item = (usize, usize)>) {
    let mut system = SparseLuSystem::new(dimension, coordinates).unwrap();
    system.fill(|index, row, column| {
        let coupling = 1.0 / (index % 7 + 2) as f64;
        coupling + if row == column { 200.0 } else { 0.0 }
    });
    let mut rhs = (0..dimension).map(|row| row as f64).collect::<Vec<_>>();
    if upper_halves_in_use().is_none() {
        return;
    }
    assert_eq!(
        state_after(|| assert!(system.refactor_if_changed())),
        Some(0),
        "factorization of width {dimension}"
    );
    assert_eq!(
        state_after(|| assert!(system.solve_in_place(&mut rhs))),
        Some(0),
        "solve of width {dimension}"
    );
}

#[test]
fn a_dense_solve_leaves_no_upper_half_in_use() {
    for dimension in [3, 8, 17, 64, 150] {
        check(
            dimension,
            (0..dimension * dimension).map(|entry| (entry / dimension, entry % dimension)),
        );
    }
}

#[test]
fn a_sparse_solve_leaves_no_upper_half_in_use() {
    for dimension in [20, 200] {
        let near = |(row, column): &(usize, usize)| row.abs_diff(*column) <= 8;
        check(
            dimension,
            (0..dimension * dimension)
                .map(|entry| (entry / dimension, entry % dimension))
                .filter(near),
        );
    }
}

#[test]
fn a_mass_matrix_solve_leaves_no_upper_half_in_use() {
    if upper_halves_in_use().is_none() {
        return;
    }
    let dimension = 40;
    let entries = (0..dimension * dimension)
        .map(|entry| (entry / dimension, entry % dimension))
        .map(|(row, column)| MassMatrixEntry {
            row,
            column,
            value: if row == column { 200.0 } else { 1.0 },
        })
        .collect();
    let mass = MassMatrix::Sparse { entries };
    let mut prepared = None;
    let factor = || prepared = Some(PreparedMassMatrix::new(&mass, dimension).unwrap());
    assert_eq!(state_after(factor), Some(0), "factorization");
    let prepared = prepared.unwrap();
    let solve = || drop(prepared.solve(&vec![1.0; dimension]).unwrap());
    assert_eq!(state_after(solve), Some(0), "solve");
}
