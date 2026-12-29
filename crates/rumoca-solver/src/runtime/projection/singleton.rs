//! Acceptance rule for a singleton initialization projection block.
//!
//! A singleton block is one row solved for one unknown, so the row can be
//! *isolated* rather than Newton-solved. Whether the isolated value is written
//! back decides whether a variable keeps its `0.0` seed, which is the
//! difference between a converged initialization and a `NaN` cascade.

use super::{AlgebraicProjectionModel, ProjectionBlockUpdate, y_index_for_slot};
use crate::numerics::scaling;

/// Accept an isolated singleton assignment when it strictly reduces the row
/// residual, or when it *settles* a row that was already within tolerance
/// without moving the unknown beyond its own tolerance.
///
/// The second case is the one a plain "must strictly improve" rule gets wrong.
/// `Modelica.Magnetic.FluxTubes.Basic.ElectroMagneticConverter` declares
/// `Real eps = 100*Modelica.Constants.eps` and then divides by it
/// (`L_stat = ... abs(Psi/eps)`). The residual of `eps`'s own assignment row at
/// the `0.0` seed is `2.2e-14`, far below any usable tolerance, so the write was
/// rejected as "no improvement", `eps` stayed `0.0`, and the dependent quotient
/// became `0/0` — poisoning the whole initialization with `NaN`.
///
/// The move guard is what keeps that from re-seeding unrelated variables: on a
/// nearly-singular row an already-converged residual can isolate to a value far
/// from the current one, and writing it would silently replace a legitimate
/// initial condition. Such a jump has to be earned by an actual residual
/// reduction.
pub(super) fn singleton_assignment(
    before: f64,
    after: f64,
    previous: f64,
    candidate: f64,
    row_tol: f64,
    variable_tol: f64,
    isolated: bool,
) -> Option<ProjectionBlockUpdate> {
    let (accepted, changed, settled) = scaling::array_assignment(
        before,
        after,
        previous,
        candidate,
        row_tol,
        variable_tol,
        isolated,
    )
    .expect("scalar assignment");
    accepted.then_some(ProjectionBlockUpdate { changed, settled })
}

/// Name of the variable an initialization residual row solves for, when the
/// lowered model carries one.
pub(super) fn initial_row_target_name<M: AlgebraicProjectionModel>(
    model: &M,
    row: usize,
) -> Option<String> {
    model
        .initial_target(row)
        .and_then(y_index_for_slot)
        .and_then(|index| model.variable_name_for_y_index(index))
}
