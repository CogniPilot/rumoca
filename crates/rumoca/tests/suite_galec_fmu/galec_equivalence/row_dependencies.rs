//! Row updates must observe the values from before their own stores.

use super::{
    F32_PROFILE, Field, assert_cli_emits_the_rendered_bytes, assert_equivalent,
    assert_executing_legs_agree, assert_oracle_agrees, oracle_ticks, project_embedded_c,
    reference_ticks, run_c_ticks, write_rendered,
};

// ===========================================================================
// Fixture 12 — a scalar local two array updates read is assigned before the
// update that overwrites what its own right-hand side reads.
// ===========================================================================

/// Gaussian elimination in the two shapes `LinearAlgebra.solve` is written in.
///
/// `factor` is one scalar local that both row updates read, and the second of
/// them overwrites `y[row, column]`, which `factor`'s own right-hand side
/// divides. Assigning `factor` after that update, with its right-hand side
/// expanded into the update, makes the division re-read the zero the same
/// element loop has just stored: every column past the pivot then scales by
/// zero, only the pivot column is ever eliminated, and the emitted block still
/// reports a clear `ErrorSignalStatus`.
///
/// `eliminatePlain` puts the three statements directly under the guard.
/// `eliminateGuarded` puts the row loop inside the guard, which is the shape
/// `LinearAlgebra.solve` has: the three values then reach the projection as one
/// correlated group of conditional values instead of three plain ones, and only
/// carrying the assigned local back into its own branch lets the second update
/// read it.
pub(in super::super) const ELIMINATION_ORDER: &str = r#"
function eliminatePlain
  input Real m[3, 3];
  input Real b[3, 3];
  output Real upperDiagonal[3];
  output Real inverseRow3[3];
protected
  Integer n = 3;
  Real factor;
  Real y[3, 3];
  Real z[3, 3];
algorithm
  y := m;
  z := b;
  for column in 1:2 loop
    for row in 2:3 loop
      if row > column then
        factor := y[row, column] / y[column, column];
        z[row, :] := z[row, :] - factor * z[column, :];
        y[row, column:n] := y[row, column:n] - factor * y[column, column:n];
      end if;
    end for;
  end for;
  upperDiagonal := {y[1, 1], y[2, 2], y[3, 3]};
  inverseRow3 := z[3, :];
end eliminatePlain;

function eliminateGuarded
  input Real m[3, 3];
  input Real b[3, 3];
  output Real upperDiagonal[3];
  output Real inverseRow3[3];
protected
  Integer n = 3;
  Real factor;
  Real pivotMagnitude;
  Boolean accepted;
  Real y[3, 3];
  Real z[3, 3];
algorithm
  y := m;
  z := b;
  accepted := true;
  for column in 1:2 loop
    pivotMagnitude := abs(y[column, column]);
    if pivotMagnitude <= 1e-12 then
      accepted := false;
    elseif accepted then
      for row in column + 1:3 loop
        factor := y[row, column] / y[column, column];
        z[row, :] := z[row, :] - factor * z[column, :];
        y[row, column:n] := y[row, column:n] - factor * y[column, column:n];
      end for;
    end if;
  end for;
  upperDiagonal := {y[1, 1], y[2, 2], y[3, 3]};
  inverseRow3 := z[3, :];
end eliminateGuarded;

model EliminationOrderSmoke
  constant Real samplePeriod = 0.1;
  parameter Real m[3, 3] = [4.0, 2.0, 1.0; 4.0, 5.0, 3.0; 4.0, 7.0, 9.0];
  parameter Real b[3, 3] = [1.0, 0.0, 0.0; 0.0, 1.0, 0.0; 0.0, 0.0, 1.0];
  discrete Real scale(start = 0.0, fixed = true);
  discrete output Real plainDiagonal[3](each start = 0.0);
  discrete output Real plainRow3[3](each start = 0.0);
  discrete output Real guardedDiagonal[3](each start = 0.0);
  discrete output Real guardedRow3[3](each start = 0.0);
algorithm
  when sample(0.0, samplePeriod) then
    scale := pre(scale) + 1.0;
    (plainDiagonal, plainRow3) := eliminatePlain(scale * m, b);
    (guardedDiagonal, guardedRow3) := eliminateGuarded(scale * m, b);
  end when;
end EliminationOrderSmoke;
"#;

const ELIMINATION_ORDER_DRIVER: &str = r#"#include <stdio.h>
#include "EliminationOrderSmoke.h"
static void row(const char *label, const EliminationOrderSmokeState *state) {
    printf("%s,%.17g,%.17g,%.17g,%.17g,%.17g,%.17g,%.17g,%.17g,%.17g,%.17g,%.17g,%.17g,%lu\n",
           label,
           (double)state->plainDiagonal[0], (double)state->plainDiagonal[1],
           (double)state->plainDiagonal[2],
           (double)state->plainRow3[0], (double)state->plainRow3[1],
           (double)state->plainRow3[2],
           (double)state->guardedDiagonal[0], (double)state->guardedDiagonal[1],
           (double)state->guardedDiagonal[2],
           (double)state->guardedRow3[0], (double)state->guardedRow3[1],
           (double)state->guardedRow3[2],
           (unsigned long)state->rumoca_galec_error_signal_status);
}
int main(void) {
    EliminationOrderSmokeState state;
    char label[16];
    EliminationOrderSmoke_startup(&state);
    row("startup", &state);
    EliminationOrderSmoke_recalibrate(&state);
    row("recalibrate", &state);
    for (int step = 0; step < 5; ++step) {
        EliminationOrderSmoke_dostep(&state);
        snprintf(label, sizeof label, "%d", step);
        row(label, &state);
    }
    return 0;
}
"#;

/// The compared channels, in the driver's column order: each function's
/// row-echelon diagonal, then its third accumulator row.
const ELIMINATION_ORDER_FIELDS: [Field; 12] = [
    Field::real("plainDiagonal[1]"),
    Field::real("plainDiagonal[2]"),
    Field::real("plainDiagonal[3]"),
    Field::real("plainRow3[1]"),
    Field::real("plainRow3[2]"),
    Field::real("plainRow3[3]"),
    Field::real("guardedDiagonal[1]"),
    Field::real("guardedDiagonal[2]"),
    Field::real("guardedDiagonal[3]"),
    Field::real("guardedRow3[1]"),
    Field::real("guardedRow3[2]"),
    Field::real("guardedRow3[3]"),
];

/// Gaussian elimination of
/// `[4 2 1; 4 5 3; 4 7 9]` against the identity, by hand and without pivoting,
/// exactly as the fixture's loops run it on the first tick, where `scale` is 1.
///
/// Column 1. Row 2: `factor = 4/4 = 1`, so row 2 becomes `[0 3 2]` and
/// accumulator row 2 becomes `[-1 1 0]`. Row 3: `factor = 4/4 = 1`, so row 3
/// becomes `[0 5 8]` and accumulator row 3 becomes `[-1 0 1]`.
/// Column 2. Row 3: `factor = 5/3`, so row 3 becomes `[0 0 8 - 10/3]` and
/// accumulator row 3 becomes `[-1 + 5/3, -5/3, 1]`.
///
/// The diagonal is therefore `[4, 3, 14/3]` and the third accumulator row is
/// `[2/3, -5/3, 1]`. Scheduling `factor` after the row update instead yields
/// `[4, 5, 9]` and `[0.4, -1.4, 1]`: with `factor` re-read as zero past the
/// pivot, only column 1 is ever eliminated, `y[2,2]` and `y[3,2]` keep their
/// input values, and column 2 then eliminates with `7/5` instead of `5/3`.
///
/// Tick j scales the matrix by j, which scales the row-echelon diagonal by j
/// and leaves the accumulator alone: every factor is a ratio of two scaled
/// entries. That is what makes the first compared channel advance, so the
/// harness's non-vacuity check sees a block that actually recomputes.
const ELIMINATION_DIAGONAL: [f64; 3] = [4.0, 3.0, 14.0 / 3.0];
const ELIMINATION_ROW3: [f64; 3] = [2.0 / 3.0, -5.0 / 3.0, 1.0];

#[test]
fn embedded_c_elimination_assigns_the_shared_factor_before_the_row_it_overwrites() {
    let dir = tempfile::tempdir().expect("tempdir");
    let out_dir = dir.path().join("out");
    let fields = ELIMINATION_ORDER_FIELDS;

    let projection = project_embedded_c(dir.path(), "EliminationOrderSmoke", ELIMINATION_ORDER);
    write_rendered(&out_dir, "EliminationOrderSmoke", &projection.files);
    let c_run = run_c_ticks(
        &out_dir,
        "EliminationOrderSmoke",
        ELIMINATION_ORDER_DRIVER,
        fields.len(),
    );
    let ref_ticks = reference_ticks(
        "EliminationOrderSmoke",
        ELIMINATION_ORDER,
        &fields,
        0.0,
        0.1,
        5,
    );
    let oracle = oracle_ticks(&projection.package, "EliminationOrderSmoke", &fields, 5);
    assert_cli_emits_the_rendered_bytes(&projection, "EliminationOrderSmoke");

    assert_oracle_agrees(&oracle, &c_run, &ref_ticks, &fields, 0);
    assert_equivalent(&c_run, &ref_ticks, &fields);

    for tick in 0..5 {
        let scale = (tick + 1) as f64;
        let expected = expected_elimination_row(scale);
        assert_hand_row("generated C", &fields, &c_run.steps[tick].values, &expected);
        assert_hand_row(
            "galec oracle",
            &fields,
            &oracle.steps[tick].values,
            &expected,
        );
    }
}

/// The twelve compared channels of the tick whose matrix is scaled by `scale`,
/// in the driver's column order: both functions must produce the same pair.
fn expected_elimination_row(scale: f64) -> Vec<f64> {
    let mut expected = Vec::with_capacity(ELIMINATION_ORDER_FIELDS.len());
    for _ in 0..2 {
        expected.extend(ELIMINATION_DIAGONAL.map(|value| scale * value));
        expected.extend(ELIMINATION_ROW3);
    }
    expected
}

// ===========================================================================
// A simultaneous array exchange keeps MLS §11.4 value semantics: the whole
// right-hand side is the value the target held before the assignment, so the
// element loop that realizes it must not read what it has already stored.
// ===========================================================================

/// The two simultaneous-assignment shapes whose target appears on its own
/// right-hand side under subscripts that overlap the ones being stored.
///
/// `exchangeRows` is the row swap `LinearAlgebra.solve` pivots with. Its index
/// lists name the same two rows on both sides with the pairing crossed, so an
/// in-place element loop stores row 1 from row `pivotRow` and then reads row 1
/// back for row `pivotRow`: with the input `[1 2 3; 4 5 6; 7 8 9]` and
/// `pivotRow = 3` that answers `[7 8 9; 4 5 6; 7 8 9]` instead of the exchange
/// `[7 8 9; 4 5 6; 1 2 3]`.
///
/// `shiftRowsDown` is the same defect through a range subscript rather than an
/// index list: `y[2:3, :] := y[1:2, :]` stores row 2 from row 1 and then reads
/// row 2 back for row 3, answering `[1 2 3]` twice instead of rows 1 and 2.
/// Its stored region and the region it reads overlap in exactly one row, which
/// is the smallest overlap the value semantics can be broken on.
///
/// `eliminateRow` is the neighbouring shape that must NOT be materialized: it
/// stores one row and reads that row and one other, so every read is either
/// the element being stored or an element in a row this assignment never
/// stores. It shares the fixture so a proof that stopped placing those reads
/// would show up as an emitted-code change here rather than only in a
/// corpus-wide byte comparison.
pub(in super::super) const EXCHANGE_ROWS: &str = r#"
function exchangeRows
  input Real m[3, 3];
  input Integer pivotRow;
  output Real firstRow[3];
  output Real lastRow[3];
protected
  Real y[3, 3];
algorithm
  y := m;
  y[{1, pivotRow}, :] := y[{pivotRow, 1}, :];
  firstRow := y[1, :];
  lastRow := y[3, :];
end exchangeRows;

model ExchangeRowsSmoke
  constant Real samplePeriod = 0.1;
  parameter Real m[3, 3] = [1.0, 2.0, 3.0; 4.0, 5.0, 6.0; 7.0, 8.0, 9.0];
  discrete Real scale(start = 0.0, fixed = true);
  discrete output Real exchangedFirst[3](each start = 0.0);
  discrete output Real exchangedLast[3](each start = 0.0);
algorithm
  when sample(0.0, samplePeriod) then
    scale := pre(scale) + 1.0;
    (exchangedFirst, exchangedLast) := exchangeRows(scale * m, 3);
  end when;
end ExchangeRowsSmoke;
"#;

pub(in super::super) const SHIFT_ROWS: &str = r#"
function shiftRowsDown
  input Real m[3, 3];
  output Real secondRow[3];
  output Real lastRow[3];
protected
  Real y[3, 3];
algorithm
  y := m;
  y[2:3, :] := y[1:2, :];
  secondRow := y[2, :];
  lastRow := y[3, :];
end shiftRowsDown;

function eliminateRow
  input Real m[3, 3];
  output Real secondRow[3];
  output Real lastRow[3];
protected
  Real y[3, 3];
  Real factor;
algorithm
  y := m;
  for column in 1:2 loop
    for row in 2:3 loop
      if row > column then
        factor := y[row, column] / y[column, column];
        y[row, :] := y[row, :] - factor * y[column, :];
      end if;
    end for;
  end for;
  secondRow := y[2, :];
  lastRow := y[3, :];
end eliminateRow;

model ShiftRowsSmoke
  constant Real samplePeriod = 0.1;
  parameter Real m[3, 3] = [1.0, 2.0, 3.0; 4.0, 5.0, 6.0; 7.0, 8.0, 9.0];
  parameter Real e[3, 3] = [4.0, 2.0, 1.0; 4.0, 5.0, 3.0; 4.0, 7.0, 9.0];
  discrete Real scale(start = 0.0, fixed = true);
  discrete output Real shiftedSecond[3](each start = 0.0);
  discrete output Real shiftedLast[3](each start = 0.0);
  discrete output Real eliminatedSecond[3](each start = 0.0);
  discrete output Real eliminatedLast[3](each start = 0.0);
algorithm
  when sample(0.0, samplePeriod) then
    scale := pre(scale) + 1.0;
    (shiftedSecond, shiftedLast) := shiftRowsDown(scale * m);
    (eliminatedSecond, eliminatedLast) := eliminateRow(scale * e);
  end when;
end ShiftRowsSmoke;
"#;

const EXCHANGE_ROWS_DRIVER: &str = r#"#include <stdio.h>
#include "ExchangeRowsSmoke.h"
static void row(const char *label, const ExchangeRowsSmokeState *state) {
    printf("%s,%.17g,%.17g,%.17g,%.17g,%.17g,%.17g,%lu\n",
           label,
           (double)state->exchangedFirst[0], (double)state->exchangedFirst[1],
           (double)state->exchangedFirst[2],
           (double)state->exchangedLast[0], (double)state->exchangedLast[1],
           (double)state->exchangedLast[2],
           (unsigned long)state->rumoca_galec_error_signal_status);
}
int main(void) {
    ExchangeRowsSmokeState state;
    char label[16];
    ExchangeRowsSmoke_startup(&state);
    row("startup", &state);
    ExchangeRowsSmoke_recalibrate(&state);
    row("recalibrate", &state);
    for (int step = 0; step < 5; ++step) {
        ExchangeRowsSmoke_dostep(&state);
        snprintf(label, sizeof label, "%d", step);
        row(label, &state);
    }
    return 0;
}
"#;

const SHIFT_ROWS_DRIVER: &str = r#"#include <stdio.h>
#include "ShiftRowsSmoke.h"
static void row(const char *label, const ShiftRowsSmokeState *state) {
    printf("%s,%.17g,%.17g,%.17g,%.17g,%.17g,%.17g,%.17g,%.17g,%.17g,%.17g,%.17g,%.17g,%lu\n",
           label,
           (double)state->shiftedSecond[0], (double)state->shiftedSecond[1],
           (double)state->shiftedSecond[2],
           (double)state->shiftedLast[0], (double)state->shiftedLast[1],
           (double)state->shiftedLast[2],
           (double)state->eliminatedSecond[0], (double)state->eliminatedSecond[1],
           (double)state->eliminatedSecond[2],
           (double)state->eliminatedLast[0], (double)state->eliminatedLast[1],
           (double)state->eliminatedLast[2],
           (unsigned long)state->rumoca_galec_error_signal_status);
}
int main(void) {
    ShiftRowsSmokeState state;
    char label[16];
    ShiftRowsSmoke_startup(&state);
    row("startup", &state);
    ShiftRowsSmoke_recalibrate(&state);
    row("recalibrate", &state);
    for (int step = 0; step < 5; ++step) {
        ShiftRowsSmoke_dostep(&state);
        snprintf(label, sizeof label, "%d", step);
        row(label, &state);
    }
    return 0;
}
"#;

const EXCHANGE_ROWS_FIELDS: [Field; 6] = [
    Field::real("exchangedFirst[1]"),
    Field::real("exchangedFirst[2]"),
    Field::real("exchangedFirst[3]"),
    Field::real("exchangedLast[1]"),
    Field::real("exchangedLast[2]"),
    Field::real("exchangedLast[3]"),
];

const SHIFT_ROWS_FIELDS: [Field; 12] = [
    Field::real("shiftedSecond[1]"),
    Field::real("shiftedSecond[2]"),
    Field::real("shiftedSecond[3]"),
    Field::real("shiftedLast[1]"),
    Field::real("shiftedLast[2]"),
    Field::real("shiftedLast[3]"),
    Field::real("eliminatedSecond[1]"),
    Field::real("eliminatedSecond[2]"),
    Field::real("eliminatedSecond[3]"),
    Field::real("eliminatedLast[1]"),
    Field::real("eliminatedLast[2]"),
    Field::real("eliminatedLast[3]"),
];

/// The exchange by hand, on tick `scale`.
///
/// `y` starts as `scale * [1 2 3; 4 5 6; 7 8 9]`, and
/// `y[{1, 3}, :] := y[{3, 1}, :]` gives row 1 the old row 3 and row 3 the old
/// row 1, so the compared pair is `scale * [7 8 9]` then `scale * [1 2 3]`.
/// The in-place answer this pins against repeats `scale * [7 8 9]`.
fn expected_exchange_row(scale: f64) -> Vec<f64> {
    let mut expected = Vec::with_capacity(EXCHANGE_ROWS_FIELDS.len());
    expected.extend([7.0, 8.0, 9.0].map(|value: f64| scale * value));
    expected.extend([1.0, 2.0, 3.0].map(|value: f64| scale * value));
    expected
}

/// Both shift shapes by hand, on tick `scale`.
///
/// `shiftRowsDown` moves rows 1 and 2 of `scale * [1 2 3; 4 5 6; 7 8 9]` down
/// one place at once, so row 2 becomes `scale * [1 2 3]` and row 3 becomes
/// `scale * [4 5 6]`. The in-place answer repeats `scale * [1 2 3]`.
///
/// `eliminateRow` runs Gaussian elimination without pivoting on
/// `scale * [4 2 1; 4 5 3; 4 7 9]`. Column 1 gives factor `4/4 = 1` for both
/// rows, so row 2 becomes `scale * [0 3 2]` and row 3 `scale * [0 5 8]`;
/// column 2 gives factor `5/3` and row 3 becomes `scale * [0 0 8 - 10/3]`.
fn expected_shift_row(scale: f64) -> Vec<f64> {
    let mut expected = Vec::with_capacity(SHIFT_ROWS_FIELDS.len());
    expected.extend([1.0, 2.0, 3.0].map(|value: f64| scale * value));
    expected.extend([4.0, 5.0, 6.0].map(|value: f64| scale * value));
    expected.extend([0.0, 3.0, 2.0].map(|value: f64| scale * value));
    expected.extend([0.0, 0.0, 8.0 - 10.0 / 3.0].map(|value: f64| scale * value));
    expected
}

/// Check the width before zipping channels. The float32 profile tolerance
/// distinguishes both a stale row and the misscheduled elimination (3 versus 5).
fn assert_hand_row(leg: &str, fields: &[Field], got: &[f64], want: &[f64]) {
    assert_eq!(
        got.len(),
        want.len(),
        "{leg}: compared {} channels, expected {}",
        got.len(),
        want.len()
    );
    assert_eq!(
        fields.len(),
        want.len(),
        "{leg}: missing channel descriptors"
    );
    for (field, (got, want)) in fields.iter().zip(got.iter().zip(want)) {
        let (atol, rtol) = F32_PROFILE;
        let bound = atol + rtol * want.abs();
        let delta = (got - want).abs();
        assert!(
            delta <= bound,
            "{leg} channel `{}`: {got} vs hand-computed {want}, delta {delta} exceeds {bound}",
            field.name
        );
    }
}

/// The index-list exchange, on the two executing legs and against hand values.
///
/// `simulate_dae` is not a leg here: an index-list array update is refused by
/// the Solve IR's typed aggregate projection (`EL005`, `rumoca-ir-solve`), so
/// the Modelica reference cannot execute this fixture at all. Its sibling
/// [`embedded_c_shifted_rows_read_the_value_the_assignment_started_from`]
/// carries the same defect through a range subscript, which the reference does
/// execute, and keeps all three legs on it.
#[test]
fn embedded_c_exchanged_rows_read_the_value_the_assignment_started_from() {
    let dir = tempfile::tempdir().expect("tempdir");
    let out_dir = dir.path().join("out");
    let fields = EXCHANGE_ROWS_FIELDS;

    let projection = project_embedded_c(dir.path(), "ExchangeRowsSmoke", EXCHANGE_ROWS);
    write_rendered(&out_dir, "ExchangeRowsSmoke", &projection.files);
    let c_run = run_c_ticks(
        &out_dir,
        "ExchangeRowsSmoke",
        EXCHANGE_ROWS_DRIVER,
        fields.len(),
    );
    let oracle = oracle_ticks(&projection.package, "ExchangeRowsSmoke", &fields, 5);
    assert_cli_emits_the_rendered_bytes(&projection, "ExchangeRowsSmoke");

    assert_executing_legs_agree(&oracle, &c_run, &fields, 0);
    for tick in 0..5 {
        let expected = expected_exchange_row((tick + 1) as f64);
        assert_hand_row("generated C", &fields, &c_run.steps[tick].values, &expected);
        assert_hand_row(
            "galec oracle",
            &fields,
            &oracle.steps[tick].values,
            &expected,
        );
    }
}

/// The overlapping-range shift on all three legs, beside the one-row
/// elimination that must stay in place.
#[test]
fn embedded_c_shifted_rows_read_the_value_the_assignment_started_from() {
    let dir = tempfile::tempdir().expect("tempdir");
    let out_dir = dir.path().join("out");
    let fields = SHIFT_ROWS_FIELDS;

    let projection = project_embedded_c(dir.path(), "ShiftRowsSmoke", SHIFT_ROWS);
    write_rendered(&out_dir, "ShiftRowsSmoke", &projection.files);
    let c_run = run_c_ticks(&out_dir, "ShiftRowsSmoke", SHIFT_ROWS_DRIVER, fields.len());
    let ref_ticks = reference_ticks("ShiftRowsSmoke", SHIFT_ROWS, &fields, 0.0, 0.1, 5);
    let oracle = oracle_ticks(&projection.package, "ShiftRowsSmoke", &fields, 5);
    assert_cli_emits_the_rendered_bytes(&projection, "ShiftRowsSmoke");

    assert_oracle_agrees(&oracle, &c_run, &ref_ticks, &fields, 0);
    assert_equivalent(&c_run, &ref_ticks, &fields);
    for tick in 0..5 {
        let expected = expected_shift_row((tick + 1) as f64);
        assert_hand_row("generated C", &fields, &c_run.steps[tick].values, &expected);
        assert_hand_row(
            "galec oracle",
            &fields,
            &oracle.steps[tick].values,
            &expected,
        );
    }
}

// ===========================================================================
// Fixture 13: a value the checked DAE substitutes into its siblings, instead
// of giving it a name of its own, must be expanded where the storage its
// definition reads still holds what that definition named.
// ===========================================================================

/// One elimination, written four ways around a scratch value that the checked
/// DAE carries as an expression rather than as storage.
///
/// A scratch a guard nest writes has no total owner, so the checked function
/// conditional drops it from its target list and substitutes its right-hand
/// side into every sibling of the group that reads it. Each of those siblings
/// then expands the division `y[row, column] / y[column, column]` at its own
/// store, and the group is emitted one store at a time, so the expansion is
/// faithful only while `y` still holds what the division named.
///
/// * `scratchIntoOwnUpdate` and `scratchNestedGuard` expand it inside the
///   element loop that overwrites `y[row, column]` itself. The per-axis
///   placement proof owns that hazard and materializes the pre-assignment
///   aggregate, so both legs pin what the snapshot rewrite already
///   established, at one guard and at two.
/// * `scalarIntoSecondAggregate` and `elementIntoSecondAggregate` expand it a
///   second time, in the accumulator update that follows the row update. That
///   read is of `y` while the *row* update is what stores into `y`, so no
///   per-axis proof about the accumulator's own loop sees it: it is placed
///   only by emitting the accumulator's store ahead of the row's.
///
/// The two spellings of the scratch (a whole scalar and an array element)
/// carry the same hazard, which is why both are here: recovering an owner for
/// the scratch works for some spellings and not others, and the placement
/// decision may not depend on which one the source used.
pub(in super::super) const SUBSTITUTED_SCRATCH_ELIMINATION: &str = r#"
function scratchIntoOwnUpdate
  input Real m[3, 3];
  input Integer mode;
  output Real upperDiagonal[3];
protected
  Integer n = 3;
  Real tmp[3];
  Real y[3, 3];
algorithm
  y := m;
  for column in 1:2 loop
    if mode == 2 then
      for row in column + 1:3 loop
        tmp[row] := y[row, column] / y[column, column];
        y[row, column:n] := y[row, column:n] - tmp[row] * y[column, column:n];
      end for;
    end if;
  end for;
  upperDiagonal := {y[1, 1], y[2, 2], y[3, 3]};
end scratchIntoOwnUpdate;

function scratchNestedGuard
  input Real m[3, 3];
  input Integer mode;
  output Real upperDiagonal[3];
protected
  Integer n = 3;
  Real tmp[3];
  Real y[3, 3];
algorithm
  y := m;
  for column in 1:2 loop
    if mode == 2 then
      for row in 2:3 loop
        if row > column then
          tmp[row] := y[row, column] / y[column, column];
          y[row, column:n] := y[row, column:n] - tmp[row] * y[column, column:n];
        end if;
      end for;
    end if;
  end for;
  upperDiagonal := {y[1, 1], y[2, 2], y[3, 3]};
end scratchNestedGuard;

function scalarIntoSecondAggregate
  input Real m[3, 3];
  input Real b[3, 3];
  input Integer mode;
  output Real upperDiagonal[3];
  output Real inverseRow3[3];
protected
  Integer n = 3;
  Real factor;
  Real y[3, 3];
  Real z[3, 3];
algorithm
  y := m;
  z := b;
  for column in 1:2 loop
    if mode == 2 then
      for row in 2:3 loop
        if row > column then
          factor := y[row, column] / y[column, column];
          y[row, column:n] := y[row, column:n] - factor * y[column, column:n];
          z[row, :] := z[row, :] - factor * z[column, :];
        end if;
      end for;
    end if;
  end for;
  upperDiagonal := {y[1, 1], y[2, 2], y[3, 3]};
  inverseRow3 := z[3, :];
end scalarIntoSecondAggregate;

function elementIntoSecondAggregate
  input Real m[3, 3];
  input Real b[3, 3];
  input Integer mode;
  output Real upperDiagonal[3];
  output Real inverseRow3[3];
protected
  Integer n = 3;
  Real tmp[3];
  Real y[3, 3];
  Real z[3, 3];
algorithm
  y := m;
  z := b;
  for column in 1:2 loop
    if mode == 2 then
      for row in 2:3 loop
        if row > column then
          tmp[row] := y[row, column] / y[column, column];
          y[row, column:n] := y[row, column:n] - tmp[row] * y[column, column:n];
          z[row, :] := z[row, :] - tmp[row] * z[column, :];
        end if;
      end for;
    end if;
  end for;
  upperDiagonal := {y[1, 1], y[2, 2], y[3, 3]};
  inverseRow3 := z[3, :];
end elementIntoSecondAggregate;

model SubstitutedScratchSmoke
  constant Real samplePeriod = 0.1;
  parameter Real m[3, 3] = [4.0, 2.0, 1.0; 4.0, 5.0, 3.0; 4.0, 7.0, 9.0];
  parameter Real b[3, 3] = [1.0, 0.0, 0.0; 0.0, 1.0, 0.0; 0.0, 0.0, 1.0];
  discrete Real scale(start = 0.0, fixed = true);
  discrete output Real ownDiagonal[3](each start = 0.0);
  discrete output Real nestedDiagonal[3](each start = 0.0);
  discrete output Real scalarDiagonal[3](each start = 0.0);
  discrete output Real scalarRow3[3](each start = 0.0);
  discrete output Real elementDiagonal[3](each start = 0.0);
  discrete output Real elementRow3[3](each start = 0.0);
algorithm
  when sample(0.0, samplePeriod) then
    scale := pre(scale) + 1.0;
    ownDiagonal := scratchIntoOwnUpdate(scale * m, 2);
    nestedDiagonal := scratchNestedGuard(scale * m, 2);
    (scalarDiagonal, scalarRow3) := scalarIntoSecondAggregate(scale * m, b, 2);
    (elementDiagonal, elementRow3) := elementIntoSecondAggregate(scale * m, b, 2);
  end when;
end SubstitutedScratchSmoke;
"#;

const SUBSTITUTED_SCRATCH_DRIVER: &str = r#"#include <stdio.h>
#include "SubstitutedScratchSmoke.h"
static void row(const char *label, const SubstitutedScratchSmokeState *state) {
    printf("%s,%.17g,%.17g,%.17g,%.17g,%.17g,%.17g,%.17g,%.17g,%.17g,%.17g,%.17g,%.17g,%.17g,%.17g,%.17g,%.17g,%.17g,%.17g,%lu\n",
           label,
           (double)state->ownDiagonal[0], (double)state->ownDiagonal[1],
           (double)state->ownDiagonal[2],
           (double)state->nestedDiagonal[0], (double)state->nestedDiagonal[1],
           (double)state->nestedDiagonal[2],
           (double)state->scalarDiagonal[0], (double)state->scalarDiagonal[1],
           (double)state->scalarDiagonal[2],
           (double)state->scalarRow3[0], (double)state->scalarRow3[1],
           (double)state->scalarRow3[2],
           (double)state->elementDiagonal[0], (double)state->elementDiagonal[1],
           (double)state->elementDiagonal[2],
           (double)state->elementRow3[0], (double)state->elementRow3[1],
           (double)state->elementRow3[2],
           (unsigned long)state->rumoca_galec_error_signal_status);
}
int main(void) {
    SubstitutedScratchSmokeState state;
    char label[16];
    SubstitutedScratchSmoke_startup(&state);
    row("startup", &state);
    SubstitutedScratchSmoke_recalibrate(&state);
    row("recalibrate", &state);
    for (int step = 0; step < 5; ++step) {
        SubstitutedScratchSmoke_dostep(&state);
        snprintf(label, sizeof label, "%d", step);
        row(label, &state);
    }
    return 0;
}
"#;

/// The compared channels, in the driver's column order: each leg's row-echelon
/// diagonal, and the accumulator row of the two legs that keep one.
const SUBSTITUTED_SCRATCH_FIELDS: [Field; 18] = [
    Field::real("ownDiagonal[1]"),
    Field::real("ownDiagonal[2]"),
    Field::real("ownDiagonal[3]"),
    Field::real("nestedDiagonal[1]"),
    Field::real("nestedDiagonal[2]"),
    Field::real("nestedDiagonal[3]"),
    Field::real("scalarDiagonal[1]"),
    Field::real("scalarDiagonal[2]"),
    Field::real("scalarDiagonal[3]"),
    Field::real("scalarRow3[1]"),
    Field::real("scalarRow3[2]"),
    Field::real("scalarRow3[3]"),
    Field::real("elementDiagonal[1]"),
    Field::real("elementDiagonal[2]"),
    Field::real("elementDiagonal[3]"),
    Field::real("elementRow3[1]"),
    Field::real("elementRow3[2]"),
    Field::real("elementRow3[3]"),
];

#[test]
fn embedded_c_expands_a_substituted_scratch_where_the_storage_it_reads_still_holds_it() {
    let dir = tempfile::tempdir().expect("tempdir");
    let out_dir = dir.path().join("out");
    let fields = SUBSTITUTED_SCRATCH_FIELDS;
    let model = "SubstitutedScratchSmoke";

    let projection = project_embedded_c(dir.path(), model, SUBSTITUTED_SCRATCH_ELIMINATION);
    write_rendered(&out_dir, model, &projection.files);
    let c_run = run_c_ticks(&out_dir, model, SUBSTITUTED_SCRATCH_DRIVER, fields.len());
    let ref_ticks = reference_ticks(model, SUBSTITUTED_SCRATCH_ELIMINATION, &fields, 0.0, 0.1, 5);
    let oracle = oracle_ticks(&projection.package, model, &fields, 5);
    assert_cli_emits_the_rendered_bytes(&projection, model);

    assert_oracle_agrees(&oracle, &c_run, &ref_ticks, &fields, 0);
    assert_equivalent(&c_run, &ref_ticks, &fields);

    for tick in 0..5 {
        let expected = expected_substituted_scratch_row((tick + 1) as f64);
        assert_hand_row("generated C", &fields, &c_run.steps[tick].values, &expected);
        assert_hand_row(
            "galec oracle",
            &fields,
            &oracle.steps[tick].values,
            &expected,
        );
    }
}

/// The eighteen compared channels of the tick whose matrix is scaled by
/// `scale`.
///
/// Every leg runs the elimination fixture 12 computes by hand, so all four
/// diagonals are that diagonal scaled and both accumulator rows are that
/// accumulator row. An expansion that reads `y` after the row update stores
/// into it divides by the zero the update left, so every factor it computes is
/// zero: the accumulator legs then report the untouched identity row
/// `[0, 0, 1]` instead of `[2/3, -5/3, 1]`, and a diagonal leg reports
/// `[4, 5, 9]` scaled.
fn expected_substituted_scratch_row(scale: f64) -> Vec<f64> {
    let mut expected = Vec::with_capacity(SUBSTITUTED_SCRATCH_FIELDS.len());
    expected.extend(ELIMINATION_DIAGONAL.map(|value| scale * value));
    expected.extend(ELIMINATION_DIAGONAL.map(|value| scale * value));
    expected.extend(ELIMINATION_DIAGONAL.map(|value| scale * value));
    expected.extend(ELIMINATION_ROW3);
    expected.extend(ELIMINATION_DIAGONAL.map(|value| scale * value));
    expected.extend(ELIMINATION_ROW3);
    expected
}
