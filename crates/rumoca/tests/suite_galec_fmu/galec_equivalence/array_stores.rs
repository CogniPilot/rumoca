//! Coordinate, region and slice writes with aliases and exceptional selectors.

use super::{
    Field, FieldKind, NAN_SIGNAL_BIT, assert_cli_emits_the_rendered_bytes, assert_equivalent,
    assert_oracle_agrees, oracle_ticks, project_embedded_c, reference_ticks, run_c_ticks,
    write_rendered,
};

// ===========================================================================
// Fixture 11 - a guarded element write whose subscript is a proven local.
//
// GALEC statically evaluates an assignment target's subscript (EG022), so a
// function local may not stand there however well its range is proven. The
// write therefore lowers to the statement form of the read path's bounded
// selection: the value is bound once and one branch per candidate coordinate
// stores it through a literal subscript.
//
// The fixture is the dense-solve shape that reaches it: an unconditional index
// assignment, a guarded region around the write, and a nested loop supplying
// the second axis. Every element receives a distinct value derived from both
// axes, so a branch that stored through the wrong coordinate would land on a
// value no leg can reproduce.
//
// The guard is false for the first two ticks and true afterwards, so the run
// compares both the untaken path (the seeded zeros survive) and the taken one.
// ===========================================================================

pub(in super::super) const GUARDED_SCATTER: &str = r#"
function reverseScatter
  input Real u[6];
  input Boolean enabled;
  output Real y[6];
protected
  Integer row;
algorithm
  y := zeros(6);
  for step in 1:3 loop
    row := 4 - step;
    if enabled then
      for column in 1:2 loop
        y[2 * (row - 1) + column] :=
          u[2 * (row - 1) + column] + row + 10 * column;
      end for;
    end if;
  end for;
end reverseScatter;

model GuardedScatterSmoke
  constant Real samplePeriod = 0.1;
  discrete Integer count(start = 0, fixed = true);
  discrete output Real y[6](each start = 0.0);
equation
  when sample(0.0, samplePeriod) then
    count = pre(count) + 1;
    y = reverseScatter(
      {count, 2.0 * count, 3.0 * count, 4.0 * count, 5.0 * count, 6.0 * count},
      count >= 3);
  end when;
end GuardedScatterSmoke;
"#;

const GUARDED_SCATTER_DRIVER: &str = r#"#include <stdio.h>
#include "GuardedScatterSmoke.h"
static void row(const char *label, const GuardedScatterSmokeState *state) {
    printf("%s,%d,%.17g,%.17g,%.17g,%.17g,%.17g,%.17g,%lu\n",
           label, (int)state->count,
           (double)state->y[0], (double)state->y[1],
           (double)state->y[2], (double)state->y[3],
           (double)state->y[4], (double)state->y[5],
           (unsigned long)state->rumoca_galec_error_signal_status);
}
int main(void) {
    GuardedScatterSmokeState state;
    char label[16];
    GuardedScatterSmoke_startup(&state);
    row("startup", &state);
    GuardedScatterSmoke_recalibrate(&state);
    row("recalibrate", &state);
    for (int step = 0; step < 5; ++step) {
        GuardedScatterSmoke_dostep(&state);
        snprintf(label, sizeof label, "%d", step);
        row(label, &state);
    }
    return 0;
}
"#;

#[test]
fn embedded_c_guarded_dynamic_element_write_stores_every_coordinate_exactly() {
    let dir = tempfile::tempdir().expect("tempdir");
    let out_dir = dir.path().join("out");
    let fields = [
        Field {
            name: "count",
            kind: FieldKind::Integer,
        },
        Field::real("y[1]"),
        Field::real("y[2]"),
        Field::real("y[3]"),
        Field::real("y[4]"),
        Field::real("y[5]"),
        Field::real("y[6]"),
    ];

    let projection = project_embedded_c(dir.path(), "GuardedScatterSmoke", GUARDED_SCATTER);
    write_rendered(&out_dir, "GuardedScatterSmoke", &projection.files);
    let c_run = run_c_ticks(
        &out_dir,
        "GuardedScatterSmoke",
        GUARDED_SCATTER_DRIVER,
        fields.len(),
    );
    let ref_ticks = reference_ticks("GuardedScatterSmoke", GUARDED_SCATTER, &fields, 0.0, 0.1, 5);
    let oracle = oracle_ticks(&projection.package, "GuardedScatterSmoke", &fields, 5);
    assert_cli_emits_the_rendered_bytes(&projection, "GuardedScatterSmoke");

    assert_oracle_agrees(&oracle, &c_run, &ref_ticks, &fields, 0);
    assert_equivalent(&c_run, &ref_ticks, &fields);

    // The untaken guard leaves the seeded zeros in place; the taken one stores
    // `u[k] + row + 10 * column` at every one of the six coordinates.
    assert_eq!(
        c_run.steps[1].values,
        vec![2.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0],
        "the guard is still false at count = 2, so no element is written"
    );
    assert_eq!(
        c_run.steps[4].values,
        vec![5.0, 16.0, 31.0, 27.0, 42.0, 38.0, 53.0],
        "each coordinate must carry the value its own axes select"
    );
    assert_eq!(
        oracle.steps[4].values,
        vec![5.0, 16.0, 31.0, 27.0, 42.0, 38.0, 53.0],
        "the oracle must select the same six coordinates"
    );
}

// ===========================================================================
// Literal-region stores into a function-local matrix
//
// A block store such as `m[1:2, 3:4] := v` names a fixed region of its target.
// It is stored in place, one element per region coordinate, and every element
// outside the region keeps what the target already holds. The fixture covers
// a rectangular block, an index axis beside a slice, a reversed slice, a
// region read from a disjoint region of the same target, and an
// overlapping self-read, `m[2:3, 1] := m[1:2, 1]`, whose value must be the
// target before the store: storing m[2, 1] first and then reading it for
// m[3, 1] would publish the new value instead of the old one.
// ===========================================================================

const REGION_STORES: &str = r#"
function blockStores
  input Real a;
  output Real y[16];
protected
  Real m[4, 4];
algorithm
  m := fill(-1.0, 4, 4);
  m[1:2, 3:4] := [a, 2 * a; 3 * a, 4 * a];
  m[3, 1:3] := {a + 1, a + 2, a + 3};
  m[4, 3:-1:2] := {5 * a, 6 * a};
  m[2:3, 1:2] := m[1:2, 3:4];
  m[2:3, 1] := m[1:2, 1];
  m[4, 4] := a * a;
  for i in 1:4 loop
    for j in 1:4 loop
      y[4 * (i - 1) + j] := m[i, j];
    end for;
  end for;
end blockStores;

model RegionStoreSmoke
  constant Real samplePeriod = 0.1;
  discrete Integer count(start = 0, fixed = true);
  discrete output Real y[16](each start = 0.0);
equation
  when sample(0.0, samplePeriod) then
    count = pre(count) + 1;
    y = blockStores(count);
  end when;
end RegionStoreSmoke;
"#;

const REGION_STORES_DRIVER: &str = r#"#include <stdio.h>
#include "RegionStoreSmoke.h"
static void row(const char *label, const RegionStoreSmokeState *state) {
    printf("%s,%d,%.17g,%.17g,%.17g,%.17g,%.17g,%.17g,%.17g,%.17g,%.17g,%.17g,%.17g,%.17g,%.17g,%.17g,%.17g,%.17g,%lu\n",
           label, (int)state->count,
           (double)state->y[0], (double)state->y[1], (double)state->y[2], (double)state->y[3], (double)state->y[4], (double)state->y[5], (double)state->y[6], (double)state->y[7], (double)state->y[8], (double)state->y[9], (double)state->y[10], (double)state->y[11], (double)state->y[12], (double)state->y[13], (double)state->y[14], (double)state->y[15],
           (unsigned long)state->rumoca_galec_error_signal_status);
}
int main(void) {
    RegionStoreSmokeState state;
    char label[16];
    RegionStoreSmoke_startup(&state);
    row("startup", &state);
    RegionStoreSmoke_recalibrate(&state);
    row("recalibrate", &state);
    for (int step = 0; step < 5; ++step) {
        RegionStoreSmoke_dostep(&state);
        snprintf(label, sizeof label, "%d", step);
        row(label, &state);
    }
    return 0;
}
"#;

#[test]
fn embedded_c_literal_region_stores_keep_untouched_elements_and_read_old_values() {
    let dir = tempfile::tempdir().expect("tempdir");
    let out_dir = dir.path().join("out");
    let fields = [
        Field {
            name: "count",
            kind: FieldKind::Integer,
        },
        Field::real("y[1]"),
        Field::real("y[2]"),
        Field::real("y[3]"),
        Field::real("y[4]"),
        Field::real("y[5]"),
        Field::real("y[6]"),
        Field::real("y[7]"),
        Field::real("y[8]"),
        Field::real("y[9]"),
        Field::real("y[10]"),
        Field::real("y[11]"),
        Field::real("y[12]"),
        Field::real("y[13]"),
        Field::real("y[14]"),
        Field::real("y[15]"),
        Field::real("y[16]"),
    ];

    let projection = project_embedded_c(dir.path(), "RegionStoreSmoke", REGION_STORES);
    write_rendered(&out_dir, "RegionStoreSmoke", &projection.files);
    let c_run = run_c_ticks(
        &out_dir,
        "RegionStoreSmoke",
        REGION_STORES_DRIVER,
        fields.len(),
    );
    let ref_ticks = reference_ticks("RegionStoreSmoke", REGION_STORES, &fields, 0.0, 0.1, 5);
    let oracle = oracle_ticks(&projection.package, "RegionStoreSmoke", &fields, 5);
    assert_cli_emits_the_rendered_bytes(&projection, "RegionStoreSmoke");

    assert_oracle_agrees(&oracle, &c_run, &ref_ticks, &fields, 0);
    assert_equivalent(&c_run, &ref_ticks, &fields);

    // a = 2, worked by hand from the algorithm above, in row-major order.
    let expected = vec![
        2.0, -1.0, -1.0, 2.0, 4.0, -1.0, 4.0, 6.0, 8.0, 2.0, 8.0, 5.0, -1.0, -1.0, 12.0, 10.0, 4.0,
    ];
    assert_eq!(
        c_run.steps[1].values, expected,
        "each region stores only its own coordinates, and the overlapping \
         m[2:3, 1] := m[1:2, 1] publishes the old m[2, 1] into m[3, 1]"
    );
    assert_eq!(oracle.steps[1].values, expected, "the oracle must agree");
}

// ===========================================================================
// A slice store whose selected column compares a NaN
//
// `k := if probe > 1.0 then 1 else 2; m[2:3, k] := v` stores a row range at a
// column a real comparison selects (GALEC refuses the conditional written
// directly as the subscript, as on main). The comparison sees a NaN, so it is false (column
// 2) and raises the NAN status. Narrowing the row loop to 2..3 must keep that
// evaluation, and the following overlapping self-read
// `m[1:2, 1] := m[2:3, 2]` must read the values before its own store. Both
// lowering routes are compared: the GALEC oracle and C carry the status bit,
// and the direct DAE/Solve reference carries the values.
// ===========================================================================

const SLICE_SELECTOR_NAN: &str = r#"
function selectedSliceStore
  input Real a;
  input Real probe;
  output Real y[6];
protected
  Real m[3, 2];
  Integer k;
algorithm
  m := fill(-1.0, 3, 2);
  k := if probe > 1.0 then 1 else 2;
  m[2:3, k] := {a, 2 * a};
  m[1:2, 1] := m[2:3, 2];
  y := {m[1, 1], m[1, 2], m[2, 1], m[2, 2], m[3, 1], m[3, 2]};
end selectedSliceStore;

model SliceSelectorNanSmoke
  constant Real samplePeriod = 0.1;
  parameter Real zeroGain = 0.0;
  discrete Integer count(start = 0, fixed = true);
  discrete output Real y[6](each start = 0.0);
equation
  when sample(0.0, samplePeriod) then
    count = pre(count) + 1;
    y = selectedSliceStore(count, zeroGain / zeroGain);
  end when;
end SliceSelectorNanSmoke;
"#;

const SLICE_SELECTOR_NAN_DRIVER: &str = r#"#include <stdio.h>
#include "SliceSelectorNanSmoke.h"
static void row(const char *label, const SliceSelectorNanSmokeState *state) {
    printf("%s,%d,%.17g,%.17g,%.17g,%.17g,%.17g,%.17g,%lu\n",
           label, (int)state->count,
           (double)state->y[0], (double)state->y[1], (double)state->y[2],
           (double)state->y[3], (double)state->y[4], (double)state->y[5],
           (unsigned long)state->rumoca_galec_error_signal_status);
}
int main(void) {
    SliceSelectorNanSmokeState state;
    char label[16];
    SliceSelectorNanSmoke_startup(&state);
    row("startup", &state);
    SliceSelectorNanSmoke_recalibrate(&state);
    row("recalibrate", &state);
    for (int step = 0; step < 5; ++step) {
        SliceSelectorNanSmoke_dostep(&state);
        snprintf(label, sizeof label, "%d", step);
        row(label, &state);
    }
    return 0;
}
"#;

#[test]
fn embedded_c_slice_store_keeps_a_nan_selector_signal_and_reads_old_values() {
    let dir = tempfile::tempdir().expect("tempdir");
    let out_dir = dir.path().join("out");
    let fields = [
        Field {
            name: "count",
            kind: FieldKind::Integer,
        },
        Field::real("y[1]"),
        Field::real("y[2]"),
        Field::real("y[3]"),
        Field::real("y[4]"),
        Field::real("y[5]"),
        Field::real("y[6]"),
    ];

    let projection = project_embedded_c(dir.path(), "SliceSelectorNanSmoke", SLICE_SELECTOR_NAN);

    write_rendered(&out_dir, "SliceSelectorNanSmoke", &projection.files);
    let c_run = run_c_ticks(
        &out_dir,
        "SliceSelectorNanSmoke",
        SLICE_SELECTOR_NAN_DRIVER,
        fields.len(),
    );
    let ref_ticks = reference_ticks(
        "SliceSelectorNanSmoke",
        SLICE_SELECTOR_NAN,
        &fields,
        0.0,
        0.1,
        5,
    );
    let oracle = oracle_ticks(&projection.package, "SliceSelectorNanSmoke", &fields, 5);
    assert_cli_emits_the_rendered_bytes(&projection, "SliceSelectorNanSmoke");

    assert_oracle_agrees(&oracle, &c_run, &ref_ticks, &fields, NAN_SIGNAL_BIT);
    assert_equivalent(&c_run, &ref_ticks, &fields);

    // a = 2, probe NaN: column 2 takes {2, 4}, then rows 1..2 of column 1 take
    // the old column-2 rows 2..3.
    let expected = vec![2.0, 2.0, -1.0, 4.0, 2.0, -1.0, 4.0];
    for (label, run) in [("C", &c_run), ("oracle", &oracle)] {
        assert_eq!(run.steps[1].values, expected, "{label} values at a = 2");
        for (j, tick) in run.steps.iter().enumerate() {
            assert_eq!(
                tick.status,
                NAN_SIGNAL_BIT,
                "{label} NAN bit at tick {}",
                j + 1
            );
        }
    }
}
