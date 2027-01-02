//! Counters, filters, array-valued functions, multirate clocks and NaN signaling.

use super::{
    ATOL, Field, FieldKind, NAN_SIGNAL_BIT, RTOL, assert_cli_emits_the_rendered_bytes,
    assert_equivalent, assert_oracle_agrees, oracle_ticks, project_embedded_c, reference_ticks,
    run_c_ticks, write_rendered,
};

// ===========================================================================
// Fixture 1 — Integer counter: exact match.
// ===========================================================================

pub(in super::super) const EQUIV_COUNTER: &str = r#"
model EquivCounter
  constant Real samplePeriod = 0.1;
  discrete Integer count(start = 0, fixed = true);
equation
  when sample(0.0, samplePeriod) then
    count = pre(count) + 1;
  end when;
end EquivCounter;
"#;

// Every driver row is `<label>,<fields…>,<ErrorSignalStatus>`: the leading
// label is `startup`, `recalibrate`, or the 0-based dostep index, so the
// prologue methods are observed and not just the ticks; the trailing column is
// the eFMI ErrorSignalStatus, so the §3.2.5 signal channel is compared on
// every fixture (see the module docs). `%lu` plus an explicit `unsigned long`
// cast keeps the print portable under `-Wconversion -Wsign-conversion
// -Werror`, and `snprintf` into a fixed buffer renders the tick label without
// duplicating the row format per call site.
const COUNTER_DRIVER: &str = r#"#include <stdio.h>
#include "EquivCounter.h"
static void row(const char *label, const EquivCounterState *state) {
    printf("%s,%d,%lu\n", label, (int)state->count,
           (unsigned long)state->rumoca_galec_error_signal_status);
}
int main(void) {
    EquivCounterState state;
    char label[16];
    EquivCounter_startup(&state);
    row("startup", &state);
    EquivCounter_recalibrate(&state);
    row("recalibrate", &state);
    for (int step = 0; step < 5; ++step) {
        EquivCounter_dostep(&state);
        snprintf(label, sizeof label, "%d", step);
        row(label, &state);
    }
    return 0;
}
"#;

#[test]
fn embedded_c_counter_matches_rumoca_evaluation_exactly() {
    let dir = tempfile::tempdir().expect("tempdir");
    let out_dir = dir.path().join("out");
    let fields = [Field {
        name: "count",
        kind: FieldKind::Integer,
    }];

    let projection = project_embedded_c(dir.path(), "EquivCounter", EQUIV_COUNTER);
    write_rendered(&out_dir, "EquivCounter", &projection.files);
    let c_run = run_c_ticks(&out_dir, "EquivCounter", COUNTER_DRIVER, fields.len());
    let ref_ticks = reference_ticks("EquivCounter", EQUIV_COUNTER, &fields, 0.0, 0.1, 5);
    let oracle = oracle_ticks(&projection.package, "EquivCounter", &fields, 5);
    assert_cli_emits_the_rendered_bytes(&projection, "EquivCounter");

    assert_oracle_agrees(&oracle, &c_run, &ref_ticks, &fields, 0);
    assert_equivalent(&c_run, &ref_ticks, &fields);
    // Anchor the absolute values so a coincidental C-vs-ref agreement on a
    // wrong recurrence is still caught, and pin the seed both executing legs
    // must carry out of `startup`.
    assert_eq!(c_run.startup.values[0] as i64, 0, "counter startup seed");
    let counts: Vec<i64> = c_run
        .steps
        .iter()
        .map(|tick| tick.values[0] as i64)
        .collect();
    assert_eq!(counts, vec![1, 2, 3, 4, 5], "counter recurrence");
}

// ===========================================================================
// Fixture 2 — Real IIR: floating-point equivalence within tolerance.
// ===========================================================================

pub(in super::super) const DISCRETE_IIR: &str = r#"
model DiscreteIirSmoke
  constant Real samplePeriod = 0.1;
  parameter Real a = 0.9;
  parameter Real b = 0.1;
  discrete Real u(start = 0.0);
  discrete output Real y(start = 0.0);
equation
  when sample(0.0, samplePeriod) then
    u = pre(u) + 1.0;
    y = a * pre(y) + b * u;
  end when;
end DiscreteIirSmoke;
"#;

const IIR_DRIVER: &str = r#"#include <stdio.h>
#include "DiscreteIirSmoke.h"
static void row(const char *label, const DiscreteIirSmokeState *state) {
    printf("%s,%.17g,%.17g,%lu\n", label, (double)state->u, (double)state->y,
           (unsigned long)state->rumoca_galec_error_signal_status);
}
int main(void) {
    DiscreteIirSmokeState state;
    char label[16];
    DiscreteIirSmoke_startup(&state);
    row("startup", &state);
    DiscreteIirSmoke_recalibrate(&state);
    row("recalibrate", &state);
    for (int step = 0; step < 5; ++step) {
        DiscreteIirSmoke_dostep(&state);
        snprintf(label, sizeof label, "%d", step);
        row(label, &state);
    }
    return 0;
}
"#;

#[test]
fn embedded_c_iir_matches_rumoca_evaluation_within_tolerance() {
    let dir = tempfile::tempdir().expect("tempdir");
    let out_dir = dir.path().join("out");
    let fields = [Field::real("u"), Field::real("y")];

    let projection = project_embedded_c(dir.path(), "DiscreteIirSmoke", DISCRETE_IIR);
    write_rendered(&out_dir, "DiscreteIirSmoke", &projection.files);
    let c_run = run_c_ticks(&out_dir, "DiscreteIirSmoke", IIR_DRIVER, fields.len());
    let ref_ticks = reference_ticks("DiscreteIirSmoke", DISCRETE_IIR, &fields, 0.0, 0.1, 5);
    let oracle = oracle_ticks(&projection.package, "DiscreteIirSmoke", &fields, 5);
    assert_cli_emits_the_rendered_bytes(&projection, "DiscreteIirSmoke");

    assert_oracle_agrees(&oracle, &c_run, &ref_ticks, &fields, 0);
    assert_equivalent(&c_run, &ref_ticks, &fields);
    // Anchor y against the closed-form recurrence so both sides agreeing on a
    // wrong difference equation is still caught.
    let y: Vec<f64> = c_run.steps.iter().map(|tick| tick.values[1]).collect();
    let expected = [0.1, 0.29, 0.561, 0.9049, 1.31441];
    for (got, want) in y.iter().zip(expected) {
        assert!(
            (got - want).abs() <= ATOL + RTOL * want.abs(),
            "IIR y sequence: got {got}, want {want}"
        );
    }
}

// ===========================================================================
// Fixture 3 — array-valued function calls retain their selected element.
// ===========================================================================

pub(in super::super) const ARRAY_FUNCTION: &str = r#"
function offsetVector
  input Real u[4];
  output Real y[4];
algorithm
  for i in 1:4 loop
    y[i] := u[i] + i;
  end for;
end offsetVector;

model ArrayFunctionSmoke
  constant Real samplePeriod = 0.1;
  discrete Integer count(start = 0, fixed = true);
  discrete output Real y[4](each start = 0.0);
equation
  when sample(0.0, samplePeriod) then
    count = pre(count) + 1;
    y = offsetVector({count, 2.0 * count, 3.0 * count, 4.0 * count});
  end when;
end ArrayFunctionSmoke;
"#;

const ARRAY_FUNCTION_DRIVER: &str = r#"#include <stdio.h>
#include "ArrayFunctionSmoke.h"
static void row(const char *label, const ArrayFunctionSmokeState *state) {
    printf("%s,%d,%.17g,%.17g,%.17g,%.17g,%lu\n",
           label, (int)state->count,
           (double)state->y[0], (double)state->y[1],
           (double)state->y[2], (double)state->y[3],
           (unsigned long)state->rumoca_galec_error_signal_status);
}
int main(void) {
    ArrayFunctionSmokeState state;
    char label[16];
    ArrayFunctionSmoke_startup(&state);
    row("startup", &state);
    ArrayFunctionSmoke_recalibrate(&state);
    row("recalibrate", &state);
    for (int step = 0; step < 5; ++step) {
        ArrayFunctionSmoke_dostep(&state);
        snprintf(label, sizeof label, "%d", step);
        row(label, &state);
    }
    return 0;
}
"#;

#[test]
fn embedded_c_array_function_preserves_each_selected_element() {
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
    ];

    let projection = project_embedded_c(dir.path(), "ArrayFunctionSmoke", ARRAY_FUNCTION);
    write_rendered(&out_dir, "ArrayFunctionSmoke", &projection.files);
    let c_run = run_c_ticks(
        &out_dir,
        "ArrayFunctionSmoke",
        ARRAY_FUNCTION_DRIVER,
        fields.len(),
    );
    let ref_ticks = reference_ticks("ArrayFunctionSmoke", ARRAY_FUNCTION, &fields, 0.0, 0.1, 5);
    let oracle = oracle_ticks(&projection.package, "ArrayFunctionSmoke", &fields, 5);
    assert_cli_emits_the_rendered_bytes(&projection, "ArrayFunctionSmoke");

    assert_oracle_agrees(&oracle, &c_run, &ref_ticks, &fields, 0);
    assert_equivalent(&c_run, &ref_ticks, &fields);
    assert_eq!(
        c_run.steps[4].values,
        vec![5.0, 6.0, 12.0, 18.0, 24.0],
        "the four selected function-result elements must remain distinct"
    );
    assert_eq!(
        oracle.steps[4].values,
        vec![5.0, 6.0, 12.0, 18.0, 24.0],
        "the oracle must select the same four distinct elements"
    );
}

// ===========================================================================
// Fixture 4 — exact commensurate clocks execute on one base-period lattice.
// ===========================================================================

pub(in super::super) const MULTIRATE_COUNTER: &str = r#"
model MultirateCounter
  discrete output Real fastValue(start = 0.0, fixed = true);
  discrete output Real slowSnapshot(start = 0.0, fixed = true);
  Real fastAlias;
equation
  fastAlias = fastValue;
  // Deliberately declare the slow clock first. Correct coincident-tick
  // ordering must follow the alias dependency, not source-clock order.
  when sample(0.0, 0.2) then
    slowSnapshot = fastAlias;
  end when;
  when sample(0.0, 0.1) then
    fastValue = pre(fastValue) + 1.0;
  end when;
end MultirateCounter;
"#;

const MULTIRATE_DRIVER: &str = r#"#include <stdio.h>
#include "MultirateCounter.h"
static void row(const char *label, const MultirateCounterState *state) {
    printf("%s,%.17g,%.17g,%lu\n", label,
           (double)state->fastValue, (double)state->slowSnapshot,
           (unsigned long)state->rumoca_galec_error_signal_status);
}
int main(void) {
    MultirateCounterState state;
    char label[16];
    MultirateCounter_startup(&state);
    row("startup", &state);
    MultirateCounter_recalibrate(&state);
    row("recalibrate", &state);
    for (int step = 0; step < 5; ++step) {
        MultirateCounter_dostep(&state);
        snprintf(label, sizeof label, "%d", step);
        row(label, &state);
    }
    return 0;
}
"#;

#[test]
fn embedded_c_commensurate_clocks_match_rumoca_tick_for_tick() {
    let dir = tempfile::tempdir().expect("tempdir");
    let out_dir = dir.path().join("out");
    let fields = [Field::real("fastValue"), Field::real("slowSnapshot")];

    let projection = project_embedded_c(dir.path(), "MultirateCounter", MULTIRATE_COUNTER);
    write_rendered(&out_dir, "MultirateCounter", &projection.files);
    let c_run = run_c_ticks(&out_dir, "MultirateCounter", MULTIRATE_DRIVER, fields.len());
    let ref_ticks = reference_ticks("MultirateCounter", MULTIRATE_COUNTER, &fields, 0.0, 0.1, 5);
    let oracle = oracle_ticks(&projection.package, "MultirateCounter", &fields, 5);
    assert_cli_emits_the_rendered_bytes(&projection, "MultirateCounter");

    // The oracle executes the checked divider lattice independently, so a
    // template that renders the coincident-tick order wrong — or that seeds
    // the divider differently in `startup`/`recalibrate` — cannot agree with
    // it (GAL-016/GAL-038).
    assert_oracle_agrees(&oracle, &c_run, &ref_ticks, &fields, 0);
    assert_equivalent(&c_run, &ref_ticks, &fields);
    let counts = c_run
        .steps
        .iter()
        .map(|tick| (tick.values[0], tick.values[1]))
        .collect::<Vec<_>>();
    assert_eq!(
        counts,
        vec![(1.0, 1.0), (2.0, 1.0), (3.0, 3.0), (4.0, 3.0), (5.0, 5.0)]
    );
}

// ===========================================================================
// Fixture 5 — signal/error case: a NaN Real comparison raises the predefined
// `NAN` signal in both *executing* legs — the generated C and the GALEC oracle
// (SPEC_0034 GAL-018/GAL-027, §3.2.5). The Modelica reference leg has no
// `ErrorSignalStatus` channel at all, so it participates in this fixture only
// through the branch value the NaN forces; nothing here is evidence that
// `simulate_dae` signals anything.
// ===========================================================================

/// `zeroGain` is an independent `parameter`, which GAL-020 forbids the
/// projection from constant-folding, so `zeroGain / zeroGain` is a genuine
/// runtime `0/0` and the comparison below sees a NaN operand at every tick in
/// every leg. The projection derives `signals NAN;` on `DoStep` from that
/// comparison, the C template routes it through
/// `rumoca_galec_compare_gt(&self->rumoca_galec_error_signal_status, …)`, and
/// the oracle raises `"NAN"` in `Evaluator::compare`.
///
/// The quotient is written *inline* in the condition on purpose. Binding it to
/// a `discrete Real ratio` variable first makes the Modelica reference leg
/// refuse to run at all — `simulate_dae` rejects a NaN variable value during
/// event iteration ("event-iteration run 1 has an invalid current value NaN")
/// — which would leave the signal case comparable on only two of the three
/// legs. Inline, no model variable ever holds the NaN, and all three legs
/// execute.
///
/// The NaN itself is therefore never a compared channel (NaN equals nothing,
/// including itself, so comparing it would assert on a float payload rather
/// than on semantics). What is compared is its two observable consequences,
/// and they are compared over different leg sets: the branch every leg must
/// take — GALEC comparisons yield `false` on a NaN operand, so `y` is the
/// else-value 2.0 — is checked on all three legs, while the
/// `ErrorSignalStatus` bit is checked oracle-vs-C only, because the reference
/// leg exposes no such channel to check.
pub(in super::super) const NAN_SIGNAL: &str = r#"
model NanSignalSmoke
  constant Real samplePeriod = 0.1;
  parameter Real zeroGain = 0.0;
  discrete Integer count(start = 0, fixed = true);
  discrete output Real y(start = 0.0);
equation
  when sample(0.0, samplePeriod) then
    count = pre(count) + 1;
    y = if zeroGain / zeroGain > 1.0 then 1.0 else 2.0;
  end when;
end NanSignalSmoke;
"#;

const NAN_SIGNAL_DRIVER: &str = r#"#include <stdio.h>
#include "NanSignalSmoke.h"
static void row(const char *label, const NanSignalSmokeState *state) {
    printf("%s,%d,%.17g,%lu\n", label, (int)state->count, (double)state->y,
           (unsigned long)state->rumoca_galec_error_signal_status);
}
int main(void) {
    NanSignalSmokeState state;
    char label[16];
    NanSignalSmoke_startup(&state);
    row("startup", &state);
    NanSignalSmoke_recalibrate(&state);
    row("recalibrate", &state);
    for (int step = 0; step < 5; ++step) {
        NanSignalSmoke_dostep(&state);
        snprintf(label, sizeof label, "%d", step);
        row(label, &state);
    }
    return 0;
}
"#;

#[test]
fn embedded_c_nan_comparison_signals_match_the_galec_oracle() {
    let dir = tempfile::tempdir().expect("tempdir");
    let out_dir = dir.path().join("out");
    let fields = [
        Field {
            name: "count",
            kind: FieldKind::Integer,
        },
        Field::real("y"),
    ];

    let projection = project_embedded_c(dir.path(), "NanSignalSmoke", NAN_SIGNAL);

    write_rendered(&out_dir, "NanSignalSmoke", &projection.files);
    let c_run = run_c_ticks(&out_dir, "NanSignalSmoke", NAN_SIGNAL_DRIVER, fields.len());
    let ref_ticks = reference_ticks("NanSignalSmoke", NAN_SIGNAL, &fields, 0.0, 0.1, 5);
    let oracle = oracle_ticks(&projection.package, "NanSignalSmoke", &fields, 5);
    assert_cli_emits_the_rendered_bytes(&projection, "NanSignalSmoke");

    // `assert_oracle_agrees` also pins `startup`/`recalibrate` to a clear
    // status, so the NAN bit must be raised by `DoStep` and by nothing else.
    assert_oracle_agrees(&oracle, &c_run, &ref_ticks, &fields, NAN_SIGNAL_BIT);
    assert_equivalent(&c_run, &ref_ticks, &fields);

    // Anchor the absolute values: every tick raises NAN and takes the else
    // branch, so neither "nobody signals" nor "the NaN comparison was folded
    // away" can pass.
    for (j, tick) in oracle.steps.iter().enumerate() {
        assert_eq!(
            tick.status,
            NAN_SIGNAL_BIT,
            "oracle NAN bit at tick {}",
            j + 1
        );
        assert_eq!(
            tick.values[1],
            2.0,
            "oracle else-branch value at tick {}",
            j + 1
        );
    }
    let y: Vec<f64> = c_run.steps.iter().map(|tick| tick.values[1]).collect();
    assert_eq!(y, vec![2.0; 5], "C else-branch value on a NaN comparison");
}
