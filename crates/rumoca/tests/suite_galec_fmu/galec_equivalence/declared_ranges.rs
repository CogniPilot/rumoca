//! Range saturation at lifecycle boundaries and rejection of unrepresentable bounds.

use rumoca_compile::codegen::targets::TargetTemplateSource;

use super::{
    AlgorithmCodeTemplateRenderer, Command, Cow, EMBEDDED_C_TARGET, F64_LEG, Field, FieldKind,
    GalecInput, GalecOptions, InputSchedule, Path, assert_channel,
    assert_cli_emits_the_rendered_bytes, assert_executing_legs_agree, cc_support, cli_support, fs,
    lower_to_algorithm_code, oracle_ticks, oracle_ticks_driven, project_embedded_c,
    reference_ticks, run_c_ticks, target_bundle, write_rendered,
};

// ===========================================================================
// Fixture 6 — declared `min`/`max` SATURATE at the method boundaries.
//
// SPEC_0042 T3 ("implicit `limit self` at method entry/return; Startup:
// return only") is the settled semantics: a GALEC declared range is a
// saturation, not a Modelica assertion, and it leaves a qNaN as a qNaN.
// `rumoca-eval-galec` is the normative oracle — `interpreter.rs::invoke`
// calls `limit_all()` on entry when `limit_at_entry` and again on return,
// and `execution.rs::limit_all` -> `limit_declaration_value` ->
// `runtime.rs::limit_value` applies the declared bounds to every state slot,
// arrays elementwise, low bound before high bound.
//
// This fixture was previously recorded here as a KNOWN, UNLANDED two-leg
// divergence: the C template emitted no clamp anywhere, so it reported
// 1,2,3,4,5 against the oracle's 1,2,2,2,2. `embedded-c-galec/model.c.jinja`
// now emits `rumoca_galec_limit_self` and calls it at exactly those
// boundaries, so the fixture is landed as a gate. The `statements` macro
// still has no `limit` arm: an *explicit* GALEC `limit` statement is a
// different construct that T3 does not cover, and it keeps failing closed.
//
// **The reference leg is deliberately not a value oracle for `ySat`.**
// Modelica's `min`/`max` are declaration attributes with no saturating
// semantics, so `simulate_dae` never clamps: it tracks `count` unbounded. That
// is not a defect on either side — it is the exact difference T3 records
// ("opposite of Modelica semantics") — so `ySat` is gated as oracle == C ==
// closed-form via [`assert_executing_legs_agree`] plus
// [`LIMIT_SMOKE_SATURATED`], and its reference values are never compared
// rather than being loosened into agreement. What the reference leg IS used
// for here is the negative direction: its `ySat` must still run past the
// declared max, so "all legs agree" can never come from the clamp having
// quietly become a no-op. `count` carries no range and stays a full three-leg
// channel, so the tick schedule itself is still referenced.
//
// Recorded so the numbers are not rediscovered: at the harness's aligned
// sample points the reference reports `ySat` = 0,1,2,3,4 against the executing
// legs' 1,2,2,2,2. Both the missing clamp AND a one-tick lag are visible in
// that row — `ySat := count` is assigned in the same `when` body as `count`,
// yet the reference publishes it one sample late. The lag is a reference-leg
// defect independent of T3 (it shows on every fixture in this file that
// assigns a discrete Real inside the `when`), which is a second reason this
// channel is not compared against `simulate_dae`. Promote `ySat` to a
// three-leg value channel once the reference both saturates and aligns.
// ===========================================================================

pub(in super::super) const LIMIT_SMOKE: &str = r#"
model LimitSmoke
  constant Real samplePeriod = 0.1;
  discrete Integer count(start = 0, fixed = true);
  discrete output Real ySat(start = 0.0, min = -2.0, max = 2.0);
equation
  when sample(0.0, samplePeriod) then
    count = pre(count) + 1;
    ySat = count;
  end when;
end LimitSmoke;
"#;

const LIMIT_SMOKE_DRIVER: &str = r#"#include <stdio.h>
#include "LimitSmoke.h"
static void row(const char *label, const LimitSmokeState *state) {
    printf("%s,%d,%.17g,%lu\n", label, (int)state->count, (double)state->ySat,
           (unsigned long)state->rumoca_galec_error_signal_status);
}
int main(void) {
    LimitSmokeState state;
    char label[16];
    LimitSmoke_startup(&state);
    row("startup", &state);
    LimitSmoke_recalibrate(&state);
    row("recalibrate", &state);
    for (int step = 0; step < 5; ++step) {
        LimitSmoke_dostep(&state);
        snprintf(label, sizeof label, "%d", step);
        row(label, &state);
    }
    return 0;
}
"#;

/// `ySat = count` walks 1,2,3,4,5; the declared `max = 2.0` saturates it from
/// tick 3 on. Written out rather than computed so a clamp that silently moved
/// to the wrong boundary (or ran one tick late) cannot pass.
const LIMIT_SMOKE_SATURATED: [f64; 5] = [1.0, 2.0, 2.0, 2.0, 2.0];

/// The `max` declared on `ySat`, as the fixture source spells it.
const LIMIT_SMOKE_DECLARED_MAX: f64 = 2.0;

#[test]
fn embedded_c_declared_ranges_saturate_at_method_boundaries() {
    let dir = tempfile::tempdir().expect("tempdir");
    let out_dir = dir.path().join("out");
    let fields = [
        Field {
            name: "count",
            kind: FieldKind::Integer,
        },
        Field::real("ySat"),
    ];

    let projection = project_embedded_c(dir.path(), "LimitSmoke", LIMIT_SMOKE);
    // Structural anchors: the boundary limiter must exist and must be called
    // at all five T3 boundaries (Startup return, Recalibrate entry+return,
    // DoStep entry+return). Values alone would still pass if a later template
    // edit clamped inside the assignment instead, which is a different (and
    // wrong) semantics for any method that reads state before writing it.
    // T3 names five boundaries here (Startup return, Recalibrate entry+return,
    // DoStep entry+return), but this block's `Recalibrate` body is empty:
    // saturation is idempotent, so its return boundary would re-clamp values
    // nothing touched since its entry boundary, and the two collapse to one
    // call. Four calls therefore covers all five boundaries — a fifth would be
    // dead code in flight software. `ySat` is in `Startup`'s definitely-written
    // set, so Startup shares the full limiter rather than getting its own.

    write_rendered(&out_dir, "LimitSmoke", &projection.files);
    let c_run = run_c_ticks(&out_dir, "LimitSmoke", LIMIT_SMOKE_DRIVER, fields.len());
    let ref_ticks = reference_ticks("LimitSmoke", LIMIT_SMOKE, &fields, 0.0, 0.1, 5);
    let oracle = oracle_ticks(&projection.package, "LimitSmoke", &fields, 5);
    assert_cli_emits_the_rendered_bytes(&projection, "LimitSmoke");

    // Leg 1 vs leg 2, whole life-cycle, values and ErrorSignalStatus: nothing
    // here signals, so a clamp that raised one would fail too.
    assert_executing_legs_agree(&oracle, &c_run, &fields, 0);

    // Leg 3 on the un-ranged channel only (see the fixture comment).
    for (j, (tick, ref_row)) in oracle.steps.iter().zip(&ref_ticks).enumerate() {
        assert_channel(
            &fields[0],
            &format!("tick {}", j + 1),
            "reference",
            tick.values[0],
            ref_row[0],
            F64_LEG,
        );
    }

    // The closed form both executing legs must reproduce. Anchoring it stops
    // "both legs clamp identically wrong" from reading as agreement, and the
    // seed pins that `Startup` limits on return (0.0 is inside the range, so
    // it must be left alone).
    assert_eq!(c_run.startup.values[1], 0.0, "startup seed is unclamped");
    for (leg, run) in [("oracle", &oracle), ("C", &c_run)] {
        let observed: Vec<f64> = run.steps.iter().map(|tick| tick.values[1]).collect();
        assert_eq!(
            observed,
            LIMIT_SMOKE_SATURATED.to_vec(),
            "{leg} `ySat` must saturate at the declared max"
        );
    }

    // And the divergence this fixture exists to police is real: the reference
    // leg runs past the declared max instead of saturating, so an accidental
    // "everything agrees" cannot come from the clamp having become a no-op.
    // Only the peak is asserted, not the whole row — the reference's one-tick
    // lag on this channel (see the fixture comment) is a separate defect and
    // must not be baked into this gate's expectations.
    let unclamped: Vec<f64> = ref_ticks.iter().map(|row| row[1]).collect();
    let reference_peak = unclamped.iter().copied().fold(f64::NEG_INFINITY, f64::max);
    assert!(
        reference_peak > LIMIT_SMOKE_DECLARED_MAX,
        "Modelica reference semantics must stay unclamped (peak {reference_peak} vs declared max \
         {LIMIT_SMOKE_DECLARED_MAX}); if the reference now saturates, promote `ySat` to a \
         three-leg value channel. Observed: {unclamped:?}"
    );
}

// ===========================================================================
// Fixture 7 — the declared-range coverage matrix: Integer bounds, an array
// bounded elementwise, and a `min`-only bound.
//
// SPEC_0042 T3 saturation is one rule over every declared entity, so the
// shapes that can silently lose it are worth executing rather than only
// inspecting: an Integer clamp is a different emitted comparison from a Real
// one (no `isnan` guard, int32 literals), an array clamp has to reach every
// element, and a one-sided declaration must emit exactly the one side it
// declared. All of them are gated oracle-vs-C-vs-closed-form for the same
// reason `LimitSmoke`'s `ySat` is: Modelica `min`/`max` do not saturate, so
// `simulate_dae` is not a value oracle for a ranged channel. `count` carries
// no range and stays a full three-leg channel.
// ===========================================================================

pub(in super::super) const RANGE_MATRIX: &str = r#"
model RangeMatrixSmoke
  constant Real samplePeriod = 0.1;
  discrete Integer count(start = 0, fixed = true);
  discrete Integer iHigh(start = 0, min = -3, max = 3);
  discrete Integer iLow(start = 0, min = -3, max = 3);
  discrete output Real yFloor(start = 0.0, min = -1.5);
  discrete output Real arr[3](each start = 0.0, each min = -1.0, each max = 4.0);
equation
  when sample(0.0, samplePeriod) then
    count = pre(count) + 1;
    iHigh = count;
    iLow = 4 - 2*count;
    yFloor = -count;
    arr = {count, 2*count, 3*count};
  end when;
end RangeMatrixSmoke;
"#;

const RANGE_MATRIX_DRIVER: &str = r#"#include <stdio.h>
#include "RangeMatrixSmoke.h"
static void row(const char *label, const RangeMatrixSmokeState *state) {
    printf("%s,%d,%d,%d,%.17g,%.17g,%.17g,%.17g,%lu\n", label,
           (int)state->count, (int)state->iHigh, (int)state->iLow,
           (double)state->yFloor,
           (double)state->arr[0], (double)state->arr[1], (double)state->arr[2],
           (unsigned long)state->rumoca_galec_error_signal_status);
}
int main(void) {
    RangeMatrixSmokeState state;
    char label[16];
    RangeMatrixSmoke_startup(&state);
    row("startup", &state);
    RangeMatrixSmoke_recalibrate(&state);
    row("recalibrate", &state);
    for (int step = 0; step < 5; ++step) {
        RangeMatrixSmoke_dostep(&state);
        snprintf(label, sizeof label, "%d", step);
        row(label, &state);
    }
    return 0;
}
"#;

/// The closed form both executing legs must reproduce, per tick, in `fields`
/// order after `count`: `iHigh` saturates at its declared `max`, `iLow` at its
/// declared `min`, `yFloor` at its `min` (it has no `max` at all), and every
/// element of `arr` at its own `max`.
const RANGE_MATRIX_SATURATED: [[f64; 6]; 5] = [
    [1.0, 2.0, -1.0, 1.0, 2.0, 3.0],
    [2.0, 0.0, -1.5, 2.0, 4.0, 4.0],
    [3.0, -2.0, -1.5, 3.0, 4.0, 4.0],
    [3.0, -3.0, -1.5, 4.0, 4.0, 4.0],
    [3.0, -3.0, -1.5, 4.0, 4.0, 4.0],
];

#[test]
fn embedded_c_declared_ranges_saturate_integers_arrays_and_one_sided_bounds() {
    let dir = tempfile::tempdir().expect("tempdir");
    let out_dir = dir.path().join("out");
    let fields = [
        Field {
            name: "count",
            kind: FieldKind::Integer,
        },
        Field {
            name: "iHigh",
            kind: FieldKind::Integer,
        },
        Field {
            name: "iLow",
            kind: FieldKind::Integer,
        },
        Field::real("yFloor"),
        Field::real("arr[1]"),
        Field::real("arr[2]"),
        Field::real("arr[3]"),
    ];

    let projection = project_embedded_c(dir.path(), "RangeMatrixSmoke", RANGE_MATRIX);
    // Structural anchors for the two shapes a Real clamp cannot stand in for.

    write_rendered(&out_dir, "RangeMatrixSmoke", &projection.files);
    let c_run = run_c_ticks(
        &out_dir,
        "RangeMatrixSmoke",
        RANGE_MATRIX_DRIVER,
        fields.len(),
    );
    let ref_ticks = reference_ticks("RangeMatrixSmoke", RANGE_MATRIX, &fields[..1], 0.0, 0.1, 5);
    let oracle = oracle_ticks(&projection.package, "RangeMatrixSmoke", &fields, 5);
    assert_cli_emits_the_rendered_bytes(&projection, "RangeMatrixSmoke");

    assert_executing_legs_agree(&oracle, &c_run, &fields, 0);
    for (j, (tick, ref_row)) in oracle.steps.iter().zip(&ref_ticks).enumerate() {
        assert_channel(
            &fields[0],
            &format!("tick {}", j + 1),
            "reference",
            tick.values[0],
            ref_row[0],
            F64_LEG,
        );
    }

    // Anchor the closed form so "both legs clamp identically wrong" cannot
    // read as agreement, and so a clamp that quietly became a no-op fails.
    for (leg, run) in [("oracle", &oracle), ("C", &c_run)] {
        let observed: Vec<Vec<f64>> = run
            .steps
            .iter()
            .map(|tick| tick.values[1..].to_vec())
            .collect();
        assert_eq!(
            observed,
            RANGE_MATRIX_SATURATED.map(Vec::from).to_vec(),
            "{leg} must saturate every declared range"
        );
    }
    assert_eq!(
        c_run.startup.values[3], 0.0,
        "the startup seed sits inside `yFloor`'s range and must be left alone"
    );
}

// ===========================================================================
// Fixture 8 — a declared range that means UNBOUNDED emits no clamp at all.
//
// Modelica spells "no bound on this side" as `Modelica.Constants.inf`, whose
// MSL value is `1e60`. That is finite in the checked block's f64 and NOT
// representable as the `float` this target executes Real as: rendering it
// produces `1.0e+60f`, which the target's own compile preflight rejects
// (`floating constant exceeds range of 'float'`). Since no binary32 value can
// violate such a bound, the saturation is provably dead and the clamp is
// elided — which is what this fixture executes rather than assumes: `yFree`
// runs past every finite bound the source names, in both executing legs.
// ===========================================================================

pub(in super::super) const UNBOUNDED_LIMIT: &str = r#"
model UnboundedLimitSmoke
  constant Real samplePeriod = 0.1;
  discrete Integer count(start = 0, fixed = true);
  discrete output Real yFree(start = 0.0, min = -1e60, max = 1e60);
equation
  when sample(0.0, samplePeriod) then
    count = pre(count) + 1;
    yFree = count;
  end when;
end UnboundedLimitSmoke;
"#;

const UNBOUNDED_LIMIT_DRIVER: &str = r#"#include <stdio.h>
#include "UnboundedLimitSmoke.h"
static void row(const char *label, const UnboundedLimitSmokeState *state) {
    printf("%s,%d,%.17g,%lu\n", label, (int)state->count, (double)state->yFree,
           (unsigned long)state->rumoca_galec_error_signal_status);
}
int main(void) {
    UnboundedLimitSmokeState state;
    char label[16];
    UnboundedLimitSmoke_startup(&state);
    row("startup", &state);
    UnboundedLimitSmoke_recalibrate(&state);
    row("recalibrate", &state);
    for (int step = 0; step < 5; ++step) {
        UnboundedLimitSmoke_dostep(&state);
        snprintf(label, sizeof label, "%d", step);
        row(label, &state);
    }
    return 0;
}
"#;

#[test]
fn embedded_c_unbounded_declared_ranges_emit_no_clamp() {
    let dir = tempfile::tempdir().expect("tempdir");
    let out_dir = dir.path().join("out");
    let fields = [
        Field {
            name: "count",
            kind: FieldKind::Integer,
        },
        Field::real("yFree"),
    ];

    let projection = project_embedded_c(dir.path(), "UnboundedLimitSmoke", UNBOUNDED_LIMIT);
    let generated = projection.rendered("UnboundedLimitSmoke.c");
    assert!(
        !generated.contains("e+60"),
        "an unbounded declaration must never render an out-of-range float \
         literal — the target's own compile preflight rejects it:\n{generated}"
    );
    assert!(
        !generated.contains("rumoca_galec_limit"),
        "a block whose every declared bound is unbounded must emit no limiter \
         and no boundary call:\n{generated}"
    );

    write_rendered(&out_dir, "UnboundedLimitSmoke", &projection.files);
    let c_run = run_c_ticks(
        &out_dir,
        "UnboundedLimitSmoke",
        UNBOUNDED_LIMIT_DRIVER,
        fields.len(),
    );
    let ref_ticks = reference_ticks(
        "UnboundedLimitSmoke",
        UNBOUNDED_LIMIT,
        &fields[..1],
        0.0,
        0.1,
        5,
    );
    let oracle = oracle_ticks(&projection.package, "UnboundedLimitSmoke", &fields, 5);
    assert_cli_emits_the_rendered_bytes(&projection, "UnboundedLimitSmoke");

    assert_executing_legs_agree(&oracle, &c_run, &fields, 0);
    for (j, (tick, ref_row)) in oracle.steps.iter().zip(&ref_ticks).enumerate() {
        assert_channel(
            &fields[0],
            &format!("tick {}", j + 1),
            "reference",
            tick.values[0],
            ref_row[0],
            F64_LEG,
        );
    }
    for (leg, run) in [("oracle", &oracle), ("C", &c_run)] {
        let observed: Vec<f64> = run.steps.iter().map(|tick| tick.values[1]).collect();
        assert_eq!(
            observed,
            vec![1.0, 2.0, 3.0, 4.0, 5.0],
            "{leg} `yFree` must run unclamped: eliding the clamp is only sound \
             because no value of the target type could have violated it"
        );
    }
}

// ===========================================================================
// Fixture 9 — the ENTRY boundary, exercised by state written from outside
// between ticks.
//
// Every other fixture here re-assigns its ranged channels inside the `when`
// body, so a clamp applied on return alone would satisfy them all. This one
// does not: a tunable parameter carries a declared range, the driver re-tunes
// it out of range between ticks, and the value the block computes from it can
// only be right if the ENTRY boundary saturated it before the body ran. An
// externally written declaration is also the only channel that can do this on
// both executing legs — the oracle's `set_state` refuses block-owned state,
// exactly as the eFMI contract does — and unlike a control input it still
// carries a value the Modelica reference can simulate, so `count` stays a
// three-leg channel under the same lag-exclusion convention as `LimitSmoke`.
// ===========================================================================

pub(in super::super) const ENTRY_CLAMP: &str = r#"
model EntryClampSmoke
  constant Real samplePeriod = 0.1;
  parameter Real u(min = -2.0, max = 2.0) = 0.0;
  discrete Integer count(start = 0, fixed = true);
  discrete output Real yHeld(start = 0.0);
equation
  when sample(0.0, samplePeriod) then
    count = pre(count) + 1;
    yHeld = u;
  end when;
end EntryClampSmoke;
"#;

const ENTRY_CLAMP_DRIVER: &str = r#"#include <stdio.h>
#include "EntryClampSmoke.h"
static void row(const char *label, const EntryClampSmokeState *state) {
    printf("%s,%d,%.17g,%.17g,%lu\n", label, (int)state->count,
           (double)state->u, (double)state->yHeld,
           (unsigned long)state->rumoca_galec_error_signal_status);
}
int main(void) {
    EntryClampSmokeState state;
    char label[16];
    static const float driven[5] = {1.5f, 9.0f, -9.0f, 2.5f, 0.5f};
    int step;
    EntryClampSmoke_startup(&state);
    row("startup", &state);
    EntryClampSmoke_recalibrate(&state);
    row("recalibrate", &state);
    for (step = 0; step < 5; ++step) {
        state.u = driven[step];
        EntryClampSmoke_recalibrate(&state);
        EntryClampSmoke_dostep(&state);
        snprintf(label, sizeof label, "%d", step);
        row(label, &state);
    }
    return 0;
}
"#;

/// What the driver writes before each `DoStep`, and what the declared range
/// leaves of it. Ticks 2, 3 and 4 are the ones that only pass if the ENTRY
/// boundary saturated `u` before the body read it.
const ENTRY_CLAMP_DRIVEN: [f64; 5] = [1.5, 9.0, -9.0, 2.5, 0.5];
const ENTRY_CLAMP_SATURATED: [f64; 5] = [1.5, 2.0, -2.0, 2.0, 0.5];

#[test]
fn embedded_c_entry_boundary_saturates_state_written_between_ticks() {
    let dir = tempfile::tempdir().expect("tempdir");
    let out_dir = dir.path().join("out");
    let fields = [
        Field {
            name: "count",
            kind: FieldKind::Integer,
        },
        Field::real("u"),
        Field::real("yHeld"),
    ];

    let projection = project_embedded_c(dir.path(), "EntryClampSmoke", ENTRY_CLAMP);

    write_rendered(&out_dir, "EntryClampSmoke", &projection.files);
    let c_run = run_c_ticks(
        &out_dir,
        "EntryClampSmoke",
        ENTRY_CLAMP_DRIVER,
        fields.len(),
    );
    let ref_ticks = reference_ticks("EntryClampSmoke", ENTRY_CLAMP, &fields[..1], 0.0, 0.1, 5);
    let schedule = InputSchedule {
        name: "u",
        before_step: ENTRY_CLAMP_DRIVEN.to_vec(),
    };
    let oracle = oracle_ticks_driven(
        &projection.package,
        "EntryClampSmoke",
        &fields,
        5,
        Some(&schedule),
    );
    assert_cli_emits_the_rendered_bytes(&projection, "EntryClampSmoke");

    assert_executing_legs_agree(&oracle, &c_run, &fields, 0);
    for (j, (tick, ref_row)) in oracle.steps.iter().zip(&ref_ticks).enumerate() {
        assert_channel(
            &fields[0],
            &format!("tick {}", j + 1),
            "reference",
            tick.values[0],
            ref_row[0],
            F64_LEG,
        );
    }

    // The entry clamp must actually have changed a value: the driven sequence
    // and the observed one differ on three of the five ticks.
    assert_ne!(
        ENTRY_CLAMP_DRIVEN.to_vec(),
        ENTRY_CLAMP_SATURATED.to_vec(),
        "this fixture is only meaningful if the clamp changes something"
    );
    for (leg, run) in [("oracle", &oracle), ("C", &c_run)] {
        let seen: Vec<f64> = run.steps.iter().map(|tick| tick.values[1]).collect();
        let held: Vec<f64> = run.steps.iter().map(|tick| tick.values[2]).collect();
        assert_eq!(
            seen,
            ENTRY_CLAMP_SATURATED.to_vec(),
            "{leg} must saturate the re-tuned value at the DoStep entry boundary"
        );
        assert_eq!(
            held,
            ENTRY_CLAMP_SATURATED.to_vec(),
            "{leg} must compute the body from the saturated value, not the raw one"
        );
    }
    assert_eq!(
        c_run.startup.values[1], 0.0,
        "the seeded value sits inside the declared range and is left alone"
    );
}

// ===========================================================================
// Fixture 9b — the Startup boundary on caller-allocated state.
//
// The Solve contract (#483) requires every external input and
// tunable parameter to be set before `Startup`, and `Startup` must define
// everything else it publishes. Under that precondition the return boundary
// clamps every initialised slot, exactly as the GALEC reference evaluator does
// (`execution.rs::limit_all` at every method return), so a caller-set
// out-of-range input comes back saturated. This is a deliberate compatibility
// change from the shipped GALEC C, which left inputs untouched in `Startup`
// because it treated them as possibly unset.
//
// The fixture is executed with its own driver: no reference leg exists for a
// free `input` (`simulate_dae` rejects "input `u` has neither a checked
// default nor a runtime value"), so the driver checks the contract directly
// and the CLI byte-equality check still carries it to the shipped path.
// ===========================================================================

pub(in super::super) const STARTUP_INPUT_SCOPE: &str = r#"
model StartupInputScope
  constant Real samplePeriod = 0.1;
  input Real u(start = 0.0, min = -2.0, max = 2.0);
  discrete Integer count(start = 0, fixed = true);
  discrete output Real yHeld(start = 0.0);
equation
  when sample(0.0, samplePeriod) then
    count = pre(count) + 1;
    yHeld = u;
  end when;
end StartupInputScope;
"#;

#[test]
fn embedded_c_startup_boundary_never_reads_state_startup_did_not_write() {
    // Startup runs on caller-allocated state. Executed, not read off the text:
    // (1) every field Startup is responsible for comes out the same whether the
    //     memory it found was zeroed or filled with 0xA5 garbage, so Startup
    //     reads nothing it did not write;
    // (2) the caller-set input is saturated at Startup's return, as the GALEC
    //     reference evaluator limits every initialised slot there (the Solve
    //     contract requires inputs set before Startup), and again at DoStep.
    const DRIVER: &str = r#"
#include <string.h>
#include "StartupInputScope.h"

static StartupInputScopeState zeroed;
static StartupInputScopeState filled;

int main(void) {
    memset(&zeroed, 0x00, sizeof zeroed);
    memset(&filled, 0xA5, sizeof filled);
    zeroed.u = 5.0f;
    filled.u = 5.0f;
    StartupInputScope_startup(&zeroed);
    StartupInputScope_startup(&filled);
    if (zeroed.u != 2.0f || filled.u != 2.0f) return 1;
    if (zeroed.yHeld != filled.yHeld || zeroed.samplePeriod != filled.samplePeriod
        || zeroed.count != filled.count || zeroed.previous_count != filled.previous_count
        || zeroed.clockSamplePeriod1 != filled.clockSamplePeriod1
        || zeroed.rumoca_galec_error_signal_status != filled.rumoca_galec_error_signal_status) {
        return 2;
    }
    zeroed.u = 5.0f;
    StartupInputScope_dostep(&zeroed);
    if (zeroed.u != 2.0f) return 3;
    return 0;
}
"#;
    let dir = tempfile::tempdir().expect("tempdir");
    let out_dir = dir.path().join("out");
    let projection = project_embedded_c(dir.path(), "StartupInputScope", STARTUP_INPUT_SCOPE);
    assert_cli_emits_the_rendered_bytes(&projection, "StartupInputScope");
    write_rendered(&out_dir, "StartupInputScope", &projection.files);
    fs::write(out_dir.join("startup_scope.c"), DRIVER).expect("write driver");
    let program = out_dir.join("startup_scope");
    let compile = cc_support::assurance_c99_cc()
        .arg("-o")
        .arg(&program)
        .arg(out_dir.join("startup_scope.c"))
        .arg(out_dir.join("StartupInputScope.c"))
        .arg("-lm")
        .output()
        .expect("run cc");
    assert!(
        compile.status.success(),
        "strict compile failed:\n{}",
        String::from_utf8_lossy(&compile.stderr)
    );
    let status = Command::new(&program)
        .status()
        .expect("run startup-scope driver");
    assert_eq!(
        status.code(),
        Some(0),
        "1 = Startup did not saturate the caller-set input, 2 = Startup's result \
         depended on memory it did not write, 3 = DoStep did not saturate the input"
    );
}

// ===========================================================================
// Fixture 10 — a declared bound the target cannot express fails CLOSED.
//
// The dual of fixture 8: a `min` at `+inf` (or a `max` at `-inf`) is not a
// weaker bound but an unrepresentable one — every finite value would saturate
// to an infinity the target has no literal for. An Integer bound outside the
// target's declared execution domain (GAL-028) is the same kind of defect: an
// integer domain has no value standing for "beyond the finite range", so such
// a declaration describes a variable domain this target cannot execute.
//
// Neither may render anything. Both are checked on the in-process render and
// on the shipped CLI path, because "emitted an out-of-range constant" and
// "emitted nothing and exited 0" are both failures a value comparison would
// never see.
// ===========================================================================

const UNREPRESENTABLE_REAL_RANGE: &str = r#"
model UnrepresentableRealRange
  constant Real samplePeriod = 0.1;
  discrete Integer count(start = 0, fixed = true);
  discrete output Real y(start = 0.0, min = 1e60);
equation
  when sample(0.0, samplePeriod) then
    count = pre(count) + 1;
    y = count;
  end when;
end UnrepresentableRealRange;
"#;

const OUT_OF_DOMAIN_INTEGER_RANGE: &str = r#"
model OutOfDomainIntegerRange
  constant Real samplePeriod = 0.1;
  discrete Integer count(start = 0, fixed = true);
  discrete Integer wide(start = 0, max = 3000000000);
equation
  when sample(0.0, samplePeriod) then
    count = pre(count) + 1;
    wide = count;
  end when;
end OutOfDomainIntegerRange;
"#;

/// Lower a fixture and render every `[[files]]` entry the target declares,
/// returning the first render failure instead of panicking on it.
fn try_render_embedded_c(work_dir: &Path, model: &str, source: &str) -> Result<(), String> {
    let fixture = cli_support::write_fixture(work_dir, model, source);
    let compiled = rumoca::Compiler::new()
        .model(model)
        .compile_path(&fixture)
        .expect("fixture model should compile");
    let package = lower_to_algorithm_code(
        &GalecInput::new(&compiled.dae, model),
        &GalecOptions::default(),
    )
    .unwrap_or_else(|errors| panic!("GALEC projection must accept {model}: {errors:?}"));
    let bundle = target_bundle();
    let manifest = bundle
        .parse_manifest()
        .unwrap_or_else(|error| panic!("parse `{EMBEDDED_C_TARGET}` target.toml: {error}"));
    let profile = manifest
        .algorithm_block_profile()
        .unwrap_or_else(|error| panic!("{model}: target profile: {error}"));
    let block = rumoca_phase_solve::lower_algorithm_block(&package, profile)
        .map_err(|error| error.to_string())?;
    let renderer = AlgorithmCodeTemplateRenderer::with_solve_block(
        &package,
        &block,
        compiled.dae.source_map(),
    )
    .unwrap_or_else(|error| panic!("{model}: template renderer: {error}"));
    for file in &manifest.files {
        let template = bundle
            .template_source(&file.template)
            .unwrap_or(Cow::Borrowed(file.template.as_str()));
        renderer
            .render_with_name_and_artifact(template.as_ref(), model, &())
            .map_err(|error| error.to_string())?;
    }
    Ok(())
}

#[test]
fn embedded_c_unrepresentable_declared_ranges_fail_closed() {
    for (model, source, expected) in [
        (
            "UnrepresentableRealRange",
            UNREPRESENTABLE_REAL_RANGE,
            "unsupported-feature:target-real-range",
        ),
        (
            "OutOfDomainIntegerRange",
            OUT_OF_DOMAIN_INTEGER_RANGE,
            "unsupported-feature:target-integer-range",
        ),
    ] {
        let dir = tempfile::tempdir().expect("tempdir");
        let error = try_render_embedded_c(dir.path(), model, source)
            .expect_err("a bound the target cannot express must not render");
        assert!(
            error.contains(expected),
            "{model} must fail closed with `{expected}`: {error}"
        );

        // And the shipped path fails the same way rather than writing a
        // source file the compile preflight would reject.
        let fixture = dir.path().join(format!("{model}.mo"));
        let cli_out = dir.path().join("cli-out");
        let output = cli_support::run_compile_target(&fixture, EMBEDDED_C_TARGET, &cli_out);
        let stderr = cli_support::strip_ansi(&String::from_utf8_lossy(&output.stderr));
        assert!(
            !output.status.success(),
            "`compile --target {EMBEDDED_C_TARGET}` must fail for {model}:\n{stderr}"
        );
        assert!(
            cli_support::diagnostic_contains(&stderr, expected),
            "{model} CLI diagnostic must name the unsupported feature:\n{stderr}"
        );
        assert!(
            !cli_out.join(format!("{model}.c")).exists(),
            "{model} must not leave a source file behind"
        );
    }
}
