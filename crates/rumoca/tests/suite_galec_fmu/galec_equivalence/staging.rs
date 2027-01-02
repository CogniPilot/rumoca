//! Placement of staged arguments and aliased destinations.

use super::{
    F32_PROFILE, Field, LIFECYCLE_STATUS, NAN_SIGNAL_BIT, assert_cli_emits_the_rendered_bytes,
    assert_equivalent, assert_oracle_agrees, assert_status, oracle_ticks, project_embedded_c,
    reference_ticks, run_c_ticks, write_rendered,
};

// ===========================================================================
// Fixture 18: a loop-invariant guard hoisted out of an argument-staging nest
// raises exactly the signal bits, on exactly the ticks, that leaving it inside
// raised.
//
// The actual passed to `offsetVector` is a whole-array conditional, so lowering
// stages it element by element and each element carries the same test. That
// test is `zeroGain / zeroGain > 1.0`, which is a Real comparison on a qNaN and
// therefore raises NAN every time it runs: the fixture 15 idiom, used here to
// turn the per-tick `ErrorSignalStatus` word into a record of whether the guard
// ran at all this tick.
//
// SPEC_0034 GAL-040 says accumulation is idempotent, so evaluating that guard
// four times (once per element) and once must leave the same word. This fixture
// is the evidence: with the hoist the guard runs once per tick, without it four
// times, and the pinned word below is the same either way. The word is also the
// instrument that would catch the unsound version of the rewrite: the staging
// nest sits inside `if ticks > 2.5`, so a guard lifted out of THAT would raise
// NAN on ticks 1 and 2 and both executing legs would disagree with the pin.
//
// `high` and `base` are written by the same clock tick that reads them, so the
// Modelica reference leg cannot sample this model; the two executing legs carry
// it, which is what the status channel needs anyway.
// ===========================================================================

pub(in super::super) const STAGED_GUARD: &str = r#"
function offsetVector
  input Real u[4];
  output Real y[4];
algorithm
  for i in 1:4 loop
    y[i] := u[i] + i;
  end for;
end offsetVector;

model StagedGuardSmoke
  constant Real samplePeriod = 0.1;
  parameter Real zeroGain = 0.0;
  discrete output Real ticks(start = 0.0, fixed = true);
  discrete output Real y[4](each start = 0.0, each fixed = true);
protected
  discrete Real high[4](each start = 0.0, each fixed = true);
  discrete Real base[4](each start = 0.0, each fixed = true);
algorithm
  when sample(0.0, samplePeriod) then
    ticks := pre(ticks) + 1.0;
    for i in 1:4 loop
      high[i] := 10.0 * i;
      base[i] := ticks + i;
    end for;
    if ticks > 2.5 then
      y := offsetVector(if zeroGain / zeroGain > 1.0 then high else base);
    else
      y := pre(y);
    end if;
  end when;
end StagedGuardSmoke;
"#;

const STAGED_GUARD_DRIVER: &str = r#"#include <stdio.h>
#include "StagedGuardSmoke.h"
static void row(const char *label, const StagedGuardSmokeState *s) {
    printf("%s,%.17g,%.17g,%.17g,%.17g,%.17g,%lu\n", label, (double)s->ticks,
           (double)s->y[0], (double)s->y[1], (double)s->y[2], (double)s->y[3],
           (unsigned long)s->rumoca_galec_error_signal_status);
}
int main(void) {
    StagedGuardSmokeState state;
    char label[16];
    StagedGuardSmoke_startup(&state);
    row("startup", &state);
    StagedGuardSmoke_recalibrate(&state);
    row("recalibrate", &state);
    for (int step = 0; step < 5; ++step) {
        StagedGuardSmoke_dostep(&state);
        snprintf(label, sizeof label, "%d", step);
        row(label, &state);
    }
    return 0;
}
"#;

#[test]
fn embedded_c_hoisting_a_staging_guard_keeps_the_per_tick_signal_word() {
    check_staged_guard(STAGED_GUARD);
}

#[test]
fn embedded_c_keeps_a_staged_array_call_lazy_in_the_fallback() {
    let fallback = STAGED_GUARD.replace(
        "if ticks > 2.5 then\n      y := offsetVector(if zeroGain / zeroGain > 1.0 then high else base);\n    else\n      y := pre(y);",
        "if ticks <= 2.5 then\n      y := pre(y);\n    else\n      y := offsetVector(if zeroGain / zeroGain > 1.0 then high else base);",
    );
    assert_ne!(fallback, STAGED_GUARD);
    check_staged_guard(&fallback);
}

fn check_staged_guard(source: &str) {
    let dir = tempfile::tempdir().expect("tempdir");
    let out_dir = dir.path().join("out");
    let model = "StagedGuardSmoke";
    let fields = ["ticks", "y[1]", "y[2]", "y[3]", "y[4]"].map(Field::real);

    let projection = project_embedded_c(dir.path(), model, source);
    write_rendered(&out_dir, model, &projection.files);
    let c_run = run_c_ticks(&out_dir, model, STAGED_GUARD_DRIVER, fields.len());
    let oracle = oracle_ticks(&projection.package, model, &fields, 5);
    assert_cli_emits_the_rendered_bytes(&projection, model);

    // The per-tick status differs by design here, so only the life-cycle
    // boundaries are pinned wholesale; every tick is pinned individually below,
    // on both executing legs, against a closed form.
    assert_status("startup", &oracle.startup, &c_run.startup, LIFECYCLE_STATUS);
    assert_status(
        "recalibrate",
        &oracle.recalibrate,
        &c_run.recalibrate,
        LIFECYCLE_STATUS,
    );

    // The claim under test. Ticks 1 and 2 never enter the staging nest, so the
    // guard cannot run and no bit may appear. Ticks 3 to 5 enter it, and the
    // word must read exactly NAN whether the guard ran once (hoisted) or four
    // times (not hoisted). That is what "idempotent" has to mean to be worth
    // anything.
    let expected_status = [0, 0, NAN_SIGNAL_BIT, NAN_SIGNAL_BIT, NAN_SIGNAL_BIT];
    for (tick, want) in expected_status.into_iter().enumerate() {
        let label = format!("tick {}", tick + 1);
        assert_status(&label, &oracle.steps[tick], &c_run.steps[tick], want);
        // The values are the other half: the guard is false (a NaN comparison
        // yields false), so every element takes `base[i] + i = ticks + 2i`, and
        // the arm the hoisted Boolean selects must still be that one.
        let time = (tick + 1) as f64;
        let held = time > 2.5;
        let element = |index: usize| {
            if held {
                time + 2.0 * (index as f64)
            } else {
                0.0
            }
        };
        let expected = [time, element(1), element(2), element(3), element(4)];
        for (leg, values) in [
            ("generated C", &c_run.steps[tick].values),
            ("galec oracle", &oracle.steps[tick].values),
        ] {
            for (field, (got, want)) in fields.iter().zip(values.iter().zip(expected)) {
                let (atol, rtol) = F32_PROFILE;
                assert!(
                    (got - want).abs() <= atol + rtol * want.abs(),
                    "{leg} tick {} channel `{}`: {got} vs {want}",
                    tick + 1,
                    field.name
                );
            }
        }
    }
}

// ===========================================================================
// Fixture 20: destination placement, and the aliasing case that refuses it.
//
// A callee's array output may be emitted into a slot the caller already owns,
// so the read-back copy is never generated (originally the GALEC-C
// projection's destination placement; the Solve-printed C is held to the same
// fixture). The whole risk of that is aliasing: the callee writes the
// destination WHILE its own body runs, so an operand that shares storage with
// the destination would stop seeing its pre-call value.
//
// `stage` calls two identical blends. `mixed := blendA(hold)` writes a slot no
// operand names and is the placement's own case. `hold := blendB(hold)` assigns
// its result back over the very argument it read, which the permission refuses,
// and both bodies read `u[1]` on every iteration AFTER writing `y[1]` on the
// first — so a placement taken there would feed the second and third elements a
// value the model never computes. The two channels differ in exactly that way,
// which is what makes this fixture evidence rather than a smoke test.
// ===========================================================================

pub(in super::super) const DESTINATION_ALIAS: &str = r#"
function blendA
  input Real u[3];
  output Real y[3];
algorithm
  for i in 1:3 loop
    y[i] := 3.0 * u[1] + u[i];
  end for;
end blendA;

function blendB
  input Real u[3];
  output Real y[3];
algorithm
  for i in 1:3 loop
    y[i] := 3.0 * u[1] + u[i];
  end for;
end blendB;

function stage
  input Real u[3];
  output Real y[3];
protected
  Real hold[3];
  Real mixed[3];
algorithm
  hold := u;
  mixed := blendA(hold);
  hold := blendB(hold);
  for i in 1:3 loop
    y[i] := mixed[i] + hold[i];
  end for;
end stage;

model DestinationAliasSmoke
  constant Real samplePeriod = 0.1;
  discrete Real k(start = 0.0, fixed = true);
  discrete output Real o[3](each start = 0.0);
equation
  when sample(0.0, samplePeriod) then
    k = pre(k) + 1.0;
    o = stage({k + 1.0, k + 2.0, k + 3.0});
  end when;
end DestinationAliasSmoke;
"#;

const DESTINATION_ALIAS_DRIVER: &str = r#"#include <stdio.h>
#include "DestinationAliasSmoke.h"
static void row(const char *label, const DestinationAliasSmokeState *state) {
    printf("%s,%.17g,%.17g,%.17g,%.17g,%lu\n", label,
           (double)state->k, (double)state->o[0],
           (double)state->o[1], (double)state->o[2],
           (unsigned long)state->rumoca_galec_error_signal_status);
}
int main(void) {
    DestinationAliasSmokeState state;
    char label[16];
    DestinationAliasSmoke_startup(&state);
    row("startup", &state);
    DestinationAliasSmoke_recalibrate(&state);
    row("recalibrate", &state);
    for (int step = 0; step < 5; ++step) {
        DestinationAliasSmoke_dostep(&state);
        snprintf(label, sizeof label, "%d", step);
        row(label, &state);
    }
    return 0;
}
"#;

#[test]
fn embedded_c_places_a_result_only_where_no_operand_can_reach_the_destination() {
    let dir = tempfile::tempdir().expect("tempdir");
    let out_dir = dir.path().join("out");
    let model = "DestinationAliasSmoke";
    let fields = [
        Field::real("k"),
        Field::real("o[1]"),
        Field::real("o[2]"),
        Field::real("o[3]"),
    ];

    let projection = project_embedded_c(dir.path(), model, DESTINATION_ALIAS);
    write_rendered(&out_dir, model, &projection.files);
    let c_run = run_c_ticks(&out_dir, model, DESTINATION_ALIAS_DRIVER, fields.len());
    let ref_ticks = reference_ticks(model, DESTINATION_ALIAS, &fields, 0.0, 0.1, 5);
    let oracle = oracle_ticks(&projection.package, model, &fields, 5);
    assert_cli_emits_the_rendered_bytes(&projection, model);

    assert_oracle_agrees(&oracle, &c_run, &ref_ticks, &fields, 0);
    assert_equivalent(&c_run, &ref_ticks, &fields);

    // The closed form, which every leg has to reproduce. With
    // `s = (k+1, k+2, k+3)` both blends give `3*s[1] + s[i]` and `stage`
    // returns twice that. A placement taken on the aliasing call would instead
    // feed elements 2 and 3 the already-overwritten `y[1] = 4*s[1]`, which is a
    // different number on every tick from the first.
    for tick in 0..5 {
        let count = (tick + 1) as f64;
        let seed = [count + 1.0, count + 2.0, count + 3.0];
        let expected = [
            count,
            2.0 * (3.0 * seed[0] + seed[0]),
            2.0 * (3.0 * seed[0] + seed[1]),
            2.0 * (3.0 * seed[0] + seed[2]),
        ];
        for (leg, values) in [
            ("generated C", &c_run.steps[tick].values),
            ("galec oracle", &oracle.steps[tick].values),
        ] {
            for (field, (got, want)) in fields.iter().zip(values.iter().zip(expected)) {
                let (atol, rtol) = F32_PROFILE;
                assert!(
                    (got - want).abs() <= atol + rtol * want.abs(),
                    "{leg} tick {} channel `{}`: {got} vs {want}",
                    tick + 1,
                    field.name
                );
            }
        }
    }
}
