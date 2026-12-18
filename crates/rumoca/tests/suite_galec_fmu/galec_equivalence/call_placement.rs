use super::*;

// ===========================================================================
// Fixture 21: a wrapper whose only emitted use of its region was the read-back.
//
// Both liveness questions the placement raises are asked here, because a thin
// pass-through is where they bite. `mid` stages its argument and returns
// `leaf`'s result unchanged, and it is called twice, so `mid.y` stays a member
// of `mid`'s own region while `leaf.y` is placed there.
//
// What is left of `mid` after both rewrites is one call: marshalling retires
// the staging temporary, and the placement drops the read-back that was the ONE
// statement naming `mid`'s region. A projection that decided `uses_scratch`
// from the checked statements rather than from the printed ones emitted a `ctx`
// alias nothing reads, which the assurance profile reports as an unused
// variable and a structural-coverage argument has to account for either way.
// The compile below is the load-bearing half of this test; the value legs prove
// the pass-through still computes what it always did.
// ===========================================================================

pub(in super::super) const PASS_THROUGH_WRAPPER: &str = r#"
function leaf
  input Real u[3];
  output Real y[3];
algorithm
  for i in 1:3 loop
    y[i] := 2.0 * u[1] + u[i];
  end for;
end leaf;

function mid
  input Real u[3];
  output Real y[3];
protected
  Real t[3];
algorithm
  t := u;
  y := leaf(t);
end mid;

function stage
  input Real u[3];
  output Real y[3];
protected
  Real d[3];
  Real e[3];
algorithm
  d := u;
  d := mid(d);
  e := mid(d);
  for i in 1:3 loop
    y[i] := d[i] + e[i];
  end for;
end stage;

model PassThroughWrapperSmoke
  constant Real samplePeriod = 0.1;
  discrete Real k(start = 0.0, fixed = true);
  discrete output Real o[3](each start = 0.0);
equation
  when sample(0.0, samplePeriod) then
    k = pre(k) + 1.0;
    o = stage({k + 1.0, k + 2.0, k + 3.0});
  end when;
end PassThroughWrapperSmoke;
"#;

const PASS_THROUGH_WRAPPER_DRIVER: &str = r#"#include <stdio.h>
#include "PassThroughWrapperSmoke.h"
static void row(const char *label, const PassThroughWrapperSmokeState *state) {
    printf("%s,%.17g,%.17g,%.17g,%.17g,%lu\n", label,
           (double)state->k, (double)state->o[0],
           (double)state->o[1], (double)state->o[2],
           (unsigned long)state->rumoca_galec_error_signal_status);
}
int main(void) {
    PassThroughWrapperSmokeState state;
    char label[16];
    PassThroughWrapperSmoke_startup(&state);
    row("startup", &state);
    PassThroughWrapperSmoke_recalibrate(&state);
    row("recalibrate", &state);
    for (int step = 0; step < 5; ++step) {
        PassThroughWrapperSmoke_dostep(&state);
        snprintf(label, sizeof label, "%d", step);
        row(label, &state);
    }
    return 0;
}
"#;

#[test]
fn embedded_c_emits_no_region_alias_for_a_wrapper_whose_read_back_was_dropped() {
    let dir = tempfile::tempdir().expect("tempdir");
    let out_dir = dir.path().join("out");
    let model = "PassThroughWrapperSmoke";
    let fields = [
        destination_alias_field("k"),
        destination_alias_field("o[1]"),
        destination_alias_field("o[2]"),
        destination_alias_field("o[3]"),
    ];

    let projection = project_embedded_c(dir.path(), model, PASS_THROUGH_WRAPPER);
    write_rendered(&out_dir, model, &projection.files);
    let c_run = run_c_ticks(&out_dir, model, PASS_THROUGH_WRAPPER_DRIVER, fields.len());
    let ref_ticks = reference_ticks(model, PASS_THROUGH_WRAPPER, &fields, 0.0, 0.1, 5);
    let oracle = oracle_ticks(&projection.package, model, &fields, 5);
    assert_cli_emits_the_rendered_bytes(&projection, model);

    assert_oracle_agrees(&oracle, &c_run, &ref_ticks, &fields, 0);
    assert_equivalent(&c_run, &ref_ticks, &fields);

    // The closed form. `mid` is the identity on `leaf`, `leaf(v)[i]` is
    // `2*v[1] + v[i]`, and `stage` returns `d + leaf(d)` for `d = leaf(seed)`.
    for tick in 0..5 {
        let count = (tick + 1) as f64;
        let seed = [count + 1.0, count + 2.0, count + 3.0];
        let d: Vec<f64> = (0..3).map(|i| 2.0 * seed[0] + seed[i]).collect();
        let e: Vec<f64> = (0..3).map(|i| 2.0 * d[0] + d[i]).collect();
        let expected = [count, d[0] + e[0], d[1] + e[1], d[2] + e[2]];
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

    // The emitted unit must satisfy the strict profile every GALEC C
    // product is preflighted with.
    let compile = cc_support::assurance_c99_cc()
        .arg("-c")
        .arg(out_dir.join(format!("{model}.c")))
        .arg("-o")
        .arg(dir.path().join("wrapper.o"))
        .output()
        .expect("run cc");
    assert!(
        compile.status.success(),
        "the emitted unit must satisfy the strict profile.\nstderr:\n{}",
        String::from_utf8_lossy(&compile.stderr)
    );
}

// ===========================================================================
// Fixture 22: a guarded shared-call node also serves the conditional branch
// its own guard selects.
//
// An `if`/`elseif` chain inside a clocked algorithm reaches the checked DAE
// twice over: as one guarded definition per branch, and as one conditional
// expression per value that reads what the chain assigned. `low`, `high` and
// `span` are the definitions and `echoLow` is such a reader, so before the two
// were connected the call ran once for the definitions and once more inside
// `echoLow`'s branch.
//
// Only one value reads the chain here, which is what makes this fixture the
// shape it is: a conditional whose branch repeats a call across two readers is
// already shared by fixture 16's node, and with a single reader nothing in that
// branch looks repeated at all. What removes the second evaluation is the proof
// that the guarded node's guard IS this branch's selection, so the node has
// already run wherever the branch is reached.
//
// `signallingSplit` raises NAN on every call, so the compared
// `ErrorSignalStatus` word is a per-tick record of the ticks it ran on. The
// branch is not selected on ticks 1 and 2; a node whose temporaries were taken
// where its guard had not held would either raise NAN on those ticks or hand
// back a stale slot, and both executing legs would part company with the pinned
// expectations below.
// ===========================================================================

pub(in super::super) const BRANCH_ALIAS_SHARED_CALL: &str = r#"
function signallingSplit
  input Real level;
  input Real zeroGain;
  output Real low;
  output Real high;
  output Real span;
algorithm
  low := if zeroGain / zeroGain > 1.0 then -1.0 else 0.5 * level;
  high := 2.0 * level;
  span := high - low;
end signallingSplit;

model BranchAliasSharedCallSmoke
  constant Real samplePeriod = 0.1;
  parameter Real zeroGain = 0.0;
  discrete output Real ticks(start = 0.0, fixed = true);
  discrete output Real low(start = 0.0, fixed = true);
  discrete output Real high(start = 0.0, fixed = true);
  discrete output Real span(start = 0.0, fixed = true);
  discrete output Real echoLow(start = 0.0, fixed = true);
algorithm
  when sample(0.0, samplePeriod) then
    ticks := pre(ticks) + 1.0;
    if ticks > 2.5 then
      (low, high, span) := signallingSplit(ticks, zeroGain);
    else
      low := pre(low);
      high := pre(high);
      span := pre(span);
    end if;
    echoLow := low;
  end when;
end BranchAliasSharedCallSmoke;
"#;

const BRANCH_ALIAS_SHARED_CALL_DRIVER: &str = r#"#include <stdio.h>
#include "BranchAliasSharedCallSmoke.h"
static void row(const char *label, const BranchAliasSharedCallSmokeState *state) {
    printf("%s,%.17g,%.17g,%.17g,%.17g,%.17g,%lu\n", label,
           (double)state->ticks, (double)state->low,
           (double)state->high, (double)state->span,
           (double)state->echoLow,
           (unsigned long)state->rumoca_galec_error_signal_status);
}
int main(void) {
    BranchAliasSharedCallSmokeState state;
    char label[16];
    BranchAliasSharedCallSmoke_startup(&state);
    row("startup", &state);
    BranchAliasSharedCallSmoke_recalibrate(&state);
    row("recalibrate", &state);
    for (int step = 0; step < 5; ++step) {
        BranchAliasSharedCallSmoke_dostep(&state);
        snprintf(label, sizeof label, "%d", step);
        row(label, &state);
    }
    return 0;
}
"#;

/// One compared Real channel of fixture 22.
const fn branch_alias_field(name: &'static str) -> Field {
    Field {
        name,
        kind: FieldKind::Real,
    }
}

#[test]
fn embedded_c_serves_a_conditional_branch_from_the_node_its_guard_selects() {
    let dir = tempfile::tempdir().expect("tempdir");
    let out_dir = dir.path().join("out");
    let model = "BranchAliasSharedCallSmoke";
    let fields = [
        branch_alias_field("ticks"),
        branch_alias_field("low"),
        branch_alias_field("high"),
        branch_alias_field("span"),
        branch_alias_field("echoLow"),
    ];

    let projection = project_embedded_c(dir.path(), model, BRANCH_ALIAS_SHARED_CALL);
    write_rendered(&out_dir, model, &projection.files);
    let c_run = run_c_ticks(
        &out_dir,
        model,
        BRANCH_ALIAS_SHARED_CALL_DRIVER,
        fields.len(),
    );
    let ref_ticks = reference_ticks(model, BRANCH_ALIAS_SHARED_CALL, &fields, 0.0, 0.1, 5);
    let oracle = oracle_ticks(&projection.package, model, &fields, 5);
    assert_cli_emits_the_rendered_bytes(&projection, model);

    assert_equivalent(&c_run, &ref_ticks, &fields);
    // The per-tick status differs by design here, so it is pinned tick by tick
    // below instead of through the whole-run helper.
    assert_status("startup", &oracle.startup, &c_run.startup, LIFECYCLE_STATUS);
    assert_status(
        "recalibrate",
        &oracle.recalibrate,
        &c_run.recalibrate,
        LIFECYCLE_STATUS,
    );

    // Ticks 1 and 2 leave the branch unselected: the call must not run, so no
    // NAN. Ticks 3 to 5 select it: the one shared call raises NAN there.
    let expected_status = [0, 0, NAN_SIGNAL_BIT, NAN_SIGNAL_BIT, NAN_SIGNAL_BIT];
    for (tick, want) in expected_status.into_iter().enumerate() {
        let label = format!("tick {}", tick + 1);
        assert_status(&label, &oracle.steps[tick], &c_run.steps[tick], want);
        let time = (tick + 1) as f64;
        let level = if time > 2.5 { time } else { 0.0 };
        let expected = [time, 0.5 * level, 2.0 * level, 1.5 * level, 0.5 * level];
        for (leg, values) in [
            ("generated C", &c_run.steps[tick].values),
            ("galec oracle", &oracle.steps[tick].values),
        ] {
            for (field, (got, want)) in fields.iter().zip(values.iter().zip(expected)) {
                let (atol, rtol) = F32_PROFILE;
                assert!(
                    (got - want).abs() <= atol + rtol * want.abs(),
                    "{leg} tick {tick} channel `{}`: {got} vs {want}",
                    field.name
                );
            }
        }
    }

    // The emitted unit must satisfy the strict profile every GALEC C
    // product is preflighted with.
    let compile = cc_support::assurance_c99_cc()
        .arg("-c")
        .arg(out_dir.join(format!("{model}.c")))
        .arg("-o")
        .arg(dir.path().join("branch_alias.o"))
        .output()
        .expect("run cc");
    assert!(
        compile.status.success(),
        "the emitted unit must satisfy the strict profile.\nstderr:\n{}",
        String::from_utf8_lossy(&compile.stderr)
    );
}

// MLS §10.4/§10.6.13: mixed Integer/Real array constructors have one
// common Real element type. Rank-one cat is represented by the same array
// constructor, so its Integer zeros must be converted before GALEC selection.
#[test]
fn embedded_c_mixed_array_selection_promotes_every_branch() {
    let source = r#"
model MixedArraySmoke
  function sigma
    input Real u[2];
    output Real y[2,3];
  algorithm
    y[:,1] := zeros(2);
    for column in 1:2 loop
      y[:,column+1] := column * u;
    end for;
  end sigma;
  function mixed
    input Real u[2];
    output Real y[6];
  protected
    Real padded[6];
    Real left[2];
    Real right[2];
    Real matrix[2,3];
  algorithm
    padded := cat(1, zeros(2), u, zeros(2));
    left := {0, u[1]};
    right := {u[2], 0};
    matrix := sigma(u);
    y := padded + cat(1, left, zeros(2), right)
      + cat(1, matrix[:,1], matrix[:,2], matrix[:,3]);
  end mixed;
  constant Real samplePeriod = 0.1;
  discrete Integer count(start = 0, fixed = true);
  discrete output Real y[6](each start = 0.0);
equation
  when sample(0.0, samplePeriod) then
    count = pre(count) + 1;
    y = mixed({0.5 * count, -0.25 * count});
  end when;
end MixedArraySmoke;
"#;
    let driver = r#"#include <stdio.h>
#include "MixedArraySmoke.h"
static void row(const char *label, const MixedArraySmokeState *state) {
    printf("%s,%.17g,%.17g,%.17g,%.17g,%.17g,%.17g,%.17g,%lu\n", label,
           (double)state->count,
           (double)state->y[0], (double)state->y[1], (double)state->y[2],
           (double)state->y[3], (double)state->y[4], (double)state->y[5],
           (unsigned long)state->rumoca_galec_error_signal_status);
}
int main(void) {
    MixedArraySmokeState state;
    char label[16];
    MixedArraySmoke_startup(&state);
    row("startup", &state);
    MixedArraySmoke_recalibrate(&state);
    row("recalibrate", &state);
    for (int step = 0; step < 5; ++step) {
        MixedArraySmoke_dostep(&state);
        snprintf(label, sizeof label, "%d", step);
        row(label, &state);
    }
    return 0;
}
"#;
    let fields = ["count", "y[1]", "y[2]", "y[3]", "y[4]", "y[5]", "y[6]"].map(|name| Field {
        name,
        kind: if name == "count" {
            FieldKind::Integer
        } else {
            FieldKind::Real
        },
    });
    let dir = tempfile::tempdir().expect("tempdir");
    let out = dir.path().join("out");
    let projection = project_embedded_c(dir.path(), "MixedArraySmoke", source);
    write_rendered(&out, "MixedArraySmoke", &projection.files);
    let c_run = run_c_ticks(&out, "MixedArraySmoke", driver, fields.len());
    let reference = reference_ticks("MixedArraySmoke", source, &fields, 0.0, 0.1, 5);
    let oracle = oracle_ticks(&projection.package, "MixedArraySmoke", &fields, 5);
    assert_cli_emits_the_rendered_bytes(&projection, "MixedArraySmoke");
    assert_oracle_agrees(&oracle, &c_run, &reference, &fields, 0);
    assert_equivalent(&c_run, &reference, &fields);
    assert_eq!(
        c_run.steps[4].values,
        vec![5.0, 0.0, 2.5, 5.0, -2.5, 3.75, -2.5]
    );
}
