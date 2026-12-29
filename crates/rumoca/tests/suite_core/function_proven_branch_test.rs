//! MLS §11.5 branch selection and MLS §10.4.1 array constructors with iterators
//! inside a value-proven function specialization.
//!
//! `Modelica.Electrical.Polyphase.Functions.symmetricOrientation` is the shape
//! this covers: its body is a nested conditional over the phase count `m`, one
//! arm of which is an array constructor with an iterator whose range is written
//! over `m`. Before the fix `ToDae` rejected the whole function with ED019
//! `function conditional` — "requires assignments or nested conditionals in
//! every checked branch" — because the checked-branch rule reads every arm as a runtime
//! branch, and it had no shape rule for the constructor at all.
//!
//! A specialization that proves `m` proves which arm MLS §11.5 executes, so the
//! selected statements are an ordinary unconditional algorithm section and the
//! constructor's extent is an ordinary translation-time constant.

use rumoca::Compiler;
use rumoca_sim::{SimOptions, eval_dae_at};

/// The MSL `symmetricOrientation` shape, reduced to what the rules need.
///
/// The even-`m` arm is deliberately left with a recursive call and a `fill`
/// extent: for `m = 3` MLS §11.5 never executes it, and this asserts the
/// analysis agrees rather than demanding owners for statements the program
/// never runs.
const ORIENTATION_MODEL: &str = r#"
within;
function orient
  input Integer m;
  output Real orientation[m];
protected
  constant Real pi = 3.141592653589793;
algorithm
  if mod(m, 2) == 0 then
    if m == 2 then
      orientation[1] := 0;
      orientation[2] := pi/2;
    else
      orientation[1:integer(m/2)] := orient(integer(m/2));
      orientation[integer(m/2) + 1:m] := orient(integer(m/2)) - fill(pi/m, integer(m/2));
    end if;
  else
    orientation := {(k - 1)*2*pi/m for k in 1:m};
  end if;
end orient;
model ProvenBranchOrientation
  Real three[3];
  Real five[5];
  Real two[2];
equation
  three = orient(3);
  five = orient(5);
  two = orient(2);
end ProvenBranchOrientation;
"#;

fn algebraic(report: &rumoca_sim::EvalAtReport, name: &str) -> f64 {
    report
        .solver_y
        .iter()
        .find(|slot| slot.name.replace(' ', "") == name)
        .unwrap_or_else(|| {
            panic!(
                "missing solver value {name}; have: {:?}",
                report
                    .solver_y
                    .iter()
                    .map(|slot| slot.name.clone())
                    .collect::<Vec<_>>()
            )
        })
        .value
}

fn evaluate(source: &str, model: &str, file: &str) -> rumoca_sim::EvalAtReport {
    let compiled = Compiler::new()
        .model(model)
        .compile_str(source, file)
        .expect("model should compile to a checked DAE");
    let probe = eval_dae_at(&compiled.dae, &SimOptions::default(), &[], 0.0)
        .expect("checked DAE should evaluate");
    assert!(
        probe.report.error.is_none(),
        "eval error: {:?}",
        probe.report.error
    );
    probe.report
}

fn close(found: f64, expected: f64, name: &str) {
    assert!(
        (found - expected).abs() < 1e-9,
        "{name}: expected {expected}, found {found}"
    );
}

#[test]
fn a_proven_false_condition_selects_the_else_arm() {
    let report = evaluate(
        ORIENTATION_MODEL,
        "ProvenBranchOrientation",
        "ProvenBranchOrientation.mo",
    );
    // `mod(3, 2) == 0` is false, so MLS §11.5 executes the constructor arm:
    // orientation[k] = (k - 1)*2*pi/3.
    let pi = std::f64::consts::PI;
    close(algebraic(&report, "three[1]"), 0.0, "three[1]");
    close(algebraic(&report, "three[2]"), 2.0 * pi / 3.0, "three[2]");
    close(algebraic(&report, "three[3]"), 4.0 * pi / 3.0, "three[3]");
}

#[test]
fn each_specialization_owns_its_own_constructor_extent() {
    let report = evaluate(
        ORIENTATION_MODEL,
        "ProvenBranchOrientation",
        "ProvenBranchOrientation.mo",
    );
    // The same source span denotes `1:3` in one specialization and `1:5` in the
    // other, so the domain cannot be a property of the span alone.
    let pi = std::f64::consts::PI;
    for k in 1..=5 {
        close(
            algebraic(&report, &format!("five[{k}]")),
            (f64::from(k) - 1.0) * 2.0 * pi / 5.0,
            "five",
        );
    }
}

#[test]
fn a_proven_true_condition_selects_a_nested_arm() {
    let report = evaluate(
        ORIENTATION_MODEL,
        "ProvenBranchOrientation",
        "ProvenBranchOrientation.mo",
    );
    // `mod(2, 2) == 0` and `m == 2` both hold, so the two element writes of the
    // inner arm are the whole body. That nesting is exactly what the
    // checked-branch rule cannot admit and a proven branch does not need to.
    close(algebraic(&report, "two[1]"), 0.0, "two[1]");
    close(
        algebraic(&report, "two[2]"),
        std::f64::consts::PI / 2.0,
        "two[2]",
    );
}

/// The fold must not start at a *later* condition just because that one is
/// proven: MLS §11.5 reaches `elseif m == 3` only if `u < 0.5` evaluated to
/// false, and nothing here settles that. The function is value-keyed (`y[m]`
/// reads `m`), so the specialization exists and `m == 3` really is proven; the
/// runtime condition still selects first, so `u < 0.5` yields the loop's value.
#[test]
fn an_unproven_condition_keeps_the_runtime_scan_order() {
    let source = r#"
within;
function pickchain
  input Integer m;
  input Real u;
  output Real y[m];
algorithm
  if u < 0.5 then
    for i in 1:m loop
      y[i] := u;
    end for;
  elseif m == 3 then
    y := {1.0, 2.0, 3.0};
  else
    y := {0.0, 0.0, 0.0};
  end if;
end pickchain;
model UnprovenBranch
  Real z[3];
equation
  z = pickchain(3, time);
end UnprovenBranch;
"#;
    let compiled = Compiler::new()
        .model("UnprovenBranch")
        .compile_str(source, "UnprovenBranch.mo")
        .expect("every runtime path defines y");
    for (time, expected) in [(0.25, [0.25; 3]), (0.75, [1.0, 2.0, 3.0])] {
        let probe = eval_dae_at(&compiled.dae, &SimOptions::default(), &[], time)
            .expect("checked DAE should evaluate");
        assert!(probe.report.error.is_none(), "{:?}", probe.report.error);
        for (index, value) in expected.into_iter().enumerate() {
            let name = format!("z[{}]", index + 1);
            close(algebraic(&probe.report, &name), value, &name);
        }
    }
}

/// The complement of the scan-order rule: when the *first* condition is proven
/// false, MLS §11.5 does reach the second, and a proven second condition folds.
#[test]
fn a_proven_false_condition_lets_the_fold_reach_the_next_arm() {
    let source = r#"
within;
function chain2
  input Integer m;
  output Real y[m];
algorithm
  if m == 5 then
    y[1] := 99.0;
    y := {9.0, 9.0, 9.0};
  elseif m == 3 then
    y[1] := 1.0;
    y[2] := 2.0;
    y[3] := 3.0;
  else
    y := {0.0, 0.0, 0.0};
  end if;
end chain2;
model ElseIfChain
  Real z[3];
equation
  z = chain2(3);
end ElseIfChain;
"#;
    let report = evaluate(source, "ElseIfChain", "ElseIfChain.mo");
    close(algebraic(&report, "z[1]"), 1.0, "z[1]");
    close(algebraic(&report, "z[2]"), 2.0, "z[2]");
    close(algebraic(&report, "z[3]"), 3.0, "z[3]");
}

/// MLS §11.2.1 makes an assignment's two sides compatible or not as a property
/// of the *statement*. MLS §11.5 decides what runs, not what is well formed, so
/// folding must not turn a malformed statement into an accepted program. Before
/// this check the fold compiled this model clean while the unfolded compiler
/// rejected it at the same statement.
#[test]
fn a_dead_arm_shape_error_is_still_rejected() {
    let source = r#"
within;
function deadbad
  input Integer m;
  output Real y[m];
protected
  Boolean flag;
algorithm
  if m == 3 then
    y := {1.0, 2.0, 3.0};
  else
    flag := y;
  end if;
end deadbad;
model DeadArmShapeError
  Real a[3];
equation
  a = deadbad(3);
end DeadArmShapeError;
"#;
    let error = Compiler::new()
        .model("DeadArmShapeError")
        .compile_str(source, "DeadArmShapeError.mo")
        .expect_err("an unexecuted branch is still an algorithm section");
    let rendered = format!("{error:?}");
    assert!(
        rendered.contains("assigns a value of shape [3] to a target of shape []"),
        "unexpected diagnostic: {rendered}"
    );
}

/// The other side of the same rule: an unexecuted branch owes no *proof*, only
/// well-formedness. Its callee is never specialized — `unprovable` has an
/// extent this scope cannot settle and would be rejected if it were — so the
/// statement is exempt rather than checked against a proof the executed path
/// never needs. This is the MSL `symmetricOrientation` shape in miniature.
#[test]
fn a_dead_arm_call_no_specialization_can_prove_stays_accepted() {
    let source = r#"
within;
function unprovable
  input Integer n;
  output Real y[n];
protected
  Integer q;
algorithm
  q := n;
  y := {1.0*k for k in 1:q};
end unprovable;
function caller
  input Integer m;
  output Real y[m];
algorithm
  if m == 3 then
    y := {1.0, 2.0, 3.0};
  else
    y := unprovable(m);
  end if;
end caller;
model DeadArmUnprovableCallee
  Real a[3];
equation
  a = caller(3);
end DeadArmUnprovableCallee;
"#;
    let report = evaluate(
        source,
        "DeadArmUnprovableCallee",
        "DeadArmUnprovableCallee.mo",
    );
    close(algebraic(&report, "a[1]"), 1.0, "a[1]");
    close(algebraic(&report, "a[3]"), 3.0, "a[3]");
}

/// Whether a conditional folds is gated on `ValueReadInputs`: only an input
/// whose value a declared dimension, compact range, or `zeros`/`ones`/`fill`
/// extent reads becomes part of the specialization key. These two functions
/// differ only in that dimension, and they are rejected by two different owners
/// because of it — the unkeyed one never folds and hits the checked-branch
/// join, the keyed one folds and hits output totality. The gate is what keeps
/// MLS §4.5 non-structural parameters out of translation-time control flow, so
/// this pair pins it in both directions.
#[test]
fn a_declared_dimension_that_reads_the_input_is_what_enables_the_fold() {
    let unkeyed = r#"
within;
function partial_assembly
  input Integer m;
  output Real y[3];
algorithm
  if m == 3 then
    y[1] := 1.0;
    y[2] := 2.0;
  end if;
end partial_assembly;
model GateOff
  Real a[3];
equation
  a = partial_assembly(3);
end GateOff;
"#;
    let error = Compiler::new()
        .model("GateOff")
        .compile_str(unkeyed, "GateOff.mo")
        .expect_err("an unkeyed input leaves the conditional unproven");
    let rendered = format!("{error:?}");
    assert!(
        rendered.contains("without a definition on some branch"),
        "unkeyed function should hit the checked-branch join: {rendered}"
    );

    let keyed = unkeyed
        .replace("output Real y[3]", "output Real y[m]")
        .replace("GateOff", "GateOn");
    let error = Compiler::new()
        .model("GateOn")
        .compile_str(&keyed, "GateOn.mo")
        .expect_err("the folded arm still defines only two of three elements");
    let rendered = format!("{error:?}");
    assert!(
        rendered.contains("without defining every declared element"),
        "keyed function should fold and hit output totality: {rendered}"
    );
}

/// An MLS §12.9 external argument is inside a function specialization with no
/// Modelica body to lower into, so "has a body" is the wrong predicate for
/// which comprehension-domain owner applies. Keying on the body panicked here —
/// on both sides of the fold — because the span has no model-wide plan.
#[test]
fn an_external_argument_comprehension_is_owned_by_its_specialization() {
    let source = r#"
within;
function extcomp
  input Integer m;
  input Real u[m];
  output Real y;
  external "C" y = ext_sum({u[k]*k for k in 1:m}, m);
end extcomp;
model ExternalArgumentComprehension
  Real z;
equation
  z = extcomp(3, {time, time, time});
end ExternalArgumentComprehension;
"#;
    Compiler::new()
        .model("ExternalArgumentComprehension")
        .compile_str(source, "ExternalArgumentComprehension.mo")
        .expect("an external argument's comprehension is folded by its specialization");
}

/// `Modelica.Math.BooleanVectors.countTrue` writes its iterator range over an
/// argument's *shape* rather than an input's value, which is the other half of
/// what MLS §12.2 lets a range be written over. Before the fix this reached the
/// lowering with no plan for the span at all and panicked there.
#[test]
fn a_constructor_range_over_an_argument_shape_axis_is_settled() {
    let source = r#"
within;
function weigh
  input Real u[:];
  output Real total;
algorithm
  total := sum({u[i]*i for i in 1:size(u, 1)});
end weigh;
model ShapeBoundComprehension
  Real z;
equation
  z = weigh({time, 2*time, 3*time});
end ShapeBoundComprehension;
"#;
    let report = evaluate(
        source,
        "ShapeBoundComprehension",
        "ShapeBoundComprehension.mo",
    );
    // u = {0, 0, 0} at t = 0, so the sum is 0; the point is that the extent is
    // proven at all. A nonzero probe would need a time-varying evaluation.
    close(algebraic(&report, "z"), 0.0, "z");
}

#[test]
fn a_constructor_range_the_specialization_cannot_settle_is_rejected() {
    let source = r#"
within;
function ramp
  input Real u;
  output Real y[3];
protected
  Integer n;
algorithm
  n := integer(u);
  y := {u*k for k in 1:n};
end ramp;
model UnprovenComprehension
  Real z[3];
equation
  z = ramp(time);
end UnprovenComprehension;
"#;
    let error = Compiler::new()
        .model("UnprovenComprehension")
        .compile_str(source, "UnprovenComprehension.mo")
        .expect_err("a constructor extent this scope does not settle has no checked domain");
    let rendered = format!("{error:?}");
    // The rejection must name the unsettled *bound*, not merely the construct:
    // `n` depends on the runtime input value, so this specialization cannot
    // prove a compact constructor domain from the declared output shape alone.
    assert!(
        rendered.contains("range end is not an exact Integer this function specialization settles"),
        "unexpected diagnostic: {rendered}"
    );
    assert!(
        rendered.contains("value of scalar `n`"),
        "the rejection must name the unsettled bound: {rendered}"
    );
}

/// MLS §10.4.1 opens each index as a fresh scalar of the comprehension, so a
/// triangular domain reads an index that has a shape and no value. It must be
/// reported at that index, never folded to a rectangular over-approximation.
#[test]
fn a_triangular_constructor_domain_is_rejected_at_its_index() {
    let source = r#"
within;
function triangular
  input Integer m;
  output Real y;
algorithm
  y := sum({1.0*i*j for j in 1:i, i in 1:m});
end triangular;
model TriangularComprehension
  Real z;
equation
  z = triangular(3);
end TriangularComprehension;
"#;
    let error = Compiler::new()
        .model("TriangularComprehension")
        .compile_str(source, "TriangularComprehension.mo")
        .expect_err("a triangular domain is not rectangular");
    let rumoca::CompilerError::CompileDiagnosticsError { failures, .. } = error else {
        panic!("the comprehension must retain a typed phase diagnostic: {error:?}");
    };
    assert_eq!(failures.len(), 1, "{failures:?}");
    let failure = &failures[0];
    assert_eq!(failure.error_code.as_deref(), Some("ED019"));
    assert!(failure.error.contains("array comprehension domain"));
    let span = failure.primary_label().expect("index provenance").span;
    let index = source.find("1:i").unwrap() + 2;
    assert_eq!((span.start.0, span.end.0), (index, index + 1));
}

/// `Modelica.Math.Vectors.relNodePositions` is the shape this covers: several
/// conditionals over the node count `nNodes`, the last of which carries a `for`
/// loop in its `elseif` arm. The loop rewrite that snapshots a branch predicate
/// before its arm runs presents that conditional to the planner as a generated
/// branch guard rather than its source relation, so a specialization that proves
/// `nNodes` must fold the guard back to settle which arm MLS §11.5 executes.
/// Before the fix `ToDae` rejected the whole function with ED019 `function
/// conditional` ("requires assignments or nested conditionals in every checked
/// branch") because the guarded loop arm read as a runtime branch that has no
/// owner for the loop.
///
/// The proven arm is an ordinary unconditional algorithm section: the loop
/// contributes its element coverage exactly as a top-level loop does, and the
/// per-element definedness certificate makes `xsi` total across the three
/// conditionals. OMC (MSL 4.1.0) gives `relNodePositions(7) = {0, 0.1, 0.3, 0.5,
/// 0.7, 0.9, 1}`, `relNodePositions(5) = {0, 1/6, 0.5, 5/6, 1}`, and
/// `relNodePositions(3) = {0, 0.5, 1}`; these values are asserted below.
const REL_NODE_POSITIONS: &str = r#"
within;
function relNodePositions
  input Integer nNodes;
  output Real xsi[nNodes];
protected
  Real delta;
algorithm
  if nNodes >= 1 then
    xsi[1] := 0;
  end if;
  if nNodes >= 2 then
    xsi[nNodes] := 1;
  end if;
  if nNodes == 3 then
    xsi[2] := 0.5;
  elseif nNodes > 3 then
    delta := 1/(nNodes - 2);
    for i in 2:nNodes - 1 loop
      xsi[i] := (i - 1.5)*delta;
    end for;
  end if;
end relNodePositions;
model NodePositions
  Real seven[7];
  Real five[5];
  Real three[3];
equation
  seven = relNodePositions(7);
  five = relNodePositions(5);
  three = relNodePositions(3);
end NodePositions;
"#;

#[test]
fn a_proven_guard_arm_that_carries_a_loop_folds_and_covers_every_element() {
    let report = evaluate(REL_NODE_POSITIONS, "NodePositions", "NodePositions.mo");
    // nNodes = 7 proves `nNodes > 3`, so the `for` loop arm runs: it writes
    // xsi[2..6] while xsi[1] and xsi[7] come from the two earlier conditionals.
    let seven = [0.0, 0.1, 0.3, 0.5, 0.7, 0.9, 1.0];
    for (index, value) in seven.iter().enumerate() {
        close(
            algebraic(&report, &format!("seven[{}]", index + 1)),
            *value,
            "seven",
        );
    }
    // nNodes = 5 owns a distinct loop domain (2:4) over the same source span.
    let five = [0.0, 1.0 / 6.0, 0.5, 5.0 / 6.0, 1.0];
    for (index, value) in five.iter().enumerate() {
        close(
            algebraic(&report, &format!("five[{}]", index + 1)),
            *value,
            "five",
        );
    }
    // nNodes = 3 proves `nNodes == 3`, so the loop arm is unexecuted and the
    // scalar arm defines the middle element instead.
    let three = [0.0, 0.5, 1.0];
    for (index, value) in three.iter().enumerate() {
        close(
            algebraic(&report, &format!("three[{}]", index + 1)),
            *value,
            "three",
        );
    }
}

/// Folding the guard back settles which arm runs; it does not widen coverage.
/// A proven loop arm that writes only some of the output's elements leaves the
/// rest undefined, and MLS §12.4.4 gives an unwritten function value no value,
/// so the output totality boundary rejects it at the same place and with the
/// same message a partial straight-line body would. The `for` loop here covers
/// `xsi[1..nNodes-1]` and never writes `xsi[nNodes]`.
#[test]
fn a_proven_loop_arm_that_leaves_an_element_undefined_is_still_rejected() {
    let source = r#"
within;
function partialNodes
  input Integer nNodes;
  output Real xsi[nNodes];
algorithm
  if nNodes > 1 then
    for i in 1:nNodes - 1 loop
      xsi[i] := i;
    end for;
  end if;
end partialNodes;
model PartialNodePositions
  Real four[4];
equation
  four = partialNodes(4);
end PartialNodePositions;
"#;
    let error = Compiler::new()
        .model("PartialNodePositions")
        .compile_str(source, "PartialNodePositions.mo")
        .expect_err("a proven loop arm that skips an element defines an incomplete output");
    let rendered = format!("{error:?}");
    assert!(
        rendered.contains("without defining every declared element"),
        "the loop's element coverage must stay exact: {rendered}"
    );
}

/// MSL `Polyphase.Functions.indexNonPositiveSequence`, with a base-system count
/// of the same form. Its result's extent reads the input `m`, and the arm that
/// runs for `m = 1` assigns `fill(0, 0)`. For `m = 3` that arm is dead, and
/// under `m = 3` it would read as shape [0] into [2]; the extent depends on the
/// input, so the dead arm owes no agreement the specialization's values decide.
const NON_POSITIVE_SEQUENCE_MODEL: &str = r#"
within;
function bases
  input Integer m;
  output Integer n;
algorithm
  n := if mod(m, 2) == 0 and m > 2 then 2 else 1;
end bases;
function nonPositive
  input Integer m = 3;
  output Integer ind[bases(m)*(integer(m/bases(m)) - 1)];
protected
  Integer nBase = bases(m);
  Integer mBase = integer(m/nBase);
algorithm
  if mBase == 1 then
    ind := fill(0, 0);
  elseif mBase == 2 then
    for k in 1:nBase loop
      ind[k] := 2 + 2*(k - 1);
    end for;
  else
    for k in 1:nBase loop
      ind[(mBase - 1)*(k - 1) + 1:(mBase - 1)*k] := (2:mBase) + mBase*(k - 1)*ones(mBase - 1);
    end for;
  end if;
end nonPositive;
model NonPositiveSequence
  Real three[2];
  Real four[2];
  Real one[0];
equation
  three = nonPositive(3);
  four = nonPositive(4);
  one = nonPositive(1);
end NonPositiveSequence;
"#;

/// A dead arm's mismatch in an extent that depends on an input is not
/// reported, and each specialization still computes its own result: the
/// `else` arm for `m = 3`, the `mBase == 2` arm for `m = 4`, and the
/// `mBase == 1` arm, where `fill(0, 0)` is the live assignment, for `m = 1`.
#[test]
fn a_dead_arm_mismatch_only_the_specialization_decides_is_accepted() {
    let report = evaluate(
        NON_POSITIVE_SEQUENCE_MODEL,
        "NonPositiveSequence",
        "NonPositiveSequence.mo",
    );
    close(algebraic(&report, "three[1]"), 2.0, "three[1]");
    close(algebraic(&report, "three[2]"), 3.0, "three[2]");
    close(algebraic(&report, "four[1]"), 2.0, "four[1]");
    close(algebraic(&report, "four[2]"), 4.0, "four[2]");
}

/// The exemption is for unexecuted arms only: the same kind of mismatch in the
/// arm the specialization executes is still rejected.
#[test]
fn an_executed_arm_shape_error_in_an_input_extent_is_still_rejected() {
    let source = r#"
within;
function livebad
  input Integer m;
  output Real y[m];
algorithm
  if m == 3 then
    y := {1.0, 2.0};
  else
    y := fill(0.0, m);
  end if;
end livebad;
model LiveArmShapeError
  Real a[3];
equation
  a = livebad(3);
end LiveArmShapeError;
"#;
    let error = Compiler::new()
        .model("LiveArmShapeError")
        .compile_str(source, "LiveArmShapeError.mo")
        .expect_err("the executed arm assigns two values to three");
    let rendered = format!("{error:?}");
    // The pre-fold assignment check rejects it on the selected arm with the
    // specialization's values.
    assert!(
        rendered.contains("`livebad` assigns a value of shape [2] to a target of shape [3]"),
        "unexpected diagnostic: {rendered}"
    );
}

const PROFILE: &str = r#"
function profile
  input Real levels[:];
  input Real extra[:]=fill(0.0,0);
  output Real data[3*size(levels,1),if size(extra,1)==0 then 2 else 3];
protected
  Integer n=size(levels,1);
algorithm
  if size(extra,1)==n then
    for k in 1:n loop
      data[3*k-2:3*k,:] := [k,0,0; k,levels[k],extra[k]; k,0,0];
    end for;
  else
    for k in 1:n loop
      data[3*k-2:3*k,:] := [k,0; k,levels[k]; k,0];
    end for;
  end if;
end profile;
model Profiles
  Real wide[6,3]=profile({time,2.0},{11.0,13.0});
  Real thin[6,2]=profile({time,3.0});
  Real result=wide[5,3]+thin[5,2];
end Profiles;
"#;

#[test]
fn a_full_slice_keeps_the_specialized_axis_of_each_call() {
    let report = evaluate(PROFILE, "Profiles", "Profiles.mo");
    close(algebraic(&report, "result"), 16.0, "result");
}

#[test]
fn a_scalar_index_drops_only_its_own_axis() {
    let source = r#"
function row
  input Real v[:];
  output Real table[1, size(v,1)];
algorithm
  if size(v,1)==2 then
    table[1,:] := {v[2],v[1]};
  else
    table[1,:] := {v[1]};
  end if;
end row;
model Rows
  Real a[1,2]=row({time,7.0});
  Real b[1,1]=row({5.0});
  Real y=a[1,1]+b[1,1];
end Rows;
"#;
    let report = evaluate(source, "Rows", "Rows.mo");
    close(algebraic(&report, "y"), 12.0, "y");
}

#[test]
fn an_explicit_slice_does_not_inherit_the_extent_of_its_source_axis() {
    for (from, to) in [
        ("[k,0; k,levels[k]; k,0]", "[k,0; k,levels[k]]"),
        ("data[3*k-2:3*k,:]", "data[3*k-2:3*k,1:3]"),
    ] {
        let source = PROFILE.replace(from, to);
        let error = Compiler::new()
            .model("Profiles")
            .compile_str(&source, "Profiles.mo")
            .expect_err("a fixed selection extent must agree in every branch");
        assert!(
            format!("{error:?}").contains("assigns a value of shape"),
            "{error}"
        );
    }
}

/// An extent the function text fixes is still compared in a dead arm.
#[test]
fn a_dead_arm_mismatch_in_literal_extents_is_still_rejected() {
    let source = r#"
within;
function deadliteral
  input Integer m;
  output Real y;
protected
  Real a[2];
algorithm
  if m == 3 then
    y := 1.0;
  else
    a := {1.0, 2.0, 3.0};
    y := a[1];
  end if;
end deadliteral;
model DeadArmLiteralError
  Real b;
equation
  b = deadliteral(3);
end DeadArmLiteralError;
"#;
    let error = Compiler::new()
        .model("DeadArmLiteralError")
        .compile_str(source, "DeadArmLiteralError.mo")
        .expect_err("a literal extent disagrees in every specialization");
    let rendered = format!("{error:?}");
    assert!(
        rendered.contains("assigns a value of shape [3] to a target of shape [2]"),
        "unexpected diagnostic: {rendered}"
    );
}

/// Beside an input-dependent extent, a dead arm's mismatch in an extent the
/// function text fixes is still rejected: the arm is the one the MSL shape
/// above leaves dead, and `w` is declared with a literal extent.
#[test]
fn a_dead_arm_literal_mismatch_beside_an_input_extent_is_still_rejected() {
    let source = NON_POSITIVE_SEQUENCE_MODEL
        .replace(
            "  Integer mBase = integer(m/nBase);\nalgorithm",
            "  Integer mBase = integer(m/nBase);\n  Integer w[2];\nalgorithm",
        )
        .replace(
            "    ind := fill(0, 0);\n",
            "    ind := fill(0, 0);\n    w := {1, 2, 3};\n",
        );
    assert_ne!(
        source, NON_POSITIVE_SEQUENCE_MODEL,
        "the literal mismatch was written"
    );
    let error = Compiler::new()
        .model("NonPositiveSequence")
        .compile_str(&source, "NonPositiveSequence.mo")
        .expect_err("w's extent is fixed by the function text");
    let rendered = format!("{error:?}");
    assert!(
        rendered.contains("assigns a value of shape [3] to a target of shape [2]"),
        "unexpected diagnostic: {rendered}"
    );
}

/// The dependence on an input is followed through a local's binding: `w`'s
/// extent reads `n`, and `n = m - 1` reads the input. The `m == 1` arm, dead
/// for `m = 3`, assigns `fill(0, 0)` to `w[2]` under the specialization's
/// values only, so the function is accepted and the executed arm's value is
/// computed.
#[test]
fn a_dead_arm_extent_that_reaches_the_input_through_a_local_is_exempt() {
    let source = r#"
within;
function vialocal
  input Integer m;
  output Real y;
protected
  Integer n = m - 1;
  Integer w[n];
algorithm
  if m == 1 then
    w := fill(0, 0);
    y := 0;
  else
    w := fill(1, m - 1);
    y := sum(w);
  end if;
end vialocal;
model ViaLocal
  Real a;
equation
  a = vialocal(3);
end ViaLocal;
"#;
    let report = evaluate(source, "ViaLocal", "ViaLocal.mo");
    close(algebraic(&report, "a"), 2.0, "a");
}
