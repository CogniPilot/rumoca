//! A relation that reads only `pre` values and parameters has a side that is
//! fixed for the whole event pass: it changes only when `pre` advances. It is
//! not a party to a relation cycle, so the mode search that resolves a cycle
//! (SPEC_0044 ME-EVENT-008) leaves it out by what it reads.
//!
//! `b1` and `b2` read each other's alias and cycle under simultaneous
//! updates at x = 0.5; the search pins a consistent joint mode. The
//! four relations on `pre(m)` follow `b1` one iteration behind and change
//! with it. Counted as candidates, they would carry the cycle past the
//! search limit and the event would be refused. `c5` reads the current `m`,
//! which a pass settles, so it stays a candidate.

use rumoca::Compiler;
use rumoca_ir_solve::RootRelationRefreshRole;
use rumoca_sim::{SimOptions, lower_dae_for_simulation, simulate_dae_with_diagnostics};

const SOURCE: &str = r#"
model FlipWithPreReads
  Real x(start = 0, fixed = true);
  Boolean b1;
  Boolean b2;
  Real y1;
  Real y2;
  Integer m(start = 0, fixed = true);
  Boolean c1;
  Boolean c2;
  Boolean c3;
  Boolean c4;
  Boolean c5;
equation
  der(x) = 1;
  y1 = if b2 then x - 5 else x;
  y2 = if b1 then x - 5 else x;
  b1 = y1 > 0.5;
  b2 = y2 > 0.5;
  m = if b1 then 1 else 0;
  c1 = pre(m) == 1;
  c2 = pre(m) >= 1;
  c3 = pre(m) > 0;
  c4 = pre(m) <> 0;
  c5 = m > 0;
end FlipWithPreReads;
"#;

#[test]
fn relations_on_pre_values_are_not_counted_in_a_relation_cycle() {
    let compiled = Compiler::new()
        .model("FlipWithPreReads")
        .compile_str(SOURCE, "FlipWithPreReads.mo")
        .expect("the model compiles");
    // Solve IR lists exactly the four relations on pre(m), the frozen ones:
    // b1 and b2 read the algebraics y1 and y2, and c5 reads m.
    let model =
        lower_dae_for_simulation(&compiled.dae, &SimOptions::default()).expect("the model lowers");
    let events = &model.problem.events;
    let frozen = (0..events.root_relation_refresh_roles.len())
        .filter(|&root| {
            events.root_relation_refresh_roles[root] == RootRelationRefreshRole::Frozen
                && events.root_relation_memory_targets[root].is_some()
        })
        .collect::<Vec<_>>();
    assert_eq!(frozen.len(), 4, "{:?}", events.root_relation_refresh_roles);
    assert_eq!(
        model.problem.events.pass_fixed_relation_roots.clone(),
        frozen
    );
    let result = simulate_dae_with_diagnostics(
        &compiled.dae,
        &SimOptions {
            t_end: 1.0,
            dt: Some(0.25),
            max_wall_seconds: Some(30.0),
            ..SimOptions::default()
        },
    )
    .unwrap_or_else(|error| panic!("the cycle resolves: {error:?}"));
    let last = |name: &str| {
        let index = result
            .names
            .iter()
            .position(|candidate| candidate == name)
            .unwrap_or_else(|| panic!("missing `{name}` in {:?}", result.names));
        *result.data[index].last().expect("a sample")
    };
    // A consistent joint mode: exactly one of b1 and b2, as both readings
    // of the cycle allow, and m follows b1. No event follows, so pre(m) = m
    // and every relation on m agrees with it.
    let (b1, b2, m) = (last("b1"), last("b2"), last("m"));
    assert_eq!(b1 + b2, 1.0, "b1 = {b1}, b2 = {b2}");
    assert_eq!(m, b1, "m follows b1");
    for name in ["c1", "c2", "c3", "c4", "c5"] {
        assert_eq!(last(name), m, "{name}");
    }
}

/// The same cycle with `m` an array whose equation lists every cell. Such a
/// constructor is one whole assignment (MLS §10.4.1), not a body repeated
/// over a domain, so no structured update writes `m`: its cells are written
/// as the scalar `m` above is, and the relations on `pre(m)` are still
/// fixed for the pass.
const ENUMERATED: &str = r#"
model FlipWithEnumeratedPreReads
  Real x(start = 0, fixed = true);
  Boolean b1;
  Boolean b2;
  Real y1;
  Real y2;
  Integer m[2](each start = 0, each fixed = true);
  Boolean c1;
  Boolean c2;
  Boolean c3;
  Boolean c4;
equation
  der(x) = 1;
  y1 = if b2 then x - 5 else x;
  y2 = if b1 then x - 5 else x;
  b1 = y1 > 0.5;
  b2 = y2 > 0.5;
  m = {if b1 then 1 else 0, if b2 then 1 else 0};
  c1 = pre(m[1]) == 1;
  c2 = pre(m[1]) >= 1;
  c3 = pre(m[2]) > 0;
  c4 = pre(m[2]) <> 0;
end FlipWithEnumeratedPreReads;
"#;

#[test]
fn relations_on_pre_values_of_an_enumerated_array_are_not_counted() {
    let compiled = Compiler::new()
        .model("FlipWithEnumeratedPreReads")
        .compile_str(ENUMERATED, "FlipWithEnumeratedPreReads.mo")
        .expect("the model compiles");
    let model =
        lower_dae_for_simulation(&compiled.dae, &SimOptions::default()).expect("the model lowers");
    assert!(
        model.problem.discrete.structured_updates.is_empty(),
        "an array that lists its cells is one whole assignment"
    );
    let events = &model.problem.events;
    let frozen = (0..events.root_relation_refresh_roles.len())
        .filter(|&root| {
            events.root_relation_refresh_roles[root] == RootRelationRefreshRole::Frozen
                && events.root_relation_memory_targets[root].is_some()
        })
        .collect::<Vec<_>>();
    assert_eq!(frozen.len(), 4, "{:?}", events.root_relation_refresh_roles);
    assert_eq!(
        model.problem.events.pass_fixed_relation_roots.clone(),
        frozen
    );
    let result = simulate_dae_with_diagnostics(
        &compiled.dae,
        &SimOptions {
            t_end: 1.0,
            dt: Some(0.25),
            max_wall_seconds: Some(30.0),
            ..SimOptions::default()
        },
    )
    .unwrap_or_else(|error| panic!("the cycle resolves: {error:?}"));
    let last = |name: &str| {
        let index = result
            .names
            .iter()
            .position(|candidate| candidate == name)
            .unwrap_or_else(|| panic!("missing `{name}` in {:?}", result.names));
        *result.data[index].last().expect("a sample")
    };
    let (b1, b2) = (last("b1"), last("b2"));
    assert_eq!(b1 + b2, 1.0, "b1 = {b1}, b2 = {b2}");
    assert_eq!((last("m[1]"), last("m[2]")), (b1, b2));
    assert_eq!((last("c1"), last("c2")), (b1, b1));
    assert_eq!((last("c3"), last("c4")), (b2, b2));
}

/// A cycle that runs only through `pre`: `m` flips whenever `pre(m)` does,
/// so it has no solution. Its only changing relation, `c = pre(m) > 0`, is
/// fixed for a pass, so the search has no candidate; the refusal says why and
/// names the relation instead of an empty cycle. (Written inline, as
/// `if pre(m) > 0` under `if x > 0.5`, the relation also reads `x` through
/// its guard and the iteration fails to converge instead.)
const PRE_DRIVEN: &str = r#"
model PreDriven
  Real x(start = 0, fixed = true);
  Integer m(start = 0, fixed = true);
  Boolean c;
equation
  der(x) = 1;
  c = pre(m) > 0;
  m = if x > 0.5 then (if c then 0 else 1) else 0;
end PreDriven;
"#;

#[test]
fn a_cycle_that_runs_only_through_pre_is_refused_naming_its_relations() {
    let compiled = Compiler::new()
        .model("PreDriven")
        .compile_str(PRE_DRIVEN, "PreDriven.mo")
        .expect("the model compiles");
    let model =
        lower_dae_for_simulation(&compiled.dae, &SimOptions::default()).expect("the model lowers");
    let fixed = model.problem.events.pass_fixed_relation_roots.clone();
    assert_eq!(
        fixed.len(),
        1,
        "only pre(m) > 0 is fixed for a pass: {fixed:?}"
    );
    let error = simulate_dae_with_diagnostics(
        &compiled.dae,
        &SimOptions {
            t_end: 1.0,
            dt: Some(0.25),
            max_wall_seconds: Some(30.0),
            ..SimOptions::default()
        },
    )
    .expect_err("m has no consistent value once x > 0.5");
    let message = format!("{error:?}");
    let expected = format!(
        "relations {fixed:?} read only values fixed for a pass, and they keep changing as pre advances"
    );
    assert!(message.contains(&expected), "{message}");
    assert!(!message.contains("relations []"), "{message}");
}
