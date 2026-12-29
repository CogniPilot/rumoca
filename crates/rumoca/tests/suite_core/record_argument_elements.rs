//! MLS §12.4.1: "The type of each argument must agree with the type of the
//! corresponding parameter, except where the standard type coercion, §10.6.13,
//! can be used to make the types agree." By §6.2 the type of a record is its
//! interface, its elements (a record has no protected ones, §4.7): a record
//! of another class with the same named elements of agreeing types is an
//! argument of that type (compare §6.7, "the same named elements"), whatever
//! its base classes. Its elements pass by name, not by position, at every
//! level of a nested record, also from a call, a conditional or an array.
//! A record with fewer, more or other elements, or an element of another type
//! or size, is refused at the argument, as before.

use rumoca::Compiler;
use rumoca_sim::{SimOptions, eval_dae_at};

const SOURCE: &str = r#"
package Water
  record State
    Real p;
    Real T;
  end State;
  record Outer
    State i;
    Real z;
  end Outer;
  function weigh "Pressure and temperature weighted apart, so a swap shows"
    input State state;
    output Real w;
  algorithm
    w := 1000 * state.p + state.T;
  end weigh;
  function lift
    input Outer o;
    output Real w;
  algorithm
    w := 10000 * o.z + 1000 * o.i.p + o.i.T;
  end lift;
  function make
    input Real t;
    output State s;
  algorithm
    s := State(p = 3 + t, T = 7);
  end make;
  function pair
    input State s[2];
    output Real w;
  algorithm
    w := 1000 * s[1].p + s[1].T + 100000 * s[2].p;
  end pair;
end Water;
package Steam
  record State "The elements of Water.State in another order, no common base"
    Real T;
    Real p;
  end State;
  record Outer "Water.Outer's elements in another order, its inner record Steam's"
    Real z;
    State i;
  end Outer;
  function make
    extends Gen;
  algorithm
    s := State(T = 7, p = 3 + t);
  end make;
  partial function Gen "The type of make, for a functional input"
    input Real t;
    output State s;
  end Gen;
  function use "Passes what its functional input returns on to Water.weigh"
    input Gen g;
    input Real t;
    output Real w;
  algorithm
    w := Water.weigh(g(t));
  end use;
  record Wider "One element more than Water.State"
    Real p;
    Real T;
    Real d;
  end Wider;
  record Narrower "One element fewer than Water.State"
    Real p;
  end Narrower;
  record Flagged "T is a Boolean here"
    Real p;
    Boolean T;
  end Flagged;
  record Counted "T is an Integer here"
    Real p;
    Integer T;
  end Counted;
  record Sized "T has two elements here"
    Real p;
    Real T[2];
  end Sized;
  record FlaggedInner
    Real T;
    Boolean p;
  end FlaggedInner;
  record FlaggedOuter "The inner record's p is a Boolean"
    Real z;
    FlaggedInner i;
  end FlaggedOuter;
end Steam;
model Passed
  Steam.State s(T = 7, p = 3 + time);
  Real w = Water.weigh(s);
end Passed;
model Built
  Real w = Water.weigh(Steam.State(7, 3 + time));
end Built;
model Chosen
  Steam.State s1(T = 7, p = 3);
  Steam.State s2(T = 8, p = 4);
  Real w = Water.weigh(if time > 0.5 then s1 else s2);
end Chosen;
model Result
  Real w = Water.weigh(Steam.make(time));
end Result;
model ResultSame "The same call with a function result of the parameter's own class"
  Real w = Water.weigh(Water.make(time));
end ResultSame;
model CallChosen
  Steam.State s2(T = 8, p = 4);
  Real w = Water.weigh(if time > 0.5 then Steam.make(time) else s2);
end CallChosen;
model CallArray
  Steam.State s(T = 8, p = 4);
  Real w = Water.pair({Steam.make(time), s});
end CallArray;
model CallComprehension
  Real w = Water.pair({Steam.make(time + k) for k in 1:2});
end CallComprehension;
model Functional
  Real w = Steam.use(function Steam.make(), time);
end Functional;
model Nested
  Steam.Outer o(z = 2, i(T = 7, p = 3 + time));
  Real w = Water.lift(o);
end Nested;
model Array
  Steam.State a[2] = {Steam.State(T = 7, p = 3 + time), Steam.State(T = 8, p = 4)};
  Real w = Water.pair(a);
end Array;
model Wider
  Steam.Wider s(p = 3, T = 7, d = 1);
  Real w = Water.weigh(s);
end Wider;
model Narrower
  Steam.Narrower s(p = 3);
  Real w = Water.weigh(s);
end Narrower;
model Flagged
  Steam.Flagged s(p = 3, T = true);
  Real w = Water.weigh(s);
end Flagged;
model Counted
  Steam.Counted s(p = 3, T = 7);
  Real w = Water.weigh(s);
end Counted;
model Sized
  Steam.Sized s(p = 3, T = {7, 8});
  Real w = Water.weigh(s);
end Sized;
model NestedMismatch
  Steam.FlaggedOuter o(z = 2, i(T = 7, p = true));
  Real w = Water.lift(o);
end NestedMismatch;
"#;

/// `w` of a row at 0 and at 1.
fn values(model: &str) -> [f64; 2] {
    let compiled = Compiler::new()
        .model(model)
        .compile_str(SOURCE, "RecordArgumentElements.mo")
        .unwrap_or_else(|error| panic!("{model} compiles: {error:?}"));
    [0.0, 1.0].map(|time| {
        let report = eval_dae_at(&compiled.dae, &SimOptions::default(), &[], time)
            .unwrap_or_else(|error| panic!("{model} evaluates at {time}: {error}"))
            .report;
        assert!(report.error.is_none(), "{model}: {:?}", report.error);
        report
            .solver_y
            .iter()
            .find(|slot| slot.name == "w")
            .unwrap_or_else(|| panic!("{model} reports w: {:?}", report.solver_y))
            .value
    })
}

/// The refusal of `model`: a type mismatch (ET002) at the call on its last line.
fn assert_refused_at_the_call(model: &str) {
    let error = Compiler::new()
        .model(model)
        .compile_str(SOURCE, "RecordArgumentElements.mo")
        .expect_err("a record whose elements do not agree is refused");
    let rendered = format!("{error:?}");
    assert!(rendered.contains("ET002"), "{model}: {rendered}");
    let start = SOURCE
        .find(&format!("model {model}\n"))
        .unwrap_or_else(|| panic!("model {model}"));
    let call = start + SOURCE[start..].find("Real w = ").expect("the call");
    let line = SOURCE[..call].lines().count();
    assert!(
        rendered.contains(&format!("RecordArgumentElements.mo:{line}:")),
        "{model}: the refusal points at the call on line {line}: {rendered}"
    );
}

/// `p` and `T` reach `weigh` by name whatever the order `Steam.State` declares
/// them in: 1000 * p + T with p = 3 + time and T = 7.
#[test]
fn a_record_with_the_same_elements_in_another_order_passes_them_by_name() {
    assert_eq!(values("Passed"), [3007.0, 4007.0]);
}

#[test]
fn a_constructed_record_of_another_class_passes_its_elements_by_name() {
    assert_eq!(values("Built"), [3007.0, 4007.0]);
}

#[test]
fn a_function_result_of_another_class_passes_its_elements_by_name() {
    assert_eq!(values("ResultSame"), [3007.0, 4007.0]);
    assert_eq!(values("Result"), [3007.0, 4007.0]);
}

/// A call among other values passes by name too: inside `if` (s2 before the
/// switch, make(1) = (7, 4) after it), as an element of an array (3007 +
/// 100000 * 4), and in a comprehension (make(t + 1), make(t + 2)).
#[test]
fn a_call_result_among_other_values_passes_its_elements_by_name() {
    let rows = ["CallChosen", "CallArray", "CallComprehension"].map(values);
    assert_eq!(
        rows,
        [[4008.0, 4007.0], [403007.0, 404007.0], [504007.0, 605007.0],]
    );
}

/// What a functional input returns passes by name as well.
#[test]
fn a_functional_input_result_of_another_class_passes_its_elements_by_name() {
    assert_eq!(values("Functional"), [3007.0, 4007.0]);
}

/// The chosen record passes by name as well: s2 (8, 4) before the switch,
/// s1 (7, 3) after it.
#[test]
fn a_chosen_record_of_another_class_passes_its_elements_by_name() {
    assert_eq!(values("Chosen"), [4008.0, 3007.0]);
}

/// Every level passes by name: z = 2, and the inner record's p and T.
#[test]
fn a_nested_record_of_another_class_passes_every_level_by_name() {
    assert_eq!(values("Nested"), [23007.0, 24007.0]);
}

/// Each element of the array passes its fields by name: 3007 + 100000 * 4.
#[test]
fn an_array_of_records_of_another_class_passes_each_element_by_name() {
    assert_eq!(values("Array"), [403007.0, 404007.0]);
}

#[test]
fn a_record_with_an_element_more_is_refused() {
    assert_refused_at_the_call("Wider");
}

#[test]
fn a_record_with_an_element_fewer_is_refused() {
    assert_refused_at_the_call("Narrower");
}

#[test]
fn a_record_whose_element_has_another_type_is_refused() {
    assert_refused_at_the_call("Flagged");
    assert_refused_at_the_call("Counted");
}

#[test]
fn a_record_whose_element_has_another_size_is_refused() {
    assert_refused_at_the_call("Sized");
}

#[test]
fn a_nested_record_whose_inner_element_has_another_type_is_refused() {
    assert_refused_at_the_call("NestedMismatch");
}
