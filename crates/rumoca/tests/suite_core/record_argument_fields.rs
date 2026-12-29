//! MLS 3.7 §12.6: a record constructor takes its arguments in the order its
//! own record declares its fields (§12.4.1), an inherited field standing at
//! the extends clause (§7.1). A redeclared one stands where the redeclaration
//! is written, as in OpenModelica; the specification names no place. A
//! function reads each field by its name, also when it takes the base record
//! of the value, or a record with the same fields in another order. Swapped
//! fields give a wrong number without a message. OpenModelica gives the same
//! values, except that it refuses a derived record for its base.

use rumoca::Compiler;
use rumoca_sim::{SimOptions, eval_dae_at};

const SOURCE: &str = r#"
package R
  record S Real p; Real T = 2; end S;
  record First Real q; extends S; end First;
  record Preset Real q; extends S(T = 4); end Preset;
  record Between Real a; extends S; Real b; end Between;
  record Base replaceable Real p; Real T; end Base;
  record Again extends Base; redeclare Real p; end Again;
  record Last extends S; Real q; end Last;
  record BaseOne replaceable Real p = 1; Real T; end BaseOne;
  record Early redeclare Real p = 5; extends BaseOne; end Early;
  record Late redeclare Real p = 5; extends Base; end Late;

  function own input First s; output Real y;
  algorithm y := 100 * s.q + 10 * s.p + s.T; end own;
  function moved input Again s; output Real y; algorithm y := 10 * s.p + s.T; end moved;
  function local input Real t; output Real y; protected First r;
  algorithm r := First(7, 1 + t, 3); y := 100 * r.q + 10 * r.p + r.T; end local;
  function make input Real t; output First r; algorithm r := First(7, 1 + t, 3); end make;

  function f input S s; output Real y; algorithm y := 10 * s.p + s.T; end f;
  function g input Base s; output Real y; algorithm y := 10 * s.p + s.T; end g;
  function h input BaseOne s; output Real y; algorithm y := 10 * s.p + s.T; end h;
  function pair input S s[2]; output Real y;
  algorithm y := 1000 * (10 * s[1].p + s[1].T) + 10 * s[2].p + s[2].T; end pair;
  function same input S s; output S r; algorithm r := s; end same;
  function body input Real t; output Real y;
  algorithm y := f(First(7, 1 + t, 2)); end body;
  function branch input Real t; output Real y; protected S r;
  algorithm
    if t < 5 then r := First(7, 1 + t, 2); else r.p := 0; r.T := 0; end if;
    y := 10 * r.p + r.T;
  end branch;

  model Own Real y = own(First(7, 1 + time, 3)); end Own;
  model OwnMixed Real y = own(First(7, T = 3, p = 1 + time)); end OwnMixed;
  model OwnDefault Real y = own(First(7, 1 + time)); end OwnDefault;
  model OwnNamed Real y = own(First(q = 7, p = 1 + time, T = 3)); end OwnNamed;
  model Moved Real y = moved(Again(3, 1 + time)); end Moved;
  model Local Real y = local(time); end Local;
  model Made First s = make(time); Real y = 100 * s.q + 10 * s.p + s.T; end Made;


  record A Real p; end A;
  record B Real T; end B;
  record Two extends A; extends B; end Two;
  record Owt extends B; extends A; end Owt;
  function g1 input A a; output Real y; algorithm y := a.p; end g1;
  function g2 input B b; output Real y; algorithm y := b.T; end g2;
  model FirstOfTwo Real y = g1(Owt(2, 1 + time)); end FirstOfTwo;
  model SecondOfTwo Real y = g2(Two(1 + time, 2)); end SecondOfTwo;
  model Beside "Both records, no positional call"
    First s(q = 7, p = 1 + time, T = 2); S u(p = 3, T = 4); Real y = f(s) + 100 * f(u); end Beside;

  model Same Real y = f(S(1 + time, 2)); end Same;
  model Positional Real y = f(First(7, 1 + time, 2)); end Positional;
  model Named Real y = f(First(q = 7, T = 2, p = 1 + time)); end Named;
  model Constant constant First k = First(7, 1, 2); Real y = f(k) + 10 * time; end Constant;
  model Array Real y = pair({First(7, 1 + time, 2), First(8, 3, 4)}); end Array;
  model Comprehension Real y = pair({First(7, i + time, 2) for i in 1:2}); end Comprehension;
  model Through S r = same(First(7, 1 + time, 2)); Real y = 10 * r.p + r.T; end Through;
  model Body Real y = body(time); end Body;
  model Branch Real y = branch(time); end Branch;

  model Mixed Real y = f(First(7, T = 2, p = 1 + time)); end Mixed;
  model Omitted Real y = f(First(7, 1 + time)); end Omitted;
  model PresetValue Real y = f(Preset(7, 1 + time)); end PresetValue;
  model BothSides Real y = f(Between(7, 1 + time, 2, 8)); end BothSides;
  model Redeclared Real y = g(Again(2, 1 + time)); end Redeclared;
  model LastPos Real y = f(Last(1 + time, 2, 7)); end LastPos;
  model EarlyDefault Real y = h(Early(T = 2 + time)); end EarlyDefault;
  model EarlyPositional Real y = h(Early(6, 2 + time)); end EarlyPositional;
  model LateDefault Real y = g(Late(T = 2 + time)); end LateDefault;
  model EarlyConstant constant Early k = Early(6, 2); Real y = h(k) + 10 * time; end EarlyConstant;

  record Holder First i; Real z; end Holder;
  function held input Holder o; output Real y;
  algorithm y := 1000 * o.i.q + 100 * o.z + 10 * o.i.p + o.i.T; end held;
  model Held Real y = held(Holder(First(7, 1 + time, 2), 3)); end Held;

  package P
    record S Real p; Real T; end S;
    function f input S s; output Real y; algorithm y := 10 * s.p + s.T; end f;
    function two input S s; output Real y; output Real z;
    algorithm y := 10 * s.p + s.T; z := s.T; end two;
    record O S i; Real z; end O;
    function nested input O o; output Real y;
    algorithm y := 100 * o.z + 10 * o.i.p + o.i.T; end nested;
  end P;
  package Turned "The same fields in another order"
    record S Real T; Real p; end S;
    constant S k = S(T = 2, p = 1);
    record O S i; Real z; end O;
    function nested input Real t; output Real y;
    algorithm y := P.nested(O(S(2, 1 + t), 3)); end nested;
    function body input Real t; output Real y; algorithm y := P.f(S(2, 1 + t)); end body;
    function pair input Real t; output Real y; protected Real z;
    algorithm (y, z) := P.two(S(2, 1 + t)); end pair;
    function choice input Real t; output Real y;
    algorithm y := if P.f(S(2, 1)) < 12.5 then 12 + 10 * t else -1; end choice;
    function repeated input Real t; output Real y;
    algorithm y := 0; for i in 1:2 loop y := y + P.f(S(2, 1 + t)); end for; end repeated;
  end Turned;
  model TurnedBody Real y = Turned.body(time); end TurnedBody;
  model TurnedPair Real y = Turned.pair(time); end TurnedPair;
  model TurnedChoice Real y = Turned.choice(time); end TurnedChoice;
  model TurnedLoop Real y = Turned.repeated(time); end TurnedLoop;
  model TurnedNested Real y = Turned.nested(time); end TurnedNested;
  model TurnedConstant Real y = P.f(Turned.k) + 10 * time; end TurnedConstant;
  model TurnedStart Real y(start = P.f(Turned.S(2, 1)), fixed = true); equation der(y) = 0; end TurnedStart;
end R;
"#;

/// `y` of a row at 0 and at 1.
fn values(model: &str) -> [f64; 2] {
    let compiled = Compiler::new()
        .model(&format!("R.{model}"))
        .compile_str(SOURCE, "RecordArgumentFields.mo")
        .unwrap_or_else(|error| panic!("{model} compiles: {error:?}"));
    [0.0, 1.0].map(|time| {
        let report = eval_dae_at(&compiled.dae, &SimOptions::default(), &[], time)
            .unwrap_or_else(|error| panic!("{model} evaluates at {time}: {error}"))
            .report;
        assert!(report.error.is_none(), "{model}: {:?}", report.error);
        report
            .solver_y
            .iter()
            .find(|slot| slot.name == "y")
            .unwrap_or_else(|| panic!("{model} reports y: {:?}", report.solver_y))
            .value
    })
}

fn assert_rows(rows: &[(&str, [f64; 2])]) {
    let measured = rows
        .iter()
        .map(|(model, _)| (*model, values(model)))
        .collect::<Vec<_>>();
    assert_eq!(measured, rows);
}

#[test]
fn a_record_built_by_its_constructor_has_each_value_in_its_own_field() {
    assert_rows(&[
        ("Own", [713.0, 723.0]),
        ("OwnMixed", [713.0, 723.0]),
        ("OwnDefault", [712.0, 722.0]),
        ("OwnNamed", [713.0, 723.0]),
        ("Moved", [13.0, 23.0]),
        ("Local", [713.0, 723.0]),
        ("Made", [713.0, 723.0]),
        ("Held", [7312.0, 7322.0]),
    ]);
}

#[test]
fn a_record_with_the_same_fields_in_another_order_keeps_them() {
    assert_rows(&[
        ("TurnedBody", [12.0, 22.0]),
        ("TurnedPair", [12.0, 22.0]),
        ("TurnedChoice", [12.0, 22.0]),
        ("TurnedLoop", [24.0, 44.0]),
        ("TurnedNested", [312.0, 322.0]),
        ("TurnedConstant", [12.0, 22.0]),
        ("TurnedStart", [12.0, 12.0]),
    ]);
}

#[test]
fn a_derived_record_passed_for_its_base_keeps_its_fields() {
    assert_rows(&[
        ("Same", [12.0, 22.0]),
        ("Positional", [12.0, 22.0]),
        ("Named", [12.0, 22.0]),
        ("Constant", [12.0, 22.0]),
        ("Array", [12034.0, 22034.0]),
        ("Comprehension", [12022.0, 22032.0]),
        ("Through", [12.0, 22.0]),
        ("Body", [12.0, 22.0]),
        ("Branch", [12.0, 22.0]),
        ("LastPos", [12.0, 22.0]),
    ]);
}

#[test]
fn an_inherited_field_keeps_its_place_in_each_record() {
    assert_rows(&[
        ("FirstOfTwo", [1.0, 2.0]),
        ("SecondOfTwo", [2.0, 2.0]),
        ("Beside", [3412.0, 3422.0]),
    ]);
}

#[test]
fn a_derived_record_passed_for_its_base_uses_its_own_order_and_defaults() {
    assert_rows(&[
        ("Mixed", [12.0, 22.0]),
        ("Omitted", [12.0, 22.0]),
        ("PresetValue", [14.0, 24.0]),
        ("BothSides", [12.0, 22.0]),
        ("Redeclared", [12.0, 22.0]),
    ]);
}

/// A `redeclare` element written before the extends clause keeps its place
/// and its declaration: the replaceable element it replaces, met afterwards
/// at the extends clause, neither moves it nor takes its default back.
#[test]
fn a_field_redeclared_before_its_extends_clause_keeps_its_declaration() {
    assert_rows(&[
        ("EarlyDefault", [52.0, 53.0]),
        ("EarlyPositional", [62.0, 63.0]),
        ("LateDefault", [52.0, 53.0]),
        ("EarlyConstant", [62.0, 72.0]),
    ]);
}
