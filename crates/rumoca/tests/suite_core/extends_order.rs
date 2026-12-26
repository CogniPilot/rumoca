//! MLS 3.7 §7.1: an extends clause is replaced by its base's elements, in
//! which the base's own extends clauses are already expanded in place. A
//! class's components therefore come in inheritance order however deep the
//! chain is, and a record constructor (§12.6) takes them as inputs in that
//! order. Expected values are OpenModelica's for the same source.

use rumoca::Compiler;
use rumoca_core::{Expression, Literal};

const SOURCE: &str = r#"
package EO
  record Base0
    Real a;
    Real c;
  end Base0;
  record Ext
    extends Base0;
    Real d = 7;
  end Ext;
  record E2
    extends Ext;
  end E2;
  record L1
    extends Base0;
    Real m = 1;
  end L1;
  record L2
    extends L1;
    Real m = 1;
    Real e = 9;
  end L2;
  model TwoLevel
    parameter E2 r = E2(1, 2, 3);
  end TwoLevel;
  model Alias
    replaceable record R = Ext constrainedby Base0;
    parameter R r = R(1, 2, 3);
  end Alias;
  model ThreeLevel
    parameter L2 r = L2(1, 2, 3, 4);
  end ThreeLevel;
  record Bc
    Real c;
  end Bc;
  record Mid
    Real a;
    extends Bc;
    Real b;
  end Mid;
  record Top
    extends Mid;
  end Top;
  model MidPos
    parameter Mid r = Mid(1, 2, 3);
  end MidPos;
  model TopPos
    parameter Top r = Top(1, 2, 3);
  end TopPos;
end EO;
"#;

/// Adversarial cases, each checked against OpenModelica: an own element between
/// two extends, a diamond, multi-declarations around an extends, an inherited
/// name declared again, a short class with a modifier, and a model's
/// component order.
const ADVERSARIAL: &str = r#"
package ADV
  record B1
    Real p;
    Real q;
  end B1;
  record B2
    Real s;
  end B2;
  record A0
    Real z;
  end A0;
  record DA
    extends A0;
    Real u;
  end DA;
  record DB
    extends A0;
    Real v;
  end DB;
  // own element between two extends
  record Sand
    extends B1;
    Real x;
    extends B2;
  end Sand;
  // diamond: A0.z reached twice
  record Dia
    extends DA;
    extends DB;
  end Dia;
  // multi-declaration around an extends
  record Multi
    Real a, b;
    extends B2;
    Real c, d;
  end Multi;
  // own element first, then extends, then the inherited name declared again
  record Again
    Real w;
    extends B1;
    Real p;
  end Again;
  // short class with modifier of an interleaved record
  record Mid
    Real a;
    extends B2;
    Real b;
  end Mid;
  record MidS = Mid(b = 5);
  model MSand  parameter Sand r = Sand(1, 2, 3, 4); end MSand;
  model MDia   parameter Dia r = Dia(1, 2, 3); end MDia;
  model MMulti parameter Multi r = Multi(1, 2, 3, 4, 5); end MMulti;
  model MAgain parameter Again r = Again(1, 2, 3); end MAgain;
  model MMidS  parameter MidS r = MidS(1, 2); end MMidS;
  // component instance order (not a constructor): model with interleaved extends
  model PM
    Real a = 1;
  end PM;
  model QM
    Real k = 2;
    extends PM;
    Real m = 3;
  end QM;
  model MComp
    QM qm;
  end MComp;
end ADV;
"#;

/// Names met again, each checked against OpenModelica: the first place wins.
const DUPLICATES: &str = r#"
package DUP
  record HasM
    Real a;
    Real m;
  end HasM;
  // own name declared before the extends clause that also brings it
  record OwnFirst
    Real m;
    Real r;
    extends HasM;
  end OwnFirst;
  record L1
    Real a;
    Real m;
    Real c;
  end L1;
  // a base inheriting a name and then declaring it again
  record X
    extends L1;
    Real m;
  end X;
  record Y
    extends X;
  end Y;
  // a base declaring a name before the clause that brings it, one level down
  record Z
    extends OwnFirst;
  end Z;
  model MOwnFirst parameter OwnFirst r = OwnFirst(1, 2, 3); end MOwnFirst;
  model MY parameter Y r = Y(1, 2, 3); end MY;
  model MZ parameter Z r = Z(1, 2, 3); end MZ;
end DUP;
"#;

/// Redeclare elements against plain repeats (omc/RD.mo, omc/omc.out): a
/// `redeclare` element takes its own place; a plain repeat or a redeclare in an
/// extends modifier keeps the earlier one.
const REDECLARES: &str = r#"
package RD
  record RB
    replaceable Real x;
    Real y;
  end RB;
  // redeclare after the extends (record)
  record After
    Real a;
    extends RB;
    redeclare Real x;
  end After;
  model MAfter parameter After r = After(1, 2, 3); end MAfter;
  // one level down
  record Down
    extends After;
  end Down;
  model MDown parameter Down r = Down(1, 2, 3); end MDown;
  // one level down, with an own component after
  record Down2
    extends After;
    Real z;
  end Down2;
  model MDown2 parameter Down2 r = Down2(1, 2, 3, 4); end MDown2;
  // redeclare in the extends modifier (not an element)
  record InMod
    Real a;
    extends RB(redeclare Real x);
    Real b;
  end InMod;
  model MInMod parameter InMod r = InMod(1, 2, 3, 4); end MInMod;
  // redeclare after, with an own element between
  record Mid
    extends RB;
    Real m;
    redeclare Real x;
  end Mid;
  model MMid parameter Mid r = Mid(1, 2, 3); end MMid;
  // plain repeat after (no redeclare) keeps the earlier place (control)
  record RC
    Real x;
    Real y;
  end RC;
  record Plain
    Real a;
    extends RC;
    Real x;
  end Plain;
  model MPlain parameter Plain r = Plain(1, 2, 3); end MPlain;
  // model components, flat order
  model PinM
    Real v = 1;
  end PinM;
  model PinN
    Real v = 2;
  end PinN;
  model PB
    replaceable PinM p;
    PinM q;
  end PB;
  model PAfter
    PinM a;
    extends PB;
    redeclare PinN p;
  end PAfter;
  // redeclare of the first of two replaceables, in a base two levels up
  record RB2
    replaceable Real x;
    replaceable Real y;
    Real w;
  end RB2;
  record Two
    extends RB2;
    redeclare Real y;
    redeclare Real x;
  end Two;
  model MTwo parameter Two r = Two(1, 2, 3); end MTwo;
end RD;
"#;

/// The flat model's `prefix*` fields, in declaration order, with their values.
fn fields_of(source: &str, model: &str, prefix: &str) -> Vec<(String, f64)> {
    let flat = Compiler::new()
        .model(model)
        .compile_str_flat(source, "extends_order.mo")
        .unwrap_or_else(|error| panic!("{model}: {error:#}"));
    flat.variables
        .iter()
        .filter(|(name, _)| name.as_str().starts_with(prefix))
        .map(|(name, variable)| {
            let value = match variable.binding.as_ref() {
                Some(Expression::Literal {
                    value: Literal::Integer(value),
                    ..
                }) => *value as f64,
                Some(Expression::Literal {
                    value: Literal::Real(value),
                    ..
                }) => *value,
                other => panic!("{model}: `{name}` is bound to {other:?}"),
            };
            (name.as_str().to_string(), value)
        })
        .collect()
}

fn expect_in(source: &str, model: &str, prefix: &str, expected: &[(&str, f64)]) {
    let expected: Vec<(String, f64)> = expected
        .iter()
        .map(|(name, value)| (name.to_string(), *value))
        .collect();
    assert_eq!(fields_of(source, model, prefix), expected, "{model}");
}

fn expect(model: &str, expected: &[(&str, f64)]) {
    expect_in(SOURCE, model, "r.", expected);
}

/// `E2 extends Ext extends Base0`: Base0's `a`, `c` come before Ext's `d`.
#[test]
fn a_two_level_extends_chain_declares_the_grandparent_first() {
    expect("EO.TwoLevel", &[("r.a", 1.0), ("r.c", 2.0), ("r.d", 3.0)]);
}

/// A replaceable short-class alias of a two-level record binds the same way.
#[test]
fn a_replaceable_alias_of_a_two_level_record_binds_in_inheritance_order() {
    expect("EO.Alias", &[("r.a", 1.0), ("r.c", 2.0), ("r.d", 3.0)]);
}

/// `L2` declares `m` again (identically, MLS §5.6): it keeps the place it
/// inherits from `L1`, ahead of `L2`'s own `e`.
#[test]
fn a_component_declared_again_keeps_its_inherited_place() {
    expect(
        "EO.ThreeLevel",
        &[("r.a", 1.0), ("r.c", 2.0), ("r.m", 3.0), ("r.e", 4.0)],
    );
}

/// `Mid` declares `a`, then `extends Bc` (giving `c`), then `b`: the extends
/// clause is expanded where it stands, so `c` sits between `a` and `b`.
#[test]
fn an_extends_clause_between_own_elements_is_expanded_where_it_stands() {
    expect("EO.MidPos", &[("r.a", 1.0), ("r.c", 2.0), ("r.b", 3.0)]);
}

/// `Top extends Mid` keeps `Mid`'s own order, the extends inside it included.
#[test]
fn a_base_keeps_its_own_in_place_order_when_extended() {
    expect("EO.TopPos", &[("r.a", 1.0), ("r.c", 2.0), ("r.b", 3.0)]);
}

/// `Sand` writes `extends B1`, then `x`, then `extends B2`.
#[test]
fn an_own_element_between_two_extends_clauses_stays_between_them() {
    let fields = [("r.p", 1.0), ("r.q", 2.0), ("r.x", 3.0), ("r.s", 4.0)];
    expect_in(ADVERSARIAL, "ADV.MSand", "r.", &fields);
}

/// `Dia` reaches `A0.z` through both `DA` and `DB`: it keeps its first place.
#[test]
fn a_diamond_keeps_the_shared_element_where_it_first_stands() {
    expect_in(
        ADVERSARIAL,
        "ADV.MDia",
        "r.",
        &[("r.z", 1.0), ("r.u", 2.0), ("r.v", 3.0)],
    );
}

/// `Multi` declares `a, b`, extends `B2`, then declares `c, d`.
#[test]
fn multi_declarations_around_an_extends_keep_their_places() {
    let fields = [
        ("r.a", 1.0),
        ("r.b", 2.0),
        ("r.s", 3.0),
        ("r.c", 4.0),
        ("r.d", 5.0),
    ];
    expect_in(ADVERSARIAL, "ADV.MMulti", "r.", &fields);
}

/// `Again` declares `w`, extends `B1`, then declares `p` again: `p` keeps
/// the place `B1` gives it.
#[test]
fn an_inherited_name_declared_again_keeps_its_inherited_place() {
    expect_in(
        ADVERSARIAL,
        "ADV.MAgain",
        "r.",
        &[("r.w", 1.0), ("r.p", 2.0), ("r.q", 3.0)],
    );
}

/// `MidS = Mid(b = 5)`: a short class keeps its base's in-place order, and the
/// modified `b` is no constructor input left to the positional arguments.
#[test]
fn a_short_class_with_a_modifier_keeps_its_bases_order() {
    expect_in(
        ADVERSARIAL,
        "ADV.MMidS",
        "r.",
        &[("r.a", 1.0), ("r.s", 2.0), ("r.b", 5.0)],
    );
}

/// `QM` declares `k`, extends `PM` (giving `a`), then declares `m`: a model's
/// components follow the same order.
#[test]
fn a_models_components_follow_where_its_extends_clause_stands() {
    expect_in(
        ADVERSARIAL,
        "ADV.MComp",
        "qm.",
        &[("qm.k", 2.0), ("qm.a", 1.0), ("qm.m", 3.0)],
    );
}

/// `OwnFirst` declares `m` before `extends HasM`, which brings `m` again:
/// `m` keeps its own, earlier place (as `DiodeBridge2mPulse` declares `m`).
#[test]
fn an_own_element_declared_before_an_extends_bringing_it_keeps_its_place() {
    expect_in(
        DUPLICATES,
        "DUP.MOwnFirst",
        "r.",
        &[("r.m", 1.0), ("r.r", 2.0), ("r.a", 3.0)],
    );
}

/// `X` extends `L1` (`a, m, c`) and declares `m` again: one level down, `m`
/// keeps the place `L1` gives it.
#[test]
fn a_base_declaring_an_inherited_name_again_keeps_its_inherited_place() {
    expect_in(
        DUPLICATES,
        "DUP.MY",
        "r.",
        &[("r.a", 1.0), ("r.m", 2.0), ("r.c", 3.0)],
    );
}

/// `Z` extends `OwnFirst`: one level down, `m` keeps its own, earlier place.
#[test]
fn a_base_declaring_a_name_before_the_extends_bringing_it_keeps_its_place() {
    expect_in(
        DUPLICATES,
        "DUP.MZ",
        "r.",
        &[("r.m", 1.0), ("r.r", 2.0), ("r.a", 3.0)],
    );
}

/// `After` declares `a`, extends `RB` (`x`, `y`), then `redeclare Real x`:
/// the redeclare element stands where it is written, after `y`.
#[test]
fn a_redeclare_element_after_its_extends_takes_its_own_place() {
    expect_in(
        REDECLARES,
        "RD.MAfter",
        "r.",
        &[("r.a", 1.0), ("r.y", 2.0), ("r.x", 3.0)],
    );
}

/// `Down` extends `After`: one level down, `x` keeps the place `After`'s
/// redeclare gives it.
#[test]
fn a_bases_redeclare_element_keeps_its_own_place_one_level_down() {
    expect_in(
        REDECLARES,
        "RD.MDown",
        "r.",
        &[("r.a", 1.0), ("r.y", 2.0), ("r.x", 3.0)],
    );
    expect_in(
        REDECLARES,
        "RD.MDown2",
        "r.",
        &[("r.a", 1.0), ("r.y", 2.0), ("r.x", 3.0), ("r.z", 4.0)],
    );
}

/// `extends RB(redeclare Real x)`: a redeclare in the extends modifier is no
/// element of the class, so `x` keeps the place `RB` gives it.
#[test]
fn a_redeclare_in_an_extends_modifier_keeps_the_inherited_place() {
    expect_in(
        REDECLARES,
        "RD.MInMod",
        "r.",
        &[("r.a", 1.0), ("r.x", 2.0), ("r.y", 3.0), ("r.b", 4.0)],
    );
}

/// An own element between the extends and the redeclare: `x` follows it.
#[test]
fn a_redeclare_element_follows_the_own_elements_before_it() {
    expect_in(
        REDECLARES,
        "RD.MMid",
        "r.",
        &[("r.y", 1.0), ("r.m", 2.0), ("r.x", 3.0)],
    );
}

/// A plain repeat (no `redeclare`) after the extends keeps the earlier place.
#[test]
fn a_plain_repeat_after_its_extends_keeps_the_inherited_place() {
    expect_in(
        REDECLARES,
        "RD.MPlain",
        "r.",
        &[("r.a", 1.0), ("r.x", 2.0), ("r.y", 3.0)],
    );
}

/// Model components: `redeclare PinN p` after `extends PB` comes after `q`.
#[test]
fn a_models_redeclared_component_takes_its_own_place() {
    expect_in(
        REDECLARES,
        "RD.PAfter",
        "",
        &[("a.v", 1.0), ("q.v", 1.0), ("p.v", 2.0)],
    );
}

/// Two redeclare elements stand in the order they are written.
#[test]
fn redeclare_elements_stand_in_the_order_written() {
    expect_in(
        REDECLARES,
        "RD.MTwo",
        "r.",
        &[("r.w", 1.0), ("r.y", 2.0), ("r.x", 3.0)],
    );
}

/// `Two2` extends `A1`, which redeclares its base's replaceable `x`, and then
/// `RB2`, which inherits a different replaceable `x`.
const A_REDECLARE_FROM_AN_EARLIER_CLAUSE: &str = r#"
package RX
  record RA
    replaceable Real x = 1;
    Real a;
  end RA;
  record A1
    extends RA;
    redeclare Real x = 2;
  end A1;
  record RB
    replaceable Real x = 3;
    Real b;
  end RB;
  record RB2
    extends RB;
    Real b2;
  end RB2;
  record Two2
    extends A1;
    extends RB2;
  end Two2;
  model MTwo2
    parameter Two2 r(a = 1, b = 2, b2 = 3);
  end MTwo2;
end RX;
"#;

/// A redeclare element excuses a replaceable element of its name only where
/// that name stands in the class's own segment. One that came through an
/// earlier extends clause does not excuse a different inherited element from
/// a later clause (MLS 3.7 §5.6.1.4).
#[test]
fn a_redeclare_from_an_earlier_clause_does_not_excuse_a_later_bases_element() {
    let refusal = match Compiler::new()
        .model("RX.MTwo2")
        .compile_str_flat(A_REDECLARE_FROM_AN_EARLIER_CLAUSE, "extends_order.mo")
    {
        Ok(_) => panic!("two different inherited elements named `x` must be refused"),
        Err(error) => format!("{error:?}"),
    };
    assert!(
        refusal.contains("conflicting definitions of `x`"),
        "{refusal}"
    );
}

const TWIN_PACKAGE: &str = r#"
model TwinAlias
  package P
    constant Real k=2;
    type T=Real;
  end P;
  partial model Parent
    replaceable package D=P "used" annotation(choicesAllMatching=true);
  end Parent;
  partial model A
    extends Parent;
  end A;
  partial model B
    replaceable package D=P "used";
  end B;
  model Both
    extends A;
    extends B;
    D.T y=D.k*time;
  end Both;
  Both one;
end TwinAlias;
"#;

#[test]
fn a_redeclaration_menu_preserves_the_shared_inherited_package() {
    let compiled = Compiler::new()
        .model("TwinAlias")
        .compile_str(TWIN_PACKAGE, "TwinAlias.mo")
        .expect("both aliases select the same package");
    let options = rumoca_sim::SimOptions {
        t_end: 1.0,
        ..Default::default()
    };
    let result = rumoca_sim::simulate_dae_with_diagnostics(&compiled.dae, &options).unwrap();
    let column = result
        .names
        .iter()
        .position(|name| name == "one.y")
        .unwrap();
    for (time, value) in result.times.iter().zip(&result.data[column]) {
        assert!((value - 2.0 * time).abs() < 1e-10);
    }
}

#[test]
fn the_same_menu_does_not_reconcile_distinct_inherited_packages() {
    let source = TWIN_PACKAGE
        .replace(
            "  partial model Parent",
            "  package Q extends P(k=3); end Q;\n  partial model Parent",
        )
        .replace("package D=P \"used\";", "package D=Q \"used\";");
    let error = Compiler::new()
        .model("TwinAlias")
        .compile_str(&source, "TwinAlias.mo")
        .expect_err("the declarations select distinct packages");
    assert!(error.to_string().contains("D.T"), "{error}");
}
