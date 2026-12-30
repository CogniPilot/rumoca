//! A replacement written with modifiers (MLS 3.7 §7.3), used where it is
//! written or handed on with `redeclare ... = M`, written in a component
//! modifier or an extends clause, for packages, functions and models. Every
//! row is the value OpenModelica 1.28 computes.

use rumoca_core::{Expression, Literal, VarName, WithoutCallResults};
use rumoca_ir_ast as ast;
use rumoca_ir_flat as flat;

const PACKAGES: &str = r#"
package Fwd
  package P constant Real c = 10; end P;
  model Inner replaceable package M = P; constant Real value = 99; Real y = M.c; end Inner;
  model Mid replaceable package M = P; Inner i(redeclare package M = M); Real ym = M.c; end Mid;
  model Top replaceable package M = P; Mid m(redeclare package M = M); Real yt = M.c; end Top;
  model MidE extends Inner; end MidE;
  model MidX replaceable package M = P; extends Inner2(redeclare package N = M); end MidX;
  model Inner2 replaceable package N = P; Real y = N.c; end Inner2;

  model T1_Direct       Inner i(redeclare package M = P(c = 30)); end T1_Direct;
  model T2_InlineThenForward Mid m(redeclare package M = P(c = 30)); end T2_InlineThenForward;
  model T3_OwnDefForward package Mine = P(c = 30); Inner i(redeclare package M = Mine); end T3_OwnDefForward;
  model T5_OwnDefTwoHops package Mine = P(c = 30); Mid m(redeclare package M = Mine); end T5_OwnDefTwoHops;
  model T6_ReplOwnDefTwoHops replaceable package Mine = P(c = 30); Mid m(redeclare package M = Mine); end T6_ReplOwnDefTwoHops;
  model T7_ThreeHops package Mine = P(c = 30); Top t(redeclare package M = Mine); end T7_ThreeHops;
  model T8_InlineThreeHops Top t(redeclare package M = P(c = 30)); end T8_InlineThreeHops;
  model T9_ExtendsInline extends Mid(redeclare package M = P(c = 30)); end T9_ExtendsInline;
  model TA_ExtendsOwnDef package Mine = P(c = 30); extends Mid(redeclare package M = Mine); end TA_ExtendsOwnDef;
  model TB_InheritedComp MidE i(redeclare package M = P(c = 30)); end TB_InheritedComp;
  model TC_ForwardByExtends MidX m(redeclare package M = P(c = 30)); end TC_ForwardByExtends;
  package Q = P(c = 30);
  model TD_GlobalAlias Mid m(redeclare package M = Q); end TD_GlobalAlias;
  package R extends P(c = 30); end R;
  model TE_GlobalExtends Mid m(redeclare package M = R); end TE_GlobalExtends;
  model Relay
    replaceable package Data = P;
    Real c = Data.c;
    Inner through(redeclare package M = Data);
    Inner other(redeclare package M = P);
  end Relay;
  model Inherited
    extends Relay(redeclare replaceable package Data = P(c = 30) constrainedby P);
  end Inherited;
  model Twice extends Inherited; end Twice;
  model Independent
    Twice kept;
    Twice changed(redeclare package Data = P(c = 12));
    Twice reset(redeclare package Data = P);
    Relay plain;
  end Independent;
  model Local
    constant Real value = 30;
    extends Relay(redeclare package Data = P(c = value));
  end Local;
  model Scoped
    constant Real value = 10;
    Local a;
    Local b(value = 15);
    Relay d(redeclare package Data = P(c = value));
  end Scoped;
end Fwd;
"#;

const FUNCTIONS_AND_MODELS: &str = r#"
package Fwd2
  function f input Real u; input Real g = 1; output Real v; algorithm v := g*u; end f;
  model InnerF replaceable function ff = f; Real y = ff(time); end InnerF;
  model MidF replaceable function ff = f; InnerF i(redeclare function ff = ff); Real ym = ff(time); end MidF;
  model HT parameter Real k = 1; Real q = k; end HT;
  model Vessel replaceable model H = HT; H h; end Vessel;
  model Wrapper replaceable model H = HT; Vessel v(redeclare model H = H); end Wrapper;

  model U1_FuncDirect        InnerF i(redeclare function ff = f(g = 30)); end U1_FuncDirect;
  model U2_FuncForward       MidF m(redeclare function ff = f(g = 30)); end U2_FuncForward;
  model U3_FuncExtends       extends InnerF(redeclare function ff = f(g = 30)); end U3_FuncExtends;
  model U4_FuncExtendsRepl   extends InnerF(redeclare replaceable function ff = f(g = 30)); end U4_FuncExtendsRepl;
  model U5_FuncExtendsForward extends MidF(redeclare function ff = f(g = 30)); end U5_FuncExtendsForward;
  model V1_ModelDirect       Vessel v(redeclare model H = HT(k = 30)); end V1_ModelDirect;
  model V2_ModelForward      Wrapper w(redeclare model H = HT(k = 30)); end V2_ModelForward;
  model V3_ModelExtends      extends Vessel(redeclare model H = HT(k = 30)); end V3_ModelExtends;
  model V4_ModelExtendsForward extends Wrapper(redeclare model H = HT(k = 30)); end V4_ModelExtendsForward;
end Fwd2;
"#;

fn flatten(source: &str, model: &str) -> flat::Model {
    let name = "forwarded_replacements.mo";
    let stored = rumoca_phase_parse::parse_to_ast(source, name).expect("source parses");
    let mut tree = ast::ClassTree::from_parsed(stored);
    tree.source_map.add(name, source);
    let resolved =
        rumoca_phase_resolve::resolve(ast::ParsedTree::new(tree)).expect("source resolves");
    let mut instanced =
        rumoca_phase_instantiate::instantiate(resolved, model).expect("source instantiates");
    rumoca_phase_typecheck::typecheck_instanced(&instanced.tree, &mut instanced.overlay, model)
        .expect("source typechecks");
    rumoca_phase_flatten::flatten_ref(&instanced.tree, &instanced.overlay, model)
        .unwrap_or_else(|error| panic!("{model} flattens: {error}"))
}

/// The numeric constants the binding of `variable` reads.
fn binding_constants(flat: &flat::Model, variable: &str) -> Option<Vec<f64>> {
    let binding = flat
        .variables
        .get(&VarName::new(variable))?
        .binding
        .as_ref()?;
    let mut found = Vec::new();
    let _ = binding.contains_subexpression(&WithoutCallResults, |node| {
        match node {
            Expression::Literal {
                value: Literal::Real(value),
                ..
            } => found.push(*value),
            Expression::Literal {
                value: Literal::Integer(value),
                ..
            } => found.push(*value as f64),
            _ => {}
        }
        false
    });
    Some(found)
}

fn check(source: &str, rows: &[(&str, &[&str])], wrong: &mut Vec<String>) {
    for (model, variables) in rows {
        let flat = flatten(source, model);
        for variable in *variables {
            let found = binding_constants(&flat, variable);
            if found.as_deref() != Some(&[30.0][..]) {
                wrong.push(format!("{model}: {variable} reads {found:?}, expected 30"));
            }
        }
    }
}

#[test]
fn a_replacement_with_modifiers_keeps_them_where_used_and_handed_on() {
    let mut wrong = Vec::new();
    check(
        PACKAGES,
        &[
            ("Fwd.T1_Direct", &["i.y"]),
            ("Fwd.T2_InlineThenForward", &["m.i.y", "m.ym"]),
            ("Fwd.T3_OwnDefForward", &["i.y"]),
            ("Fwd.T5_OwnDefTwoHops", &["m.i.y", "m.ym"]),
            ("Fwd.T6_ReplOwnDefTwoHops", &["m.i.y", "m.ym"]),
            ("Fwd.T7_ThreeHops", &["t.m.i.y", "t.m.ym", "t.yt"]),
            ("Fwd.T8_InlineThreeHops", &["t.m.i.y", "t.m.ym", "t.yt"]),
            ("Fwd.T9_ExtendsInline", &["i.y", "ym"]),
            ("Fwd.TA_ExtendsOwnDef", &["i.y", "ym"]),
            ("Fwd.TB_InheritedComp", &["i.y"]),
            ("Fwd.TC_ForwardByExtends", &["m.y"]),
            ("Fwd.TD_GlobalAlias", &["m.i.y", "m.ym"]),
            ("Fwd.TE_GlobalExtends", &["m.i.y", "m.ym"]),
        ],
        &mut wrong,
    );
    check(
        FUNCTIONS_AND_MODELS,
        &[
            ("Fwd2.U1_FuncDirect", &["i.y"]),
            ("Fwd2.U2_FuncForward", &["m.ym", "m.i.y"]),
            ("Fwd2.U3_FuncExtends", &["y"]),
            ("Fwd2.U4_FuncExtendsRepl", &["y"]),
            ("Fwd2.U5_FuncExtendsForward", &["ym", "i.y"]),
            ("Fwd2.V1_ModelDirect", &["v.h.k"]),
            ("Fwd2.V2_ModelForward", &["w.v.h.k"]),
            ("Fwd2.V3_ModelExtends", &["h.k"]),
            ("Fwd2.V4_ModelExtendsForward", &["v.h.k"]),
        ],
        &mut wrong,
    );
    assert!(wrong.is_empty(), "{}", wrong.join("\n"));
}

#[test]
fn an_inherited_inline_modifier_belongs_only_to_its_selected_package() {
    let flat = flatten(PACKAGES, "Fwd.Independent");
    for (name, expected) in [
        ("kept", 30.0),
        ("changed", 12.0),
        ("reset", 10.0),
        ("plain", 10.0),
    ] {
        for (member, value) in [("c", expected), ("through.y", expected), ("other.y", 10.0)] {
            let variable = format!("{name}.{member}");
            assert_eq!(
                binding_constants(&flat, &variable),
                Some(vec![value]),
                "{variable}"
            );
        }
    }
}

#[test]
fn forwarded_constants_are_read_in_the_occurrence_that_wrote_the_modifier() {
    let flat = flatten(PACKAGES, "Fwd.Scoped");
    for (name, expected) in [("a", 30.0), ("b", 15.0), ("d", 10.0)] {
        for member in ["c", "through.y"] {
            let variable = format!("{name}.{member}");
            assert_eq!(
                binding_constants(&flat, &variable),
                Some(vec![expected]),
                "{variable}"
            );
        }
    }
}
