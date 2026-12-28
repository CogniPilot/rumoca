//! MLS 3.7 §7.3: `redeclare package M = A(c = 30)` selects `A` modified by
//! `c = 30`. A model that hands its `M` on with `redeclare package M = M`
//! hands on that selection, modifier included, through any number of levels,
//! under its own name or another one; arguments it writes itself take
//! precedence over the ones it hands on.

use rumoca_core::{Expression, Literal, VarName, WithoutCallResults};
use rumoca_ir_ast as ast;
use rumoca_ir_flat as flat;

const SOURCE_NAME: &str = "forwarded_package_modifiers.mo";
const SOURCE: &str = r#"
package R3
  package A
    constant Real c = 10;
    constant Real d = 1;
  end A;
  model Inner
    replaceable package M = A;
    Real y = M.c * time;
    Real z = M.d * time;
  end Inner;
  model Mid
    replaceable package M = A;
    Inner i(redeclare package M = M);
  end Mid;
  model Outer
    replaceable package M = A;
    Mid m(redeclare package M = M);
  end Outer;
  model MidArgs
    replaceable package M = A;
    Inner i(redeclare package M = M(d = 5));
  end MidArgs;
  model MidRenamed
    replaceable package P = A;
    Inner i(redeclare package M = P);
  end MidRenamed;
  package B = A(c = 30);
  model T1 "one level"
    Inner i(redeclare package M = A(c = 30));
  end T1;
  model T2 "two levels"
    Mid m(redeclare package M = A(c = 30));
  end T2;
  model T3 "two levels, named package"
    Mid m(redeclare package M = B);
  end T3;
  model T4 "three levels"
    Outer o(redeclare package M = A(c = 30));
  end T4;
  model T5 "handed on with an argument of its own"
    MidArgs m(redeclare package M = A(c = 30));
  end T5;
  model T6 "handed on under another name"
    MidRenamed m(redeclare package P = A(c = 30));
  end T6;
end R3;
"#;

fn flatten(model: &str) -> flat::Model {
    let stored = rumoca_phase_parse::parse_to_ast(SOURCE, SOURCE_NAME).expect("source parses");
    let mut tree = ast::ClassTree::from_parsed(stored);
    tree.source_map.add(SOURCE_NAME, SOURCE);
    let resolved =
        rumoca_phase_resolve::resolve(ast::ParsedTree::new(tree)).expect("source resolves");
    let mut instanced =
        rumoca_phase_instantiate::instantiate(resolved, model).expect("source instantiates");
    rumoca_phase_typecheck::typecheck_instanced(&instanced.tree, &mut instanced.overlay, model)
        .expect("source typechecks");
    rumoca_phase_flatten::flatten_ref(&instanced.tree, &instanced.overlay, model)
        .unwrap_or_else(|error| panic!("{model} flattens: {error}"))
}

/// The constants the binding of `variable` reads once `M.c` is settled.
fn binding_constants(model: &str, variable: &str) -> Vec<f64> {
    let flat = flatten(model);
    let binding = flat.variables[&VarName::new(variable)]
        .binding
        .as_ref()
        .unwrap_or_else(|| panic!("`{variable}` of {model} keeps its binding"));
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
    found
}

#[test]
fn a_forwarded_package_keeps_its_modifier_at_every_level() {
    for (model, variable, expected) in [
        ("R3.T1", "i.y", 30.0),
        ("R3.T2", "m.i.y", 30.0),
        ("R3.T3", "m.i.y", 30.0),
        ("R3.T4", "o.m.i.y", 30.0),
        ("R3.T5", "m.i.y", 30.0),
        ("R3.T5", "m.i.z", 5.0),
        ("R3.T6", "m.i.y", 30.0),
        ("R3.T6", "m.i.z", 1.0),
    ] {
        assert_eq!(
            binding_constants(model, variable),
            vec![expected],
            "{model} {variable}"
        );
    }
}
