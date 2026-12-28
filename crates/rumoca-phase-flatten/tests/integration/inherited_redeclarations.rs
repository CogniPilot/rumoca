//! MLS 3.7 §7.3: a redeclaration in the modification of an extends clause
//! replaces the element of the extended class, whether the class declares it,
//! inherits it, or already redeclared it with `redeclare replaceable`
//! (§7.3.3). A redeclaration naming no element of the class is an error
//! (§7.2), and a target that is not replaceable is refused as when declared
//! directly.

use rumoca_core::{Expression, Literal, VarName, WithoutCallResults};
use rumoca_ir_ast as ast;
use rumoca_ir_flat as flat;
use rumoca_phase_instantiate::InstantiateError;

const SOURCE_NAME: &str = "inherited_redeclarations.mo";
const SOURCE: &str = r#"
package Redeclare
  partial model Part
    parameter Real k = 0;
    Real z;
  end Part;
  model One
    extends Part;
  equation
    z = 1;
  end One;
  model Two
    extends Part;
  equation
    z = 2;
  end Two;
  model Three
    extends Part;
  equation
    z = 3;
  end Three;
  model Base
    replaceable One c constrainedby Part(k = 5);
  end Base;
  model Middle "Inherits c"
    extends Base;
  end Middle;
  model MiddleTwo "Inherits c and redeclares it"
    extends Base(redeclare replaceable Two c constrainedby Part(k = 5));
  end MiddleTwo;
  model Holder
    Base b;
  end Holder;
  model Direct
    extends Base(redeclare Two c);
  end Direct;
  model Inherited
    extends Middle(redeclare Two c);
  end Inherited;
  model Again
    extends MiddleTwo(redeclare Three c);
  end Again;
  model Nested
    Holder h(b(redeclare Two c));
  end Nested;
  model UnknownInherited
    extends Middle(redeclare Two notThere);
  end UnknownInherited;
  model UnknownDeclared
    extends Base(redeclare Two notThere);
  end UnknownDeclared;
  model Deselected "break takes c out of what the clause brings"
    extends Base(break c, redeclare Two c);
  end Deselected;
  model Fixed
    One c;
  end Fixed;
  model MiddleFixed
    extends Fixed;
  end MiddleFixed;
  model FixedDirect
    extends Fixed(redeclare Two c);
  end FixedDirect;
  model FixedInherited
    extends MiddleFixed(redeclare Two c);
  end FixedInherited;
end Redeclare;
"#;

fn flatten(model: &str) -> Result<flat::Model, Box<InstantiateError>> {
    let stored = rumoca_phase_parse::parse_to_ast(SOURCE, SOURCE_NAME).expect("source parses");
    let mut tree = ast::ClassTree::from_parsed(stored);
    tree.source_map.add(SOURCE_NAME, SOURCE);
    let resolved =
        rumoca_phase_resolve::resolve(ast::ParsedTree::new(tree)).expect("source resolves");
    let mut instanced = rumoca_phase_instantiate::instantiate(resolved, model)?;
    rumoca_phase_typecheck::typecheck_instanced(&instanced.tree, &mut instanced.overlay, model)
        .expect("source typechecks");
    Ok(
        rumoca_phase_flatten::flatten_ref(&instanced.tree, &instanced.overlay, model)
            .unwrap_or_else(|error| panic!("{model} flattens: {error}")),
    )
}

fn literals(expression: &Expression, found: &mut Vec<f64>) {
    let _ = expression.contains_subexpression(&WithoutCallResults, |node| {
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
}

/// The constants the model's equations state; each model here has one,
/// `z = n` of the class `c` is.
fn equation_constants(model: &str) -> Vec<f64> {
    let flat = flatten(model).unwrap_or_else(|error| panic!("{model} instantiates: {error:?}"));
    let mut found = Vec::new();
    for equation in &flat.equations {
        literals(&equation.residual, &mut found);
    }
    found
}

fn binding_constants(model: &str, variable: &str) -> Vec<f64> {
    let flat = flatten(model).unwrap_or_else(|error| panic!("{model} instantiates: {error:?}"));
    let binding = flat.variables[&VarName::new(variable)]
        .binding
        .as_ref()
        .unwrap_or_else(|| panic!("`{variable}` of {model} keeps its binding"));
    let mut found = Vec::new();
    literals(binding, &mut found);
    found
}

#[test]
fn an_extends_redeclaration_replaces_the_element_however_the_class_has_it() {
    for (model, expected) in [
        ("Redeclare.Direct", 2.0),
        ("Redeclare.Inherited", 2.0),
        ("Redeclare.Again", 3.0),
        ("Redeclare.Nested", 2.0),
    ] {
        assert_eq!(equation_constants(model), vec![expected], "{model}");
    }
}

#[test]
fn the_replacement_keeps_the_constraining_clause_modifier() {
    for (model, variable) in [
        ("Redeclare.Direct", "c.k"),
        ("Redeclare.Inherited", "c.k"),
        ("Redeclare.Again", "c.k"),
        ("Redeclare.Nested", "h.b.c.k"),
    ] {
        assert_eq!(binding_constants(model, variable), vec![5.0], "{model}");
    }
}

#[test]
fn a_redeclaration_naming_no_element_is_an_error() {
    for (model, name) in [
        ("Redeclare.UnknownInherited", "notThere"),
        ("Redeclare.UnknownDeclared", "notThere"),
        ("Redeclare.Deselected", "c"),
    ] {
        match flatten(model) {
            Err(error) => assert!(
                matches!(*error, InstantiateError::InvalidModPath { ref path, .. } if path.starts_with(name)),
                "{model}: {error:?}"
            ),
            Ok(_) => panic!("{model} redeclares an element its base does not have"),
        }
    }
}

#[test]
fn an_inherited_element_that_is_not_replaceable_is_refused_like_a_declared_one() {
    for model in ["Redeclare.FixedDirect", "Redeclare.FixedInherited"] {
        match flatten(model) {
            Err(error) => assert!(
                matches!(*error, InstantiateError::RedeclareNonReplaceable { ref name, .. } if name == "c"),
                "{model}: {error:?}"
            ),
            Ok(_) => panic!("{model} redeclares an element that is not replaceable"),
        }
    }
}
