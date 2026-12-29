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
  model Wrapped
    Holder h;
  end Wrapped;
  model WrappedTwice
    Wrapped innerHolder;
  end WrappedTwice;
  model NestedExtends
    extends Wrapped(h(b(redeclare Two c(k = 8))));
  end NestedExtends;
  model DottedExtends
    extends Wrapped(h.b(redeclare Two c(k = 9)));
  end DottedExtends;
  model MixedPath
    extends WrappedTwice(innerHolder.h(b(redeclare Two c(k = 10))));
  end MixedPath;
  model DottedComponent
    Wrapped w(h.b(redeclare Two c(k = 11)));
  end DottedComponent;
  model ReplaceableParent
    replaceable Base b;
  end ReplaceableParent;
  model Extended
    extends Middle;
    parameter Real tag = 42;
  end Extended;
  model Inline
    ReplaceableParent h(redeclare Extended b(redeclare Two c(k = 12)));
  end Inline;
  model ModifiedPrior
    ReplaceableParent h(redeclare Extended b(c(k = 14)));
  end ModifiedPrior;
  model Fresh
    extends ModifiedPrior(h(b(redeclare Two c)));
  end Fresh;
  model Prior
    ReplaceableParent h(redeclare Extended b);
  end Prior;
  model ModifyPrior
    extends Prior(h(b(redeclare Two c(k = 13))));
  end ModifyPrior;
  model Pair
    extends Base;
    replaceable One d constrainedby Part;
  end Pair;
  model Both
    Pair pair;
  end Both;
  model Selected
    Both parent(pair(redeclare Two c(k = 4)));
  end Selected;
  model OtherSibling
    extends Selected(parent(pair(redeclare Three d(k = 6))));
  end OtherSibling;
  model MixedModifiers
    Selected s(parent(pair(c(k = 9), redeclare Three d(k = 7))));
  end MixedModifiers;
  model LaterValues
    Selected s(parent(pair(c(k = 9))));
  end LaterValues;
  model First
    extends Wrapped(h(b(redeclare final Two c)));
  end First;
  model AfterFinal
    extends First(h(b(redeclare Three c)));
  end AfterFinal;
  model UnknownComponent
    Middle b(redeclare Two notThere);
  end UnknownComponent;
  model UnknownNested
    Holder h(b(redeclare Two notThere));
  end UnknownNested;
  model UnknownNestedExtends
    extends Wrapped(h(b(redeclare Two notThere)));
  end UnknownNestedExtends;
  model UnknownIntermediate
    extends Wrapped(h(notThere(redeclare Two c)));
  end UnknownIntermediate;
  model UnknownRoot
    extends Wrapped(notThere(b(redeclare Two c)));
  end UnknownRoot;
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

/// The number assigned to each child's z identifies its selected class.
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

#[test]
fn a_nested_redeclaration_selects_its_type_and_applies_its_modifiers() {
    for (model, variable, value) in [
        ("Redeclare.NestedExtends", "h.b.c.k", 8.0),
        ("Redeclare.DottedExtends", "h.b.c.k", 9.0),
        ("Redeclare.MixedPath", "innerHolder.h.b.c.k", 10.0),
        ("Redeclare.DottedComponent", "w.h.b.c.k", 11.0),
        ("Redeclare.Inline", "h.b.c.k", 12.0),
        ("Redeclare.ModifyPrior", "h.b.c.k", 13.0),
        ("Redeclare.Fresh", "h.b.c.k", 5.0),
    ] {
        assert_eq!(equation_constants(model), vec![2.0], "{model}");
        assert_eq!(binding_constants(model, variable), vec![value], "{model}");
    }
    for model in ["Redeclare.Inline", "Redeclare.ModifyPrior"] {
        assert_eq!(binding_constants(model, "h.b.tag"), vec![42.0], "{model}");
    }
}

#[test]
fn modifying_a_sibling_or_a_value_preserves_the_previous_selection() {
    for (model, root, classes, k) in [
        ("Redeclare.OtherSibling", "parent", [2.0, 3.0], [4.0, 6.0]),
        (
            "Redeclare.MixedModifiers",
            "s.parent",
            [2.0, 3.0],
            [9.0, 7.0],
        ),
        ("Redeclare.LaterValues", "s.parent", [2.0, 1.0], [9.0, 0.0]),
    ] {
        assert_eq!(equation_constants(model), classes, "{model}");
        for (name, value) in ["c", "d"].into_iter().zip(k) {
            let variable = format!("{root}.pair.{name}.k");
            assert_eq!(
                binding_constants(model, &variable),
                vec![value],
                "{model}: {variable}"
            );
        }
    }
}

#[test]
fn a_missing_redeclaration_target_reports_the_missing_name_at_any_depth() {
    for model in [
        "Redeclare.UnknownComponent",
        "Redeclare.UnknownNested",
        "Redeclare.UnknownNestedExtends",
        "Redeclare.UnknownIntermediate",
        "Redeclare.UnknownRoot",
    ] {
        let error = flatten(model).expect_err("a missing element must be refused");
        let InstantiateError::InvalidModPath { path, span } = *error else {
            panic!("{model}: {error:?}");
        };
        assert_eq!(path, "notThere", "{model}");
        assert_eq!(&SOURCE[span.start.0..span.end.0], "notThere", "{model}");
    }
}

#[test]
fn a_nested_final_redeclaration_prevents_a_later_replacement() {
    assert_eq!(equation_constants("Redeclare.First"), vec![2.0]);
    let error = flatten("Redeclare.AfterFinal").expect_err("cannot replace a final child");
    assert!(
        matches!(*error, InstantiateError::RedeclareFinal { .. }),
        "{error:?}"
    );
}
