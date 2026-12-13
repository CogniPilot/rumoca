//! MLS §7.3.2 (constraining type), SPEC_0022 INST-027 and INST-043:
//! "modifications following the constraining type" are applied to the
//! declaration and to subsequent redeclarations, and a redeclaration replaces
//! the whole declaration, so the replaced declaration's own modifiers do not
//! carry over (#1001). "If a constraining-clause is not present, the type of
//! the declaration is also used as a constraining type" (INST-043), so then the
//! declaration's modifiers are the constraint's and stay. Every expected value
//! below is also OpenModelica's (a96aa1a) for the same model.

use rumoca::Compiler;
use rumoca_sim::{SimOptions, simulate_dae_with_diagnostics};

const SOURCE: &str = r#"package Layers
  model Leaf
    parameter Real p = 1;
    output Real y = p;
  end Leaf;
  model Replacement
    extends Leaf;
  end Replacement;
  model Base
    replaceable Leaf a(p = 2) constrainedby Leaf(p = 4);
  end Base;
  model BareBase
    replaceable Leaf a(p = 2) constrainedby Leaf;
  end BareBase;
  model ConstraintOnly
    replaceable Leaf a constrainedby Leaf(p = 4);
  end ConstraintOnly;
  model OwnConstraint
    replaceable Leaf a(p = 2);
  end OwnConstraint;
  model ViaExtends
    extends Base(redeclare Replacement a);
  end ViaExtends;
  model ViaInstance
    Base b(redeclare Replacement a);
  end ViaInstance;
  model Unredeclared
    Base b;
  end Unredeclared;
  model ExplicitOverride
    Base b(redeclare Replacement a(p = 6));
  end ExplicitOverride;
  model BareInstance
    BareBase b(redeclare Replacement a);
  end BareInstance;
  model ConstraintOnlyExtends
    extends ConstraintOnly(redeclare Replacement a);
  end ConstraintOnlyExtends;
  model ConstraintOnlyInstance
    ConstraintOnly b(redeclare Replacement a);
  end ConstraintOnlyInstance;
  model OwnConstraintExtends
    extends OwnConstraint(redeclare Replacement a);
  end OwnConstraintExtends;
  model OwnConstraintInstance
    OwnConstraint b(redeclare Replacement a);
  end OwnConstraintInstance;
  model ArrayLeafBase
    replaceable Leaf a[2](each p = 2) constrainedby Leaf(each p = 4);
  end ArrayLeafBase;
  model EachExtends
    extends ArrayLeafBase(redeclare Replacement a);
  end EachExtends;
  model EachInstance
    ArrayLeafBase b(redeclare Replacement a);
  end EachInstance;
  model Inner
    parameter Real q = 1;
  end Inner;
  model Holder
    Inner sub;
    output Real y = sub.q;
  end Holder;
  model HolderReplacement
    extends Holder;
  end HolderReplacement;
  model NestedModifierBase
    replaceable Holder a(sub(q = 2)) constrainedby Holder(sub(q = 4));
  end NestedModifierBase;
  model NestedModifierExtends
    extends NestedModifierBase(redeclare HolderReplacement a);
  end NestedModifierExtends;
  model NestedModifierInstance
    NestedModifierBase b(redeclare HolderReplacement a);
  end NestedModifierInstance;
  partial package ValuesInterface
    constant Real p;
  end ValuesInterface;
  package ValuesA
    extends ValuesInterface(p = 1);
  end ValuesA;
  package ValuesB
    extends ValuesInterface(p = 4);
  end ValuesB;
  model PackageLeaf
    replaceable package Values = ValuesA constrainedby ValuesInterface;
    output Real y = Values.p;
  end PackageLeaf;
  model PackageReplacement
    extends PackageLeaf;
  end PackageReplacement;
  model NestedRedeclareBase
    replaceable PackageLeaf a constrainedby PackageLeaf(redeclare package Values = ValuesB);
  end NestedRedeclareBase;
  model NestedRedeclareExtends
    extends NestedRedeclareBase(redeclare PackageReplacement a);
  end NestedRedeclareExtends;
  model NestedRedeclareInstance
    NestedRedeclareBase b(redeclare PackageReplacement a);
  end NestedRedeclareInstance;
  model VectorLeaf
    parameter Real p[2] = {1, 1};
    output Real y = p[1] + 10 * p[2];
  end VectorLeaf;
  model VectorReplacement
    extends VectorLeaf;
  end VectorReplacement;
  model ShadowedEachBase
    replaceable VectorLeaf a[2](p = [2, 3; 6, 7]) constrainedby VectorLeaf(each p = {4, 5});
  end ShadowedEachBase;
  model ShadowedEachExtends
    extends ShadowedEachBase(redeclare VectorReplacement a[2]);
  end ShadowedEachExtends;
  model ShadowedEachInstance
    ShadowedEachBase b(redeclare VectorReplacement a[2]);
  end ShadowedEachInstance;
end Layers;
"#;

/// The value of `output` at the end of a short run of `Layers.<model>`.
fn bound(model: &str, output: &str) -> f64 {
    let compiled = Compiler::new()
        .model(&format!("Layers.{model}"))
        .compile_str(SOURCE, "Layers.mo")
        .unwrap_or_else(|error| panic!("{model} compiles: {error:?}"));
    let result = simulate_dae_with_diagnostics(
        &compiled.dae,
        &SimOptions {
            t_end: 0.01,
            ..SimOptions::default()
        },
    )
    .unwrap_or_else(|error| panic!("{model} simulates: {error:?}"));
    let column = result
        .names
        .iter()
        .position(|name| name == output)
        .unwrap_or_else(|| panic!("{model} records {output}: {:?}", result.names));
    *result.data[column].last().expect("a sample")
}

#[test]
fn a_redeclared_component_takes_the_constraining_modifier_on_both_paths() {
    assert_eq!(bound("ViaExtends", "a.y"), 4.0, "extends path");
    assert_eq!(bound("ViaInstance", "b.a.y"), 4.0, "instance path");
}

#[test]
fn the_unredeclared_declaration_and_explicit_overrides_keep_their_values() {
    assert_eq!(bound("Unredeclared", "b.a.y"), 2.0, "not redeclared");
    assert_eq!(
        bound("ExplicitOverride", "b.a.y"),
        6.0,
        "the redeclaration's own modifier"
    );
}

#[test]
fn a_bare_constraint_drops_the_declaration_modifier_and_no_constraint_keeps_it() {
    // An explicit constraining clause replaces the declaration's modifiers,
    // even when it states none: the class default applies.
    assert_eq!(bound("BareInstance", "b.a.y"), 1.0, "bare constrainedby");
    // Without one, the declaration is its own constraint and keeps p = 2.
    assert_eq!(
        bound("OwnConstraintExtends", "a.y"),
        2.0,
        "no constraint, extends"
    );
    assert_eq!(
        bound("OwnConstraintInstance", "b.a.y"),
        2.0,
        "no constraint, instance"
    );
}

#[test]
fn a_constraint_value_with_no_declaration_modifier_stays_on_both_paths() {
    // The constraint's own value is not the declaration's, so the
    // redeclaration keeps it, though it is recorded among the source arguments.
    assert_eq!(bound("ConstraintOnlyExtends", "a.y"), 4.0, "extends path");
    assert_eq!(
        bound("ConstraintOnlyInstance", "b.a.y"),
        4.0,
        "instance path"
    );
}

#[test]
fn a_redeclaration_keeps_the_constraints_final_and_refuses_to_override_it() {
    // MLS §7.2.6: `final p = 4` in the constraining clause stays final through
    // the redeclaration, so `p = 6` on it is refused, as OpenModelica does
    // ("Trying to override final element p").
    const FINAL: &str = r#"package F
  model Leaf
    parameter Real p = 1;
    output Real y = p;
  end Leaf;
  model Replacement
    extends Leaf;
  end Replacement;
  model FinalConstraint
    replaceable Leaf a constrainedby Leaf(final p = 4);
  end FinalConstraint;
  model Kept
    FinalConstraint b(redeclare Replacement a);
  end Kept;
  model Overrides
    FinalConstraint b(redeclare Replacement a(p = 6));
  end Overrides;
end F;
"#;
    let compile = |model: &str| {
        Compiler::new()
            .model(&format!("F.{model}"))
            .compile_str(FINAL, "F.mo")
    };
    assert!(compile("Kept").is_ok(), "the final value itself compiles");
    let error = format!("{:?}", compile("Overrides").expect_err("refused"));
    assert!(error.contains("final"), "{error}");
}

/// Every kind of constraining-clause argument survives a redeclaration on
/// both paths, while the declaration's own modifier of the same kind goes:
/// an `each` value on a component array, a nested modifier, and a nested
/// redeclaration. (A plain value and a `final` one are pinned above.)
#[test]
fn every_kind_of_constraint_argument_survives_the_redeclaration_on_both_paths() {
    for (model, outputs) in [
        ("EachExtends", ["a[1].y", "a[2].y"].as_slice()),
        ("EachInstance", &["b.a[1].y", "b.a[2].y"]),
        ("NestedModifierExtends", &["a.y"]),
        ("NestedModifierInstance", &["b.a.y"]),
        ("NestedRedeclareExtends", &["a.y"]),
        ("NestedRedeclareInstance", &["b.a.y"]),
    ] {
        for output in outputs {
            assert_eq!(bound(model, output), 4.0, "{model} {output}");
        }
    }
}

/// A shadowed constraint argument comes back whole: `each p = {4, 5}` on a
/// component array whose declaration wrote one row per element is applied to
/// every element again, with its `each` (a shadowed `each` on an array
/// constraint).
#[test]
fn a_shadowed_each_constraint_argument_comes_back_whole_on_both_paths() {
    for output in ["a[1].y", "a[2].y"] {
        assert_eq!(
            bound("ShadowedEachExtends", output),
            54.0,
            "extends {output}"
        );
    }
    for output in ["b.a[1].y", "b.a[2].y"] {
        assert_eq!(
            bound("ShadowedEachInstance", output),
            54.0,
            "instance {output}"
        );
    }
}
