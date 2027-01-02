//! Redeclaration and modifier resolution: inherited slot identity, modifier
//! value scoping, and replaceable package redeclare forwarding.

use super::*;

#[test]
fn class_extends_inherits_the_slot_even_when_its_name_is_predefined() {
    let source = r#"
        partial package Base
            replaceable partial function product
                input Real x;
                input Real y;
                output Real z;
            end product;
        end Base;
        partial package Middle
            extends Base;
        end Middle;
        package Concrete
            extends Middle;
            redeclare function extends product
            algorithm
                z := x*y;
            end product;
        end Concrete;
    "#;
    let resolved = resolve_test_source(source).expect("the inherited slot hides the built-in");
    let tree = resolved.inner();
    let slot = tree
        .get_class_by_qualified_name("Base.product")
        .unwrap()
        .def_id
        .unwrap();
    let derived = tree
        .get_class_by_qualified_name("Concrete.product")
        .unwrap();
    assert_eq!(derived.extends[0].base_def_id, Some(slot));
    assert_eq!(derived.redeclare_target_def_id, Some(slot));
}

#[test]
fn redeclaration_slot_and_explicit_qualified_base_are_distinct() {
    let source = r#"
        package Other
            record State Real x; end State;
        end Other;
        package Base
            replaceable record State Real x; end State;
        end Base;
        package Derived
            extends Base;
            redeclare record State
                extends Other.State;
            end State;
        end Derived;
    "#;
    let resolved = resolve_test_source(source).expect("qualified replacement base");
    let tree = resolved.inner();
    let slot = tree
        .get_class_by_qualified_name("Base.State")
        .unwrap()
        .def_id
        .unwrap();
    let base = tree
        .get_class_by_qualified_name("Other.State")
        .unwrap()
        .def_id
        .unwrap();
    let child = tree.get_class_by_qualified_name("Derived.State").unwrap();
    assert!(!child.is_class_extends);
    assert_ne!(slot, base);
    assert_eq!(child.redeclare_target_def_id, Some(slot));
    assert_eq!(child.extends[0].base_def_id, Some(base));
}

#[test]
fn class_extends_cannot_select_an_unrelated_enclosing_class() {
    let source = r#"
        package Outer
            record Slot Real x; end Slot;
            package Inner
                redeclare record extends Slot end Slot;
            end Inner;
        end Outer;
    "#;
    let errors = resolve_test_source(source).expect_err("a class-extends needs an inherited slot");
    assert!(
        errors.iter().any(|d| d.code.as_deref() == Some("ER003")),
        "{errors:?}"
    );
}

#[test]
fn class_extends_checks_replaceability_through_intermediate_bases() {
    let source = r#"
        package Base
            record Slot Real x; end Slot;
        end Base;
        package Middle extends Base; end Middle;
        package Derived
            extends Middle;
            redeclare record extends Slot end Slot;
        end Derived;
    "#;
    let errors = resolve_test_source(source).expect_err("the original slot must be replaceable");
    assert!(
        errors.iter().any(|d| d.code.as_deref() == Some("ER123")),
        "{errors:?}"
    );
}

#[test]
fn class_redeclarations_record_exact_inherited_slot_identity() {
    let source = r#"
        package Base
            replaceable record State
                Real x;
            end State;
        end Base;
        package Middle
            extends Base;
            redeclare replaceable record State
                Real x;
                Real y;
            end State;
        end Middle;
        package Concrete
            extends Middle;
            redeclare record extends State
                Real z;
            end State;
        end Concrete;
    "#;

    let resolved = resolve_test_source(source).expect("resolution should succeed");
    let tree = resolved.inner();
    let base = tree
        .get_class_by_qualified_name("Base.State")
        .and_then(|class| class.def_id)
        .expect("base slot DefId");
    let middle_class = tree
        .get_class_by_qualified_name("Middle.State")
        .expect("middle redeclaration");
    let middle = middle_class.def_id.expect("middle DefId");
    let concrete_class = tree
        .get_class_by_qualified_name("Concrete.State")
        .expect("concrete redeclaration");

    assert!(middle_class.is_redeclare);
    assert!(concrete_class.is_redeclare);
    assert_eq!(middle_class.redeclare_target_def_id, Some(base));
    assert_eq!(concrete_class.redeclare_target_def_id, Some(middle));
}
#[test]
fn test_redeclare_package_modifier_resolves_rhs_in_modifier_scope() {
    let source = r#"
package Interfaces
  partial package PartialMedium
  end PartialMedium;
end Interfaces;

package TableBased
  extends Interfaces.PartialMedium;
end TableBased;

model B
  replaceable package Medium = Interfaces.PartialMedium;
end B;

model C
  package Medium = TableBased;
  B b(redeclare package Medium = Medium);
end C;
"#;
    let tree = resolve_tree_source(source).into_inner();
    let model = tree.definitions.classes.get("C").expect("C should exist");
    let component = model.components.get("b").expect("b should exist");
    let modification = component
        .modifications
        .get("Medium")
        .expect("Medium redeclare should be preserved");
    let rumoca_ir_ast::Expression::ClassModification { target, .. } = modification else {
        panic!("expected redeclare package value to be a class modification");
    };
    let def_id = target
        .root_def_id()
        .expect("redeclare package RHS should resolve to enclosing Medium");
    let resolved = tree
        .def_map
        .get(&def_id)
        .expect("resolved Medium def_id should exist in def_map");

    assert_eq!(resolved, "C.Medium");
    assert_eq!(target.to_string(), "Medium");
}

#[test]
fn component_modifier_values_resolve_in_the_declaring_class_scope() {
    let source = r#"
model Device
  parameter Integer m;
end Device;

partial model Template
  parameter Integer m = 3;
  Device device(final m = m);
end Template;
"#;

    let tree = resolve_tree_source(source).into_inner();
    let template = tree
        .definitions
        .classes
        .get("Template")
        .expect("Template should exist");
    let parameter_def_id = template
        .components
        .get("m")
        .and_then(|component| component.def_id)
        .expect("m should have a DefId");
    let modifier = template
        .components
        .get("device")
        .and_then(|component| component.modifications.get("m"))
        .expect("device.m modifier");

    assert_eq!(find_comp_ref_def_id(modifier), Some(parameter_def_id));
}

#[test]
fn test_replaceable_medium_member_calls_resolve_through_forwarded_redeclare() {
    let source = r#"
package Interfaces
  partial package PartialMedium
replaceable function setState_pTX
  input Real p;
  input Real T;
  output Real state;
algorithm
  state := p + T;
end setState_pTX;
replaceable function density
  input Real state;
  output Real d;
algorithm
  d := state;
end density;
  end PartialMedium;
end Interfaces;

package TableBased
  extends Interfaces.PartialMedium;
end TableBased;

model Boundary
  replaceable package Medium = Interfaces.PartialMedium;
  Real d;
equation
  d = Medium.density(Medium.setState_pTX(1.0, 2.0));
end Boundary;

model Network
  replaceable package Medium = TableBased constrainedby Interfaces.PartialMedium;
  Boundary source(redeclare package Medium = Medium);
end Network;
"#;
    let _ = resolve_tree_source(source);
}

#[test]
fn test_extends_redeclared_replaceable_medium_member_calls_resolve() {
    let source = r#"
package Interfaces
  partial package PartialMedium
replaceable function setState_pTX
  input Real p;
  input Real T;
  output Real state;
algorithm
  state := p + T;
end setState_pTX;
replaceable function density
  input Real state;
  output Real d;
algorithm
  d := state;
end density;
  end PartialMedium;
  partial package PartialTwoPhaseMedium
extends PartialMedium;
replaceable function saturationPressure
  input Real T;
  output Real p;
algorithm
  p := T;
end saturationPressure;
  end PartialTwoPhaseMedium;
end Interfaces;

package TableBased
  extends Interfaces.PartialTwoPhaseMedium;
end TableBased;

partial model Base
  replaceable package Medium = Interfaces.PartialMedium;
end Base;

model Derived
  extends Base(
    redeclare replaceable package Medium = TableBased
      constrainedby Interfaces.PartialTwoPhaseMedium);
  Real p = Medium.saturationPressure(1.0);
end Derived;
"#;
    let tree = resolve_tree_source(source).into_inner();
    let model = tree
        .definitions
        .classes
        .get("Derived")
        .expect("Derived should exist");
    let component = model.components.get("p").expect("p should exist");
    let binding = component.binding.as_ref().expect("p should have a binding");
    let rumoca_ir_ast::Expression::FunctionCall { comp, .. } = binding else {
        panic!("expected Medium.saturationPressure call");
    };
    let def_id = comp
        .root_def_id()
        .expect("deferred medium call should be anchored to replaceable package root");
    let resolved = tree
        .def_map
        .get(&def_id)
        .expect("resolved Medium def_id should exist in def_map");
    assert_eq!(resolved, "Base.Medium");
}

#[test]
fn redeclare_without_extends_targets_the_container_chain_slot() {
    let source = r#"
        package Lib
            package Bottom
                replaceable record State
                    Real x;
                end State;
            end Bottom;
            package Middle
                extends Bottom;
            end Middle;
            package Top
                extends Middle;
                redeclare record State
                    Real x;
                    Real y;
                end State;
            end Top;
        end Lib;
    "#;

    let resolved = resolve_test_source(source).expect("resolution should succeed");
    let tree = resolved.inner();
    let bottom_state = tree
        .get_class_by_qualified_name("Lib.Bottom.State")
        .and_then(|class| class.def_id)
        .expect("inherited slot DefId");
    let top_state = tree
        .get_class_by_qualified_name("Lib.Top.State")
        .expect("redeclaring class");

    assert!(top_state.is_redeclare);
    assert_eq!(
        top_state.redeclare_target_def_id,
        Some(bottom_state),
        "MLS §5.3.2/§7.3: a redeclare with no extends clause replaces the element the \
         *enclosing* class inherits, found through that container's base chain"
    );
}

/// The container a redeclared class replaces an element in is the owner of its
/// parent scope (SPEC_0002), addressed by `DefId` (SPEC_0001).
///
/// The fixture deliberately gives the nested class a rendered qualified name
/// whose leading segments name a *different*, unrelated class. Structure and
/// display text therefore disagree, so an implementation that recovered the
/// container by chopping the last segment off the rendered name would answer
/// with the unrelated class's inherited element and fail this test.
#[test]
fn redeclare_container_identity_comes_from_the_scope_tree_not_rendered_text() {
    let mut resolver = Resolver::new();
    let global = resolver.scope_tree.global();

    let (_base, _) = declare_test_class(&mut resolver, None, "Base", global);
    let base_state = resolver.alloc_def_id(
        crate::identity::DeclarationKind::Class,
        Some("Base"),
        "State",
    );
    let (container, container_scope) = declare_test_class(&mut resolver, None, "Outer", global);
    let mut inherited = rumoca_ir_ast::AstIndexMap::default();
    inherited.insert(
        ComponentPath::from_parts(["State"]),
        rumoca_ir_ast::InheritedMember::Unique(base_state),
    );
    resolver
        .scope_tree
        .set_inherited_members(container_scope, inherited);

    let (_unrelated_base, _) = declare_test_class(&mut resolver, None, "Unrelated", global);
    let unrelated_state = resolver.alloc_def_id(
        crate::identity::DeclarationKind::Class,
        Some("Unrelated"),
        "State",
    );
    let (unrelated, unrelated_scope) = declare_test_class(&mut resolver, None, "Decoy", global);
    let mut unrelated_inherited = rumoca_ir_ast::AstIndexMap::default();
    unrelated_inherited.insert(
        ComponentPath::from_parts(["State"]),
        rumoca_ir_ast::InheritedMember::Unique(unrelated_state),
    );
    resolver
        .scope_tree
        .set_inherited_members(unrelated_scope, unrelated_inherited);

    // Declared inside `Outer`'s scope, but rendered as `Decoy.State`.
    let (nested, _) = declare_test_class(&mut resolver, Some("Decoy"), "State", container_scope);

    assert_ne!(
        base_state, unrelated_state,
        "fixture must distinguish the structural answer from the textual one"
    );
    assert_eq!(
        resolver.lookup_class_member(unrelated, "State"),
        Some(unrelated_state),
        "fixture check: the textually named container inherits a different `State`"
    );
    assert_eq!(
        resolver.enclosing_class_def_id(nested),
        Some(container),
        "the container is the class owning the parent scope, not a name prefix"
    );
    assert_eq!(
        resolver
            .enclosing_class_def_id(nested)
            .and_then(|owner| resolver.lookup_class_member(owner, "State")),
        Some(base_state),
        "the redeclared slot must come from the structural container's base chain"
    );
}

/// Register a class the way the registration phase does: one DefId plus its own
/// scope, linked to the enclosing scope in both directions.
fn declare_test_class(
    resolver: &mut Resolver,
    enclosing: Option<&str>,
    leaf: &str,
    enclosing_scope: ScopeId,
) -> (DefId, ScopeId) {
    let def_id = resolver.alloc_def_id(crate::identity::DeclarationKind::Class, enclosing, leaf);
    let scope = resolver
        .scope_tree
        .create_scope(enclosing_scope, rumoca_ir_ast::ScopeKind::Class);
    resolver.scope_to_class_def.insert(scope, def_id);
    resolver.class_def_scopes.insert(def_id, scope);
    (def_id, scope)
}

#[test]
fn inherited_nested_redeclare_value_resolves_in_modifier_scope() {
    let source = r#"
model Replacement
  Real x;
end Replacement;
model Host
  replaceable Replacement item;
  model Replacement
    Real x;
  end Replacement;
end Host;
model Base
  Host h;
end Base;
model Derived
  extends Base(h(redeclare Replacement item));
end Derived;
"#;
    let tree = resolve_tree_source(source).into_inner();
    let expected = tree.definitions.classes["Replacement"].def_id;
    let ast::Expression::ClassModification { modifications, .. } =
        &tree.definitions.classes["Derived"].extends[0].modifications[0].expr
    else {
        panic!("fixture modifies h");
    };
    let ast::Expression::Modification {
        target: slot,
        value,
        ..
    } = &modifications[0]
    else {
        panic!("fixture redeclares item");
    };
    let ast::Expression::ClassModification { target, .. } = value.as_ref() else {
        panic!("fixture names the replacement type");
    };
    assert_eq!(slot.target_def_id(), None, "slot stays instance-owned");
    assert_eq!(
        target.target_def_id(),
        expected,
        "replacement uses declaring scope"
    );
}

#[test]
fn inherited_bound_nested_modifier_keeps_target_and_value_scopes_separate() {
    let source = r#"
model Element
  parameter Real x=1;
end Element;
model Base
  Element h;
end Base;
model Derived
  parameter Real x=4;
  extends Base(h(x(min=0)=x));
end Derived;
"#;
    let tree = resolve_tree_source(source).into_inner();
    let derived = &tree.definitions.classes["Derived"];
    let expected = derived.components["x"].def_id;
    let ast::Expression::ClassModification { modifications, .. } =
        &derived.extends[0].modifications[0].expr
    else {
        panic!("fixture modifies h");
    };
    let ast::Expression::Binary { lhs, rhs, .. } = &modifications[0] else {
        panic!("fixture binds a nested modification");
    };
    let ast::Expression::ClassModification { target, .. } = lhs.as_ref() else {
        panic!("fixture gives x an attribute");
    };
    assert_eq!(
        target.target_def_id(),
        None,
        "nested target stays instance-owned"
    );
    assert_eq!(
        find_comp_ref_def_id(rhs),
        expected,
        "value uses declaring scope"
    );
}
