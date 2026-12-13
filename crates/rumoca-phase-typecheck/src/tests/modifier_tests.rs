//! Component-modifier diagnostics on the class tree: unknown builtin,
//! nested, and class-member modifier names, and modifier value types.

use super::*;

#[test]
fn test_unknown_builtin_modifier_reports_error() {
    let source = r#"
        model Test
            Real x(startd = 1.0);
        end Test;
    "#;

    let parsed = parse(source);
    let resolved = resolve(parsed).expect("resolve should succeed");
    let result = typecheck(resolved);
    assert!(result.is_err(), "typecheck should reject unknown modifiers");

    let diags = result.expect_err("expected diagnostics");
    assert!(
        diags.iter().any(|d| d.code.as_deref() == Some("ET001")
            && d.message.contains("unknown modifier `startd`")),
        "expected unknown modifier diagnostic, got: {:?}",
        diags
    );
}

#[test]
fn test_unknown_builtin_modifier_startdt_reports_error() {
    let source = r#"
        model Test
            Real x(startdt = 1.0);
        end Test;
    "#;

    let parsed = parse(source);
    let resolved = resolve(parsed).expect("resolve should succeed");
    let result = typecheck(resolved);
    assert!(result.is_err(), "typecheck should reject unknown modifiers");

    let diags = result.expect_err("expected diagnostics");
    assert!(
        diags.iter().any(|d| d.code.as_deref() == Some("ET001")
            && d.message.contains("unknown modifier `startdt`")),
        "expected unknown modifier diagnostic, got: {:?}",
        diags
    );
}

#[test]
fn test_unknown_builtin_modifier_startdt_without_spaces_reports_error() {
    let source = r#"
        model Test
            Real x(startdt=1.0);
        end Test;
    "#;

    let parsed = parse(source);
    let resolved = resolve(parsed).expect("resolve should succeed");
    let result = typecheck(resolved);
    assert!(result.is_err(), "typecheck should reject unknown modifiers");

    let diags = result.expect_err("expected diagnostics");
    assert!(
        diags.iter().any(|d| d.code.as_deref() == Some("ET001")
            && d.message.contains("unknown modifier `startdt`")),
        "expected unknown modifier diagnostic, got: {:?}",
        diags
    );
}

#[test]
fn test_unknown_class_component_modifier_reports_error() {
    let source = r#"
        model PID
            parameter Real kp = 1.0;
        end PID;

        model Test
            PID pid(kps = 10.0);
        end Test;
    "#;

    let parsed = parse(source);
    let resolved = resolve(parsed).expect("resolve should succeed");
    let result = typecheck(resolved);
    assert!(
        result.is_err(),
        "typecheck should reject unknown class modifiers"
    );

    let diags = result.expect_err("expected diagnostics");
    assert!(
        diags
            .iter()
            .any(|d| d.code.as_deref() == Some("ET001")
                && d.message.contains("unknown modifier `kps`")),
        "expected unknown class modifier diagnostic, got: {:?}",
        diags
    );
}

#[test]
fn test_unknown_class_component_start_modifier_reports_error() {
    let source = r#"
        model Main
            Test t1(start=1), t2(start=2);
        end Main;

        model Test
            Real x;
        end Test;
    "#;

    let parsed = parse(source);
    let resolved = resolve(parsed).expect("resolve should succeed");
    let result = typecheck(resolved);
    assert!(
        result.is_err(),
        "typecheck should reject unknown class modifiers"
    );

    let diags = result.expect_err("expected diagnostics");
    assert!(
        diags.iter().any(|d| d.code.as_deref() == Some("ET001")
            && d.message.contains("unknown modifier `start`")),
        "expected unknown class start modifier diagnostic, got: {:?}",
        diags
    );
}

#[test]
fn test_unknown_nested_builtin_modifier_reports_error() {
    let source = r#"
        model Plane
            Real x;
            Real y;
            Real theta;
        end Plane;

        model Test
            Plane p1(x.star88t = 1.0);
        end Test;
    "#;

    let parsed = parse(source);
    let resolved = resolve(parsed).expect("resolve should succeed");
    let result = typecheck(resolved);
    assert!(
        result.is_err(),
        "typecheck should reject unknown nested builtin modifiers"
    );

    let diags = result.expect_err("expected diagnostics");
    assert!(
        diags.iter().any(|d| d.code.as_deref() == Some("ET001")
            && d.message.contains("unknown modifier `x.star88t`")),
        "expected unknown nested builtin modifier diagnostic, got: {:?}",
        diags
    );
}

#[test]
fn test_inherited_class_component_modifier_is_allowed() {
    let source = r#"
        model Base
            parameter Real kp = 1.0;
        end Base;

        model PID
            extends Base;
        end PID;

        model Test
            PID pid(kp = 10.0);
        end Test;
    "#;

    let parsed = parse(source);
    let resolved = resolve(parsed).expect("resolve should succeed");
    let result = typecheck(resolved);
    assert!(
        result.is_ok(),
        "typecheck should allow inherited class member modifiers"
    );
}

#[test]
fn test_builtin_start_modifier_type_mismatch_reports_error() {
    let source = r#"
        model Test
            Boolean df = true;
            Real v(start = df);
        end Test;
    "#;

    let parsed = parse(source);
    let resolved = resolve(parsed).expect("resolve should succeed");
    let result = typecheck(resolved);
    assert!(
        result.is_err(),
        "typecheck should reject incompatible builtin modifier types"
    );

    let diags = result.expect_err("expected diagnostics");
    assert!(
        diags.iter().any(|d| d.code.as_deref() == Some("ET002")
            && d.message.contains("modifier `start`")
            && d.message.contains("expects `Real`, found `Boolean`")),
        "expected modifier type mismatch diagnostic, got: {:?}",
        diags
    );
}

#[test]
fn test_builtin_fixed_modifier_type_mismatch_reports_error() {
    let source = r#"
        model Test
            Real v(fixed = 1);
        end Test;
    "#;

    let parsed = parse(source);
    let resolved = resolve(parsed).expect("resolve should succeed");
    let result = typecheck(resolved);
    assert!(
        result.is_err(),
        "typecheck should reject incompatible builtin modifier types"
    );

    let diags = result.expect_err("expected diagnostics");
    assert!(
        diags.iter().any(|d| d.code.as_deref() == Some("ET002")
            && d.message.contains("modifier `fixed`")
            && d.message.contains("expects `Boolean`")),
        "expected modifier type mismatch diagnostic, got: {:?}",
        diags
    );
}

/// MLS 3.7 §4.1: a protected element is modified only in an `extends`
/// clause; a component modifier naming one is refused by the element's name.
fn protected_modifier_diagnostics(source: &str) -> Option<String> {
    let resolved = resolve(parse(source)).expect("resolve should succeed");
    let diags = typecheck(resolved).err()?;
    diags
        .iter()
        .find(|d| d.code.as_deref() == Some("ET001") && d.message.contains("protected element"))
        .map(|d| d.message.clone())
}

#[test]
fn a_component_modifier_of_a_protected_element_is_refused_by_name() {
    let refusal = protected_modifier_diagnostics(
        r#"
        model Test
            model Plant
                Real x;
            protected
                parameter Real k = 1;
            equation
                x = k;
            end Plant;
            Plant p(k = 2);
        end Test;
    "#,
    )
    .expect("a protected element's modifier is refused");
    assert!(refusal.contains("protected element `k`"), "{refusal}");
    assert!(refusal.contains("component `p`"), "{refusal}");
}

#[test]
fn an_element_inherited_through_protected_extends_is_protected() {
    let refusal = protected_modifier_diagnostics(
        r#"
        model Test
            model Base
                parameter Real k = 1;
            end Base;
            model Plant
                Real x;
            protected
                extends Base;
            equation
                x = k;
            end Plant;
            Plant p(k = 2);
        end Test;
    "#,
    )
    .expect("an element inherited through a protected extends is protected");
    assert!(refusal.contains("protected element `k`"), "{refusal}");
}

#[test]
fn a_nested_modifier_of_a_protected_element_is_refused_by_name() {
    let refusal = protected_modifier_diagnostics(
        r#"
        model Test
            model Inner
                Real x;
            protected
                parameter Real k = 1;
            equation
                x = k;
            end Inner;
            model Plant
                Inner sub;
            end Plant;
            Plant p(sub(k = 2));
        end Test;
    "#,
    )
    .expect("a nested protected element's modifier is refused");
    assert!(refusal.contains("protected element `k`"), "{refusal}");
}

#[test]
fn public_elements_and_extends_modifiers_of_protected_elements_stay_legal() {
    for source in [
        r#"
        model Test
            model Plant
                parameter Real k = 1;
                Real x;
            equation
                x = k;
            end Plant;
            Plant p(k = 2);
        end Test;
    "#,
        r#"
        model Test
            model Plant
                Real x;
            protected
                parameter Real k = 1;
            equation
                x = k;
            end Plant;
            model Tuned
                extends Plant(k = 2);
            end Tuned;
            Tuned p;
        end Test;
    "#,
    ] {
        assert_eq!(protected_modifier_diagnostics(source), None, "{source}");
    }
}

/// MSL's own nested forms stay legal: an enumeration signal's attributes
/// (Modelica.Electrical.Digital's `y(start = ..., fixed = true)`) and an
/// element of a record this pass can't resolve.
#[test]
fn nested_modifications_of_attributes_and_unresolved_records_stay_legal() {
    let source = r#"
        model Test
            type Logic = enumeration('0', '1');
            model Gate
                output Logic y;
            equation
                y = Logic.'1';
            end Gate;
            model Delay
                Gate g;
            end Delay;
            Delay d(g(y(start = Logic.'0', fixed = true)));
        end Test;
    "#;
    assert_eq!(protected_modifier_diagnostics(source), None);
    let resolved = resolve(parse(source)).expect("resolve should succeed");
    if let Err(diags) = typecheck(resolved) {
        assert!(
            !diags.iter().any(|d| d.message.contains("unknown modifier")),
            "{diags:?}"
        );
    }
}
