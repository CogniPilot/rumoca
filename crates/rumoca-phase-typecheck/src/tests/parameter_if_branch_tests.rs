//! MLS §8.3.4: a parameter if-equation contributes only the equations of the
//! branch selected at translation time, so the branches that are not selected
//! are removed before the array-bounds rule of MLS §10.5.1 applies to them.
use super::*;

fn parsed_tree(source: &str) -> ClassTree {
    let parsed = parse(source);
    resolve(parsed)
        .expect("resolve should succeed")
        .into_inner()
}

fn overlay_for(tree: &ClassTree, model_name: &str, component_names: &[&str]) -> InstanceOverlay {
    let model = tree
        .get_class_by_qualified_name(model_name)
        .expect("model class");
    let mut overlay = InstanceOverlay::new();
    for name in component_names {
        add_instanced_component(
            &mut overlay,
            &format!("{model_name}.{name}"),
            model.components.get(*name).expect("model component"),
            true,
        );
    }
    overlay
}

#[test]
fn unselected_parameter_if_branch_is_not_bounds_checked() {
    let source = r#"
        model Test
            parameter Integer n = 1;
            Real x[n];
            Real y;
        equation
            x[1] = 1.0;
            if n == 1 then
                y = x[1];
            else
                y = x[2];
            end if;
        end Test;
    "#;
    let tree = parsed_tree(source);
    let mut overlay = overlay_for(&tree, "Test", &["n", "x", "y"]);

    typecheck_instanced(&tree, &mut overlay, "Test")
        .expect("a branch removed at translation time carries no subscript obligation");
}

#[test]
fn selected_parameter_if_branch_is_still_bounds_checked() {
    let source = r#"
        model Test
            parameter Integer n = 1;
            Real x[n];
            Real y;
        equation
            x[1] = 1.0;
            if n == 1 then
                y = x[2];
            else
                y = x[1];
            end if;
        end Test;
    "#;
    let tree = parsed_tree(source);
    let mut overlay = overlay_for(&tree, "Test", &["n", "x", "y"]);

    let diagnostics = typecheck_instanced(&tree, &mut overlay, "Test")
        .expect_err("the selected branch is part of the model and keeps its bounds obligation");
    assert!(
        diagnostics
            .iter()
            .any(|diagnostic| diagnostic.code.as_deref() == Some("ET009")),
        "expected ET009 for the selected branch, got: {diagnostics:?}"
    );
}

#[test]
fn simulation_time_if_condition_keeps_every_branch_checked() {
    let source = r#"
        model Test
            Real level;
            Real x[1];
            Real y;
        equation
            level = 1.0;
            x[1] = 1.0;
            if level > 0.0 then
                y = x[1];
            else
                y = x[2];
            end if;
        end Test;
    "#;
    let tree = parsed_tree(source);
    let mut overlay = overlay_for(&tree, "Test", &["level", "x", "y"]);

    // MLS §§3.3 and 8.3.4: both branches are typed, but neither read is
    // unconditionally evaluated. A value check here would reject a legal
    // guarded access even when the other branch is selected throughout.
    typecheck_instanced(&tree, &mut overlay, "Test")
        .expect("a dynamic guard leaves the value obligation conditional");

    // Check both arms independently. Neither rank nor index type depends
    // on which value is actually read.
    for arm in ["y = x[1];", "y = x[2];"] {
        for invalid in ["y = x[1,1];", "y = x[true];"] {
            let source = source.replace(arm, invalid);
            let tree = parsed_tree(&source);
            let mut overlay = overlay_for(&tree, "Test", &["level", "x", "y"]);
            let diagnostics = typecheck_instanced(&tree, &mut overlay, "Test")
                .expect_err("a simulation-time condition keeps both branches in the model");
            assert!(
                diagnostics
                    .iter()
                    .any(|d| d.code.as_deref() == Some("ET009")),
                "expected ET009 for {arm} replaced with {invalid}, got: {diagnostics:?}"
            );
        }
    }
}

#[test]
fn event_bodies_are_typed_without_assuming_a_trigger() {
    for (section, assign) in [("equation", "="), ("algorithm", ":=")] {
        let source = format!(
            "model Test discrete Real y(start=0, fixed=true); {section} when false then y {assign} sqrt(-1.0); end when; end Test;"
        );
        let tree = parsed_tree(&source);
        let mut overlay = overlay_for(&tree, "Test", &["y"]);
        typecheck_instanced(&tree, &mut overlay, "Test").expect("no event body value is required");
        let tree = parsed_tree(&source.replace("sqrt(-1.0)", "sqrt(true)"));
        let mut overlay = overlay_for(&tree, "Test", &["y"]);
        let errors = typecheck_instanced(&tree, &mut overlay, "Test").expect_err("invalid type");
        assert!(errors.iter().any(|d| d.code.as_deref() == Some("ET002")));
    }
}

#[test]
fn grouped_reference_checks_rank_always_and_bounds_only_on_demand() {
    for (expr, rejected) in [
        ("((a))[end+1]", true),
        ("(a)[end]", false),
        ("(a)[-1]", true),
        ("sum((a)[end+1:end])", false),
        ("if false then (a)[3] else 10", false),
        ("if false then (a)[true] else 10", true),
        ("if false then (a)[1,1] else 10", true),
    ] {
        let tree = parsed_tree(&format!(
            "model Test Real a[2]; Real y; equation y={expr}; end Test;"
        ));
        let mut overlay = overlay_for(&tree, "Test", &["a", "y"]);
        let result = typecheck_instanced(&tree, &mut overlay, "Test");
        if rejected {
            let errors = result.expect_err(expr);
            assert!(
                errors.iter().any(|d| d.code.as_deref() == Some("ET009")),
                "{expr}: {errors:?}"
            );
        } else {
            result.expect(expr);
        }
    }
}

#[test]
fn constant_index_proofs_bind_the_current_axis_and_instance() {
    for (expr, rejected) in [
        ("a[n]", true),
        ("(a)[n-1]", false),
        ("a[size(a,1)+1]", true),
        ("a[size(a,1)]", false),
        ("a[if true then end+1 else 1]", true),
        ("a[if flag then 3 else 2]", true),
        ("a[if false then n else end]", false),
        ("a[if time>1 then n else 1]", false),
        ("sum(a[n] for n in 1:2)", false),
        ("sum(a[n:end])", false),
        ("a[p]", false),
    ] {
        let tree = parsed_tree(&format!(
            "model Test Real a[2]; constant Integer n=3; constant Boolean flag=true;
             parameter Integer p=3; Real y; equation y={expr}; end Test;"
        ));
        let mut overlay = overlay_for(&tree, "Test", &["a", "n", "flag", "p", "y"]);
        let result = typecheck_instanced(&tree, &mut overlay, "Test");
        if rejected {
            let errors = result.expect_err(expr);
            assert!(
                errors.iter().any(|d| d.code.as_deref() == Some("ET009")),
                "{expr}: {errors:?}"
            );
        } else {
            result.expect(expr);
        }
    }
}
