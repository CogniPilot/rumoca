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
