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

#[test]
fn named_boolean_selects_the_required_builtin_operand() {
    for (binding, expr, rejected) in [
        (
            "constant Boolean k=true",
            "sqrt(if k then -1.0 else 4.0)",
            true,
        ),
        (
            "constant Boolean k=false",
            "sqrt(if k then -1.0 else 4.0)",
            false,
        ),
        (
            "constant Boolean k=true",
            "log(if not k then 1.0 else 0.0)",
            true,
        ),
        (
            "constant Boolean k=true",
            "if false then sqrt(if k then -1.0 else 4.0) else 2.0",
            false,
        ),
        (
            "parameter Boolean k=true",
            "sqrt(if k then -1.0 else 4.0)",
            false,
        ),
    ] {
        let tree = parsed_tree(&format!(
            "model Test {binding}; Real y; equation y={expr}; end Test;"
        ));
        let mut overlay = overlay_for(&tree, "Test", &["k", "y"]);
        let result = typecheck_instanced(&tree, &mut overlay, "Test");
        if rejected {
            let errors = result.expect_err(expr);
            assert!(
                errors.iter().any(|d| d.code.as_deref() == Some("ET012")),
                "{expr}: {errors:?}"
            );
        } else {
            result.expect(expr);
        }
    }
}

#[test]
fn source_coordinates_and_domains_follow_selected_values() {
    let cases = [
        ("if f[1] then sqrt(-1.0) else 2.0", Some("ET012")),
        ("if not f[1] then sqrt(-1.0) else 2.0", None),
        ("if f[1] then a[b[1]] else 2.0", Some("ET009")),
        ("if not f[1] then a[b[1]] else 2.0", None),
        ("a[({{1,3},{1,2}})[1,end]]", Some("ET009")),
        ("a[([1,3;1,2])[end,end]]", None),
        ("sqrt(if b[1]>2.0 then -1.0 else 4.0)", Some("ET012")),
        ("a[({3,1})[1]]", Some("ET009")),
        ("a[({3,1})[end]]", None),
        ("([10,20;30,40])[1,3]", Some("ET009")),
        ("([10,20;30,40])[1,2]", None),
        ("(if true then a else a)[end+1]", Some("ET009")),
        (
            "sqrt(if ({not false,false})[1] then -1.0 else 4.0)",
            Some("ET012"),
        ),
        ("sqrt(if size(a,1)>1.0 then -1.0 else 4.0)", Some("ET012")),
        ("a[size(if time>1 then a else a,1)+1]", Some("ET009")),
        ("a[if time>1 then 3 else 1]", None),
        ("a[b[1]]", Some("ET009")),
        ("a[b[end]]", None),
        ("a[b[end-1]]", Some("ET009")),
        ("a[b[p]]", None),
        ("a[size(if true then a else a,1)+1]", Some("ET009")),
        ("({10,20})[end+1]", Some("ET009")),
        ("sum(({10,20})[end+1:end])", None),
        ("if false then ({10,20})[1,1] else 2", Some("ET009")),
        ("sqrt(if f[1] then -1.0 else 4.0)", Some("ET012")),
        ("sqrt(if f[end] then -1.0 else 4.0)", None),
        ("sqrt(if size(a,1)>1 then -1.0 else 4.0)", Some("ET012")),
        ("if false then a[b[1]] else 10", None),
        ("sum(a[b[1]] for i in 1:0)", None),
    ];
    for (expr, expected) in cases {
        let tree = parsed_tree(&format!(
            "model Test Real a[2]; constant Integer b[2]={{3,1}}; constant Boolean f[2]={{true,false}};
             parameter Integer p=1; Real y; equation y={expr}; end Test;"
        ));
        let mut overlay = overlay_for(&tree, "Test", &["a", "b", "f", "p", "y"]);
        let result = typecheck_instanced(&tree, &mut overlay, "Test");
        if let Some(code) = expected {
            let errors = result.expect_err(expr);
            assert!(
                errors.iter().any(|d| d.code.as_deref() == Some(code)),
                "{expr}: {errors:?}"
            );
        } else {
            result.expect(expr);
        }
    }
}

#[test]
fn constant_array_dependencies_follow_the_writing_scope() {
    for (source, expected) in [
        (
            "constant Integer n=3; constant Boolean f[1]={n>2.0}; Real y=sqrt(if f[1] then -1.0 else 4.0);",
            Some("ET012"),
        ),
        (
            "constant Integer n=2; constant Boolean f[1]={n>2.0}; Real y=sqrt(if f[1] then -1.0 else 4.0);",
            None,
        ),
        (
            "constant Integer n=3; constant Integer b[1]={n}; Real y=a[b[1]];",
            Some("ET009"),
        ),
        (
            "constant Boolean k=true; constant Boolean f[1]={k}; Real y=sqrt(if f[1] then -1.0 else 4.0);",
            Some("ET012"),
        ),
        (
            "constant Integer n=2; constant Integer b[1]={n}; Real y=a[b[1]];",
            None,
        ),
        (
            "constant Boolean k=false; constant Boolean f[1]={k}; Real y=sqrt(if f[1] then -1.0 else 4.0);",
            None,
        ),
        (
            "constant Integer b[1]={m}; constant Integer m=n+1; constant Integer n=2; Real y=a[b[1]];",
            Some("ET009"),
        ),
        (
            "constant Integer n=3; constant Integer b[1]={n}; Real y=if false then a[b[1]] else 1;",
            None,
        ),
        (
            "constant Integer n=3; constant Integer b[1]={n}; Real y=sum(a[b[1]] for i in 1:0);",
            None,
        ),
        (
            "parameter Integer i=1; constant Integer n=3; constant Integer b[1]={n}; Real y=a[b[i]];",
            None,
        ),
        ("constant Integer n=2; C c(b={n}); Real y=c.y;", None),
        (
            "constant Integer n=3; D d(b={n}); Real y=d.y;",
            Some("ET009"),
        ),
        ("C c(n=2); Real y=c.y;", None),
        ("D d(n=3); Real y=d.y;", Some("ET009")),
    ] {
        let source=format!("model C constant Integer n=3; constant Integer b[1]={{n}}; constant Real a[2]={{10,20}}; Real y=a[b[1]]; end C;
            model D constant Integer n=2; constant Integer b[1]={{n}}; constant Real a[2]={{10,20}}; Real y=a[b[1]]; end D;
            model Test constant Real a[2]={{10,20}}; {source} end Test;");
        let resolved = resolve(parse(&source)).expect("resolved");
        let mut instanced =
            rumoca_phase_instantiate::instantiate(resolved, "Test").expect("instantiated");
        let result = typecheck_instanced(&instanced.tree, &mut instanced.overlay, "Test");
        if let Some(code) = expected {
            let errors = result.expect_err(&source);
            assert!(
                errors.iter().any(|e| e.code.as_deref() == Some(code)),
                "{source}: {errors:?}"
            );
        } else {
            result.expect(&source);
        }
    }
}

#[test]
fn constant_array_cycle_and_missing_modifier_scope_yield_no_fact() {
    let resolved = resolve(parse(
        "model Test constant Integer n=3; constant Integer b[1]={n}; Real y=b[1]; end Test;",
    ))
    .expect("resolved");
    let mut instanced =
        rumoca_phase_instantiate::instantiate(resolved, "Test").expect("instantiated");
    let types = TypeTable::new();
    let checker = TypeChecker::new();
    let overlay = &mut instanced.overlay;
    let id = |name: &str| {
        overlay
            .components
            .iter()
            .find(|(_, d)| {
                d.qualified_name
                    .parts
                    .last()
                    .is_some_and(|(part, _)| part == name)
            })
            .map(|(id, _)| *id)
            .expect("instance")
    };
    let (n, b, y) = (id("n"), id("b"), id("y"));
    let owner = overlay.components[&b].owner_class_id;
    let Some(Expression::ComponentReference(read)) = overlay.components[&y].binding.clone() else {
        panic!("array read")
    };
    let Some(Expression::Array { elements, .. }) = overlay.components[&b].binding.clone() else {
        panic!("constructor")
    };
    let has_value = |overlay: &InstanceOverlay| {
        InstanceSemanticScope::for_typecheck(overlay, &checker, &types)
            .constant_array(&read, owner, None)
            .is_some()
    };
    overlay.components.get_mut(&n).expect("n").type_id = types.integer();
    assert!(has_value(overlay));
    let value = overlay
        .components
        .get_mut(&n)
        .expect("n")
        .binding
        .replace(elements[0].clone());
    assert!(
        !has_value(overlay),
        "self-reference cannot establish an element"
    );
    overlay.components.get_mut(&n).expect("n").binding = value;
    let array = overlay.components.get_mut(&b).expect("b");
    array.binding_from_modification = true;
    array.binding_source = array.binding.clone();
    array.binding_source_scope = None;
    assert!(!has_value(overlay), "missing writer must not capture n");
}
