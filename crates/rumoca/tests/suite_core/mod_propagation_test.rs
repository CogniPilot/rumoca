//! Test modification propagation through nested components.
//!
//! This tests the pattern used in DFFREG: dFFR(n=n) should get n=2 when outer has n=2.

use rumoca_core::ComponentPath;
use rumoca_ir_ast as ast;
use rumoca_phase_instantiate::{InstantiationOutcome, instantiate_model_with_outcome};
use rumoca_phase_parse::parse_to_ast;
use rumoca_phase_resolve::resolve;
use rumoca_phase_typecheck::typecheck_instanced;

/// Helper: Find a component by qualified name in the overlay.
fn find_component<'a>(
    overlay: &'a ast::InstanceOverlay,
    name: &str,
) -> Option<&'a ast::InstanceData> {
    overlay
        .components
        .values()
        .find(|d| d.qualified_name.to_flat_string() == name)
}

fn disabled_contains(overlay: &ast::InstanceOverlay, path: &str) -> bool {
    overlay
        .disabled_components
        .contains(&ComponentPath::from_flat_path(path))
}

/// Helper: Assert that a component has the expected integer binding value.
fn assert_integer_binding(overlay: &ast::InstanceOverlay, comp_name: &str, expected: &str) {
    let data =
        find_component(overlay, comp_name).unwrap_or_else(|| panic!("{} should exist", comp_name));
    let binding = data
        .binding
        .as_ref()
        .unwrap_or_else(|| panic!("{} should have binding", comp_name));
    match binding {
        ast::Expression::Terminal {
            terminal_type: ast::TerminalType::UnsignedInteger,
            token,
            ..
        } => {
            assert_eq!(
                token.text.as_ref(),
                expected,
                "{} should have binding {}, got {}",
                comp_name,
                expected,
                token.text.as_ref()
            );
        }
        _ => panic!(
            "{} binding should be integer literal, got {:?}",
            comp_name, binding
        ),
    }
}

/// Helper: Assert that a component has the expected boolean binding value.
fn assert_bool_binding(overlay: &ast::InstanceOverlay, comp_name: &str, expected: &str) {
    let data =
        find_component(overlay, comp_name).unwrap_or_else(|| panic!("{} should exist", comp_name));
    let binding = data
        .binding
        .as_ref()
        .unwrap_or_else(|| panic!("{} should have binding", comp_name));
    match binding {
        ast::Expression::Terminal {
            terminal_type: ast::TerminalType::Bool,
            token,
            ..
        } => {
            assert_eq!(
                token.text.as_ref(),
                expected,
                "{} should have binding {}, got {}",
                comp_name,
                expected,
                token.text.as_ref()
            );
        }
        _ => panic!(
            "{} binding should be bool literal, got {:?}",
            comp_name, binding
        ),
    }
}

#[test]
fn test_array_component_modifier_reference_selects_scalar_element() {
    let source = r#"
        model Cell
            parameter Real x;
        end Cell;

        model Group
            parameter Real values[2];
            Cell cells[2](x = values);
        end Group;

        model Top
            Group group(values = {1.0, 2.0});
        end Top;
    "#;

    let (_tree, overlay) = instantiate_test_model(source, "Top");

    for (name, expected) in [("group.cells[1].x", "1.0"), ("group.cells[2].x", "2.0")] {
        let component =
            find_component(&overlay, name).unwrap_or_else(|| panic!("{name} should exist"));
        let ast::Expression::Terminal {
            terminal_type: ast::TerminalType::UnsignedReal,
            token,
            ..
        } = component
            .binding
            .as_ref()
            .unwrap_or_else(|| panic!("{name} should have a binding"))
        else {
            panic!("{name} should bind to one scalar array element");
        };
        assert_eq!(token.text.as_ref(), expected);
    }
}

#[test]
fn test_array_component_modifier_reference_selects_element_row() {
    let source = r#"
        model Tower
            parameter Real v_flow_rate[:];
        end Tower;

        model TowerGroup
            parameter Integer n = 2;
            parameter Real v_flow_rate[n, 3];
            Tower ct[n](v_flow_rate = v_flow_rate);
        end TowerGroup;

        model Top
            TowerGroup group(v_flow_rate = {{1.0, 2.0, 3.0}, {4.0, 5.0, 6.0}});
        end Top;
    "#;

    let (_tree, overlay) = instantiate_test_model(source, "Top");

    for (name, expected) in [
        ("group.ct[1].v_flow_rate", ["1.0", "2.0", "3.0"]),
        ("group.ct[2].v_flow_rate", ["4.0", "5.0", "6.0"]),
    ] {
        let component =
            find_component(&overlay, name).unwrap_or_else(|| panic!("{name} should exist"));
        assert!(
            component.binding_from_modification,
            "{name} binding should come from the array component modifier"
        );
        let ast::Expression::Array { elements, .. } = component
            .binding
            .as_ref()
            .unwrap_or_else(|| panic!("{name} should have a binding"))
        else {
            panic!("{name} should bind to one array row");
        };
        let actual = elements
            .iter()
            .map(|element| match element {
                ast::Expression::Terminal {
                    terminal_type: ast::TerminalType::UnsignedReal,
                    token,
                    ..
                } => token.text.as_ref(),
                other => panic!("{name} row should contain real literals, got {other:?}"),
            })
            .collect::<Vec<_>>();
        assert_eq!(actual, expected);
    }

    let first = find_component(&overlay, "group.ct[1].v_flow_rate")
        .expect("first tower v_flow_rate should exist");
    let ast::Expression::ComponentReference(source) = first
        .binding_source
        .as_ref()
        .expect("first tower should retain its symbolic modifier source")
    else {
        panic!("first tower modifier source should remain a component reference");
    };
    let [part] = source.parts.as_slice() else {
        panic!("first tower modifier source should be a single-part reference");
    };
    assert_eq!(part.ident.text.as_ref(), "v_flow_rate");
    let Some([ast::Subscript::Expression(ast::Expression::Terminal { token, .. })]) =
        part.subs.as_deref()
    else {
        panic!("first tower modifier source should retain its element index");
    };
    assert_eq!(token.text.as_ref(), "1");
}

/// Helper: Assert that a component has the expected dimensions.
fn assert_dims(overlay: &ast::InstanceOverlay, comp_name: &str, expected_dims: &[i64]) {
    let data =
        find_component(overlay, comp_name).unwrap_or_else(|| panic!("{} should exist", comp_name));
    assert_eq!(
        data.dims, expected_dims,
        "{} should have dims {:?}, got {:?}",
        comp_name, expected_dims, data.dims
    );
}

fn flat_expr_is_numeric_value(expr: &rumoca_core::Expression, expected: i64) -> bool {
    match expr {
        rumoca_core::Expression::Literal {
            value: rumoca_core::Literal::Integer(value),
            ..
        } => *value == expected,
        rumoca_core::Expression::Literal {
            value: rumoca_core::Literal::Real(value),
            ..
        } => (*value - expected as f64).abs() <= f64::EPSILON,
        _ => false,
    }
}

fn flat_expr_mentions_name(
    flat: &rumoca_ir_flat::Model,
    expr: &rumoca_core::Expression,
    needle: &str,
) -> bool {
    match expr {
        // A shared call is read through its one entry (MLS §7.2.3).
        rumoca_core::Expression::CallResult { id, .. } => {
            rumoca_core::CallResultTable::call_result(flat, *id)
                .is_some_and(|call| flat_expr_mentions_name(flat, call, needle))
        }
        rumoca_core::Expression::VarRef {
            name, subscripts, ..
        } => {
            name.as_str().contains(needle)
                || subscripts.iter().any(|subscript| match subscript {
                    rumoca_core::Subscript::Expr { expr, .. } => {
                        flat_expr_mentions_name(flat, expr, needle)
                    }
                    _ => false,
                })
        }
        rumoca_core::Expression::FieldAccess { base, field, .. } => {
            field.contains(needle) || flat_expr_mentions_name(flat, base, needle)
        }
        rumoca_core::Expression::FunctionCall { name, args, .. } => {
            name.as_str().contains(needle)
                || args
                    .iter()
                    .any(|expr| flat_expr_mentions_name(flat, expr, needle))
        }
        rumoca_core::Expression::BuiltinCall { args, .. }
        | rumoca_core::Expression::Array { elements: args, .. }
        | rumoca_core::Expression::Tuple { elements: args, .. } => args
            .iter()
            .any(|expr| flat_expr_mentions_name(flat, expr, needle)),
        rumoca_core::Expression::Binary { lhs, rhs, .. } => {
            flat_expr_mentions_name(flat, lhs, needle) || flat_expr_mentions_name(flat, rhs, needle)
        }
        rumoca_core::Expression::Unary { rhs, .. } => flat_expr_mentions_name(flat, rhs, needle),
        rumoca_core::Expression::StringConversion { value, format, .. } => {
            flat_expr_mentions_name(flat, value, needle)
                || format
                    .operands()
                    .any(|operand| flat_expr_mentions_name(flat, operand, needle))
        }
        rumoca_core::Expression::If {
            branches,
            else_branch,
            ..
        } => {
            branches.iter().any(|(cond, value)| {
                flat_expr_mentions_name(flat, cond, needle)
                    || flat_expr_mentions_name(flat, value, needle)
            }) || flat_expr_mentions_name(flat, else_branch, needle)
        }
        rumoca_core::Expression::Range {
            start, step, end, ..
        } => {
            flat_expr_mentions_name(flat, start, needle)
                || step
                    .as_ref()
                    .is_some_and(|expr| flat_expr_mentions_name(flat, expr, needle))
                || flat_expr_mentions_name(flat, end, needle)
        }
        rumoca_core::Expression::Index {
            base, subscripts, ..
        } => {
            flat_expr_mentions_name(flat, base, needle)
                || subscripts.iter().any(|subscript| match subscript {
                    rumoca_core::Subscript::Expr { expr, .. } => {
                        flat_expr_mentions_name(flat, expr, needle)
                    }
                    _ => false,
                })
        }
        rumoca_core::Expression::ArrayComprehension {
            expr,
            indices,
            filter,
            ..
        } => {
            flat_expr_mentions_name(flat, expr, needle)
                || indices
                    .iter()
                    .any(|index| flat_expr_mentions_name(flat, &index.range, needle))
                || filter
                    .as_ref()
                    .is_some_and(|expr| flat_expr_mentions_name(flat, expr, needle))
        }
        rumoca_core::Expression::Literal { .. } | rumoca_core::Expression::Empty { .. } => false,
    }
}

#[test]
fn test_modification_propagation_nested() {
    let source = r#"
        model SubModel
            parameter Integer n = 1;
            Real x[n];
        end SubModel;

        model Container
            parameter Integer n = 1;
            SubModel sub(n=n);
            Real y[n];
        end Container;

        model Test
            Container cont(n=2);
        end Test;
    "#;

    let stored_def = parse_to_ast(source, "<test>").expect("parse failed");
    let mut tree = ast::ClassTree::from_parsed(stored_def);
    tree.source_map.add("<test>", source);
    let parsed = ast::ParsedTree::new(tree);
    let resolved = resolve(parsed).expect("resolve failed");
    let tree = resolved.into_inner();

    let result = instantiate_model_with_outcome(&tree, "Test");
    let overlay = match result {
        InstantiationOutcome::Success(o) => o,
        InstantiationOutcome::NeedsInner { missing_inners, .. } => {
            panic!("Needs inner: {:?}", missing_inners);
        }
        InstantiationOutcome::Error(e) => {
            panic!("Error: {:?}", e);
        }
    };

    // Debug: print all component bindings
    println!("\n=== Component bindings ===");
    for (_def_id, data) in &overlay.components {
        let name = data.qualified_name.to_flat_string();
        if name.contains(".n") || name.ends_with(".x") || name.ends_with(".y") {
            println!(
                "  {}: binding={:?}, start={:?}, dims={:?}, dims_expr_len={}",
                name,
                data.binding,
                data.start,
                data.dims,
                data.dims_expr.len()
            );
        }
    }

    // Find cont.n and check its binding
    let outer_n = overlay
        .components
        .values()
        .find(|d| d.qualified_name.to_flat_string() == "cont.n")
        .expect("cont.n should exist");

    // cont.n should have binding = 2 (from Test's modification)
    let outer_n_binding = outer_n
        .binding
        .as_ref()
        .expect("cont.n should have binding");
    match outer_n_binding {
        ast::Expression::Terminal {
            terminal_type: ast::TerminalType::UnsignedInteger,
            token,
            ..
        } => {
            assert_eq!(token.text.as_ref(), "2", "cont.n should have binding 2");
        }
        _ => panic!(
            "cont.n binding should be integer literal, got {:?}",
            outer_n_binding
        ),
    }

    // Find cont.sub.n
    let inner_n = overlay
        .components
        .values()
        .find(|d| d.qualified_name.to_flat_string() == "cont.sub.n")
        .expect("cont.sub.n should exist");

    // cont.sub.n should have binding = 2 (propagated from cont.n via n=n modification)
    let inner_n_binding = inner_n
        .binding
        .as_ref()
        .expect("cont.sub.n should have binding");
    match inner_n_binding {
        ast::Expression::Terminal {
            terminal_type: ast::TerminalType::UnsignedInteger,
            token,
            ..
        } => {
            assert_eq!(
                token.text.as_ref(),
                "2",
                "cont.sub.n should have binding 2, got {}",
                token.text.as_ref()
            );
        }
        _ => panic!(
            "cont.sub.n binding should be integer literal, got {:?}",
            inner_n_binding
        ),
    }
}

#[test]
fn test_array_modifier_distribution_preserves_binding_source_scope() {
    let source = r#"
        record R
            Real p;
        end R;

        model Sub
            parameter R x[2];
        end Sub;

        model Top
            parameter Real a[2] = {1.0, 2.0};
            Sub s(x = {R(a[1]), R(a[2])});
        end Top;
    "#;

    let stored_def = parse_to_ast(source, "<test>").expect("parse failed");
    let mut tree = ast::ClassTree::from_parsed(stored_def);
    tree.source_map.add("<test>", source);
    let parsed = ast::ParsedTree::new(tree);
    let resolved = resolve(parsed).expect("resolve failed");
    let tree = resolved.into_inner();

    let overlay = match instantiate_model_with_outcome(&tree, "Top") {
        InstantiationOutcome::Success(o) => o,
        InstantiationOutcome::NeedsInner { missing_inners, .. } => {
            panic!("Needs inner: {:?}", missing_inners);
        }
        InstantiationOutcome::Error(e) => {
            panic!("Error: {:?}", e);
        }
    };

    let x1 = find_component(&overlay, "s.x[1]").expect("s.x[1] should exist");
    let x2 = find_component(&overlay, "s.x[2]").expect("s.x[2] should exist");

    assert!(
        x1.binding_from_modification,
        "s.x[1] should be marked as modifier-derived"
    );
    assert!(
        x2.binding_from_modification,
        "s.x[2] should be marked as modifier-derived"
    );
    assert!(
        x1.binding_source_scope.is_some(),
        "s.x[1] modifier binding should keep lexical source scope"
    );
    assert!(
        x2.binding_source_scope.is_some(),
        "s.x[2] modifier binding should keep lexical source scope"
    );
}

/// Test that typecheck_instanced evaluates dimensions correctly.
#[test]
fn test_dimension_evaluation_after_typecheck() {
    let source = r#"
        model SubModel
            parameter Integer n = 1;
            Real x[n];
        end SubModel;

        model Container
            parameter Integer n = 1;
            SubModel sub(n=n);
            Real y[n];
        end Container;

        model Test
            Container cont(n=2);
        end Test;
    "#;

    let stored_def = parse_to_ast(source, "<test>").expect("parse failed");
    let mut tree = ast::ClassTree::from_parsed(stored_def);
    tree.source_map.add("<test>", source);
    let parsed = ast::ParsedTree::new(tree);
    let resolved = resolve(parsed).expect("resolve failed");
    let tree = resolved.into_inner();

    let mut overlay = match instantiate_model_with_outcome(&tree, "Test") {
        InstantiationOutcome::Success(o) => o,
        InstantiationOutcome::NeedsInner { missing_inners, .. } => {
            panic!("Needs inner: {:?}", missing_inners);
        }
        InstantiationOutcome::Error(e) => {
            panic!("Error: {:?}", e);
        }
    };

    // Before typecheck, dimensions may still be symbolic (dims_expr) or already
    // concretized by instantiation-time modifier propagation.
    let sub_x_before = overlay
        .components
        .values()
        .find(|d| d.qualified_name.to_flat_string() == "cont.sub.x")
        .expect("cont.sub.x should exist");
    println!("\nBefore typecheck:");
    println!(
        "  cont.sub.x dims: {:?}, dims_expr_len: {}",
        sub_x_before.dims,
        sub_x_before.dims_expr.len()
    );
    assert!(
        (sub_x_before.dims.is_empty() && !sub_x_before.dims_expr.is_empty())
            || sub_x_before.dims == vec![2],
        "expected symbolic dims_expr or pre-evaluated dims=[2] before typecheck"
    );

    // Run typecheck_instanced
    let result = typecheck_instanced(&tree, &mut overlay, "");
    if let Err(diags) = result {
        println!("\nTypecheck errors:");
        for d in diags.iter() {
            println!("  {}", d.message);
        }
    }

    // After typecheck: check dimensions
    println!("\n=== After typecheck ===");
    for (_def_id, data) in &overlay.components {
        let name = data.qualified_name.to_flat_string();
        if name.ends_with(".x") || name.ends_with(".y") {
            println!(
                "  {}: dims={:?}, dims_expr_len={}",
                name,
                data.dims,
                data.dims_expr.len()
            );
        }
    }

    // Check that dimensions are evaluated correctly
    let sub_x = overlay
        .components
        .values()
        .find(|d| d.qualified_name.to_flat_string() == "cont.sub.x")
        .expect("cont.sub.x should exist");
    assert_eq!(sub_x.dims, vec![2], "cont.sub.x should have dimension [2]");

    let cont_y = overlay
        .components
        .values()
        .find(|d| d.qualified_name.to_flat_string() == "cont.y")
        .expect("cont.y should exist");
    assert_eq!(cont_y.dims, vec![2], "cont.y should have dimension [2]");
}

#[test]
fn test_nested_colon_parameter_binding_drives_size_dimension() {
    let source = r#"
        package P
            package Conversions
                function from_deg
                    input Real degree;
                    output Real radian;
                algorithm
                    radian := degree;
                end from_deg;
            end Conversions;

            block Kinematic
                parameter Real q_begin[:] = {0};
                parameter Real q_end[:] = {1};
                parameter Real qd_max[:] = {1};
                parameter Real qdd_max[:] = {1};
                final parameter Integer nout =
                    max([size(q_begin, 1); size(q_end, 1); size(qd_max, 1); size(qdd_max, 1)]);
                Real q[nout];
            end Kinematic;

            model PathPlanning
                import Cv = P.Conversions;
                parameter Integer naxis = 6;
                parameter Real angleBegDeg[naxis] = zeros(naxis);
                final parameter Real angleBeg[:] = Cv.from_deg(angleBegDeg);
                Kinematic path(
                    q_begin = angleBeg,
                    q_end = angleBeg,
                    qd_max = angleBeg,
                    qdd_max = angleBeg);
            end PathPlanning;

            model Test
                PathPlanning pathPlanning(
                    naxis = 6,
                    angleBegDeg = {1, 2, 3, 4, 5, 6});
            end Test;
        end P;
    "#;

    let stored_def = parse_to_ast(source, "<test>").expect("parse failed");
    let mut tree = ast::ClassTree::from_parsed(stored_def);
    tree.source_map.add("<test>", source);
    let parsed = ast::ParsedTree::new(tree);
    let resolved = resolve(parsed).expect("resolve failed");
    let tree = resolved.into_inner();
    let mut overlay = match instantiate_model_with_outcome(&tree, "P.Test") {
        InstantiationOutcome::Success(o) => o,
        InstantiationOutcome::NeedsInner { missing_inners, .. } => {
            panic!("Needs inner: {:?}", missing_inners);
        }
        InstantiationOutcome::Error(e) => {
            panic!("Error: {:?}", e);
        }
    };

    typecheck_instanced(&tree, &mut overlay, "P.Test").expect("typecheck should succeed");

    let q = find_component(&overlay, "pathPlanning.path.q").expect("path.q should exist");
    assert_eq!(q.dims, vec![6]);
}

#[test]
fn test_array_component_modifier_reference_typechecks_in_lexical_parent_scope() {
    let source = r#"
        model Sink
            parameter Real amplitude;
        end Sink;

        model Cell
            parameter Real V;
            Sink sink(final amplitude = V);
        end Cell;

        model Group
            parameter Real V[3];
            Cell cells[3](final V = V);
        end Group;

        model Top
            Group group;
        end Top;
    "#;

    let (tree, mut overlay) = instantiate_test_model(source, "Top");
    let scope_paths = ast::InstanceScopePaths::new(&tree, &overlay);
    let written_in = |scope: Option<ast::SourceScope>| {
        scope.map(|scope| {
            scope_paths
                .flat_name(scope)
                .expect("every written scope is in the instance tree")
        })
    };

    for index in 1..=3 {
        let cell_parameter_name = format!("group.cells[{index}].V");
        let cell_parameter = find_component(&overlay, &cell_parameter_name)
            .unwrap_or_else(|| panic!("{cell_parameter_name} should exist"));
        assert_eq!(
            written_in(cell_parameter.binding_source_scope),
            Some("group".to_string()),
            "{cell_parameter_name} binding must retain its enclosing lexical source scope"
        );

        let forwarded_name = format!("group.cells[{index}].sink.amplitude");
        let forwarded = find_component(&overlay, &forwarded_name)
            .unwrap_or_else(|| panic!("{forwarded_name} should exist"));
        assert_eq!(
            written_in(forwarded.binding_source_scope),
            Some(format!("group.cells[{index}]")),
            "{forwarded_name} binding must retain the scalar cell source scope"
        );
        assert_eq!(
            forwarded.binding_source.as_ref().map(ToString::to_string),
            Some("V".to_string()),
            "{forwarded_name} must retain the written scalar expression"
        );
        assert_eq!(
            forwarded.binding.as_ref().map(ToString::to_string),
            Some(format!("V[{index}]")),
            "{forwarded_name} must retain the resolved outer array value"
        );
    }

    typecheck_instanced(&tree, &mut overlay, "Top")
        .expect("source-scoped array element modifier bindings should typecheck");
}

/// Test that mimics the DFFREG structure more closely
/// DFFREG has: parameter n, dataIn[n], and DFFR dFFR(n=n) where DFFR also has dataIn[n]
#[test]
fn test_dffreg_like_structure() {
    // Mimics: DFFR has dataIn[n], DFFREG has dataIn[n] and DFFR dFFR(n=n), Example has DFFREG(n=2)
    let source = r#"
        connector DataIn = input Real;
        model DFFR
            parameter Integer n = 1;
            DataIn dataIn[n];
        end DFFR;
        model DFFREG
            parameter Integer n = 1;
            DataIn dataIn[n];
            DFFR dFFR(n=n);
        end DFFREG;
        model Example
            DFFREG dFFREG(n=2);
        end Example;
    "#;

    let (tree, mut overlay) = instantiate_test_model(source, "Example");

    // Debug output
    print_components_matching(&overlay, |name| {
        name.contains(".n") || name.ends_with("dataIn") || name.contains("dataIn[")
    });

    // Check binding propagation
    assert!(
        find_component(&overlay, "dFFREG.n")
            .unwrap()
            .binding
            .is_some()
    );
    assert_integer_binding(&overlay, "dFFREG.dFFR.n", "2");

    // Run typecheck and verify dimensions
    let _ = typecheck_instanced(&tree, &mut overlay, "");
    assert_dims(&overlay, "dFFREG.dataIn", &[2]);
    assert_dims(&overlay, "dFFREG.dFFR.dataIn", &[2]);
}

#[test]
fn test_inherited_component_start_modifier_from_extends_is_preserved() {
    let source = r#"
        connector BooleanInput = input Boolean;
        connector BooleanOutput = output Boolean;

        partial block PartialClockedSISO
            BooleanInput u;
            BooleanOutput y;
        end PartialClockedSISO;

        block UnitDelay
            extends PartialClockedSISO(u(final start = y_start));
            parameter Boolean y_start = true;
        equation
            y = previous(u);
        end UnitDelay;

        model Top
            UnitDelay delay;
        end Top;
    "#;

    let (_tree, overlay) = instantiate_test_model(source, "Top");
    let input = find_component(&overlay, "delay.u").expect("delay.u should be instantiated");
    let start = input
        .start
        .as_ref()
        .expect("extends modifier must preserve inherited input start attribute");

    match start {
        ast::Expression::ComponentReference(reference) => {
            assert_eq!(reference.to_string(), "y_start");
        }
        other => panic!("expected start to reference y_start, got {other:?}"),
    }
}

#[test]
fn test_nested_modifier_name_collision_prefers_local_component_mod() {
    // Reproduces the BatteryDischargeCharge pattern:
    // parent has `useHeatPort=false`, while nested component declares
    // `useHeatPort=true` in its own modifier list.
    let source = r#"
        model Child
            parameter Boolean useHeatPort = false;
        end Child;

        model Parent
            parameter Boolean useHeatPort = false;
            Child c(useHeatPort=true);
        end Parent;

        model Top
            Parent p(useHeatPort=false);
        end Top;
    "#;

    let (_tree, overlay) = instantiate_test_model(source, "Top");

    assert_bool_binding(&overlay, "p.useHeatPort", "false");
    assert_bool_binding(&overlay, "p.c.useHeatPort", "true");
}

#[test]
fn test_nested_boolean_modifier_resolves_in_parent_scope_for_conditionals() {
    // Reproduces the Electrical PowerConverters pattern:
    // outer component sets `useFilter=false` and nested class forwards
    // with `final useFilter=useFilter`. The nested conditional component
    // must see `false` and be disabled.
    let source = r#"
        model Filter
            Real u;
            Real y;
        equation
            y = u;
        end Filter;

        model PassThrough
            Real u;
            Real y;
        equation
            y = u;
        end PassThrough;

        model Signal2mPulse
            parameter Boolean useFilter = true;
            Filter filter if useFilter;
            PassThrough pass if not useFilter;
        end Signal2mPulse;

        model Wrapper
            parameter Boolean useFilter = true;
            Signal2mPulse twoPulse(final useFilter=useFilter);
        end Wrapper;

        model Top
            Wrapper p(useFilter=false);
        end Top;
    "#;

    let (_tree, overlay) = instantiate_test_model(source, "Top");

    assert_bool_binding(&overlay, "p.useFilter", "false");
    assert_bool_binding(&overlay, "p.twoPulse.useFilter", "false");

    assert!(
        disabled_contains(&overlay, "p.twoPulse.filter"),
        "filter should be disabled when useFilter resolves to false"
    );
    assert!(
        !disabled_contains(&overlay, "p.twoPulse.pass"),
        "pass should stay enabled when not useFilter is true"
    );

    let mut has_filter_members = false;
    let mut has_pass_members = false;
    for data in overlay.components.values() {
        let name = data.qualified_name.to_flat_string();
        if name.starts_with("p.twoPulse.filter.") {
            has_filter_members = true;
        }
        if name.starts_with("p.twoPulse.pass.") {
            has_pass_members = true;
        }
    }

    assert!(
        !has_filter_members,
        "disabled conditional component members should not be instantiated"
    );
    assert!(
        has_pass_members,
        "enabled alternative conditional component should be instantiated"
    );
}

#[test]
fn test_fill_modifier_resolves_forwarded_boolean_for_array_components() {
    // Regression for Polyphase-style modifiers:
    // `final useHeatPort=fill(useHeatPort, m)` on arrayed components must
    // resolve the forwarded parent boolean for each scalar element.
    let source = r#"
        connector HeatPort
            Real T;
            flow Real Q_flow;
        end HeatPort;

        model Leaf
            parameter Boolean useHeatPort = false;
            HeatPort heatPort if useHeatPort;
        end Leaf;

        model Wrapper
            parameter Integer m = 3;
            parameter Boolean useHeatPort = true;
            Leaf leaf[m](final useHeatPort=fill(useHeatPort, m));
        end Wrapper;

        model Top
            Wrapper w(useHeatPort=true, m=3);
        end Top;
    "#;

    let (_tree, overlay) = instantiate_test_model(source, "Top");

    assert_bool_binding(&overlay, "w.useHeatPort", "true");
    assert_bool_binding(&overlay, "w.leaf[1].useHeatPort", "true");
    assert_bool_binding(&overlay, "w.leaf[2].useHeatPort", "true");
    assert_bool_binding(&overlay, "w.leaf[3].useHeatPort", "true");

    for i in 1..=3 {
        let heat_port = format!("w.leaf[{i}].heatPort");
        let heat_port_t = format!("{heat_port}.T");
        assert!(
            !disabled_contains(&overlay, &heat_port),
            "{heat_port} should stay enabled"
        );
        assert!(
            find_component(&overlay, &heat_port_t).is_some(),
            "{heat_port_t} should be instantiated"
        );
    }
}

#[test]
fn test_nested_string_modifier_resolves_in_parent_scope_for_conditionals() {
    // Reproduces TerminalBox-style pattern:
    // terminalConnection is forwarded from a sibling record field
    // and drives conditional components with string comparisons.
    let source = r#"
        model Star
            Real v;
        equation
            v = 1.0;
        end Star;

        model Delta
            Real v;
        equation
            v = 2.0;
        end Delta;

        record Settings
            parameter String layout = "Y3";
            parameter String terminalConnection =
                if (layout == "Y3" or layout == "Y2") then "Y" else "D";
        end Settings;

        model TerminalBoxLike
            parameter Settings settings;
            parameter String terminalConnection = settings.terminalConnection;
            Star star if terminalConnection <> "D";
            Delta delta if terminalConnection == "D";
        end TerminalBoxLike;

        model Top
            TerminalBoxLike box(settings(layout="D3"));
        end Top;
    "#;

    let (_tree, overlay) = instantiate_test_model(source, "Top");

    // For layout = "D3", terminalConnection resolves to "D":
    // star must be disabled and delta must be enabled.
    assert!(
        disabled_contains(&overlay, "box.star"),
        "star should be disabled when terminalConnection resolves to D"
    );
    assert!(
        !disabled_contains(&overlay, "box.delta"),
        "delta should stay enabled when terminalConnection resolves to D"
    );

    let mut has_star_members = false;
    let mut has_delta_members = false;
    for data in overlay.components.values() {
        let name = data.qualified_name.to_flat_string();
        if name.starts_with("box.star.") {
            has_star_members = true;
        }
        if name.starts_with("box.delta.") {
            has_delta_members = true;
        }
    }

    assert!(
        !has_star_members,
        "disabled string-conditional branch should not be instantiated"
    );
    assert!(
        has_delta_members,
        "enabled string-conditional branch should be instantiated"
    );
}

#[test]
fn test_nested_enum_modifier_resolves_forwarded_parameter_for_conditionals() {
    // Reproduces nested forwarding like resolveInFrame=resolveInFrame:
    // the child conditional must evaluate against the forwarded parent enum value.
    let source = r#"
        type Mode = enumeration(a, c);

        model PathA
            Real y;
        equation
            y = 1.0;
        end PathA;

        model PathC
            Real y;
        equation
            y = 2.0;
        end PathC;

        model Child
            parameter Mode mode = Mode.a;
            PathA path_a if mode == Mode.a;
            PathC path_c if mode == Mode.c;
        end Child;

        model Wrapper
            parameter Mode mode = Mode.a;
            Child child(final mode=mode);
        end Wrapper;

        model Top
            Wrapper w(mode=Mode.c);
        end Top;
    "#;

    let (_tree, overlay) = instantiate_test_model(source, "Top");

    assert!(
        disabled_contains(&overlay, "w.child.path_a"),
        "path_a should be disabled when forwarded mode resolves to Mode.c"
    );
    assert!(
        !disabled_contains(&overlay, "w.child.path_c"),
        "path_c should stay enabled when forwarded mode resolves to Mode.c"
    );

    let mut has_path_a_members = false;
    let mut has_path_c_members = false;
    for data in overlay.components.values() {
        let name = data.qualified_name.to_flat_string();
        if name.starts_with("w.child.path_a.") {
            has_path_a_members = true;
        }
        if name.starts_with("w.child.path_c.") {
            has_path_c_members = true;
        }
    }

    assert!(
        !has_path_a_members,
        "disabled enum-conditional branch should not be instantiated"
    );
    assert!(
        has_path_c_members,
        "enabled enum-conditional branch should be instantiated"
    );
}

#[test]
fn test_constrainedby_mod_survives_redeclare_for_replaceable_component() {
    // Mirrors Clocked logical clock pattern:
    // replaceable C c constrainedby C(n=n), then redeclare c to a derived type.
    // The constraining-clause mod (n=n) must still configure the redeclared type.
    let source = r#"
        model BaseComb
            parameter Integer n = 0;
            Real u[n];
        end BaseComb;

        model AndComb
            extends BaseComb;
        end AndComb;

        partial model PartialLogical
            parameter Integer n = 2;
            replaceable BaseComb comb constrainedby BaseComb(n=n);
        end PartialLogical;

        model Conj
            extends PartialLogical(redeclare AndComb comb);
        end Conj;

        model Top
            Conj p;
        end Top;
    "#;

    let (tree, mut overlay) = instantiate_test_model(source, "Top");
    let _ = typecheck_instanced(&tree, &mut overlay, "");

    assert_integer_binding(&overlay, "p.comb.n", "2");
    assert_dims(&overlay, "p.comb.u", &[2]);
}

#[test]
fn test_record_constructor_defaults_preserve_colon_dimension_bindings() {
    let source = r#"
        record BaseData
            parameter Real[:,:] tabris = [1, 0; 2, 1];
        end BaseData;

        block TableUse
            parameter Real table[:, :] = fill(0.0, 0, 2);
            parameter Integer columns[:] = 2:size(table, 2);
            parameter Integer n = size(columns, 1);
            input Real u[n];
            output Real y[n];
        equation
            for i in 1:n loop
                y[i] = u[i];
            end for;
        end TableUse;

        model Top
            parameter BaseData mat = BaseData();
            TableUse tab(table = mat.tabris);
        equation
            tab.u[1] = 0;
        end Top;
    "#;

    let (tree, mut overlay) = instantiate_test_model(source, "Top");
    typecheck_instanced(&tree, &mut overlay, "")
        .expect("typecheck should infer dimensions through default record constructor fields");

    assert_dims(&overlay, "mat.tabris", &[2, 2]);
    assert_dims(&overlay, "tab.table", &[2, 2]);
    assert_dims(&overlay, "tab.columns", &[1]);
    assert_dims(&overlay, "tab.u", &[1]);
    assert_dims(&overlay, "tab.y", &[1]);
}

#[test]
fn test_record_binding_modifier_keeps_reference_instead_of_collapsing_to_constructor() {
    let source = r#"
        record CoreParameters
            parameter Integer m;
            parameter Real PRef = 0;
            parameter Real VRef = 100;
            parameter Real wRef = 1;
        end CoreParameters;

        record Data
            parameter Integer m = 3;
            parameter Real fsNominal = 50;
            parameter CoreParameters statorCoreParameters(
                m = m,
                PRef = 0,
                VRef = 100,
                wRef = 2 * 3.141592653589793 * fsNominal);
        end Data;

        model Machine
            parameter Integer m = 3;
            parameter Real fsNominal = 50;
            parameter CoreParameters statorCoreParameters(
                m = m,
                PRef = 0,
                VRef = 100,
                wRef = 2 * 3.141592653589793 * fsNominal);
        end Machine;

        model Top
            parameter Data aimcData(statorCoreParameters(PRef = 410, VRef = 387.9));
            Machine aimc(statorCoreParameters = aimcData.statorCoreParameters);
        end Top;
    "#;

    let (_tree, overlay) = instantiate_test_model(source, "Top");
    let comp = find_component(&overlay, "aimc.statorCoreParameters")
        .expect("aimc.statorCoreParameters should exist");
    let binding = comp
        .binding
        .as_ref()
        .expect("aimc.statorCoreParameters should have binding");

    let ast::Expression::ComponentReference(cref) = binding else {
        panic!(
            "expected component reference binding, got {:?}",
            comp.binding.as_ref()
        );
    };
    assert_eq!(
        cref.to_string(),
        "aimcData.statorCoreParameters",
        "record binding modifier should preserve record reference"
    );
}

#[test]
fn test_nested_record_parameter_alias_preserves_child_field_bindings() {
    let source = r#"
        record R
            parameter Real a = 1;
            parameter Real b = 2;
        end R;

        model Child
            parameter R rp;
        end Child;

        model Parent
            parameter R rp(a = 3, b = 4);
            Child c(final rp = rp);
        end Parent;

        model Top
            Parent p;
        end Top;
    "#;

    let compiled = rumoca::Compiler::new()
        .model("Top")
        .compile_str(source, "test.mo")
        .expect("Top should compile");

    let unbound = compiled.flat.unbound_fixed_parameters();
    assert!(
        !unbound
            .iter()
            .any(|name| name.as_str().starts_with("p.c.rp.")),
        "child record fields should not be unbound fixed parameters; unbound={:?}",
        unbound
    );

    let child_a = compiled
        .flat
        .variables
        .iter()
        .find(|(name, _)| name.as_str() == "p.c.rp.a")
        .and_then(|(_, var)| var.binding.as_ref())
        .expect("p.c.rp.a should have binding");
    let child_b = compiled
        .flat
        .variables
        .iter()
        .find(|(name, _)| name.as_str() == "p.c.rp.b")
        .and_then(|(_, var)| var.binding.as_ref())
        .expect("p.c.rp.b should have binding");

    assert!(
        flat_expr_mentions_name(&compiled.flat, child_a, "p.rp.a")
            || flat_expr_is_numeric_value(child_a, 3),
        "unexpected binding for p.c.rp.a: {:?}",
        child_a
    );
    assert!(
        flat_expr_mentions_name(&compiled.flat, child_b, "p.rp.b")
            || flat_expr_is_numeric_value(child_b, 4),
        "unexpected binding for p.c.rp.b: {:?}",
        child_b
    );
}

#[test]
fn test_nested_modifier_forwarding_keeps_outer_alias_scope() {
    let source = r#"
        record FrictionParameters
            parameter Real wRef = 1;
        end FrictionParameters;

        record Data
            parameter FrictionParameters frictionParameters(wRef = 3);
        end Data;

        model Friction
            parameter FrictionParameters frictionParameters;
        end Friction;

        model Machine
            parameter FrictionParameters frictionParameters;
            Friction friction(frictionParameters = frictionParameters);
        end Machine;

        model Top
            parameter Data data;
            Machine mach(frictionParameters = data.frictionParameters);
        end Top;
    "#;

    let compiled = rumoca::Compiler::new()
        .model("Top")
        .compile_str(source, "test.mo")
        .expect("Top should compile");

    let binding = compiled
        .flat
        .variables
        .iter()
        .find(|(name, _)| name.as_str() == "mach.friction.frictionParameters.wRef")
        .and_then(|(_, var)| var.binding.as_ref())
        .expect("mach.friction.frictionParameters.wRef should have binding");

    assert!(
        !flat_expr_mentions_name(&compiled.flat, binding, "mach.data.frictionParameters"),
        "nested modifier forwarding should not synthesize non-existent local alias path; binding={binding:?}"
    );
    // The binding may name an enclosing alias of the same field (#709 keeps it
    // attached to its resolved declaration); every hop must be a real variable
    // and the chain must end at the outer source.
    let mut source = binding;
    for _ in 0..8 {
        let rumoca_core::Expression::VarRef { name, .. } = source else {
            break;
        };
        if name.as_str() == "data.frictionParameters.wRef" {
            break;
        }
        source = compiled
            .flat
            .variables
            .iter()
            .find(|(candidate, _)| candidate.as_str() == name.as_str())
            .and_then(|(_, var)| var.binding.as_ref())
            .unwrap_or_else(|| panic!("alias hop {} has no bound variable", name.as_str()));
    }
    assert!(
        flat_expr_mentions_name(&compiled.flat, source, "data.frictionParameters")
            || flat_expr_is_numeric_value(source, 3),
        "nested modifier forwarding should preserve outer alias source; binding={binding:?}"
    );

    let unbound = compiled.flat.unbound_fixed_parameters();
    assert!(
        !unbound
            .iter()
            .any(|name| name.as_str() == "mach.friction.frictionParameters.wRef"),
        "forwarded nested record field should not be unbound fixed parameter; unbound={unbound:?}"
    );
}

#[test]
fn test_nested_modifier_on_array_component_selects_element_row() {
    let source = r#"
        record Curve
            parameter Real eta[:];
        end Curve;

        record Performance
            parameter Curve motorEfficiency(eta={1.0});
        end Performance;

        model Pump
            parameter Performance per;
            Real y = per.motorEfficiency.eta[1];
        end Pump;

        model Top
            parameter Real motorEta[2, 2] = {{0.87, 0.88}, {0.77, 0.78}};
            Pump pumps[2](per(motorEfficiency(eta=motorEta)));
            Pump shared[2](per(motorEfficiency(each eta={5, 6})));
        end Top;
    "#;

    let compiled = rumoca::Compiler::new()
        .model("Top")
        .compile_str(source, "test.mo")
        .expect("nested modifier should select one row for each array element");

    for index in 1..=2 {
        let name = format!("pumps[{index}].per.motorEfficiency.eta");
        let eta = compiled
            .flat
            .variables
            .get(&rumoca_core::VarName::new(&name))
            .unwrap_or_else(|| panic!("{name} should be present"));
        assert_eq!(eta.dims, vec![2]);
        match eta.binding.as_ref().expect("binding should be preserved") {
            rumoca_core::Expression::VarRef {
                name, subscripts, ..
            } => {
                assert_eq!(name.as_str(), "motorEta");
                assert!(
                    matches!(
                        subscripts.as_slice(),
                        [rumoca_core::Subscript::Index { value, .. }] if *value == index
                    ),
                    "expected row {index}, got {subscripts:?}"
                );
            }
            other => panic!("expected selected source row, got {other:?}"),
        }

        let shared = format!("shared[{index}].per.motorEfficiency.eta");
        let binding = compiled.flat.variables[&rumoca_core::VarName::new(&shared)]
            .binding
            .as_ref()
            .expect("each binding should be preserved");
        let rumoca_core::Expression::Array { elements, .. } = binding else {
            panic!("each modifier should keep the full array, got {binding:?}");
        };
        assert!(flat_expr_is_numeric_value(&elements[0], 5));
        assert!(flat_expr_is_numeric_value(&elements[1], 6));
    }
}

/// Helper: Parse source and instantiate a model.
fn instantiate_test_model(
    source: &str,
    model_name: &str,
) -> (ast::ClassTree, ast::InstanceOverlay) {
    let stored_def = parse_to_ast(source, "<test>").expect("parse failed");
    let mut tree = ast::ClassTree::from_parsed(stored_def);
    tree.source_map.add("<test>", source);
    let parsed = ast::ParsedTree::new(tree);
    let resolved = resolve(parsed).expect("resolve failed");
    let tree = resolved.into_inner();

    let overlay = match instantiate_model_with_outcome(&tree, model_name) {
        InstantiationOutcome::Success(o) => o,
        InstantiationOutcome::NeedsInner { missing_inners, .. } => {
            panic!("Needs inner: {:?}", missing_inners);
        }
        InstantiationOutcome::Error(e) => {
            panic!("Error: {:?}", e);
        }
    };
    (tree, overlay)
}

/// Which of min and max the instantiated component has.
fn bounds_of(source: &str, model: &str, component: &str) -> (bool, bool) {
    let (_tree, overlay) = instantiate_test_model(source, model);
    let data = find_component(&overlay, component)
        .unwrap_or_else(|| panic!("{component} should exist in {model}"));
    (data.min.is_some(), data.max.is_some())
}

const DOTTED_MODIFIER_LIBRARY: &str = r#"
    connector Port
        Real h;
        flow Real q;
    end Port;

    model C
        Port p;
    end C;
"#;

/// MLS 3.7 §7.2.4: a qualified name is a syntactic rewriting of the nested
/// modifier. Losing one is silent, since a bound is not needed to compile.
#[test]
fn dotted_modifier_targets_are_the_same_as_nested_ones() {
    for declaration in [
        "C c(p(h(min = 0, max = 5)));",
        "C c(p.h(min = 0, max = 5));",
        "C c(p(h.min = 0, h.max = 5));",
        "C c(p.h.min = 0, p.h.max = 5);",
    ] {
        let source = format!("{DOTTED_MODIFIER_LIBRARY} model Top {declaration} end Top;");
        assert_eq!(
            bounds_of(&source, "Top", "c.p.h"),
            (true, true),
            "{declaration}"
        );
    }
}

/// The example of MLS 3.7 §7.2.4, with bounds: attributes and value of one
/// component, designated by different qualified names.
#[test]
fn dotted_modifier_targets_merge_with_a_value_modifier() {
    let source = r#"
        model C4
            Real x;
        end C4;

        model Top
            C4 a(final x.min = 0, x.max = 5, x = 3.0);
        end Top;
    "#;
    assert_eq!(bounds_of(source, "Top", "a.x"), (true, true));
    assert_real_binding(source, "Top", "a.x", "3.0");
}

fn assert_real_binding(source: &str, model: &str, component: &str, expected: &str) {
    let (_tree, overlay) = instantiate_test_model(source, model);
    let data = find_component(&overlay, component)
        .unwrap_or_else(|| panic!("{component} should exist in {model}"));
    let Some(ast::Expression::Terminal { token, .. }) = data.binding.as_ref() else {
        panic!(
            "{component} should have a literal binding, got {:?}",
            data.binding
        );
    };
    assert_eq!(token.text.as_ref(), expected);
}

#[test]
fn dotted_modifier_targets_in_extends_clauses() {
    let library = format!(
        "{DOTTED_MODIFIER_LIBRARY}
        model E
            extends C(p.h(min = 0));
        end E;
        model Nested
            extends C(p(h(min = 0)));
        end Nested;"
    );
    for (declaration, expected) in [
        ("Nested c;", (true, false)),
        ("E c;", (true, false)),
        // The instance adds to what the extends clause states
        ("E c(p.h(max = 5));", (true, true)),
        ("E c(p(h(max = 5)));", (true, true)),
    ] {
        let source = format!("{library} model Top {declaration} end Top;");
        assert_eq!(
            bounds_of(&source, "Top", "c.p.h"),
            expected,
            "{declaration}"
        );
    }
}

/// A target refers to an inherited component, also when that has the name of
/// the base class. Through an array of components, `each` applies per element.
#[test]
fn dotted_modifier_target_named_like_the_base_class() {
    let source = r#"
        package Lib
            connector Port
                input Real q;
            end Port;

            partial model ports
                parameter Integer n = 0;
                Port ports[n];
            end ports;
        end Lib;

        model E
            extends Lib.ports(ports.q(each min = 0));
        end E;

        model Top
            E c(n = 2);
        end Top;
    "#;
    assert_eq!(bounds_of(source, "Top", "c.ports[1].q"), (true, false));
    assert_eq!(bounds_of(source, "Top", "c.ports[2].q"), (true, false));
}

/// A quoted identifier is one name, as all names in Base Modelica are.
#[test]
fn quoted_modifier_target_keeps_its_dots() {
    let source = r#"
        model Inner
            Real 'a.b';
        end Inner;

        model Top
            Inner c('a.b'(min = 0));
        end Top;
    "#;
    assert_eq!(bounds_of(source, "Top", "c.'a.b'"), (true, false));
}

/// Helper: Print components matching a predicate.
fn print_components_matching<F>(overlay: &ast::InstanceOverlay, predicate: F)
where
    F: Fn(&str) -> bool,
{
    println!("\n=== Component bindings ===");
    for (_def_id, data) in &overlay.components {
        let name = data.qualified_name.to_flat_string();
        if predicate(&name) {
            println!(
                "  {}: binding={:?}, dims={:?}",
                name,
                data.binding.as_ref().map(|_| "..."),
                data.dims
            );
        }
    }
}

#[test]
fn test_flowmodel_modifier_keeps_enclosing_port_scope() {
    let source = r#"
        package Medium
          function setState_p
            input Real p;
            output Real s;
          algorithm
            s := p;
          end setState_p;
        end Medium;

        connector FluidPort
          Real p;
          flow Real m_flow;
        end FluidPort;

        model FlowModel
          parameter Real states[2];
          Real m_flows[1];
        end FlowModel;

        model StaticPipe
          FluidPort port_a;
          FluidPort port_b;
          FlowModel flowModel(states={
            Medium.setState_p(port_a.p),
            Medium.setState_p(port_b.p)});
        equation
          port_a.m_flow = flowModel.m_flows[1];
        end StaticPipe;

        model Top
          StaticPipe pipe;
        end Top;
    "#;

    let flat = rumoca::Compiler::new()
        .model("Top")
        .compile_str_flat(source, "test.mo")
        .expect("Top should flatten");

    let flat_dump = format!("{flat:#?}");
    assert!(
        !flat_dump.contains("pipe.flowModel.port_a.p"),
        "flowModel modifier should resolve port_a.p in enclosing scope, got over-qualified ref"
    );
    assert!(
        flat_dump.contains("pipe.port_a.p"),
        "expected canonical enclosing connector pressure path in flattened model"
    );
}
