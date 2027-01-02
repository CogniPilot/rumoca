use super::*;
use rumoca_ir_ast as ast;

/// Helper to create a token with text for testing.
fn make_token(text: &str) -> rumoca_core::Token {
    rumoca_core::Token {
        text: std::sync::Arc::from(text),
        location: rumoca_core::Location::default(),
        token_number: 0,
        token_type: 0,
    }
}

fn make_location(file_name: &str, start: u32, end: u32) -> rumoca_core::Location {
    rumoca_core::Location {
        source: rumoca_core::SourceId::from_source_name(file_name),
        start,
        end,
        ..Default::default()
    }
}

fn make_token_at(text: &str, file_name: &str, start: u32, end: u32) -> rumoca_core::Token {
    rumoca_core::Token {
        text: std::sync::Arc::from(text),
        location: make_location(file_name, start, end),
        token_number: 0,
        token_type: 0,
    }
}

/// Helper to create a Name for testing.
fn make_name(text: &str) -> rumoca_ir_ast::Name {
    rumoca_ir_ast::Name {
        resolved_path: Vec::new(),
        absolute: false,
        name: vec![make_token(text)],
        def_id: None,
    }
}

fn make_int_expr(value: i64) -> ast::Expression {
    ast::Expression::Terminal {
        terminal_type: ast::TerminalType::UnsignedInteger,
        token: make_token(&value.to_string()),
        span: rumoca_core::Span::DUMMY,
    }
}

fn terminal_text(expr: &ast::Expression) -> &str {
    match expr {
        ast::Expression::Terminal { token, .. } => token.text.as_ref(),
        other => panic!("expected terminal expression, got {other:?}"),
    }
}

fn make_bool_expr(value: bool) -> ast::Expression {
    ast::Expression::Terminal {
        terminal_type: ast::TerminalType::Bool,
        token: make_token(if value { "true" } else { "false" }),
        span: rumoca_core::Span::DUMMY,
    }
}

fn make_if_expr(
    condition: ast::Expression,
    then_expr: ast::Expression,
    else_expr: ast::Expression,
) -> ast::Expression {
    ast::Expression::If {
        branches: vec![(condition, then_expr)],
        else_branch: std::sync::Arc::new(else_expr),
        span: rumoca_core::Span::DUMMY,
    }
}

fn test_span() -> rumoca_core::Span {
    rumoca_core::Span::from_offsets(
        rumoca_core::SourceId::from_source_name("phase_instantiate_tests_source_7.mo"),
        0,
        1,
    )
}

fn make_string_expr_with_span(value: &str, span: rumoca_core::Span) -> ast::Expression {
    ast::Expression::Terminal {
        terminal_type: ast::TerminalType::String,
        token: make_token(value),
        span,
    }
}

fn make_string_expr(value: &str) -> ast::Expression {
    make_string_expr_with_span(value, rumoca_core::Span::DUMMY)
}

fn make_comp_ref_expr(names: &[&str]) -> ast::Expression {
    let mut reference = ast::ComponentReference {
        local: false,
        parts: names
            .iter()
            .map(|name| ast::ComponentRefPart {
                ident: make_token(name),
                subs: None,
                def_id: None,
            })
            .collect(),
        span: rumoca_core::Span::DUMMY,
        qualified_display_name: None,
    };
    if let ["StateSelect", literal] = names
        && let Some(id) = state_select_test_id(literal)
    {
        reference.set_target_def_id(Some(id));
    }
    ast::Expression::ComponentReference(reference)
}

fn state_select_test_id(literal: &str) -> Option<rumoca_core::DefId> {
    ["never", "avoid", "default", "prefer", "always"]
        .iter()
        .position(|name| *name == literal)
        .map(|index| rumoca_core::DefId::new(60_010 + index as u64))
}

fn state_select_test_tree() -> ast::ClassTree {
    let mut tree = ast::ClassTree::default();
    for literal in ["never", "avoid", "default", "prefer", "always"] {
        tree.scope_tree.add_predefined_member(
            rumoca_core::ComponentPath::from_parts(["StateSelect", literal]),
            state_select_test_id(literal).unwrap(),
        );
    }
    tree
}

fn make_eval_ctx<'a>(
    tree: &'a ast::ClassTree,
    mod_env: &'a ast::ModificationEnvironment,
    effective_components: &'a IndexMap<String, ast::Component>,
) -> InstantiateEvalCtx<'a> {
    make_eval_ctx_with(
        tree,
        mod_env,
        effective_components,
        &rumoca_eval_ast::eval_instantiate::NoScopePaths,
    )
}

/// An evaluation context whose modifications name scopes `scope_paths` knows.
fn make_eval_ctx_with<'a>(
    tree: &'a ast::ClassTree,
    mod_env: &'a ast::ModificationEnvironment,
    effective_components: &'a IndexMap<String, ast::Component>,
    scope_paths: &'a dyn ast::ScopePaths,
) -> InstantiateEvalCtx<'a> {
    InstantiateEvalCtx {
        tree,
        mod_env,
        effective_components,
        resolvers: Resolvers::new(resolve_effective_components_for_eval, scope_paths),
    }
}

fn make_comp_ref_expr_at(names: &[&str], file_name: &str, start: u32, end: u32) -> ast::Expression {
    ast::Expression::ComponentReference(ast::ComponentReference {
        local: false,
        parts: names
            .iter()
            .enumerate()
            .map(|(index, name)| ast::ComponentRefPart {
                ident: make_token_at(
                    name,
                    file_name,
                    start + u32::try_from(index).unwrap(),
                    end + u32::try_from(index).unwrap(),
                ),
                subs: None,
                def_id: None,
            })
            .collect(),
        span: rumoca_core::Span::DUMMY,
        qualified_display_name: None,
    })
}

fn make_resolved_comp_ref_expr_at(
    name: &str,
    def_id: DefId,
    file_name: &str,
    start: u32,
    end: u32,
) -> ast::Expression {
    ast::Expression::ComponentReference(ast::ComponentReference {
        local: false,
        parts: vec![ast::ComponentRefPart {
            ident: make_token_at(name, file_name, start, end),
            subs: None,
            def_id: Some(def_id),
        }],
        span: rumoca_core::Span::DUMMY,
        qualified_display_name: None,
    })
}

fn make_binary_expr(
    op: rumoca_core::OpBinary,
    lhs: ast::Expression,
    rhs: ast::Expression,
) -> ast::Expression {
    ast::Expression::Binary {
        op,
        lhs: std::sync::Arc::new(lhs),
        rhs: std::sync::Arc::new(rhs),
        span: rumoca_core::Span::DUMMY,
    }
}

fn make_component(name: &str, type_name: &str, type_def_id: Option<DefId>) -> ast::Component {
    ast::Component {
        name: name.to_string(),
        name_token: make_token(name),
        type_name: make_name(type_name),
        type_def_id,
        ..ast::Component::empty_with_span(test_span())
    }
}

fn class_with_component(
    class_name: &str,
    class_def_id: DefId,
    class_range: (u32, u32),
    component: ast::Component,
) -> ast::ClassDef {
    let mut class = ast::ClassDef {
        def_id: Some(class_def_id),
        name: make_token_at(class_name, "scope.mo", class_range.0, class_range.0 + 1),
        location: make_location("scope.mo", class_range.0, class_range.1),
        ..Default::default()
    };
    class.components.insert(component.name.clone(), component);
    class
}

fn context_with_source_scope_tree(classes: Vec<ast::ClassDef>) -> InstantiateContext {
    let mut tree = ast::ClassTree::new();
    for class in classes {
        tree.definitions
            .classes
            .insert(class.name.text.to_string(), class);
    }
    let mut ctx = InstantiateContext::new();
    ctx.index_source_scopes(&tree);
    ctx
}

#[test]
fn test_extract_attributes_preserves_local_fixed_with_local_start() {
    let mut comp = make_component("x", "Real", None);
    comp.modifications
        .insert("start".to_string(), make_int_expr(1));
    comp.modifications
        .insert("fixed".to_string(), make_bool_expr(true));

    let tree = ast::ClassTree::default();
    let mod_env = ast::ModificationEnvironment::new();
    let effective_components = IndexMap::default();
    let eval_ctx = make_eval_ctx(&tree, &mod_env, &effective_components);
    let attrs = extract_attributes(&comp, &mod_env, "x", &eval_ctx, &[])
        .expect("valid attributes should extract");

    assert!(attrs.start.is_some());
    assert_eq!(attrs.fixed, Some(vec![true]));
}

#[test]
fn test_extract_attributes_preserves_local_fixed_with_outer_start() {
    let mut comp = make_component("x", "Real", None);
    comp.modifications
        .insert("fixed".to_string(), make_bool_expr(true));

    let mut mod_env = ast::ModificationEnvironment::new();
    mod_env.add(
        ast::QualifiedName::from_dotted("x.start"),
        ast::ModificationValue::simple(make_int_expr(2), 1),
    );

    let tree = ast::ClassTree::default();
    let effective_components = IndexMap::default();
    let eval_ctx = make_eval_ctx(&tree, &mod_env, &effective_components);
    let attrs = extract_attributes(&comp, &mod_env, "x", &eval_ctx, &[])
        .expect("valid attributes should extract");

    assert!(attrs.start.is_some());
    assert_eq!(attrs.fixed, Some(vec![true]));
}

#[test]
fn test_extract_attributes_does_not_default_an_unresolved_outer_fixed() {
    let mut comp = make_component("x", "Real", None);
    comp.modifications
        .insert("fixed".to_string(), make_bool_expr(true));
    let mut mod_env = ast::ModificationEnvironment::new();
    mod_env.add(
        ast::QualifiedName::from_dotted("x.fixed"),
        ast::ModificationValue::simple(make_comp_ref_expr(&["unsettled"]), 1),
    );
    let tree = ast::ClassTree::default();
    let effective_components = IndexMap::default();
    let eval_ctx = make_eval_ctx(&tree, &mod_env, &effective_components);
    let error = extract_attributes(&comp, &mod_env, "x", &eval_ctx, &[])
        .expect_err("an overriding fixed expression must not use the local default");
    assert!(matches!(
        *error,
        InstantiateError::UnsupportedFixedAttribute { .. }
    ));
}

#[test]
fn test_extract_attributes_preserves_nonuniform_fixed_values() {
    // MLS §4.8.6: a `fixed` modifier on an array component is itself an array
    // of the component's dimensions, and each element governs the corresponding
    // component element independently. Differing values must be retained per
    // element, not collapsed or rejected.
    let mut comp = make_component("x", "Real", None);
    comp.modifications.insert(
        "fixed".to_string(),
        ast::Expression::Array {
            elements: vec![make_bool_expr(true), make_bool_expr(false)],
            kind: rumoca_core::ArrayConstructor::Array,
            span: Span::DUMMY,
        },
    );
    let tree = ast::ClassTree::default();
    let mod_env = ast::ModificationEnvironment::new();
    let effective_components = IndexMap::default();
    let eval_ctx = make_eval_ctx(&tree, &mod_env, &effective_components);
    let attrs = extract_attributes(&comp, &mod_env, "x", &eval_ctx, &[])
        .expect("a Boolean array fixed modifier is a valid per-element attribute");
    assert_eq!(attrs.fixed, Some(vec![true, false]));
}

#[test]
fn test_extract_attributes_outer_state_select_overrides_local() {
    let mut comp = make_component("x", "Real", None);
    comp.modifications.insert(
        "stateSelect".to_string(),
        make_comp_ref_expr(&["StateSelect", "prefer"]),
    );

    let mut mod_env = ast::ModificationEnvironment::new();
    mod_env.add(
        ast::QualifiedName::from_dotted("x.stateSelect"),
        ast::ModificationValue::simple(make_comp_ref_expr(&["StateSelect", "never"]), 1),
    );

    let tree = state_select_test_tree();
    let effective_components = IndexMap::default();
    let eval_ctx = make_eval_ctx(&tree, &mod_env, &effective_components);
    let attrs = extract_attributes(&comp, &mod_env, "x", &eval_ctx, &[])
        .expect("valid attributes should extract");

    assert_eq!(attrs.state_select, rumoca_core::StateSelect::Never);
}

#[test]
fn test_extract_attributes_evaluates_outer_state_select_in_modifier_source_scope() {
    let bodies = crate::scope_paths::test_support::TestBodies::default();
    let comp = make_component("x", "Real", None);
    let state_select_expr = make_if_expr(
        make_comp_ref_expr(&["pT_explicit"]),
        make_comp_ref_expr(&["StateSelect", "prefer"]),
        make_comp_ref_expr(&["StateSelect", "default"]),
    );

    let mut mod_env = ast::ModificationEnvironment::new();
    mod_env.add(
        ast::QualifiedName::from_dotted("x.stateSelect"),
        ast::ModificationValue::with_source_scope(
            state_select_expr,
            None,
            Some(bodies.scope("Medium")),
            1,
        ),
    );

    let mut p_t_explicit = make_component("Medium.pT_explicit", "Boolean", None);
    p_t_explicit.variability = rumoca_core::Variability::Parameter(make_token("parameter"));
    p_t_explicit.binding = Some(make_if_expr(
        make_bool_expr(true),
        make_bool_expr(true),
        make_bool_expr(false),
    ));
    let mut effective_components = IndexMap::default();
    effective_components.insert("Medium.pT_explicit".to_string(), p_t_explicit);

    let tree = state_select_test_tree();
    let eval_ctx = make_eval_ctx_with(&tree, &mod_env, &effective_components, &bodies);
    let attrs = extract_attributes(&comp, &mod_env, "x", &eval_ctx, &[])
        .expect("source-scoped stateSelect should evaluate");

    assert_eq!(attrs.state_select, rumoca_core::StateSelect::Prefer);
}

#[test]
fn test_extract_attributes_evaluates_state_select_parameter() {
    let mut comp = make_component("x", "Real", None);
    comp.modifications.insert(
        "stateSelect".to_string(),
        make_comp_ref_expr(&["stateSelect"]),
    );

    let mut state_select = make_component("stateSelect", "StateSelect", None);
    state_select.binding = Some(make_comp_ref_expr(&["StateSelect", "prefer"]));
    let mut effective_components = IndexMap::default();
    effective_components.insert("stateSelect".to_string(), state_select);

    let tree = state_select_test_tree();
    let mod_env = ast::ModificationEnvironment::new();
    let eval_ctx = make_eval_ctx(&tree, &mod_env, &effective_components);
    let attrs = extract_attributes(&comp, &mod_env, "x", &eval_ctx, &[])
        .expect("valid attributes should extract");

    assert_eq!(attrs.state_select, rumoca_core::StateSelect::Prefer);
}

#[test]
fn test_lookup_type_info_accepts_predefined_state_select() {
    let tree = ast::ClassTree::new();
    let comp = make_component("stateSelect", "StateSelect", None);

    let info = lookup_type_info(&tree, &comp, "StateSelect")
        .expect("predefined StateSelect type should resolve through the type table");

    assert!(info.class_def.is_none());
    assert!(!info.is_primitive);
    assert!(info.is_discrete);
}

/// MLS §3.8.3: `String` is discrete-valued by type, so a `String` component is
/// discrete-time with no `discrete` prefix. Classifying it continuous makes the
/// DAE boundary reject it as a continuous non-Real coordinate.
#[test]
fn test_lookup_type_info_classifies_string_as_discrete() {
    let tree = ast::ClassTree::new();
    let comp = make_component("s", "String", None);

    let info = lookup_type_info(&tree, &comp, "String")
        .expect("predefined String type should resolve through the type table");

    assert!(info.is_primitive);
    assert!(info.is_discrete);
}

/// A `String` type alias must inherit the discrete-by-type classification
/// through its extends chain (MLS §3.8.3).
#[test]
fn test_lookup_type_info_classifies_string_alias_as_discrete() {
    let string_def = DefId::new(1);
    let label_def = DefId::new(2);

    let string_class = ast::ClassDef {
        name: make_token("String"),
        def_id: Some(string_def),
        ..Default::default()
    };
    let label = ast::ClassDef {
        name: make_token("Label"),
        def_id: Some(label_def),
        extends: vec![ast::Extend {
            base_name: make_name("String"),
            base_def_id: Some(string_def),
            ..Default::default()
        }],
        ..Default::default()
    };

    let mut tree = ast::ClassTree::new();
    tree.definitions
        .classes
        .insert("String".to_string(), string_class);
    tree.definitions.classes.insert("Label".to_string(), label);

    let comp = make_component("s", "Label", Some(label_def));
    let info = lookup_type_info(&tree, &comp, "Label")
        .expect("String alias should resolve through the class tree");

    assert!(info.is_discrete);
}

#[test]
fn test_extract_attributes_rejects_invalid_state_select() {
    let mut comp = make_component("x", "Real", None);
    comp.modifications.insert(
        "stateSelect".to_string(),
        make_comp_ref_expr(&["sometimes"]),
    );

    let tree = ast::ClassTree::default();
    let mod_env = ast::ModificationEnvironment::new();
    let effective_components = IndexMap::default();
    let eval_ctx = make_eval_ctx(&tree, &mod_env, &effective_components);
    let err = extract_attributes(&comp, &mod_env, "x", &eval_ctx, &[])
        .expect_err("invalid stateSelect literal should fail");

    assert!(err.to_string().contains("stateSelect"));
}

#[test]
fn test_validate_final_type_attribute_rejects_outer_override() {
    let real_def = DefId::new(1);
    let voltage_def = DefId::new(2);
    let mut tree = ast::ClassTree::default();
    let real = ast::ClassDef {
        name: make_token("Real"),
        def_id: Some(real_def),
        ..Default::default()
    };
    let voltage = ast::ClassDef {
        name: make_token("Voltage"),
        def_id: Some(voltage_def),
        extends: vec![ast::Extend {
            base_name: make_name("Real"),
            base_def_id: Some(real_def),
            modifications: vec![ast::ExtendModification {
                expr: ast::Expression::Modification {
                    target: match make_comp_ref_expr(&["unit"]) {
                        ast::Expression::ComponentReference(cref) => cref,
                        _ => unreachable!(),
                    },
                    value: std::sync::Arc::new(make_string_expr("V")),
                    span: rumoca_core::Span::DUMMY,
                },
                final_: true,
                each: false,
                redeclare: false,
            }],
            ..Default::default()
        }],
        ..Default::default()
    };
    tree.def_map.insert(real_def, "Real".to_string());
    tree.def_map.insert(voltage_def, "Voltage".to_string());
    tree.definitions.classes.insert("Real".to_string(), real);
    tree.definitions
        .classes
        .insert("Voltage".to_string(), voltage.clone());

    let comp = make_component("x", "Voltage", Some(voltage_def));
    let mut mod_env = ast::ModificationEnvironment::new();
    mod_env.add(
        ast::QualifiedName::from_dotted("x.unit"),
        ast::ModificationValue::simple(make_string_expr_with_span("kV", test_span()), 1),
    );

    let err = validate_final_type_attribute_overrides(
        &tree,
        Some(&voltage),
        &comp,
        &mod_env,
        &TypeOverrideMap::default(),
    )
    .expect_err("overriding final type attribute should fail");
    assert!(err.to_string().contains("final"));
}

#[test]
fn test_validate_final_type_attribute_requires_override_span() {
    let real_def = rumoca_core::DefId::new(1);
    let voltage_def = rumoca_core::DefId::new(2);
    let real = ast::ClassDef {
        name: make_token("Real"),
        def_id: Some(real_def),
        ..Default::default()
    };
    let voltage = ast::ClassDef {
        name: make_token("Voltage"),
        def_id: Some(voltage_def),
        extends: vec![ast::Extend {
            base_name: make_name("Real"),
            base_def_id: Some(real_def),
            modifications: vec![ast::ExtendModification {
                expr: ast::Expression::Modification {
                    target: match make_comp_ref_expr(&["unit"]) {
                        ast::Expression::ComponentReference(cref) => cref,
                        _ => unreachable!(),
                    },
                    value: std::sync::Arc::new(make_string_expr("V")),
                    span: rumoca_core::Span::DUMMY,
                },
                final_: true,
                each: false,
                redeclare: false,
            }],
            ..Default::default()
        }],
        ..Default::default()
    };
    let mut tree = ast::ClassTree::default();
    tree.def_map.insert(real_def, "Real".to_string());
    tree.def_map.insert(voltage_def, "Voltage".to_string());
    tree.definitions.classes.insert("Real".to_string(), real);
    tree.definitions
        .classes
        .insert("Voltage".to_string(), voltage.clone());

    let comp = make_component("x", "Voltage", Some(voltage_def));
    let mut mod_env = ast::ModificationEnvironment::new();
    mod_env.add(
        ast::QualifiedName::from_dotted("x.unit"),
        ast::ModificationValue::simple(make_string_expr("kV"), 1),
    );

    let err = validate_final_type_attribute_overrides(
        &tree,
        Some(&voltage),
        &comp,
        &mod_env,
        &TypeOverrideMap::default(),
    )
    .expect_err("unspanned final type attribute override should fail fast");
    assert!(matches!(
        *err,
        InstantiateError::MissingSourceContext { .. }
    ));
}

fn builtin_type_info(name: &str) -> TypeInfo<'static> {
    TypeInfo {
        class_def: None,
        is_primitive: true,
        is_discrete: name != "Real",
    }
}

#[test]
fn test_parameter_declaration_binding_promotes_builtin_default_start() {
    let mut comp = make_component("p", "Real", None);
    comp.variability = rumoca_core::Variability::Parameter(make_token("parameter"));
    comp.start = make_int_expr(0);
    comp.binding = Some(make_int_expr(5));

    let tree = ast::ClassTree::default();
    let mod_env = ast::ModificationEnvironment::new();
    let effective_components = IndexMap::default();
    let eval_ctx = make_eval_ctx(&tree, &mod_env, &effective_components);
    let result =
        extract_component_attrs_and_binding(&comp, &builtin_type_info("Real"), &eval_ctx, &[])
            .expect("valid attributes should extract");

    assert_eq!(
        result.attrs.start.as_ref().map(terminal_text),
        Some("5"),
        "parameter declaration binding should provide start when no explicit start exists"
    );
}

#[test]
fn test_parameter_declaration_binding_does_not_override_explicit_start() {
    let mut comp = make_component("p", "Real", None);
    comp.variability = rumoca_core::Variability::Parameter(make_token("parameter"));
    comp.start = make_int_expr(0);
    comp.modifications
        .insert("start".to_string(), make_int_expr(2));
    comp.binding = Some(make_int_expr(5));

    let tree = ast::ClassTree::default();
    let mod_env = ast::ModificationEnvironment::new();
    let effective_components = IndexMap::default();
    let eval_ctx = make_eval_ctx(&tree, &mod_env, &effective_components);
    let result =
        extract_component_attrs_and_binding(&comp, &builtin_type_info("Real"), &eval_ctx, &[])
            .expect("valid attributes should extract");

    assert_eq!(
        result.attrs.start.as_ref().map(terminal_text),
        Some("2"),
        "explicit start must win over declaration binding"
    );
}

#[test]
fn test_continuous_declaration_binding_preserves_runtime_expression() {
    let mut phi_rel = make_component("phi_rel", "Real", None);
    phi_rel.start = make_int_expr(0);

    let mut phi_rel0 = make_component("phi_rel0", "Real", None);
    phi_rel0.variability = rumoca_core::Variability::Parameter(make_token("parameter"));
    phi_rel0.binding = Some(make_int_expr(0));

    let binding = make_binary_expr(
        rumoca_core::OpBinary::Sub,
        make_comp_ref_expr(&["phi_rel"]),
        make_comp_ref_expr(&["phi_rel0"]),
    );
    let mut phi_diff = make_component("phi_diff", "Real", None);
    phi_diff.binding = Some(binding.clone());

    let mut effective_components = IndexMap::default();
    effective_components.insert("phi_rel".to_string(), phi_rel);
    effective_components.insert("phi_rel0".to_string(), phi_rel0);
    let tree = ast::ClassTree::default();
    let mut ctx = InstantiateContext::new();

    let info = prepare_component_binding_info(
        &tree,
        &phi_diff,
        &mut ctx,
        ComponentInstantiationScope {
            owner_class_id: None,
            effective_components: &effective_components,
            type_overrides: &TypeOverrideMap::new(),
            imports: ComponentImports::EMPTY,
            outer_values: OuterValues::default(),
        },
        &TypeInfo {
            class_def: None,
            is_primitive: true,
            is_discrete: false,
        },
        &TypeOverrideMap::new(),
    )
    .expect("continuous binding should prepare");

    assert_eq!(
        info.binding.as_ref(),
        Some(&binding),
        "continuous declaration bindings must not be evaluated from sibling start values"
    );
}

#[test]
fn test_parameter_declaration_binding_still_resolves_structural_expression() {
    let mut n = make_component("n", "Integer", None);
    n.variability = rumoca_core::Variability::Parameter(make_token("parameter"));
    n.binding = Some(make_int_expr(5));

    let mut p = make_component("p", "Integer", None);
    p.variability = rumoca_core::Variability::Parameter(make_token("parameter"));
    p.binding = Some(make_comp_ref_expr(&["n"]));

    let mut effective_components = IndexMap::default();
    effective_components.insert("n".to_string(), n);
    let tree = ast::ClassTree::default();
    let mut ctx = InstantiateContext::new();

    let info = prepare_component_binding_info(
        &tree,
        &p,
        &mut ctx,
        ComponentInstantiationScope {
            owner_class_id: None,
            effective_components: &effective_components,
            type_overrides: &TypeOverrideMap::new(),
            imports: ComponentImports::EMPTY,
            outer_values: OuterValues::default(),
        },
        &TypeInfo {
            class_def: None,
            is_primitive: true,
            is_discrete: true,
        },
        &TypeOverrideMap::new(),
    )
    .expect("parameter binding should prepare");

    assert_eq!(
        info.binding.as_ref().map(terminal_text),
        Some("5"),
        "structural parameter declaration bindings should still resolve"
    );
}

#[test]
fn conditional_component_folds_transitive_integer_function_parameter() {
    let source = r#"
package P
  function numberOfBaseSystems
    input Integer m = 3;
    output Integer n;
  algorithm
    n := 1;
    if mod(m, 2) == 0 then
      if m == 2 then
        n := 1;
      else
        n := n * 2 * numberOfBaseSystems(integer(m / 2));
      end if;
    else
      n := 1;
    end if;
  end numberOfBaseSystems;

  model Winding
    parameter Integer m = 3;
    final parameter Integer nBase = numberOfBaseSystems(m);
    final parameter Integer mBase = integer(m / nBase);
    final parameter Integer floored = integer(numberOfBaseSystems(4) / 3);
    Real zeroInductor if mBase <> 2;
    Real floorWitness if floored == 0;
  end Winding;
end P;
"#;
    let file_name = "transitive_condition.mo";
    let parsed = rumoca_phase_parse::parse_to_ast(source, file_name).expect("source should parse");
    let mut tree = ast::ClassTree::from_parsed(parsed);
    tree.source_map.add(file_name, source);
    let resolved =
        rumoca_phase_resolve::resolve(ast::ParsedTree::new(tree)).expect("source should resolve");

    let winding = resolved
        .get_class_by_qualified_name("P.Winding")
        .expect("resolved winding class");
    let effective_components = resolve_effective_components_for_eval(&resolved, winding);
    let mod_env = ast::ModificationEnvironment::new();
    let eval_ctx = make_eval_ctx(&resolved, &mod_env, &effective_components);
    for (name, expected) in [("m", 3), ("nBase", 1), ("mBase", 3), ("floored", 0)] {
        let binding = effective_components[name]
            .binding
            .as_ref()
            .expect("structural parameter binding");
        assert_eq!(
            rumoca_eval_ast::eval_instantiate::try_eval_integer_expr(&eval_ctx, binding),
            Some(expected),
            "{name} should fold transitively"
        );
    }

    let instanced = instantiate(resolved, "P.Winding")
        .expect("the parameter expression should decide the conditional component");

    assert!(
        instanced
            .overlay
            .components
            .iter()
            .any(|(_, instance)| instance.qualified_name.to_flat_string() == "zeroInductor"),
        "mBase=3 keeps the conditional component enabled"
    );
    assert!(
        instanced
            .overlay
            .components
            .iter()
            .any(|(_, instance)| instance.qualified_name.to_flat_string() == "floorWitness"),
        "integer(2 / 3) uses Real division followed by floor"
    );
}

#[test]
fn conditional_component_folds_record_field_in_record_scope() {
    let source = r#"
package P
  record Settings
    parameter String layout = "Y3";
    parameter Boolean connect3 = layout == "Y3" or layout == "D3";
  end Settings;

  model Brake
    parameter Settings settings(layout = "D3");
    Real plugToPin3 if settings.connect3;
  end Brake;
end P;
"#;
    let file_name = "record_scoped_condition.mo";
    let parsed = rumoca_phase_parse::parse_to_ast(source, file_name).expect("source should parse");
    let mut tree = ast::ClassTree::from_parsed(parsed);
    tree.source_map.add(file_name, source);
    let resolved =
        rumoca_phase_resolve::resolve(ast::ParsedTree::new(tree)).expect("source should resolve");

    let instanced = instantiate(resolved, "P.Brake")
        .expect("the record parameter expression should decide the component");

    assert!(
        instanced
            .overlay
            .components
            .iter()
            .any(|(_, instance)| instance.qualified_name.to_flat_string() == "plugToPin3"),
        "the modified record sibling is evaluated in the record instance scope"
    );
}

#[test]
fn conditional_component_folds_forwarded_enum_modifiers() {
    let source = r#"
package P
  type Frame = enumeration(world, frame_a, frame_b, frame_resolve);

  model Transform
    parameter Frame frame_r_in = Frame.frame_a;
    parameter Frame frame_r_out = frame_r_in;
    Real resolveConnector if
      frame_r_in == Frame.frame_resolve or frame_r_out == Frame.frame_resolve;
  end Transform;

  model Relative
    parameter Frame resolveInFrame = Frame.frame_a;
    parameter Frame resolveAfter = resolveInFrame;
    Transform transform(
      frame_r_in = resolveInFrame,
      frame_r_out = resolveAfter);
  end Relative;

  model Root
    Relative relative(resolveInFrame = Frame.frame_a);
  end Root;
end P;
"#;
    let file_name = "forwarded_enum_condition.mo";
    let parsed = rumoca_phase_parse::parse_to_ast(source, file_name).expect("source should parse");
    let mut tree = ast::ClassTree::from_parsed(parsed);
    tree.source_map.add(file_name, source);
    let resolved =
        rumoca_phase_resolve::resolve(ast::ParsedTree::new(tree)).expect("source should resolve");

    let instanced = instantiate(resolved, "P.Root")
        .expect("forwarded enum modifiers should decide the component");

    assert!(
        !instanced.overlay.components.iter().any(|(_, instance)| {
            instance
                .qualified_name
                .to_flat_string()
                .ends_with("resolveConnector")
        }),
        "the enum aliases all resolve to frame_a, so the conditional component is absent"
    );
}

#[test]
fn test_equations_to_instance_without_connections_filters_connect_equations()
-> InstantiateResult<()> {
    let equations = vec![
        ast::Equation::Connect {
            lhs: ast::ComponentReference {
                local: false,
                parts: vec![ast::ComponentRefPart {
                    ident: make_token("a"),
                    subs: None,
                    def_id: None,
                }],
                span: rumoca_core::Span::DUMMY,
                qualified_display_name: None,
            },
            rhs: ast::ComponentReference {
                local: false,
                parts: vec![ast::ComponentRefPart {
                    ident: make_token("b"),
                    subs: None,
                    def_id: None,
                }],
                span: rumoca_core::Span::DUMMY,
                qualified_display_name: None,
            },
        },
        ast::Equation::Simple {
            lhs: make_comp_ref_expr_at(&["x"], "test.mo", 0, 1),
            rhs: make_int_expr(1),
        },
    ];

    let mut source_map = rumoca_core::SourceMap::new();
    source_map.add("test.mo", "x = 1;");
    let origin = ast::QualifiedName::from_ident("M");
    let ctx = InstantiateContext::new();
    let converted = equations_to_instance_without_connections(
        &ctx,
        &equations,
        &origin,
        &source_map,
        None,
        &mut Vec::new(),
    )?;

    assert_eq!(converted.len(), 1);
    assert!(matches!(
        converted[0].equation,
        ast::Equation::Simple { .. }
    ));
    assert_eq!(converted[0].origin, origin);
    Ok(())
}

#[test]
fn structural_if_equations_keep_only_the_active_branch() -> InstantiateResult<()> {
    let source_name = "structural_if.mo";
    let condition = ast::Expression::Terminal {
        terminal_type: ast::TerminalType::Bool,
        token: make_token_at("false", source_name, 0, 5),
        span: rumoca_core::Span::from_offsets(
            rumoca_core::SourceId::from_source_name(source_name),
            0,
            5,
        ),
    };
    let inactive = ast::Equation::Simple {
        lhs: make_comp_ref_expr_at(&["inactive"], source_name, 7, 15),
        rhs: make_int_expr(2),
    };
    let active = ast::Equation::Simple {
        lhs: make_comp_ref_expr_at(&["active"], source_name, 17, 23),
        rhs: make_int_expr(1),
    };
    let equations = vec![ast::Equation::If {
        cond_blocks: vec![ast::EquationBlock {
            cond: condition,
            eqs: vec![inactive],
        }],
        else_block: Some(vec![active]),
    }];

    let mut source_map = rumoca_core::SourceMap::new();
    source_map.add(source_name, "false; inactive; active;");
    let tree = ast::ClassTree::default();
    let mod_env = ast::ModificationEnvironment::default();
    let effective_components = IndexMap::default();
    let eval_ctx = make_eval_ctx(&tree, &mod_env, &effective_components);
    let converted = equations_to_instance_without_connections(
        &InstantiateContext::new(),
        &equations,
        &ast::QualifiedName::from_ident("M"),
        &source_map,
        Some(&eval_ctx),
        &mut Vec::new(),
    )?;

    assert_eq!(converted.len(), 1);
    let ast::Equation::Simple { lhs, .. } = &converted[0].equation else {
        panic!("expected selected simple equation");
    };
    assert_eq!(lhs.to_string(), "active");
    Ok(())
}

#[test]
fn test_context_path() {
    let mut ctx = InstantiateContext::new();
    assert!(ctx.current_path().is_empty());

    ctx.push_path("model");
    ctx.push_path_part("component", vec![2]);
    let path = ctx.current_path();
    assert_eq!(path.to_flat_string(), "model.component[2]");
    assert_eq!(path.parts[1].0, "component");
    assert_eq!(path.parts[1].1, vec![2]);

    ctx.pop_path();
    assert_eq!(ctx.current_path().to_flat_string(), "model");
}

#[test]
fn test_zero_sized_array_component_records_parent_dimensions() {
    let mut ctx = InstantiateContext::new();
    let mut overlay = ast::InstanceOverlay::default();

    ctx.push_path("tank1");
    register_zero_sized_array_component(&mut ctx, &mut overlay, "topPorts", &[0]);
    ctx.pop_path();

    assert_eq!(
        overlay
            .array_parent_dims
            .get(&rumoca_core::ComponentPath::from_flat_path(
                "tank1.topPorts"
            )),
        Some(&vec![0])
    );
}

#[test]
fn test_extract_int_params_record_alias_prefers_rebound_field_values() {
    // Reproduces CellRCStack pattern:
    // parameter Data cellData; parameter Data cellData2(nRC=2); ... cellData=cellData2
    // For-loop ranges over cellData.nRC must use 2, not cellData's default 1.
    let mut mod_env = ast::ModificationEnvironment::new();
    mod_env.add(
        ast::QualifiedName::from_dotted("cellData.nRC"),
        ast::ModificationValue::simple(make_int_expr(1), 1),
    );
    mod_env.add(
        ast::QualifiedName::from_dotted("cellData2.nRC"),
        ast::ModificationValue::simple(make_int_expr(2), 1),
    );
    mod_env.add(
        ast::QualifiedName::from_ident("cellData"),
        ast::ModificationValue::simple(make_comp_ref_expr(&["cellData2"]), 1),
    );

    let effective_components = IndexMap::default();
    let tree = ast::ClassTree::default();
    let eval_ctx = InstantiateEvalCtx {
        tree: &tree,
        mod_env: &mod_env,
        effective_components: &effective_components,
        resolvers: Resolvers::new(
            resolve_effective_components_for_eval,
            &rumoca_eval_ast::eval_instantiate::NoScopePaths,
        ),
    };
    let int_params = extract_int_params_with_mods(&eval_ctx);

    assert_eq!(
        int_params.get("cellData2.nRC"),
        Some(&2),
        "target record field should be present"
    );
    assert_eq!(
        int_params.get("cellData.nRC"),
        Some(&2),
        "aliased record field should override stale/default value"
    );
}

#[test]
fn test_register_known_integer_instance_uses_modifier_source_scope() {
    let mut ctx = InstantiateContext::new();
    ctx.known_int_params.insert("source.n".to_string(), 2);
    ctx.known_int_params.insert("holder.n".to_string(), 1);
    let data = ast::InstanceData {
        qualified_name: ast::QualifiedName::from_dotted("holder.n"),
        binding: Some(ast::Expression::FieldAccess {
            base: std::sync::Arc::new(make_comp_ref_expr(&["source"])),
            field: "n".to_string(),
            field_def_id: None,
            span: rumoca_core::Span::DUMMY,
        }),
        binding_source_scope: Some(ast::SourceScope::Root),
        binding_from_modification: true,
        variability: rumoca_core::Variability::Parameter(make_token("parameter")),
        is_discrete_type: true,
        ..Default::default()
    };

    ctx.register_known_integer_instance(&data);

    assert_eq!(ctx.known_int_params.get("holder.n"), Some(&2));
}

#[test]
fn test_register_and_find_inner() {
    let mut ctx = InstantiateContext::new();

    // Register an inner declaration
    let qn = ast::QualifiedName::from_dotted("system.world");
    ctx.register_inner("world", qn, "World", None);

    // Should be able to find it
    let inner = ctx.find_inner("world");
    assert!(inner.is_some());
    assert_eq!(
        inner.unwrap().qualified_name.to_flat_string(),
        "system.world"
    );
    assert_eq!(inner.unwrap().type_name, "World");

    // Non-existent inner should not be found
    assert!(ctx.find_inner("nonexistent").is_none());
}

#[test]
fn test_inner_scope_visibility() {
    let mut ctx = InstantiateContext::new();

    // Register an inner in the root scope
    let qn = ast::QualifiedName::from_dotted("root.g");
    ctx.register_inner("g", qn, "Real", None);

    // Push a new scope (entering a nested component)
    ctx.push_inner_scope();

    // Inner from parent scope should still be visible
    assert!(ctx.find_inner("g").is_some());

    // Register a different inner in the nested scope
    let qn2 = ast::QualifiedName::from_dotted("root.nested.x");
    ctx.register_inner("x", qn2, "Real", None);
    assert!(ctx.find_inner("x").is_some());

    // Pop the scope
    ctx.pop_inner_scope();

    // Inner from root scope should still be visible
    assert!(ctx.find_inner("g").is_some());

    // Inner from nested scope should NOT be visible anymore
    assert!(ctx.find_inner("x").is_none());
}

#[test]
fn test_inner_shadowing() {
    // MLS §5.4: An outer element references the closest inner element
    let mut ctx = InstantiateContext::new();

    // Register "g" in root scope
    let qn_outer = ast::QualifiedName::from_dotted("root.g");
    ctx.register_inner("g", qn_outer, "Real", None);

    // Push a new scope and register another "g"
    ctx.push_inner_scope();
    let qn_inner = ast::QualifiedName::from_dotted("root.nested.g");
    ctx.register_inner("g", qn_inner, "Real", None);

    // Should find the inner (closer) "g", not the outer one
    let inner = ctx.find_inner("g").unwrap();
    assert_eq!(inner.qualified_name.to_flat_string(), "root.nested.g");

    // Pop the scope
    ctx.pop_inner_scope();

    // Now should find the outer "g"
    let inner = ctx.find_inner("g").unwrap();
    assert_eq!(inner.qualified_name.to_flat_string(), "root.g");
}

fn inner_decl(path: &str) -> InnerDeclaration {
    InnerDeclaration {
        qualified_name: ast::QualifiedName::from_dotted(path),
        type_name: "StateGraphRoot".to_string(),
        type_def_id: None,
    }
}

fn missing_inner_at(path: &str) -> MissingInnerInfo {
    MissingInnerInfo {
        name: "stateGraphRoot".to_string(),
        type_name: "StateGraphRoot".to_string(),
        type_def_id: None,
        span: Span::DUMMY,
        source_location: make_location("inner_visibility.mo", 0, 1),
        outer_path: ast::QualifiedName::from_dotted(path),
        is_inner_outer: false,
    }
}

#[test]
fn test_pending_outer_resolution_requires_inner_ancestor_scope() {
    let inner = inner_decl("tankController.makeProduct.stateGraphRoot");
    let sibling_outer = missing_inner_at("tankController.s1.stateGraphRoot");

    assert!(
        !inner_visible_to_outer(&inner, &sibling_outer),
        "inner declarations in one component must not resolve pending outers in a sibling"
    );
}

#[test]
fn test_pending_outer_resolution_allows_inner_ancestor_scope() {
    let inner = inner_decl("tankController.makeProduct.stateGraphRoot");
    let nested_outer = missing_inner_at("tankController.makeProduct.fillTank1.stateGraphRoot");

    assert!(
        inner_visible_to_outer(&inner, &nested_outer),
        "inner declarations are visible to nested component scopes"
    );
}

#[test]
fn test_pending_outer_resolution_allows_root_inner_for_nested_outer() {
    let inner = inner_decl("stateGraphRoot");
    let nested_outer = missing_inner_at("tankController.s1.stateGraphRoot");

    assert!(
        inner_visible_to_outer(&inner, &nested_outer),
        "root inner declarations remain visible to nested outer references"
    );
}

#[test]
fn test_late_inner_declaration_resolves_pending_outer_without_synthesis() {
    let state_id = DefId::new(100);
    let uses_outer_id = DefId::new(101);
    let root_id = DefId::new(102);
    let state_x_id = DefId::new(103);
    let outer_shared_id = DefId::new(104);
    let child_id = DefId::new(105);
    let inner_shared_id = DefId::new(106);

    let mut state_x = make_component("x", "Real", None);
    state_x.def_id = Some(state_x_id);
    state_x.location = make_location("late_inner.mo", 20, 21);
    let state = ast::ClassDef {
        def_id: Some(state_id),
        name: make_token("State"),
        components: [("x".to_string(), state_x)].into_iter().collect(),
        equations: vec![ast::Equation::Simple {
            lhs: make_resolved_comp_ref_expr_at("x", state_x_id, "late_inner.mo", 0, 1),
            rhs: make_int_expr(1),
        }],
        ..Default::default()
    };

    let mut outer_shared = make_component("shared", "State", Some(state_id));
    outer_shared.def_id = Some(outer_shared_id);
    outer_shared.outer = true;
    outer_shared.location = make_location("late_inner.mo", 6, 12);
    let uses_outer = ast::ClassDef {
        def_id: Some(uses_outer_id),
        name: make_token("UsesOuter"),
        components: [("shared".to_string(), outer_shared)].into_iter().collect(),
        ..Default::default()
    };

    let mut child = make_component("child", "UsesOuter", Some(uses_outer_id));
    child.def_id = Some(child_id);
    child.location = make_location("late_inner.mo", 0, 5);
    let mut inner_shared = make_component("shared", "State", Some(state_id));
    inner_shared.def_id = Some(inner_shared_id);
    inner_shared.location = make_location("late_inner.mo", 13, 19);
    inner_shared.inner = true;
    let root = ast::ClassDef {
        def_id: Some(root_id),
        name: make_token("Root"),
        components: [
            ("child".to_string(), child),
            ("shared".to_string(), inner_shared),
        ]
        .into_iter()
        .collect(),
        ..Default::default()
    };

    let mut tree = ast::ClassTree::new();
    tree.source_map
        .add("late_inner.mo", "child shared shared x");
    tree.definitions.classes.insert("State".to_string(), state);
    tree.definitions
        .classes
        .insert("UsesOuter".to_string(), uses_outer);
    tree.definitions.classes.insert("Root".to_string(), root);
    tree.def_map.insert(state_id, "State".to_string());
    tree.def_map.insert(uses_outer_id, "UsesOuter".to_string());
    tree.def_map.insert(root_id, "Root".to_string());

    let outcome = instantiate_model_with_outcome(&tree, "Root");
    let overlay = match outcome {
        InstantiationOutcome::Success(overlay) => overlay,
        other => {
            panic!("late inner declaration should resolve pending outer reference: {other:?}")
        }
    };

    assert!(
        overlay.synthesized_inners.is_empty(),
        "the real late inner declaration should avoid synthetic retry"
    );
    assert_eq!(
        overlay
            .outer_prefix_to_inner
            .get(&rumoca_core::ComponentPath::from_flat_path("child.shared")),
        Some(&rumoca_core::ComponentPath::from_flat_path("shared"))
    );

    let shared_classes: Vec<_> = overlay
        .classes
        .values()
        .filter(|class| class.qualified_name.to_flat_string() == "shared")
        .collect();
    assert_eq!(
        shared_classes.len(),
        1,
        "late inner resolution should instantiate the shared inner once"
    );
    assert_eq!(shared_classes[0].equations.len(), 1);
}

#[test]
fn test_type_compatible_exact_match() {
    // Exact type name match is always compatible
    let tree = ast::ClassTree::default();
    assert!(is_type_compatible(&tree, "Real", "Real"));
    assert!(is_type_compatible(&tree, "MyConnector", "MyConnector"));
}

#[test]
fn test_type_compatible_builtin_mismatch() {
    // Built-in types must match exactly
    let tree = ast::ClassTree::default();
    assert!(!is_type_compatible(&tree, "Real", "Integer"));
    assert!(!is_type_compatible(&tree, "Boolean", "String"));
    assert!(!is_type_compatible(&tree, "Real", "Boolean"));
}

#[test]
fn test_type_compatible_class_inheritance() {
    // Test that a derived class is compatible with its base
    // Create a simple class hierarchy: DerivedConnector extends BaseConnector
    let mut tree = ast::ClassTree::default();
    let base_def_id = rumoca_core::DefId::new(300);
    let derived_def_id = rumoca_core::DefId::new(301);
    tree.scope_tree.add_predefined_member(
        rumoca_core::ComponentPath::from_flat_path("ExternalObject"),
        rumoca_core::DefId::new(u64::from(u32::MAX)),
    );

    // Base class
    let base = ast::ClassDef {
        name: make_token("BaseConnector"),
        def_id: Some(base_def_id),
        ..Default::default()
    };

    // Derived class that extends Base
    let derived = ast::ClassDef {
        name: make_token("DerivedConnector"),
        def_id: Some(derived_def_id),
        extends: vec![ast::Extend {
            base_name: ast::Name {
                resolved_path: Vec::new(),
                absolute: false,
                name: vec![make_token("BaseConnector")],
                def_id: Some(base_def_id),
            },
            base_def_id: Some(base_def_id),
            ..Default::default()
        }],
        ..Default::default()
    };

    tree.definitions
        .classes
        .insert("BaseConnector".to_string(), base);
    tree.definitions
        .classes
        .insert("DerivedConnector".to_string(), derived);
    for (name, def_id) in [
        ("BaseConnector", base_def_id),
        ("DerivedConnector", derived_def_id),
    ] {
        tree.name_map.insert(name.to_string(), def_id);
        tree.def_map.insert(def_id, name.to_string());
    }

    // DerivedConnector should be compatible with BaseConnector (subtype)
    assert!(is_type_compatible(
        &tree,
        "BaseConnector",
        "DerivedConnector"
    ));

    // BaseConnector is NOT compatible with DerivedConnector (not a subtype)
    assert!(!is_type_compatible(
        &tree,
        "DerivedConnector",
        "BaseConnector"
    ));
}

#[test]
fn test_class_extends_direct() {
    let tree = ast::ClassTree::default();

    let derived = ast::ClassDef {
        name: make_token("Derived"),
        extends: vec![ast::Extend {
            base_name: make_name("BaseConnector"),
            ..Default::default()
        }],
        ..Default::default()
    };

    assert!(class_extends(&tree, &derived, "BaseConnector"));
    assert!(!class_extends(&tree, &derived, "OtherClass"));
}

#[test]
fn test_class_extends_transitive() {
    let mut tree = ast::ClassTree::default();

    let class_a = ast::ClassDef {
        name: make_token("A"),
        ..Default::default()
    };

    let class_b = ast::ClassDef {
        name: make_token("B"),
        extends: vec![ast::Extend {
            base_name: make_name("A"),
            ..Default::default()
        }],
        ..Default::default()
    };

    let class_c = ast::ClassDef {
        name: make_token("C"),
        extends: vec![ast::Extend {
            base_name: make_name("B"),
            ..Default::default()
        }],
        ..Default::default()
    };

    tree.definitions.classes.insert("A".to_string(), class_a);
    tree.definitions.classes.insert("B".to_string(), class_b);
    tree.definitions
        .classes
        .insert("C".to_string(), class_c.clone());

    // C extends B directly
    assert!(class_extends(&tree, &class_c, "B"));
    // C extends A transitively (through B)
    assert!(class_extends(&tree, &class_c, "A"));
    // C does not extend D
    assert!(!class_extends(&tree, &class_c, "D"));
}

#[test]
fn test_record_declaration_binding_expands_in_instance_owner_scope() {
    let mut ctx = InstantiateContext::new();
    let owner = ctx.test_body("reluctance_m");
    let ast::SourceScope::Occurrence(body) = owner else {
        panic!("a named test body is an occurrence");
    };
    ctx.bodies.enter(body);
    let scope = binding_scope_for_record_expansion(
        &ctx,
        &ast::QualifiedName::from_dotted("reluctance_m.V_m"),
        false,
        None,
    )
    .expect("the owner's body is being built");

    assert_eq!(scope, Some(owner));
}

#[test]
fn test_record_declaration_binding_outside_its_owner_body_is_refused() {
    let ctx = InstantiateContext::new();
    let scope = binding_scope_for_record_expansion(
        &ctx,
        &ast::QualifiedName::from_dotted("reluctance_m.V_m"),
        false,
        None,
    );

    assert!(scope.is_err(), "no body is being built at reluctance_m");
}

#[test]
fn test_record_modifier_binding_keeps_lexical_source_scope() {
    let mut ctx = InstantiateContext::new();
    let source_scope = ctx.test_body("outer_model");
    let scope = binding_scope_for_record_expansion(
        &ctx,
        &ast::QualifiedName::from_dotted("sub.V_m"),
        true,
        Some(source_scope),
    )
    .expect("a modifier binding keeps its written scope");

    assert_eq!(scope, Some(source_scope));
}

#[test]
fn inherited_attribute_modification_keeps_written_source_scope() {
    let mut comp = make_component("x", "Logic", Some(DefId::new(20)));
    comp.def_id = Some(DefId::new(10));
    let start_expr = make_comp_ref_expr_at(&["L", "'U'"], "scope.mo", 150, 155);
    comp.modifications
        .insert("start".to_string(), start_expr.clone());

    let ctx = context_with_source_scope_tree(vec![
        class_with_component("Base", DefId::new(1), (0, 100), comp.clone()),
        class_with_component(
            "Derived",
            DefId::new(2),
            (120, 220),
            make_component("dummy", "Real", None),
        ),
    ]);

    let mod_env = ast::ModificationEnvironment::new();
    let tree = ast::ClassTree::default();
    let effective_components = IndexMap::default();
    let eval_ctx = make_eval_ctx(&tree, &mod_env, &effective_components);
    let mut attrs = extract_attributes(&comp, &mod_env, "x", &eval_ctx, &[])
        .expect("valid attributes should extract");
    infer_local_attribute_source_scopes(&ctx, &comp, &mut attrs);

    assert_eq!(
        attrs.source_scopes.get("start"),
        Some(&ast::SourceScope::Lexical(DefId::new(2)))
    );
    assert_eq!(attrs.start, Some(start_expr));
}

#[test]
fn local_attribute_modification_keeps_instance_qualification() {
    let mut comp = make_component("nextstate", "Logic", Some(DefId::new(20)));
    comp.def_id = Some(DefId::new(10));
    let start_expr = make_comp_ref_expr_at(&["n"], "scope.mo", 50, 51);
    comp.modifications
        .insert("start".to_string(), start_expr.clone());

    let ctx = context_with_source_scope_tree(vec![class_with_component(
        "DFFR",
        DefId::new(1),
        (0, 100),
        comp.clone(),
    )]);

    let mod_env = ast::ModificationEnvironment::new();
    let tree = ast::ClassTree::default();
    let effective_components = IndexMap::default();
    let eval_ctx = make_eval_ctx(&tree, &mod_env, &effective_components);
    let mut attrs = extract_attributes(&comp, &mod_env, "nextstate", &eval_ctx, &[])
        .expect("valid attributes should extract");
    infer_local_attribute_source_scopes(&ctx, &comp, &mut attrs);

    assert!(
        !attrs.source_scopes.contains_key("start"),
        "local attributes use the instance parent prefix so sibling references like n resolve to the current instance"
    );
    assert_eq!(attrs.start, Some(start_expr));
}

#[test]
fn input_default_start_does_not_issue_authored_presence() {
    for (ty, default) in [
        ("Real", make_int_expr(0)),
        ("Integer", make_int_expr(0)),
        ("Boolean", make_bool_expr(false)),
    ] {
        let mut comp = make_component("u", ty, None);
        comp.start = default.clone();
        let tree = ast::ClassTree::default();
        let empty = ast::ModificationEnvironment::new();
        let effective = IndexMap::default();
        let eval = make_eval_ctx(&tree, &empty, &effective);
        let ordinary =
            extract_component_attrs_and_binding(&comp, &builtin_type_info(ty), &eval, &[]).unwrap();
        assert_eq!(ordinary.attrs.start, Some(default.clone()));
        comp.causality = rumoca_core::Causality::Input(make_token("input"));
        let missing =
            extract_component_attrs_and_binding(&comp, &builtin_type_info(ty), &eval, &[]).unwrap();
        assert!(missing.attrs.start.is_none());
        comp.binding = Some(default.clone());
        let bound =
            extract_component_attrs_and_binding(&comp, &builtin_type_info(ty), &eval, &[]).unwrap();
        assert_eq!(bound.binding, Some(default.clone()));
        assert!(bound.attrs.start.is_none());
        comp.modifications.insert("start".into(), default.clone());
        let explicit =
            extract_component_attrs_and_binding(&comp, &builtin_type_info(ty), &eval, &[]).unwrap();
        assert_eq!(explicit.attrs.start, Some(default.clone()));
        assert!(explicit.attrs.start_is_explicit);
        comp.modifications.clear();
        let mut modifications = ast::ModificationEnvironment::new();
        modifications.add(
            ast::QualifiedName::from_dotted("u.start"),
            ast::ModificationValue::simple(default.clone(), 1),
        );
        let eval = make_eval_ctx(&tree, &modifications, &effective);
        let inherited =
            extract_component_attrs_and_binding(&comp, &builtin_type_info(ty), &eval, &[]).unwrap();
        assert_eq!(inherited.attrs.start, Some(default));
        assert!(inherited.attrs.start_is_explicit);
    }
}

/// The root class span labels the root's facts; it never decides them. A
/// partial root is recorded as partial whether its name has a resolvable
/// location, a location in a file the tree does not register, or none.
#[test]
fn test_root_overlay_records_partial_with_or_without_a_span() {
    let partial_root = |name: rumoca_core::Token| ast::ClassDef {
        name,
        partial: true,
        ..Default::default()
    };
    let mut tree = ast::ClassTree::new();
    tree.source_map
        .add("root.mo", "partial model Root\nend Root;\n");

    let located = partial_root(make_token_at("Root", "root.mo", 14, 18));
    let overlay = entry::begin_root_overlay(&tree, &mut InstantiateContext::new(), &located);
    assert!(overlay.is_partial);
    let span = overlay
        .root_class_span
        .expect("a registered name has a span");
    assert_eq!((span.start.0, span.end.0), (14, 18));

    let unregistered = partial_root(make_token_at("Root", "elsewhere.mo", 14, 18));
    let overlay = entry::begin_root_overlay(&tree, &mut InstantiateContext::new(), &unregistered);
    assert!(overlay.is_partial);
    assert_eq!(overlay.root_class_span, None);

    let sourceless = partial_root(make_token("Root"));
    let overlay = entry::begin_root_overlay(&tree, &mut InstantiateContext::new(), &sourceless);
    assert!(overlay.is_partial);
    assert_eq!(overlay.root_class_span, None);
}

/// Inside `with_eval_components` a class of the borrowed tree is resolved
/// once and its answer shared; a class value that only carries the same
/// identifier, another tree, and a call outside any scope are each resolved
/// on their own.
#[test]
fn eval_components_are_kept_per_tree_and_only_for_the_trees_own_classes() {
    let source = r#"
package P
  record Base
    parameter Integer n = 2;
  end Base;
  record Data
    extends Base;
    parameter Integer m = 3;
  end Data;
end P;
"#;
    let resolve = |file_name: &str| {
        let parsed =
            rumoca_phase_parse::parse_to_ast(source, file_name).expect("source should parse");
        let mut tree = ast::ClassTree::from_parsed(parsed);
        tree.source_map.add(file_name, source);
        rumoca_phase_resolve::resolve(ast::ParsedTree::new(tree)).expect("source should resolve")
    };
    let resolved = resolve("kept_components.mo");
    let other = resolve("other_components.mo");
    let data = resolved
        .get_class_by_qualified_name("P.Data")
        .expect("resolved record");
    let names = |components: &rumoca_eval_ast::eval_instantiate::ClassComponents| {
        components.keys().cloned().collect::<Vec<_>>()
    };

    let outside = resolve_effective_components_for_eval(&resolved, data);
    assert_eq!(names(&outside), ["n", "m"], "inherited fields come first");
    assert!(
        !std::rc::Rc::ptr_eq(
            &outside,
            &resolve_effective_components_for_eval(&resolved, data)
        ),
        "nothing is kept outside a scope"
    );

    crate::inheritance::with_eval_components(&resolved, || {
        let first = resolve_effective_components_for_eval(&resolved, data);
        let again = resolve_effective_components_for_eval(&resolved, data);
        assert!(std::rc::Rc::ptr_eq(&first, &again), "resolved once");
        assert_eq!(names(&first), names(&outside));

        let copy = data.clone();
        assert_eq!(copy.def_id, data.def_id);
        let copied = resolve_effective_components_for_eval(&resolved, &copy);
        assert!(
            !std::rc::Rc::ptr_eq(&first, &copied),
            "a copy of the class is not the tree's definition"
        );

        let other_data = other
            .get_class_by_qualified_name("P.Data")
            .expect("resolved record");
        let foreign = resolve_effective_components_for_eval(&other, other_data);
        assert!(
            !std::rc::Rc::ptr_eq(&foreign, &first)
                && !std::rc::Rc::ptr_eq(
                    &foreign,
                    &resolve_effective_components_for_eval(&other, other_data)
                ),
            "another tree's classes are not kept in this scope"
        );

        // A nested scope keeps its own answers and restores the outer ones.
        let nested = crate::inheritance::with_eval_components(&other, || {
            let nested = resolve_effective_components_for_eval(&other, other_data);
            assert!(std::rc::Rc::ptr_eq(
                &nested,
                &resolve_effective_components_for_eval(&other, other_data)
            ));
            nested
        });
        assert!(!std::rc::Rc::ptr_eq(&nested, &first));
        assert!(std::rc::Rc::ptr_eq(
            &first,
            &resolve_effective_components_for_eval(&resolved, data)
        ));
    });

    assert!(
        !std::rc::Rc::ptr_eq(
            &outside,
            &resolve_effective_components_for_eval(&resolved, data)
        ),
        "the scope's answers end with it"
    );
}

/// An attribute scope is not always a body Instantiate built. An attribute
/// from a type definition, or from a modifier on an `extends` clause, records
/// the lexical class it was written in; a component modifier records the body
/// it was written in. A reader that looks a scope up as a class must keep
/// finding the class for the first two.
#[test]
fn attribute_scopes_name_a_lexical_class_or_the_body_they_were_written_in() {
    let source = r#"
package P
  constant Real lo = 0;
  type T = Real(min = lo);
  model Base
    constant Real s0 = 1;
    Real b(start = s0);
  end Base;
  model Inner
    Real x;
  end Inner;
  model M
    extends Base(b(start = s1));
    constant Real s1 = 3;
    T t;
    Inner i(x(start = s1));
  end M;
end P;
"#;
    let file_name = "attribute_scopes.mo";
    let parsed = rumoca_phase_parse::parse_to_ast(source, file_name).expect("source should parse");
    let mut tree = ast::ClassTree::from_parsed(parsed);
    tree.source_map.add(file_name, source);
    let resolved =
        rumoca_phase_resolve::resolve(ast::ParsedTree::new(tree)).expect("source should resolve");
    let instanced = instantiate(resolved, "P.M").expect("P.M should instantiate");
    let scope_paths = ast::InstanceScopePaths::new(&instanced.tree, &instanced.overlay);
    let attribute_scope = |path: &str, attribute: &str| {
        let data = instanced
            .overlay
            .components
            .iter()
            .map(|(_, data)| data)
            .find(|data| data.qualified_name.to_flat_string() == path)
            .unwrap_or_else(|| panic!("{path} should be instantiated"));
        data.attribute_scope(attribute).map(|scope| {
            ast::scope_path(&scope_paths, scope)
                .expect("every written scope is known")
                .to_flat_string()
        })
    };
    assert_eq!(
        attribute_scope("t", "min").as_deref(),
        Some("P.T"),
        "`min = lo` is written in the type definition, so it reads `P.lo` from `P.T`"
    );
    assert_eq!(
        attribute_scope("b", "start").as_deref(),
        Some("P.M"),
        "`start = s1` is written on M's extends clause, so it reads `s1` from `P.M`"
    );
    assert_eq!(
        attribute_scope("i.x", "start").as_deref(),
        Some(""),
        "`x(start = s1)` is written in the root body, so it reads `s1` from there"
    );
}

#[test]
fn a_modification_written_in_an_unknown_body_is_refused_not_read_elsewhere() {
    // `flag = other` was written in a body Instantiate never built. Reading
    // `other` anywhere else (here the root, where `other = true`) would give
    // a value with no error, so evaluation stops and the fault is kept for
    // the class to be refused by name.
    let mut ctx = InstantiateContext::new();
    let unknown = ast::SourceScope::Occurrence(ast::BodyId(rumoca_core::InstanceId(999)));
    ctx.mod_env_mut().add(
        ast::QualifiedName::from_ident("flag"),
        ast::ModificationValue::with_source_scope(
            make_comp_ref_expr(&["other"]),
            None,
            Some(unknown),
            1,
        ),
    );
    ctx.mod_env_mut().add(
        ast::QualifiedName::from_ident("other"),
        ast::ModificationValue::simple(make_bool_expr(true), 1),
    );
    let effective_components = IndexMap::default();
    let tree = ast::ClassTree::default();
    let scope_paths = ctx.scope_paths();
    let eval_ctx = make_eval_ctx_with(&tree, ctx.mod_env(), &effective_components, &scope_paths);

    let value = rumoca_eval_ast::eval_instantiate::evaluate_component_condition(
        &eval_ctx,
        &make_comp_ref_expr(&["flag"]),
    );

    assert_eq!(value, None, "the value must not be read in another scope");
    assert_eq!(ctx.bodies.take_fault(), Some(ast::UnknownScope(unknown)));
}

#[test]
fn a_kept_scope_fault_refuses_the_class_by_name() {
    // Evaluation inside `Model`'s body asked for a body nobody built. Even
    // when the body itself finished without an error, the class is refused,
    // and the refusal names the class, its path and the unknown scope.
    let mut ctx = InstantiateContext::new();
    let class = ast::ClassDef {
        name: make_token("Model"),
        ..Default::default()
    };
    ctx.push_inner_scope();
    ctx.open_body(
        ast::BodyId(rumoca_core::InstanceId(1)),
        ast::QualifiedName::from_ident("m"),
    );
    let unknown = ast::BodyId(rumoca_core::InstanceId(999));
    assert_eq!(
        ast::ScopePaths::body_path(&ctx.scope_paths(), unknown),
        None
    );

    let refused = ctx
        .finish_class_body(&class, Ok(()))
        .expect_err("a kept fault must refuse the class");

    let InstantiateError::MissingSourceContext { reason } = refused.as_ref() else {
        panic!("expected missing source context, got {refused:?}");
    };
    assert!(reason.contains("`Model`"), "{reason}");
    let fault = ast::UnknownScope(ast::SourceScope::Occurrence(unknown)).to_string();
    assert!(reason.contains(&fault), "{reason}");
    assert_eq!(ctx.bodies.take_fault(), None, "the fault is reported once");
}
