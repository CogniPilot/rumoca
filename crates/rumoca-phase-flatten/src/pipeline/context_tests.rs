use super::*;

#[cfg(test)]
mod tests {
    use super::*;
    use rumoca_core::InstanceId;
    use rumoca_core::{ClassType, DefId};
    use rumoca_eval_flat::constant::DeclaredScalar;
    use rumoca_ir_ast as ast;
    use rumoca_ir_ast::{ClassDef, ClassTree, InstanceData};
    use rumoca_ir_flat as flat;
    use std::sync::Arc;

    const TEST_FILE: &str = "context_tests.mo";

    fn test_source_location() -> rumoca_core::Location {
        rumoca_core::Location {
            start_line: 1,
            start_column: 1,
            end_line: 1,
            end_column: 2,
            start: 0,
            end: 1,
            source: rumoca_core::SourceId::from_source_name(TEST_FILE),
        }
    }

    fn add_test_source(tree: &mut ClassTree) {
        tree.source_map.add(TEST_FILE, "component x;");
    }

    fn source_backed_tree() -> ClassTree {
        let mut tree = ClassTree::default();
        add_test_source(&mut tree);
        tree
    }

    fn symbolic_instance(
        instance_id: InstanceId,
        qualified_name: &str,
        dims_expr: Vec<ast::Subscript>,
    ) -> InstanceData {
        InstanceData {
            owner_class_id: None,
            instance_id,
            component_ref: None,
            qualified_name: QualifiedName::from_dotted(qualified_name),
            source_location: test_source_location(),
            dims: Vec::new(),
            dims_expr,
            type_id: rumoca_core::TypeId::default(),
            type_name: String::new(),
            type_def_id: None,
            type_reference_root_def_id: None,
            type_package_origin: None,
            declaration_source_scope: None,
            class_overrides: ast::ClassOverrideMap::default(),
            has_forwarding_class_redeclare: false,
            has_unapplied_redeclare: false,
            variability: rumoca_core::Variability::Empty,
            causality: rumoca_core::Causality::Empty,
            flow: false,
            stream: false,
            start: None,
            start_origin: None,
            fixed: None,
            min: None,
            max: None,
            nominal: None,
            quantity: None,
            attribute_ranks: ast::AstIndexMap::default(),
            unit: None,
            display_unit: None,
            description: None,
            state_select: rumoca_core::StateSelect::default(),
            binding: None,
            binding_level: None,
            binding_source: None,
            binding_source_scope: None,
            attribute_source_scopes: ast::AstIndexMap::default(),
            binding_from_modification: false,
            is_primitive: true,
            is_discrete_type: false,
            from_expandable_connector: false,
            evaluate: false,
            evaluate_refused: false,
            is_final: false,
            is_overconstrained: false,
            is_protected: false,
            is_connector_type: false,
            is_expandable_connector_type: false,
            oc_record_path: None,
            oc_eq_constraint_size: None,
        }
    }

    fn test_span() -> rumoca_core::Span {
        rumoca_core::Span::from_offsets(
            rumoca_core::SourceId::from_source_name("flatten_context_test.mo"),
            8,
            32,
        )
    }

    fn component_ref_expr(path: &str) -> ast::Expression {
        let parts = crate::path_utils::segments(path)
            .into_iter()
            .map(|segment| ast::ComponentRefPart {
                ident: rumoca_core::Token {
                    text: Arc::from(segment),
                    ..rumoca_core::Token::default()
                },
                subs: None,
                def_id: None,
            })
            .collect();

        ast::Expression::ComponentReference(ast::ComponentReference {
            local: false,
            parts,
            span: test_span(),
            qualified_display_name: None,
        })
    }

    fn resolved_component_ref_expr(parts: &[(&str, DefId)]) -> ast::Expression {
        ast::Expression::ComponentReference(ast::ComponentReference {
            local: false,
            parts: parts
                .iter()
                .map(|(name, def_id)| ast::ComponentRefPart {
                    ident: token(name),
                    subs: None,
                    def_id: Some(*def_id),
                })
                .collect(),
            span: test_span(),
            qualified_display_name: None,
        })
    }

    fn core_component_ref(parts: &[(&str, DefId)]) -> rumoca_core::ComponentReference {
        rumoca_core::ComponentReference::construct(
            false,
            test_span(),
            parts
                .iter()
                .map(|(ident, def_id)| rumoca_core::ComponentRefPart {
                    ident: (*ident).to_string(),
                    span: test_span(),
                    subs: Vec::new(),
                    def_id: *def_id,
                })
                .collect(),
        )
        .expect("test Flat reference carries exact per-segment identities")
    }

    fn core_reference(parts: &[(&str, DefId)]) -> rumoca_core::Reference {
        let display = parts
            .iter()
            .map(|(name, _)| *name)
            .collect::<Vec<_>>()
            .join(".");
        rumoca_core::Reference::with_component_reference(&display, core_component_ref(parts))
    }

    fn token(name: &str) -> rumoca_core::Token {
        rumoca_core::Token {
            text: Arc::from(name.to_string()),
            ..rumoca_core::Token::default()
        }
    }

    fn int_lit(value: i64) -> Expression {
        Expression::Literal {
            value: rumoca_core::Literal::Integer(value),
            span: test_span(),
        }
    }

    fn real_lit(value: f64) -> Expression {
        Expression::Literal {
            value: rumoca_core::Literal::Real(value),
            span: test_span(),
        }
    }

    fn var_ref(parts: &[(&str, DefId)]) -> Expression {
        Expression::VarRef {
            name: core_reference(parts),
            subscripts: Vec::new(),
            span: test_span(),
        }
    }

    fn div_expr(lhs: Expression, rhs: Expression) -> Expression {
        Expression::Binary {
            op: rumoca_core::OpBinary::Div,
            lhs: Box::new(lhs),
            rhs: Box::new(rhs),
            span: test_span(),
        }
    }

    fn mul_expr(lhs: Expression, rhs: Expression) -> Expression {
        Expression::Binary {
            op: rumoca_core::OpBinary::Mul,
            lhs: Box::new(lhs),
            rhs: Box::new(rhs),
            span: test_span(),
        }
    }

    fn sqrt_expr(arg: Expression) -> Expression {
        Expression::BuiltinCall {
            function: rumoca_core::BuiltinFunction::Sqrt,
            args: vec![arg],
            span: test_span(),
        }
    }

    fn int_array(values: &[i64]) -> Expression {
        Expression::Array {
            elements: values.iter().copied().map(int_lit).collect(),
            kind: rumoca_core::ArrayConstructor::Array,
            span: test_span(),
        }
    }

    fn fill_expr(value: i64, dims: &[i64]) -> Expression {
        let mut args = vec![int_lit(value)];
        args.extend(dims.iter().copied().map(int_lit));
        Expression::BuiltinCall {
            function: rumoca_core::BuiltinFunction::Fill,
            args,
            span: test_span(),
        }
    }

    fn size_dim_expr(parts: &[(&str, DefId)], dim: i64) -> Expression {
        Expression::BuiltinCall {
            function: rumoca_core::BuiltinFunction::Size,
            args: vec![var_ref(parts), int_lit(dim)],
            span: test_span(),
        }
    }

    #[test]
    fn test_is_in_disabled_component_handles_dot_inside_bracket_expression() {
        let qn = QualifiedName {
            parts: vec![
                ("bus[data.medium]".to_string(), Vec::new()),
                ("pin".to_string(), Vec::new()),
                ("v".to_string(), Vec::new()),
            ],
        };
        let mut disabled = indexmap::IndexSet::new();
        disabled.insert(rumoca_core::ComponentPath::from_parts([
            "bus[data.medium]",
            "pin",
        ]));

        assert!(is_in_disabled_component(&qn, &disabled));
    }

    #[test]
    fn test_is_in_disabled_component_ignores_non_matching_bracket_expression() {
        let qn = QualifiedName {
            parts: vec![
                ("bus[data.medium]".to_string(), Vec::new()),
                ("pin".to_string(), Vec::new()),
                ("v".to_string(), Vec::new()),
            ],
        };
        let mut disabled = indexmap::IndexSet::new();
        disabled.insert(rumoca_core::ComponentPath::from_parts([
            "bus[data.other]",
            "pin",
        ]));

        assert!(!is_in_disabled_component(&qn, &disabled));
    }

    #[test]
    fn test_infer_array_dimensions_1d() {
        // {0} -> [1]
        let expr = Expression::Array {
            elements: vec![Expression::Literal {
                value: rumoca_core::Literal::Integer(0),
                span: test_span(),
            }],
            kind: rumoca_core::ArrayConstructor::Array,
            span: test_span(),
        };
        assert_eq!(infer_array_dimensions(&expr), Some(vec![1]));

        // {1, 2, 3} -> [3]
        let expr = Expression::Array {
            elements: vec![
                Expression::Literal {
                    value: rumoca_core::Literal::Integer(1),
                    span: test_span(),
                },
                Expression::Literal {
                    value: rumoca_core::Literal::Integer(2),
                    span: test_span(),
                },
                Expression::Literal {
                    value: rumoca_core::Literal::Integer(3),
                    span: test_span(),
                },
            ],
            kind: rumoca_core::ArrayConstructor::Array,
            span: test_span(),
        };
        assert_eq!(infer_array_dimensions(&expr), Some(vec![3]));

        // {} -> [0]
        let expr = Expression::Array {
            elements: vec![],
            kind: rumoca_core::ArrayConstructor::Array,
            span: test_span(),
        };
        assert_eq!(infer_array_dimensions(&expr), Some(vec![0]));
    }

    #[test]
    fn test_infer_array_dimensions_2d_matrix() {
        // {{1, 2}, {3, 4}} -> [2, 2]
        let expr = Expression::Array {
            elements: vec![
                Expression::Array {
                    elements: vec![
                        Expression::Literal {
                            value: rumoca_core::Literal::Integer(1),
                            span: test_span(),
                        },
                        Expression::Literal {
                            value: rumoca_core::Literal::Integer(2),
                            span: test_span(),
                        },
                    ],
                    kind: rumoca_core::ArrayConstructor::Array,
                    span: test_span(),
                },
                Expression::Array {
                    elements: vec![
                        Expression::Literal {
                            value: rumoca_core::Literal::Integer(3),
                            span: test_span(),
                        },
                        Expression::Literal {
                            value: rumoca_core::Literal::Integer(4),
                            span: test_span(),
                        },
                    ],
                    kind: rumoca_core::ArrayConstructor::Array,
                    span: test_span(),
                },
            ],
            kind: rumoca_core::ArrayConstructor::Array,
            span: test_span(),
        };
        assert_eq!(infer_array_dimensions(&expr), Some(vec![2, 2]));
    }

    #[test]
    fn test_infer_array_dimensions_single_row_matrix() {
        // [1, 2] -> [1, 2]
        let expr = Expression::Array {
            elements: vec![
                Expression::Literal {
                    value: rumoca_core::Literal::Integer(1),
                    span: test_span(),
                },
                Expression::Literal {
                    value: rumoca_core::Literal::Integer(2),
                    span: test_span(),
                },
            ],
            kind: rumoca_core::ArrayConstructor::Horizontal,
            span: test_span(),
        };
        assert_eq!(infer_array_dimensions(&expr), Some(vec![1, 2]));
    }

    #[test]
    fn test_infer_array_dimensions_non_array() {
        // Scalar literal -> None
        let expr = Expression::Literal {
            value: rumoca_core::Literal::Integer(5),
            span: test_span(),
        };
        assert_eq!(infer_array_dimensions(&expr), None);

        // flat::Variable reference -> None
        let expr = Expression::VarRef {
            name: rumoca_core::Reference::with_component_reference(
                "x",
                core_component_ref(&[("x", DefId::new(1))]),
            ),
            subscripts: vec![],
            span: test_span(),
        };
        assert_eq!(infer_array_dimensions(&expr), None);
    }

    #[test]
    fn concrete_dimensions_replace_unknown_same_rank_dimensions() {
        assert!(dims_are_better(&[4], &[0]));
        assert!(dims_are_better(&[3, 2], &[3, 0]));
        assert!(dims_are_better(&[8, 2], &[1, 2]));
        assert!(!dims_are_better(&[0], &[4]));
        assert!(!dims_are_better(&[1, 2], &[8, 2]));
    }

    #[test]
    fn test_eval_integer_params_overwrites_stale_seed_value() {
        let mut ctx = Context::new();
        ctx.values.integers_mut().insert("pipe.n".to_string(), 3);
        ctx.values
            .integers_mut()
            .insert("pipe.flowModel.n".to_string(), 5);

        let params = vec![(
            "pipe.flowModel.n".to_string(),
            Expression::Binary {
                op: rumoca_core::OpBinary::Sub,
                lhs: Box::new(Expression::VarRef {
                    name: rumoca_core::Reference::with_component_reference(
                        "pipe.n",
                        core_component_ref(&[("pipe", DefId::new(1)), ("n", DefId::new(2))]),
                    ),
                    subscripts: vec![],
                    span: test_span(),
                }),
                rhs: Box::new(Expression::Literal {
                    value: rumoca_core::Literal::Integer(1),
                    span: test_span(),
                }),
                span: test_span(),
            },
        )];

        let progress = ctx.eval_integer_params(&params);
        assert!(
            progress,
            "expected reevaluation to replace stale seeded value"
        );
        assert_eq!(ctx.get_integer_param("pipe.flowModel.n"), Some(2));
    }

    #[test]
    fn test_modified_integer_binding_resolves_in_enclosing_scope() {
        let mut ctx = Context::new();
        ctx.values.integers_mut().insert("order".to_string(), 3);
        ctx.values
            .integers_mut()
            .insert("filter.order".to_string(), 2);

        let params = vec![(
            "filter.order".to_string(),
            Expression::VarRef {
                name: rumoca_core::Reference::with_component_reference(
                    "order",
                    core_component_ref(&[("order", DefId::new(1))]),
                ),
                subscripts: vec![],
                span: test_span(),
            },
        )];

        let progress = ctx.eval_modified_integer_params(&params);
        assert!(
            progress,
            "modifier-origin binding should replace component declaration default"
        );
        assert_eq!(ctx.get_integer_param("filter.order"), Some(3));
    }

    #[test]
    fn real_modifier_bindings_resolve_in_enclosing_scope_for_sibling_instances() {
        let mut ctx = Context::new();
        let tree = ClassTree::default();
        let mut flat = flat::Model::default();

        // A modification written in the enclosing scope keeps that scope's
        // qualification, so both siblings reach the one `td` declaration.
        for (name, binding, from_modification) in [
            ("td", real_lit(0.002), false),
            (
                "line1.TD",
                div_expr(var_ref(&[("td", DefId::new(1))]), int_lit(2)),
                true,
            ),
            (
                "line2.TD",
                div_expr(var_ref(&[("td", DefId::new(1))]), int_lit(2)),
                true,
            ),
        ] {
            let var_name = rumoca_core::VarName::new(name);
            flat.add_variable(
                var_name.clone(),
                flat::Variable {
                    name: var_name,
                    variability: rumoca_core::Variability::Parameter(rumoca_core::Token::default()),
                    binding: Some(binding),
                    binding_from_modification: from_modification,
                    is_primitive: true,
                    ..flat::Variable::empty_with_span(test_span())
                },
            );
        }

        ctx.build_parameter_lookup(&flat, &tree);

        assert_eq!(ctx.values.reals().get("line1.TD"), Some(&0.001));
        assert_eq!(ctx.values.reals().get("line2.TD"), Some(&0.001));
    }

    #[test]
    fn a_modifier_binding_qualified_with_its_own_instance_is_not_recovered() {
        // `line2.td` names a member of `line2`, and no declaration provides
        // one — the value lives on the enclosing `td`. Reading this binding
        // used to work only by stripping path segments until something matched,
        // which is a guess about which declaration was meant. A rendering this
        // wrong has to be corrected where it is produced, so the binding now
        // stays unevaluated instead of silently resolving to a neighbour.
        let mut ctx = Context::new();
        let tree = ClassTree::default();
        let mut flat = flat::Model::default();

        for (name, binding, from_modification) in [
            ("td", real_lit(0.002), false),
            (
                "line2.TD",
                div_expr(
                    var_ref(&[("line2", DefId::new(2)), ("td", DefId::new(3))]),
                    int_lit(2),
                ),
                true,
            ),
        ] {
            let var_name = rumoca_core::VarName::new(name);
            flat.add_variable(
                var_name.clone(),
                flat::Variable {
                    name: var_name,
                    variability: rumoca_core::Variability::Parameter(rumoca_core::Token::default()),
                    binding: Some(binding),
                    binding_from_modification: from_modification,
                    is_primitive: true,
                    ..flat::Variable::empty_with_span(test_span())
                },
            );
        }

        ctx.build_parameter_lookup(&flat, &tree);

        assert_eq!(ctx.values.reals().get("td"), Some(&0.002));
        assert_eq!(ctx.values.reals().get("line2.TD"), None);
    }

    #[test]
    fn real_modifier_bindings_resolve_transmission_line_delay_chain() {
        let mut ctx = Context::new();
        let tree = ClassTree::default();
        let mut flat = flat::Model::default();

        let c0 = div_expr(
            real_lit(1.0),
            sqrt_expr(mul_expr(
                var_ref(&[("l", DefId::new(1))]),
                var_ref(&[("c", DefId::new(2))]),
            )),
        );
        let td = div_expr(
            var_ref(&[("len", DefId::new(3))]),
            var_ref(&[("c0", DefId::new(4))]),
        );
        for (name, binding, from_modification) in [
            ("l", real_lit(1.0e-6), false),
            ("c", real_lit(15.0e-12), false),
            ("len", real_lit(100.0e3), false),
            ("c0", c0, false),
            ("td", td, false),
            (
                "line1.TD",
                div_expr(var_ref(&[("td", DefId::new(1))]), int_lit(2)),
                true,
            ),
            (
                "line2.TD",
                div_expr(var_ref(&[("td", DefId::new(1))]), int_lit(2)),
                true,
            ),
        ] {
            let var_name = rumoca_core::VarName::new(name);
            flat.add_variable(
                var_name.clone(),
                flat::Variable {
                    name: var_name,
                    variability: rumoca_core::Variability::Parameter(rumoca_core::Token::default()),
                    binding: Some(binding),
                    binding_from_modification: from_modification,
                    is_primitive: true,
                    ..flat::Variable::empty_with_span(test_span())
                },
            );
        }

        ctx.build_parameter_lookup(&flat, &tree);

        let expected = 100.0e3 * (1.0e-6_f64 * 15.0e-12_f64).sqrt() / 2.0;
        for name in ["line1.TD", "line2.TD"] {
            let value = ctx
                .values
                .reals()
                .get(name)
                .copied()
                .expect("line delay should evaluate");
            assert!((value - expected).abs() < 1.0e-15);
        }
    }

    /// An Integer lookup answers for an Integer. A Real of that name whose
    /// value happens to be whole is still a Real.
    #[test]
    fn test_get_integer_param_does_not_answer_from_a_real() {
        let mut ctx = Context::new();
        ctx.values
            .reals_mut()
            .insert("load.PRef".to_string(), 100.0);

        assert_eq!(ctx.get_integer_param("load.PRef"), None);
    }

    /// A value is written to the one inventory of its declared type (MLS 3.7
    /// §4.9). A Real bound to the literal `3` is a Real: it gets no entry in
    /// the Integer inventory, where a later lookup would take it for one.
    #[test]
    fn test_a_real_parameter_is_written_to_the_real_inventory_only() {
        let mut ctx = Context::new();
        ctx.eval_scalar_passes_declared(DeclaredScalar::Real, &[("gain".to_string(), int_lit(3))]);
        assert_eq!(ctx.values.reals().get("gain"), Some(&3.0));
        assert_eq!(ctx.values.integers().get("gain"), None);
        assert_eq!(ctx.values.booleans().get("gain"), None);
    }

    /// An Integer is written to the Integer inventory only; a Real read of it
    /// converts on the way out (`lookup_real`), so it needs no Real copy.
    #[test]
    fn test_an_integer_parameter_is_written_to_the_integer_inventory_only() {
        let mut ctx = Context::new();
        ctx.eval_scalar_passes_declared(DeclaredScalar::Integer, &[("n".to_string(), int_lit(3))]);
        assert_eq!(ctx.values.integers().get("n"), Some(&3));
        assert_eq!(ctx.values.reals().get("n"), None);
        assert_eq!(
            rumoca_core::EvalLookup::lookup_real(&ctx, "n", ""),
            Some(3.0)
        );
    }

    /// A Boolean is written to the Boolean inventory, and only a declaration
    /// of that type is: a Real whose binding spells a Boolean gets no entry.
    #[test]
    fn test_only_a_boolean_parameter_is_written_to_the_boolean_inventory() {
        let flag = Expression::Literal {
            value: rumoca_core::Literal::Boolean(true),
            span: test_span(),
        };
        let mut ctx = Context::new();
        ctx.eval_scalar_passes_declared(
            DeclaredScalar::Boolean,
            &[("on".to_string(), flag.clone())],
        );
        assert_eq!(ctx.values.booleans().get("on"), Some(&true));

        let mut ctx = Context::new();
        ctx.eval_scalar_passes_declared(DeclaredScalar::Real, &[("gain".to_string(), flag)]);
        assert_eq!(ctx.values.booleans().get("gain"), None);
    }

    #[test]
    fn test_propagate_unexpanded_record_array_dims_prepends_parent_dims_to_field_arrays() {
        let mut flat = flat::Model::default();

        let mut field = flat::Variable {
            name: rumoca_core::VarName::new("world.cylinders.R.T"),
            is_primitive: true,
            dims: vec![3, 3],
            ..flat::Variable::empty_with_span(test_span())
        };
        flat.add_variable(field.name.clone(), field.clone());

        field.name = rumoca_core::VarName::new("world.cylinders.r_shape");
        field.dims = vec![3];
        field.binding = Some(Expression::Array {
            elements: vec![
                Expression::Literal {
                    value: rumoca_core::Literal::Integer(0),
                    span: test_span(),
                },
                Expression::Literal {
                    value: rumoca_core::Literal::Integer(0),
                    span: test_span(),
                },
                Expression::Literal {
                    value: rumoca_core::Literal::Integer(0),
                    span: test_span(),
                },
            ],
            kind: rumoca_core::ArrayConstructor::Array,
            span: test_span(),
        });
        flat.add_variable(field.name.clone(), field);

        let mut overlay = InstanceOverlay::default();
        overlay.components.insert(
            InstanceId::new(1),
            InstanceData {
                instance_id: InstanceId::new(1),
                qualified_name: QualifiedName::from_dotted("world.cylinders"),
                dims: vec![2],
                is_primitive: false,
                ..Default::default()
            },
        );

        propagate_unexpanded_record_array_dims(&mut flat, &overlay);

        assert_eq!(
            flat.variables
                .get(&rumoca_core::VarName::new("world.cylinders.R.T"))
                .expect("missing field R.T")
                .dims,
            vec![2, 3, 3]
        );
        assert_eq!(
            flat.variables
                .get(&rumoca_core::VarName::new("world.cylinders.r_shape"))
                .expect("missing field r_shape")
                .dims,
            vec![2, 3]
        );
        let binding = flat
            .variables
            .get(&rumoca_core::VarName::new("world.cylinders.r_shape"))
            .and_then(|variable| variable.binding.as_ref())
            .expect("missing field r_shape binding");
        let Expression::ArrayComprehension { expr, indices, .. } = binding else {
            panic!("declaration binding should repeat over the parent component dimensions");
        };
        assert_eq!(indices.len(), 1);
        assert!(matches!(expr.as_ref(), Expression::Array { elements, .. } if elements.len() == 3));
    }

    #[test]
    fn test_propagate_unexpanded_record_array_dims_does_not_double_prefix_dims() {
        let mut flat = flat::Model::default();
        let var_name = rumoca_core::VarName::new("world.cylinders.R.T");
        flat.add_variable(
            var_name.clone(),
            flat::Variable {
                name: var_name.clone(),
                dims: vec![2, 3, 3],
                is_primitive: true,
                ..flat::Variable::empty_with_span(test_span())
            },
        );

        let mut overlay = InstanceOverlay::default();
        overlay.components.insert(
            InstanceId::new(1),
            InstanceData {
                instance_id: InstanceId::new(1),
                qualified_name: QualifiedName::from_dotted("world.cylinders"),
                dims: vec![2],
                is_primitive: false,
                ..Default::default()
            },
        );

        propagate_unexpanded_record_array_dims(&mut flat, &overlay);

        assert_eq!(
            flat.variables
                .get(&var_name)
                .expect("missing R.T field")
                .dims,
            vec![2, 3, 3]
        );
    }

    #[test]
    fn test_propagate_unexpanded_record_array_dims_repeats_each_modifier_binding() {
        let mut flat = flat::Model::default();
        let var_name = rumoca_core::VarName::new("world.cylinders.widthDirection");
        let component_ref = core_component_ref(&[
            ("world", DefId::new(100)),
            ("cylinders", DefId::new(101)),
            ("widthDirection", DefId::new(102)),
        ]);
        flat.add_variable(
            var_name.clone(),
            flat::Variable {
                name: var_name.clone(),
                component_ref: Some(component_ref.clone()),
                dims: vec![3],
                binding: Some(Expression::Array {
                    elements: vec![
                        Expression::Literal {
                            value: rumoca_core::Literal::Integer(0),
                            span: test_span(),
                        },
                        Expression::Literal {
                            value: rumoca_core::Literal::Integer(1),
                            span: test_span(),
                        },
                        Expression::Literal {
                            value: rumoca_core::Literal::Integer(0),
                            span: test_span(),
                        },
                    ],
                    kind: rumoca_core::ArrayConstructor::Array,
                    span: test_span(),
                }),
                binding_from_modification: true,
                is_primitive: true,
                ..flat::Variable::empty_with_span(test_span())
            },
        );
        let mut overlay = InstanceOverlay::default();
        overlay.components.insert(
            InstanceId::new(1),
            InstanceData {
                instance_id: InstanceId::new(1),
                qualified_name: QualifiedName::from_dotted("world.cylinders"),
                dims: vec![2],
                is_primitive: false,
                ..Default::default()
            },
        );
        overlay.each_modifier_bindings.insert(
            rumoca_core::ComponentPath::from_component_reference(&component_ref),
        );

        propagate_unexpanded_record_array_dims(&mut flat, &overlay);

        let variable = flat.variables.get(&var_name).expect("missing field");
        assert_eq!(variable.dims, vec![2, 3]);
        assert!(matches!(
            variable.binding,
            Some(Expression::ArrayComprehension { ref indices, .. }) if indices.len() == 1
        ));
    }

    #[test]
    fn test_propagate_unexpanded_record_array_dims_repeats_record_alias_binding() {
        let mut flat = flat::Model::default();
        let source_name = rumoca_core::VarName::new("world.x_label.R.T");
        flat.add_variable(
            source_name.clone(),
            flat::Variable {
                name: source_name,
                dims: vec![3, 3],
                is_primitive: true,
                ..flat::Variable::empty_with_span(test_span())
            },
        );
        let target_name = rumoca_core::VarName::new("world.x_label.cylinders.R.T");
        let component_ref = core_component_ref(&[
            ("world", DefId::new(110)),
            ("x_label", DefId::new(111)),
            ("cylinders", DefId::new(112)),
            ("R", DefId::new(113)),
            ("T", DefId::new(114)),
        ]);
        flat.add_variable(
            target_name.clone(),
            flat::Variable {
                name: target_name.clone(),
                component_ref: Some(component_ref.clone()),
                dims: vec![3, 3],
                binding: Some(Expression::FieldAccess {
                    base: Box::new(Expression::VarRef {
                        name: rumoca_core::Reference::with_component_reference(
                            "world.x_label.R",
                            core_component_ref(&[
                                ("world", DefId::new(110)),
                                ("x_label", DefId::new(111)),
                                ("R", DefId::new(113)),
                            ]),
                        ),
                        subscripts: Vec::new(),
                        span: test_span(),
                    }),
                    field: "T".to_string(),
                    field_def_id: DefId::new(114),
                    span: test_span(),
                }),
                binding_from_modification: true,
                is_primitive: true,
                ..flat::Variable::empty_with_span(test_span())
            },
        );
        let mut overlay = InstanceOverlay::default();
        overlay.components.insert(
            InstanceId::new(1),
            InstanceData {
                instance_id: InstanceId::new(1),
                qualified_name: QualifiedName::from_dotted("world.x_label.cylinders"),
                dims: vec![2],
                is_primitive: false,
                ..Default::default()
            },
        );
        overlay.each_modifier_bindings.insert(
            rumoca_core::ComponentPath::from_component_reference(&component_ref),
        );

        propagate_unexpanded_record_array_dims(&mut flat, &overlay);

        let variable = flat.variables.get(&target_name).expect("missing field");
        assert_eq!(variable.dims, vec![2, 3, 3]);
        assert!(matches!(
            variable.binding,
            Some(Expression::ArrayComprehension { ref indices, .. }) if indices.len() == 1
        ));
    }

    #[test]
    fn test_propagate_unexpanded_record_array_dims_does_not_repeat_non_each_modifier() {
        let mut flat = flat::Model::default();
        let target_name = rumoca_core::VarName::new("world.cylinders.R.T");
        let binding = Expression::VarRef {
            name: rumoca_core::Reference::with_component_reference(
                "world.R.T",
                core_component_ref(&[
                    ("world", DefId::new(120)),
                    ("R", DefId::new(122)),
                    ("T", DefId::new(123)),
                ]),
            ),
            subscripts: Vec::new(),
            span: test_span(),
        };
        flat.add_variable(
            target_name.clone(),
            flat::Variable {
                name: target_name.clone(),
                component_ref: Some(core_component_ref(&[
                    ("world", DefId::new(120)),
                    ("cylinders", DefId::new(121)),
                    ("R", DefId::new(122)),
                    ("T", DefId::new(123)),
                ])),
                dims: vec![3, 3],
                binding: Some(binding.clone()),
                binding_from_modification: true,
                is_primitive: true,
                ..flat::Variable::empty_with_span(test_span())
            },
        );
        let mut overlay = InstanceOverlay::default();
        overlay.components.insert(
            InstanceId::new(1),
            InstanceData {
                instance_id: InstanceId::new(1),
                qualified_name: QualifiedName::from_dotted("world.cylinders"),
                dims: vec![2],
                is_primitive: false,
                ..Default::default()
            },
        );

        propagate_unexpanded_record_array_dims(&mut flat, &overlay);

        let variable = flat.variables.get(&target_name).expect("missing field");
        assert_eq!(variable.dims, vec![2, 3, 3]);
        assert_eq!(variable.binding.as_ref(), Some(&binding));
    }

    #[test]
    fn test_propagate_unexpanded_record_array_dims_combines_parent_and_child_from_start() {
        let mut flat = flat::Model::default();
        let var_name = rumoca_core::VarName::new("world.cylinders.lengthDirection");
        flat.add_variable(
            var_name.clone(),
            flat::Variable {
                name: var_name.clone(),
                is_primitive: true,
                dims: vec![2],
                binding: Some(Expression::Array {
                    elements: vec![
                        Expression::VarRef {
                            name: rumoca_core::Reference::with_component_reference(
                                "a",
                                core_component_ref(&[("a", DefId::new(130))]),
                            ),
                            subscripts: vec![],
                            span: test_span(),
                        },
                        Expression::VarRef {
                            name: rumoca_core::Reference::with_component_reference(
                                "b",
                                core_component_ref(&[("b", DefId::new(131))]),
                            ),
                            subscripts: vec![],
                            span: test_span(),
                        },
                    ],
                    kind: rumoca_core::ArrayConstructor::Array,
                    span: test_span(),
                }),
                start: Some(Expression::Array {
                    elements: vec![
                        Expression::Literal {
                            value: rumoca_core::Literal::Integer(1),
                            span: test_span(),
                        },
                        Expression::Literal {
                            value: rumoca_core::Literal::Integer(0),
                            span: test_span(),
                        },
                        Expression::Literal {
                            value: rumoca_core::Literal::Integer(0),
                            span: test_span(),
                        },
                    ],
                    kind: rumoca_core::ArrayConstructor::Array,
                    span: test_span(),
                }),
                ..flat::Variable::empty_with_span(test_span())
            },
        );

        let mut overlay = InstanceOverlay::default();
        overlay.components.insert(
            InstanceId::new(1),
            InstanceData {
                instance_id: InstanceId::new(1),
                qualified_name: QualifiedName::from_dotted("world.cylinders"),
                dims: vec![2],
                is_primitive: false,
                ..Default::default()
            },
        );

        propagate_unexpanded_record_array_dims(&mut flat, &overlay);

        assert_eq!(
            flat.variables
                .get(&var_name)
                .expect("missing world.cylinders.lengthDirection")
                .dims,
            vec![2, 3]
        );
    }

    #[test]
    fn symbolic_component_dimensions_replace_stale_flat_dimensions() {
        let real_fft_def = DefId::new(300);
        let nf_def = DefId::new(301);
        let abs_def = DefId::new(302);
        let mut ctx = Context::new();
        let tree = source_backed_tree();
        let mut flat = flat::Model::default();
        let nf_name = rumoca_core::VarName::new("realFFT.nf");
        flat.add_variable(
            nf_name.clone(),
            flat::Variable {
                name: nf_name,
                component_ref: Some(core_component_ref(&[
                    ("realFFT", real_fft_def),
                    ("nf", nf_def),
                ])),
                variability: rumoca_core::Variability::Parameter(rumoca_core::Token::default()),
                binding: Some(Expression::Literal {
                    value: rumoca_core::Literal::Integer(401),
                    span: test_span(),
                }),
                is_discrete_type: true,
                is_primitive: true,
                ..flat::Variable::empty_with_span(test_span())
            },
        );
        let abs_name = rumoca_core::VarName::new("realFFT.abs");
        flat.add_variable(
            abs_name.clone(),
            flat::Variable {
                name: abs_name.clone(),
                component_ref: Some(core_component_ref(&[
                    ("realFFT", real_fft_def),
                    ("abs", abs_def),
                ])),
                dims: vec![4],
                is_primitive: true,
                ..flat::Variable::empty_with_span(test_span())
            },
        );

        let mut overlay = InstanceOverlay::default();
        overlay.components.insert(
            InstanceId::new(1),
            symbolic_instance(
                InstanceId::new(1),
                "realFFT.abs",
                vec![ast::Subscript::Expression(resolved_component_ref_expr(&[
                    ("realFFT", real_fft_def),
                    ("nf", nf_def),
                ]))],
            ),
        );

        ctx.build_parameter_lookup(&flat, &tree);
        assert_eq!(ctx.values.dimensions().get("realFFT.abs"), Some(&vec![4]));

        let changed = ctx
            .recompute_symbolic_component_dimensions(&mut flat, &overlay, &tree)
            .expect("symbolic dimensions should resolve");

        assert!(changed);
        assert_eq!(
            flat.variables.get(&abs_name).expect("abs variable").dims,
            vec![401]
        );
        assert_eq!(ctx.values.dimensions().get("realFFT.abs"), Some(&vec![401]));
    }

    #[test]
    fn symbolic_record_field_dimensions_keep_unexpanded_parent_shape() {
        let model_def = DefId::new(310);
        let n_def = DefId::new(311);
        let records_def = DefId::new(312);
        let values_def = DefId::new(313);
        let mut ctx = Context::new();
        let tree = source_backed_tree();
        let mut flat = flat::Model::default();
        let n_name = rumoca_core::VarName::new("model.n");
        flat.add_variable(
            n_name.clone(),
            flat::Variable {
                name: n_name,
                component_ref: Some(core_component_ref(&[("model", model_def), ("n", n_def)])),
                variability: rumoca_core::Variability::Parameter(rumoca_core::Token::default()),
                binding: Some(int_lit(2)),
                is_discrete_type: true,
                is_primitive: true,
                ..flat::Variable::empty_with_span(test_span())
            },
        );
        let field_name = rumoca_core::VarName::new("model.records.values");
        flat.add_variable(
            field_name.clone(),
            flat::Variable {
                name: field_name.clone(),
                component_ref: Some(core_component_ref(&[
                    ("model", model_def),
                    ("records", records_def),
                    ("values", values_def),
                ])),
                dims: vec![2],
                is_primitive: true,
                ..flat::Variable::empty_with_span(test_span())
            },
        );

        let mut overlay = InstanceOverlay::default();
        let mut record_parent = symbolic_instance(InstanceId::new(1), "model.records", Vec::new());
        record_parent.is_primitive = false;
        record_parent.dims = vec![7];
        overlay
            .components
            .insert(record_parent.instance_id, record_parent);
        overlay.components.insert(
            InstanceId::new(2),
            symbolic_instance(
                InstanceId::new(2),
                "model.records.values",
                vec![ast::Subscript::Expression(resolved_component_ref_expr(&[
                    ("model", model_def),
                    ("n", n_def),
                ]))],
            ),
        );

        ctx.build_parameter_lookup(&flat, &tree);
        let changed = ctx
            .recompute_symbolic_component_dimensions(&mut flat, &overlay, &tree)
            .expect("record field dimensions should resolve");

        assert!(changed);
        assert_eq!(
            flat.variables
                .get(&field_name)
                .expect("record field variable")
                .dims,
            vec![7, 2]
        );
        assert_eq!(
            ctx.values.dimensions().get("model.records.values"),
            Some(&vec![7, 2])
        );
    }

    #[test]
    fn enum_type_component_dimensions_use_literal_count() {
        let mut ctx = Context::new();
        let mut tree = ClassTree::new();
        add_test_source(&mut tree);
        let logic_def_id = DefId::new(42);
        let mut logic = ClassDef {
            name: token("Logic"),
            class_type: ClassType::Type,
            def_id: Some(logic_def_id),
            ..Default::default()
        };
        for literal in ["U", "X", "0", "1", "Z", "W", "L", "H", "-"] {
            logic
                .enumeration
                .get_or_insert_with(|| ast::EnumDefinition::Explicit(Vec::new()));
            let Some(ast::EnumDefinition::Explicit(literals)) = &mut logic.enumeration else {
                unreachable!()
            };
            literals.push(ast::EnumLiteral {
                ident: token(literal),
                description: Vec::new(),
            });
        }
        tree.definitions.classes.insert("Logic".to_string(), logic);
        tree.def_map.insert(logic_def_id, "Logic".to_string());
        tree.name_map.insert("Logic".to_string(), logic_def_id);

        let mut flat = flat::Model::default();
        let table_name = rumoca_core::VarName::new("gate.delayTable");
        flat.add_variable(
            table_name.clone(),
            flat::Variable {
                name: table_name.clone(),
                dims: vec![1, 1],
                is_primitive: true,
                ..flat::Variable::empty_with_span(test_span())
            },
        );

        let mut overlay = InstanceOverlay::default();
        overlay.components.insert(
            InstanceId::new(1),
            symbolic_instance(
                InstanceId::new(1),
                "gate.delayTable",
                vec![
                    ast::Subscript::Expression(ast::Expression::ComponentReference(
                        ast::ComponentReference {
                            local: false,
                            parts: vec![ast::ComponentRefPart {
                                ident: token("Logic"),
                                subs: None,
                                def_id: Some(logic_def_id),
                            }],
                            span: test_span(),
                            qualified_display_name: None,
                        },
                    )),
                    ast::Subscript::Expression(ast::Expression::ComponentReference(
                        ast::ComponentReference {
                            local: false,
                            parts: vec![ast::ComponentRefPart {
                                ident: token("Logic"),
                                subs: None,
                                def_id: Some(logic_def_id),
                            }],
                            span: test_span(),
                            qualified_display_name: None,
                        },
                    )),
                ],
            ),
        );

        ctx.build_parameter_lookup(&flat, &tree);

        let changed = ctx
            .recompute_symbolic_component_dimensions(&mut flat, &overlay, &tree)
            .expect("enum type dimensions should resolve from literal count");

        assert!(changed);
        assert_eq!(
            flat.variables
                .get(&table_name)
                .expect("delayTable variable")
                .dims,
            vec![9, 9]
        );
        assert_eq!(
            ctx.values.dimensions().get("gate.delayTable"),
            Some(&vec![9, 9])
        );
    }

    #[test]
    fn colon_component_dimensions_use_enum_range_binding_shape() {
        let mut ctx = Context::new();
        let mut tree = ClassTree::new();
        add_test_source(&mut tree);
        let logic_def_id = DefId::new(42);
        let mut logic = ClassDef {
            name: token("Logic"),
            class_type: ClassType::Type,
            def_id: Some(logic_def_id),
            ..Default::default()
        };
        for literal in ["U", "X", "0", "1", "Z", "W", "L", "H", "-"] {
            logic
                .enumeration
                .get_or_insert_with(|| ast::EnumDefinition::Explicit(Vec::new()));
            let Some(ast::EnumDefinition::Explicit(literals)) = &mut logic.enumeration else {
                unreachable!()
            };
            literals.push(ast::EnumLiteral {
                ident: token(literal),
                description: Vec::new(),
            });
        }
        tree.definitions.classes.insert("Logic".to_string(), logic);
        tree.def_map.insert(logic_def_id, "Logic".to_string());
        tree.name_map.insert("Logic".to_string(), logic_def_id);

        let enum_ref = |literal: &str| {
            let literal_offset = ["U", "X", "0", "1", "Z", "W", "L", "H", "-"]
                .iter()
                .position(|candidate| *candidate == literal)
                .expect("fixture literal belongs to Logic");
            let literal_def_id = DefId::new(u64::from(
                43 + u32::try_from(literal_offset).expect("literal index fits u32"),
            ));
            let component_ref =
                core_component_ref(&[("Logic", logic_def_id), (literal, literal_def_id)]);
            Expression::VarRef {
                name: rumoca_core::Reference::from_component_reference(component_ref),
                subscripts: Vec::new(),
                span: test_span(),
            }
        };

        let mut flat = flat::Model::default();
        let values_name = rumoca_core::VarName::new("delay.LogicValues");
        flat.add_variable(
            values_name.clone(),
            flat::Variable {
                name: values_name.clone(),
                dims: vec![1],
                binding: Some(Expression::Range {
                    start: Box::new(enum_ref("U")),
                    step: None,
                    end: Box::new(enum_ref("-")),
                    span: test_span(),
                }),
                is_primitive: true,
                ..flat::Variable::empty_with_span(test_span())
            },
        );

        let mut overlay = InstanceOverlay::default();
        overlay.components.insert(
            InstanceId::new(1),
            symbolic_instance(
                InstanceId::new(1),
                "delay.LogicValues",
                vec![ast::Subscript::Range {
                    token: rumoca_core::Token::default(),
                }],
            ),
        );

        ctx.build_parameter_lookup(&flat, &tree);

        let changed = ctx
            .recompute_symbolic_component_dimensions(&mut flat, &overlay, &tree)
            .expect("enum range binding should resolve colon dimension");

        assert!(changed);
        assert_eq!(
            flat.variables
                .get(&values_name)
                .expect("LogicValues variable")
                .dims,
            vec![9]
        );
        assert_eq!(
            ctx.values.dimensions().get("delay.LogicValues"),
            Some(&vec![9])
        );
    }

    #[test]
    fn colon_component_dimensions_use_binding_shape() {
        let mut ctx = Context::new();
        let tree = source_backed_tree();
        let mut flat = flat::Model::default();
        let x_name = rumoca_core::VarName::new("a.x");
        flat.add_variable(
            x_name.clone(),
            flat::Variable {
                name: x_name.clone(),
                dims: vec![1],
                binding: Some(Expression::Array {
                    elements: vec![
                        Expression::Literal {
                            value: rumoca_core::Literal::Integer(1),
                            span: test_span(),
                        },
                        Expression::Literal {
                            value: rumoca_core::Literal::Integer(0),
                            span: test_span(),
                        },
                        Expression::Literal {
                            value: rumoca_core::Literal::Integer(1),
                            span: test_span(),
                        },
                        Expression::Literal {
                            value: rumoca_core::Literal::Integer(0),
                            span: test_span(),
                        },
                    ],
                    kind: rumoca_core::ArrayConstructor::Array,
                    span: test_span(),
                }),
                is_primitive: true,
                ..flat::Variable::empty_with_span(test_span())
            },
        );

        let mut overlay = InstanceOverlay::default();
        overlay.components.insert(
            InstanceId::new(1),
            symbolic_instance(
                InstanceId::new(1),
                "a.x",
                vec![ast::Subscript::Range {
                    token: rumoca_core::Token::default(),
                }],
            ),
        );

        ctx.build_parameter_lookup(&flat, &tree);

        let changed = ctx
            .recompute_symbolic_component_dimensions(&mut flat, &overlay, &tree)
            .expect("colon dimension should resolve from binding shape");

        assert!(changed);
        assert_eq!(
            flat.variables.get(&x_name).expect("a.x variable").dims,
            vec![4]
        );
        assert_eq!(ctx.values.dimensions().get("a.x"), Some(&vec![4]));
    }

    #[test]
    fn colon_component_dimensions_accept_zero_sized_binding_shape() {
        let mut ctx = Context::new();
        let tree = source_backed_tree();
        let mut flat = flat::Model::default();
        let table_name = rumoca_core::VarName::new("table");
        flat.add_variable(
            table_name.clone(),
            flat::Variable {
                name: table_name.clone(),
                dims: vec![0, 2],
                binding: Some(fill_expr(0, &[0, 2])),
                is_primitive: true,
                ..flat::Variable::empty_with_span(test_span())
            },
        );

        let mut overlay = InstanceOverlay::default();
        overlay.components.insert(
            InstanceId::new(1),
            symbolic_instance(
                InstanceId::new(1),
                "table",
                vec![
                    ast::Subscript::Range {
                        token: rumoca_core::Token::default(),
                    },
                    ast::Subscript::Range {
                        token: rumoca_core::Token::default(),
                    },
                ],
            ),
        );

        ctx.build_parameter_lookup(&flat, &tree);

        let changed = ctx
            .recompute_symbolic_component_dimensions(&mut flat, &overlay, &tree)
            .expect("zero-sized binding shape should satisfy colon dimensions");

        assert!(!changed);
        assert_eq!(
            flat.variables
                .get(&table_name)
                .expect("table variable")
                .dims,
            vec![0, 2]
        );
        assert_eq!(ctx.values.dimensions().get("table"), Some(&vec![0, 2]));
    }

    #[test]
    fn colon_component_dimensions_without_shape_fail_fast() {
        let mut ctx = Context::new();
        let tree = source_backed_tree();
        let mut flat = flat::Model::default();
        let x_name = rumoca_core::VarName::new("a.x");
        flat.add_variable(
            x_name,
            flat::Variable {
                name: rumoca_core::VarName::new("a.x"),
                dims: vec![1],
                is_primitive: true,
                ..flat::Variable::empty_with_span(test_span())
            },
        );

        let mut overlay = InstanceOverlay::default();
        overlay.components.insert(
            InstanceId::new(1),
            symbolic_instance(
                InstanceId::new(1),
                "a.x",
                vec![ast::Subscript::Range {
                    token: rumoca_core::Token::default(),
                }],
            ),
        );

        let err = ctx
            .recompute_symbolic_component_dimensions(&mut flat, &overlay, &tree)
            .expect_err("colon dimension without a known shape should fail");

        assert!(matches!(
            err,
            FlattenError::UnresolvedComponentDimension { .. }
        ));
    }

    #[test]
    fn symbolic_colon_component_dimensions_can_reuse_known_flat_dims() {
        let mut ctx = Context::new();
        let tree = source_backed_tree();
        let mut flat = flat::Model::default();
        let table_name = rumoca_core::VarName::new("model.table");
        flat.add_variable(
            table_name.clone(),
            flat::Variable {
                name: rumoca_core::VarName::new("model.table"),
                dims: vec![8, 2],
                is_primitive: true,
                ..flat::Variable::empty_with_span(test_span())
            },
        );
        let mut overlay = InstanceOverlay::default();
        overlay.components.insert(
            InstanceId::new(1),
            symbolic_instance(
                InstanceId::new(1),
                "model.table",
                vec![ast::Subscript::Range {
                    token: rumoca_core::Token::default(),
                }],
            ),
        );

        let changed = ctx
            .recompute_symbolic_component_dimensions(&mut flat, &overlay, &tree)
            .expect("known flat dimensions should satisfy colon resolution");

        assert!(changed);
        assert_eq!(
            flat.variables
                .get(&table_name)
                .expect("table variable should remain present")
                .dims,
            vec![8]
        );
    }

    #[test]
    fn lookup_infers_array_literal_dims_inside_array_component_element() {
        let mut ctx = Context::new();
        let tree = ClassTree::default();
        let mut flat = flat::Model::default();
        let a_name = rumoca_core::VarName::new("adaptor.filter[1].transferFunction[1].a");
        flat.add_variable(
            a_name.clone(),
            flat::Variable {
                name: a_name,
                variability: rumoca_core::Variability::Parameter(rumoca_core::Token::default()),
                binding: Some(int_array(&[-1, 1])),
                binding_from_modification: true,
                is_primitive: true,
                ..flat::Variable::empty_with_span(test_span())
            },
        );
        let nx_name = rumoca_core::VarName::new("adaptor.filter[1].transferFunction[1].nx");
        flat.add_variable(
            nx_name.clone(),
            flat::Variable {
                name: nx_name,
                variability: rumoca_core::Variability::Parameter(rumoca_core::Token::default()),
                binding: Some(Expression::Binary {
                    op: rumoca_core::OpBinary::Sub,
                    lhs: Box::new(size_dim_expr(&[("a", DefId::new(1))], 1)),
                    rhs: Box::new(int_lit(1)),
                    span: test_span(),
                }),
                is_primitive: true,
                ..flat::Variable::empty_with_span(test_span())
            },
        );

        ctx.build_parameter_lookup(&flat, &tree);

        assert_eq!(
            ctx.values
                .dimensions()
                .get("adaptor.filter[1].transferFunction[1].a"),
            Some(&vec![2])
        );
        assert_eq!(
            ctx.values
                .integers()
                .get("adaptor.filter[1].transferFunction[1].nx"),
            Some(&1_i64)
        );
    }

    #[test]
    fn unresolved_symbolic_component_dimensions_fail_before_flat_ir_is_used() {
        let model_def = DefId::new(320);
        let y_def = DefId::new(321);
        let missing_dim_def = DefId::new(322);
        let mut ctx = Context::new();
        let tree = source_backed_tree();
        let mut flat = flat::Model::default();
        let y_name = rumoca_core::VarName::new("model.y");
        flat.add_variable(
            y_name,
            flat::Variable {
                name: rumoca_core::VarName::new("model.y"),
                component_ref: Some(core_component_ref(&[("model", model_def), ("y", y_def)])),
                dims: vec![1],
                is_primitive: true,
                ..flat::Variable::empty_with_span(test_span())
            },
        );
        let mut overlay = InstanceOverlay::default();
        overlay.components.insert(
            InstanceId::new(1),
            symbolic_instance(
                InstanceId::new(1),
                "model.y",
                vec![ast::Subscript::Expression(resolved_component_ref_expr(&[
                    ("model", model_def),
                    ("missing_dim", missing_dim_def),
                ]))],
            ),
        );

        let err = ctx
            .recompute_symbolic_component_dimensions(&mut flat, &overlay, &tree)
            .expect_err("unresolved component dimension should fail");

        assert!(matches!(
            err,
            FlattenError::UnresolvedComponentDimension { .. }
        ));
    }

    #[test]
    fn test_eval_enum_params_resolves_alias_target_reference() {
        let mut ctx = Context::new();
        ctx.record_aliases.insert(
            rumoca_core::ComponentPath::from_flat_path("pipe1.system"),
            rumoca_core::ComponentPath::from_flat_path("system"),
        );

        let params = vec![
            (
                "system.energyDynamics".to_string(),
                Expression::VarRef {
                    name: core_reference(&[
                        ("Modelica", DefId::new(200)),
                        ("Fluid", DefId::new(201)),
                        ("Types", DefId::new(202)),
                        ("Dynamics", DefId::new(203)),
                        ("SteadyStateInitial", DefId::new(204)),
                    ]),
                    subscripts: vec![],
                    span: test_span(),
                },
            ),
            (
                "pipe1.energyDynamics".to_string(),
                Expression::VarRef {
                    name: core_reference(&[
                        ("pipe1", DefId::new(205)),
                        ("system", DefId::new(206)),
                        ("energyDynamics", DefId::new(207)),
                    ]),
                    subscripts: vec![],
                    span: test_span(),
                },
            ),
        ];

        ctx.eval_enum_params(&params);

        assert_eq!(
            ctx.get_enum_param("pipe1.energyDynamics"),
            Some("Modelica.Fluid.Types.Dynamics.SteadyStateInitial".to_string())
        );
    }

    #[test]
    fn test_eval_enum_params_requires_alias_for_outer_like_reference() {
        let mut ctx = Context::new();

        let params = vec![
            (
                "system.energyDynamics".to_string(),
                Expression::VarRef {
                    name: core_reference(&[
                        ("Modelica", DefId::new(200)),
                        ("Fluid", DefId::new(201)),
                        ("Types", DefId::new(202)),
                        ("Dynamics", DefId::new(203)),
                        ("SteadyStateInitial", DefId::new(204)),
                    ]),
                    subscripts: vec![],
                    span: test_span(),
                },
            ),
            (
                "pipe1.energyDynamics".to_string(),
                Expression::VarRef {
                    name: core_reference(&[
                        ("pipe1", DefId::new(205)),
                        ("system", DefId::new(206)),
                        ("energyDynamics", DefId::new(207)),
                    ]),
                    subscripts: vec![],
                    span: test_span(),
                },
            ),
        ];

        ctx.eval_enum_params(&params);

        // Non-vacuity guard: the enclosing declaration really is resolvable in
        // this same context, so the rejection below is about name lookup and
        // not about evaluation having failed outright.
        assert_eq!(
            ctx.get_enum_param("system.energyDynamics"),
            Some("Modelica.Fluid.Types.Dynamics.SteadyStateInitial".to_string())
        );
        // MLS 3.7 §5.3.2: every identifier after the first must name an element
        // of the instance found so far, so `pipe1.system.energyDynamics` cannot
        // silently degrade to the top-level `system.energyDynamics`.
        assert_eq!(ctx.get_enum_param("pipe1.energyDynamics"), None);
    }

    #[test]
    fn test_eval_enum_params_resolves_uppercase_scoped_reference_through_alias() {
        let mut ctx = Context::new();
        ctx.record_aliases.insert(
            rumoca_core::ComponentPath::from_flat_path("HEX.system"),
            rumoca_core::ComponentPath::from_flat_path("system"),
        );

        let params = vec![
            (
                "system.energyDynamics".to_string(),
                Expression::VarRef {
                    name: core_reference(&[
                        ("Modelica", DefId::new(200)),
                        ("Fluid", DefId::new(201)),
                        ("Types", DefId::new(202)),
                        ("Dynamics", DefId::new(203)),
                        ("SteadyStateInitial", DefId::new(204)),
                    ]),
                    subscripts: vec![],
                    span: test_span(),
                },
            ),
            (
                "HEX.energyDynamics".to_string(),
                Expression::VarRef {
                    name: core_reference(&[
                        ("HEX", DefId::new(208)),
                        ("system", DefId::new(206)),
                        ("energyDynamics", DefId::new(207)),
                    ]),
                    subscripts: vec![],
                    span: test_span(),
                },
            ),
        ];

        ctx.eval_enum_params(&params);

        assert_eq!(
            ctx.get_enum_param("HEX.energyDynamics"),
            Some("Modelica.Fluid.Types.Dynamics.SteadyStateInitial".to_string())
        );
    }

    #[test]
    fn test_eval_enum_params_normalizes_transitive_reference_values() {
        let mut ctx = Context::new();

        let params = vec![
            (
                "system.energyDynamics".to_string(),
                Expression::VarRef {
                    name: core_reference(&[
                        ("Modelica", DefId::new(200)),
                        ("Fluid", DefId::new(201)),
                        ("Types", DefId::new(202)),
                        ("Dynamics", DefId::new(203)),
                        ("SteadyStateInitial", DefId::new(204)),
                    ]),
                    subscripts: vec![],
                    span: test_span(),
                },
            ),
            (
                "pipe.energyDynamics".to_string(),
                Expression::VarRef {
                    name: core_reference(&[
                        ("system", DefId::new(206)),
                        ("energyDynamics", DefId::new(207)),
                    ]),
                    subscripts: vec![],
                    span: test_span(),
                },
            ),
            (
                "HEX.energyDynamics".to_string(),
                Expression::VarRef {
                    name: core_reference(&[
                        ("pipe", DefId::new(209)),
                        ("energyDynamics", DefId::new(210)),
                    ]),
                    subscripts: vec![],
                    span: test_span(),
                },
            ),
        ];

        ctx.eval_enum_params(&params);

        assert_eq!(
            ctx.get_enum_param("HEX.energyDynamics"),
            Some("Modelica.Fluid.Types.Dynamics.SteadyStateInitial".to_string())
        );
    }

    #[test]
    fn a_scope_the_instance_tree_does_not_hold_is_refused() {
        let mut overlay = ast::InstanceOverlay::new();
        overlay.add_class(ast::ClassInstanceData {
            instance_id: InstanceId(1),
            qualified_name: ast::QualifiedName::from_ident("outer"),
            ..Default::default()
        });
        let tree = ClassTree::default();
        let index = OverlayScopeIndex::new(&tree, &overlay);

        let known = ast::SourceScope::Occurrence(ast::BodyId(InstanceId(1)));
        assert_eq!(
            index.scope(known).expect("a built body").path(),
            &ast::QualifiedName::from_ident("outer")
        );
        let unknown = ast::SourceScope::Occurrence(ast::BodyId(InstanceId(2)));
        assert!(
            index.scope(unknown).is_err(),
            "an unknown body must not be read as another scope"
        );
        assert!(index.declaration(DefId::new(5)).is_err());
    }

    /// A component declared in a class the class tree does not hold: the two
    /// lookups that read its declaration class refuse it by name instead of
    /// reading constants through another scope or skipping it.
    #[test]
    fn a_component_declared_in_an_unknown_class_is_refused() {
        let unknown = DefId::new(999);
        let mut overlay = ast::InstanceOverlay::new();
        overlay.add_component(InstanceData {
            instance_id: InstanceId(1),
            qualified_name: ast::QualifiedName::from_ident("c"),
            type_name: "Pkg.C".into(),
            type_def_id: Some(DefId::new(7)),
            declaration_source_scope: Some(unknown),
            ..Default::default()
        });
        let tree = ClassTree::default();
        let class_index = ast::ClassDefIndex::from_tree(&tree);

        let packages = Context::new().seed_component_member_scopes(&overlay, &class_index);
        assert!(
            matches!(packages, Err(FlattenError::MissingSourceContext { .. })),
            "the type-alias lookup must refuse the component, not skip it"
        );

        let mut ctx = Context::new();
        let injected = inject_component_instance_nested_class_constants(
            &tree,
            &class_index,
            &overlay,
            &mut ctx,
        );
        assert!(
            matches!(injected, Err(FlattenError::MissingSourceContext { .. })),
            "constant injection must refuse the component, not read another scope"
        );
    }

    mod enum_and_overrides;

    mod scalar_inventory;
}
