use super::*;

fn range(name: &str) -> StructuredIndexDomain {
    StructuredIndexDomain {
        binders: vec![StructuredIndexBinder {
            provenance: rumoca_core::IndexBinderProvenance::Generated,
            id: 0,
            display_name: name.to_string(),
            lower: 1,
            upper: 2,
            step: 1,
        }],
    }
}

fn nested_index<'dae>(
    model: &mut dae::DaeConstruction<'dae>,
    outer: dae::DomainId<'dae>,
    inner: dae::DomainId<'dae>,
    offset: i64,
    only_inner: bool,
    at: dae::DaeProvenance,
) -> Result<dae::ExprId<'dae>, dae::DaeConstructionError> {
    let p = model.domains(|domains| domains.binder(outer, 0, at))?;
    let q = model.domains(|domains| domains.binder(inner, 0, at))?;
    model.expressions(|expressions| {
        let q = expressions.at(at).binder(q)?;
        if only_inner {
            let two = expressions.at(at).literal(dae::DaeLiteral::Integer(2))?;
            return expressions.at(at).binary(dae::BinaryOperator::Add, q, two);
        }
        let p = expressions.at(at).binder(p)?;
        let one = expressions.at(at).literal(dae::DaeLiteral::Integer(1))?;
        let two = expressions.at(at).literal(dae::DaeLiteral::Integer(2))?;
        let last = expressions
            .at(at)
            .literal(dae::DaeLiteral::Integer(offset))?;
        let offset = expressions
            .at(at)
            .binary(dae::BinaryOperator::Subtract, p, one)?;
        let offset = expressions
            .at(at)
            .binary(dae::BinaryOperator::Multiply, offset, two)?;
        let index = expressions
            .at(at)
            .binary(dae::BinaryOperator::Add, offset, q)?;
        expressions
            .at(at)
            .binary(dae::BinaryOperator::Add, index, last)
    })
}

fn update_nested<'dae>(
    model: &mut dae::DaeConstruction<'dae>,
    inner: &mut dae::FunctionLoop<'dae>,
    targets: [dae::FunctionValueId<'dae>; 2],
    selected: dae::ExprId<'dae>,
    at: dae::DaeProvenance,
) -> Result<(), dae::DaeConstructionError> {
    let [y, z] = targets;
    let (old_y, old_z) = model.functions(|functions| {
        Ok((
            functions.read(inner.body(), y, at)?,
            functions.read(inner.body(), z, at)?,
        ))
    })?;
    let (next_y, next_z) = model.expressions(|expressions| {
        Ok((
            expressions
                .at(at)
                .binary(dae::BinaryOperator::Add, old_y, old_z)?,
            expressions
                .at(at)
                .binary(dae::BinaryOperator::Add, old_z, selected)?,
        ))
    })?;
    model.functions(|functions| {
        functions.assign_loop(inner, y, next_y, at)?;
        functions.assign_loop(inner, z, next_z, at)
    })
}

pub(super) fn nested_function<'dae>(
    model: &mut dae::DaeConstruction<'dae>,
    vector: dae::ValueTypeId<'dae>,
    scalar: dae::ValueTypeId<'dae>,
    offset: i64,
    only_inner: bool,
    at: dae::DaeProvenance,
) -> Result<dae::FunctionId<'dae>, dae::DaeConstructionError> {
    model
        .function(
            dae::FunctionSignature::new(
                VarName::new("nested"),
                [vector],
                [scalar, scalar, scalar],
                at,
            ),
            |model, reservation| {
                let (u, y, z, unrelated) = model.functions(|functions| {
                    Ok((
                        functions.parameter(&reservation, VarName::new("u"), 0, at)?,
                        functions.output(&reservation, VarName::new("y"), 0, at)?,
                        functions.output(&reservation, VarName::new("z"), 1, at)?,
                        functions.output(&reservation, VarName::new("unrelated"), 2, at)?,
                    ))
                })?;
                let u =
                    model.expressions(|expressions| expressions.at(at).function_parameter(u))?;
                let mut body = model.functions(|functions| functions.begin(reservation, at))?;
                for (target, index) in [(y, 1), (z, 2), (unrelated, 7)] {
                    let selected = model.expressions(|expressions| {
                        let index = expressions
                            .at(at)
                            .literal(dae::DaeLiteral::Integer(index))?;
                        expressions.at(at).index(
                            u,
                            [dae::Subscript::Index {
                                expression: index,
                                provenance: at,
                            }],
                        )
                    })?;
                    model
                        .functions(|functions| functions.assign(&mut body, target, selected, at))?;
                }
                let mut outer_range = range("i");
                if only_inner {
                    outer_range.binders[0].upper = 64;
                }
                let outer_domain = model.domains(|domains| domains.structured(outer_range, at))?;
                let inner_domain =
                    model.domains(|domains| domains.nested(outer_domain, range("i"), at))?;
                let outer = model.functions(|functions| {
                    functions.begin_loop(body, outer_domain, [y, z, unrelated], at)
                })?;
                let mut inner = model.functions(|functions| {
                    functions.begin_nested_loop(outer, inner_domain, [y, z], at)
                })?;
                let index =
                    nested_index(model, outer_domain, inner_domain, offset, only_inner, at)?;
                let selected = model.expressions(|expressions| {
                    expressions.at(at).index(
                        u,
                        [dae::Subscript::Index {
                            expression: index,
                            provenance: at,
                        }],
                    )
                })?;
                update_nested(model, &mut inner, [y, z], selected, at)?;
                let outer = model.functions(|functions| functions.finish_nested_loop(inner, at))?;
                body = model.functions(|functions| functions.finish_loop(outer, at))?;
                let (last_y, last_z) = model.functions(|functions| {
                    Ok((functions.read(&body, y, at)?, functions.read(&body, z, at)?))
                })?;
                let result = model.expressions(|expressions| {
                    expressions
                        .at(at)
                        .binary(dae::BinaryOperator::Add, last_y, last_z)
                })?;
                model.functions(|functions| {
                    functions.assign(&mut body, y, result, at)?;
                    functions.define(body, at)
                })
            },
        )
        .map(|(function, ())| function)
}

pub(in crate::projection) fn fold_model(offset: i64) -> dae::Dae {
    fold_model_used_axes(offset, false)
}

pub(in crate::projection) fn fold_model_used_axes(offset: i64, only_inner: bool) -> dae::Dae {
    let text = "nested accumulation with shadowed i, sequential y/z reads and an unrelated carry";
    let mut sources = SourceMap::new();
    let source = sources.add("nested_projection.mo", text);
    let at = provenance(source, 0, text.len());
    dae::Dae::construct(sources, |model| {
        let vector = model
            .types(|types| types.derived(dae::ValueType::array(dae::ScalarType::Real, [7]), at))?;
        let scalar = model
            .types(|types| types.derived(dae::ValueType::scalar(dae::ScalarType::Real), at))?;
        let function = nested_function(model, vector, scalar, offset, only_inner, at)?;
        for name in ["a", "b"] {
            let variable = model.variables(|variables| {
                variables.algebraic(VarName::new(name), vector, at, Default::default())
            })?;
            model.expressions(|expressions| {
                let argument = expressions
                    .at(at)
                    .coordinate(dae::CoordinateInput::Algebraic(variable))?;
                expressions.at(at).call(function, 0, [argument])?;
                Ok(())
            })?;
        }
        Ok(())
    })
    .unwrap()
}

fn dependencies<'dae>(
    view: dae::DaeView<'dae>,
    root: dae::ExprId<'dae>,
    cache: &mut ScalarCoordinateProjectionCache<'dae>,
) -> Vec<(u32, usize)> {
    let mut dependencies = Vec::new();
    for_each_scalar_coordinate_cached(view, root, 0, None, cache, |coordinate, scalar| {
        if let dae::CoordinateView::Algebraic(variable) = coordinate {
            dependencies.push((variable.index(), scalar));
        } else {
            panic!("expected only actual model array coordinates");
        }
    })
    .unwrap();
    dependencies.sort_unstable();
    dependencies.dedup();
    dependencies
}

fn check_offset_incidence(view: dae::DaeView<'_>, offset: usize) {
    let calls = (0..view.expression_count())
        .filter_map(|i| view.expression_id(i))
        .filter(|expression| {
            matches!(
                view.expression(*expression).unwrap().operation(),
                dae::ExpressionOperation::Call { .. }
            )
        })
        .collect::<Vec<_>>();
    let mut original = ScalarCoordinateProjectionCache {
        uncached_fold_reference: true,
        ..Default::default()
    };
    let mut graph = ScalarCoordinateProjectionCache::default();
    let expected_scalars = [0, 1]
        .into_iter()
        .chain(offset..offset + 4)
        .collect::<std::collections::BTreeSet<_>>();
    for (variable, root) in calls.into_iter().enumerate() {
        let expected = expected_scalars
            .iter()
            .map(|scalar| (variable as u32, *scalar))
            .collect::<Vec<_>>();
        assert_eq!(dependencies(view, root, &mut original), expected);
        assert_eq!(dependencies(view, root, &mut graph), expected);
    }
}

#[test]
fn nested_update_ignoring_the_outer_counter_has_one_outer_walk() {
    fold_model_used_axes(0, true).inspect(|view| {
        let root = view.expression_id(view.expression_count() - 1).unwrap();
        let mut reference = ScalarCoordinateProjectionCache {
            uncached_fold_reference: true,
            ..Default::default()
        };
        let mut cached = ScalarCoordinateProjectionCache::default();
        assert_eq!(
            ordered_dependencies(view, root, &mut cached),
            ordered_dependencies(view, root, &mut reference)
        );
        assert!(cached.fold_point_walks < 64);
        assert_eq!(
            dependencies(view, root, &mut cached),
            [(1, 0), (1, 1), (1, 2), (1, 3)]
        );
    });
}

#[test]
fn nested_address_offsets_match_original_exact_incidence_including_sparse_controls() {
    for offset in 0..4 {
        fold_model(offset).inspect(|view| check_offset_incidence(view, offset as usize));
    }
}

fn ordered_dependencies<'dae>(
    view: dae::DaeView<'dae>,
    root: dae::ExprId<'dae>,
    cache: &mut ScalarCoordinateProjectionCache<'dae>,
) -> Vec<(u32, usize)> {
    let mut values = Vec::new();
    for_each_scalar_coordinate_cached(view, root, 0, None, cache, |coordinate, scalar| {
        let dae::CoordinateView::Algebraic(variable) = coordinate else {
            panic!("checked test calls use algebraic arguments");
        };
        values.push((variable.index(), scalar));
    })
    .unwrap();
    values
}

fn check_fragment_order(view: dae::DaeView<'_>) -> u64 {
    let mut cached = ScalarCoordinateProjectionCache::default();
    let mut reference = ScalarCoordinateProjectionCache {
        uncached_parameter_fragments: true,
        ..Default::default()
    };
    for ordinal in 0..view.expression_count() {
        let root = view.expression_id(ordinal).unwrap();
        if !matches!(
            view.expression(root).unwrap().operation(),
            dae::ExpressionOperation::Call { .. }
        ) {
            continue;
        }
        assert_eq!(
            ordered_dependencies(view, root, &mut cached),
            ordered_dependencies(view, root, &mut reference),
            "the public visitor keeps first-occurrence order"
        );
        assert_eq!(
            cached.function_results, reference.function_results,
            "function formal ownership and summary order remain exact"
        );
        assert_eq!(
            cached.completed_folds, reference.completed_folds,
            "each scalar and lexical parent keeps its complete closure"
        );
    }
    assert_eq!(reference.fragment_hits, 0);
    cached.fragment_hits
}

#[test]
fn parameter_fragments_match_uncached_ordered_summaries_at_distinct_parent_contexts() {
    let replayed: u64 = (0..4)
        .map(|offset| fold_model(offset).inspect(check_fragment_order))
        .sum();
    assert!(
        replayed > 0,
        "overlapping addresses exercise completed fragment replay; disjoint addresses retain independent captures"
    );
}

#[test]
fn lower_bound_address_error_matches_original_and_cannot_publish_a_graph() {
    fold_model(-1).inspect(|view| {
        let root = view.expression_id(view.expression_count() - 1).unwrap();
        for reference in [true, false] {
            let mut cache = ScalarCoordinateProjectionCache {
                uncached_fold_reference: reference,
                ..Default::default()
            };
            let error =
                for_each_scalar_coordinate_cached(view, root, 0, None, &mut cache, |_, _| {})
                    .unwrap_err();
            assert!(matches!(
                error,
                ProjectionError::IndexOutOfBounds {
                    index: 0,
                    extent: 7,
                    ..
                }
            ));
            assert!(cache.function_results.is_empty());
            assert!(cache.completed_folds.is_empty());
        }
    });
}

#[test]
fn nested_fold_graph_matches_original_walk_and_completes_cyclic_closures() {
    fold_model(2).inspect(|view| {
        let calls = (0..view.expression_count())
            .filter_map(|i| view.expression_id(i))
            .filter(|expression| {
                matches!(
                    view.expression(*expression).unwrap().operation(),
                    dae::ExpressionOperation::Call { .. }
                )
            })
            .collect::<Vec<_>>();
        assert_eq!(calls.len(), 2);
        let mut optimized = ScalarCoordinateProjectionCache::default();
        let mut original = ScalarCoordinateProjectionCache {
            uncached_fold_reference: true,
            ..Default::default()
        };
        for (variable, root) in calls.into_iter().enumerate() {
            let expected = (0..6)
                .map(|scalar| (variable as u32, scalar))
                .collect::<Vec<_>>();
            assert_eq!(dependencies(view, root, &mut original), expected);
            assert_eq!(dependencies(view, root, &mut optimized), expected);
        }
        assert!(
            original.fold_suppressions > 0,
            "the original reference exercises carried-value recursion"
        );
        assert!(
            optimized.fold_graph_repeated_edges > 0,
            "cyclic and already pending graph edges remain represented"
        );
        assert!(!optimized.completed_folds.is_empty());
        let mut parents = optimized
            .completed_folds
            .keys()
            .filter(|node| node.fold.ordinal() == 1 && node.carried == 1 && node.scalar == 0)
            .map(|node| node.parent.as_ref().clone())
            .collect::<Vec<_>>();
        parents.sort();
        assert_eq!(
            parents,
            [vec![(0, vec![1])], vec![(0, vec![2])]],
            "equal final incidence cannot collapse distinct checked parent addresses"
        );
        assert!(optimized.fold_walks < original.fold_walks);
    });
}

#[test]
fn completed_fold_reuse_matches_original_with_an_exact_empty_parent_context() {
    positive_model().inspect(|view| {
        let root = view.expression_id(view.expression_count() - 1).unwrap();
        let mut optimized = ScalarCoordinateProjectionCache::default();
        let mut original = ScalarCoordinateProjectionCache {
            uncached_fold_reference: true,
            ..Default::default()
        };
        let expected = (0..3).map(|scalar| (0, scalar)).collect::<Vec<_>>();
        assert_eq!(dependencies(view, root, &mut original), expected);
        assert_eq!(dependencies(view, root, &mut optimized), expected);
        assert!(optimized.fold_graph_repeated_edges > 0);
        assert!(optimized.fold_walks < original.fold_walks);
        optimized.function_results.clear();
        assert_eq!(dependencies(view, root, &mut optimized), expected);
        assert!(
            optimized.fold_reuses > 0,
            "completed reuse must be exercised"
        );
        assert!(optimized.fold_walks < original.fold_walks);
        eprintln!(
            "exact completed folds: original walks {}, optimized walks {}, reuses {}",
            original.fold_walks, optimized.fold_walks, optimized.fold_reuses
        );
    });
}

#[test]
fn failed_fold_projection_is_never_cached_and_retains_the_exact_address_error() {
    fold_model(4).inspect(|view| {
        let root = view.expression_id(view.expression_count() - 1).unwrap();
        for original in [true, false] {
            let mut cache = ScalarCoordinateProjectionCache {
                uncached_fold_reference: original,
                ..Default::default()
            };
            for _ in 0..2 {
                check_failed_projection(view, root, &mut cache);
                assert!(
                    cache.completed_folds.is_empty(),
                    "failed graph nodes stay uncached"
                );
            }
        }
    });
}

fn check_failed_projection<'dae>(
    view: dae::DaeView<'dae>,
    root: dae::ExprId<'dae>,
    cache: &mut ScalarCoordinateProjectionCache<'dae>,
) {
    let error =
        for_each_scalar_coordinate_cached(view, root, 0, None, cache, |_, _| {}).unwrap_err();
    assert!(matches!(
        error,
        ProjectionError::IndexOutOfBounds {
            index: 8,
            extent: 7,
            ..
        }
    ));
    assert!(
        cache.function_results.is_empty(),
        "a failed summary cannot become reusable"
    );
}

fn specialized_model() -> dae::Dae {
    let text = "select(a,1); select(a,2); select(a,4);";
    let mut sources = SourceMap::new();
    let source = sources.add("selector_address.mo", text);
    let at = provenance(source, 0, text.len());
    dae::Dae::construct(sources, |model| {
        let vector = model
            .types(|types| types.derived(dae::ValueType::array(dae::ScalarType::Real, [3]), at))?;
        let real = model
            .types(|types| types.derived(dae::ValueType::scalar(dae::ScalarType::Real), at))?;
        let integer = model
            .types(|types| types.derived(dae::ValueType::scalar(dae::ScalarType::Integer), at))?;
        let function = construct_select_function(model, vector, integer, real, at)?;
        let a = model.variables(|variables| {
            variables.algebraic(VarName::new("a"), vector, at, Default::default())
        })?;
        model.expressions(|expressions| {
            let a = expressions
                .at(at)
                .coordinate(dae::CoordinateInput::Algebraic(a))?;
            for index in [1, 2, 4] {
                let index = expressions
                    .at(at)
                    .literal(dae::DaeLiteral::Integer(index))?;
                expressions.at(at).call(function, 0, [a, index])?;
            }
            Ok(())
        })
    })
    .unwrap()
}

#[test]
fn specialized_actual_arguments_remain_distinct_and_out_of_bounds_stays_a_refusal() {
    specialized_model().inspect(|view| {
        let calls = (0..view.expression_count())
            .filter_map(|i| view.expression_id(i))
            .filter(|expression| {
                matches!(
                    view.expression(*expression).unwrap().operation(),
                    dae::ExpressionOperation::Call { .. }
                )
            })
            .collect::<Vec<_>>();
        let mut cache = ScalarCoordinateProjectionCache::default();
        assert_eq!(dependencies(view, calls[0], &mut cache), [(0, 0)]);
        assert_eq!(dependencies(view, calls[1], &mut cache), [(0, 1)]);
        let error =
            for_each_scalar_coordinate_cached(view, calls[2], 0, None, &mut cache, |_, _| {})
                .unwrap_err();
        assert!(matches!(
            error,
            ProjectionError::IndexOutOfBounds {
                index: 4,
                extent: 3,
                ..
            }
        ));
        assert_eq!(cache.function_results.len(), 2);
        let mut profiles = Vec::new();
        for (key, entry) in &cache.function_results {
            match entry {
                FunctionSummaryEntry::NeedsIntegers(_) => {
                    panic!("literal Integer profiles must be issued before the first walk");
                }
                FunctionSummaryEntry::Complete(dependencies) => {
                    assert_eq!(key.integers.len(), 1);
                    let binding = key.integers[0];
                    assert_eq!((binding.parameter, binding.scalar), (1, 0));
                    assert_eq!(
                        dependencies.as_ref(),
                        &[FunctionParameterDependency::Scalar {
                            activation: crate::projection::Activation::Guaranteed,
                            parameter: 0,
                            scalar: usize::try_from(binding.value - 1).unwrap(),
                        }]
                    );
                    profiles.push(binding.value);
                }
                FunctionSummaryEntry::Direct => panic!("direct fallback cannot be cached"),
            }
        }
        profiles.sort_unstable();
        assert_eq!(profiles, [1, 2], "failed profile 4 cannot be published");
        assert_eq!(cache.fold_reuses, 0);
        assert!(cache.completed_folds.is_empty());
    });
}

fn simple_function<'dae>(
    model: &mut dae::DaeConstruction<'dae>,
    vector: dae::ValueTypeId<'dae>,
    scalar: dae::ValueTypeId<'dae>,
    at: dae::DaeProvenance,
) -> Result<dae::FunctionId<'dae>, dae::DaeConstructionError> {
    model
        .function(
            dae::FunctionSignature::new(VarName::new("simple"), [vector], [scalar, scalar], at),
            |model, reservation| {
                let (u, y, z) = model.functions(|functions| {
                    Ok((
                        functions.parameter(&reservation, VarName::new("u"), 0, at)?,
                        functions.output(&reservation, VarName::new("y"), 0, at)?,
                        functions.output(&reservation, VarName::new("z"), 1, at)?,
                    ))
                })?;
                let u =
                    model.expressions(|expressions| expressions.at(at).function_parameter(u))?;
                let mut body = model.functions(|functions| functions.begin(reservation, at))?;
                for (target, index) in [(y, 1), (z, 2)] {
                    let value = model.expressions(|expressions| {
                        let index = expressions
                            .at(at)
                            .literal(dae::DaeLiteral::Integer(index))?;
                        expressions.at(at).index(
                            u,
                            [dae::Subscript::Index {
                                expression: index,
                                provenance: at,
                            }],
                        )
                    })?;
                    model.functions(|functions| functions.assign(&mut body, target, value, at))?;
                }
                let domain = model.domains(|domains| domains.structured(range("i"), at))?;
                let mut loop_body =
                    model.functions(|functions| functions.begin_loop(body, domain, [y, z], at))?;
                let binder = model.domains(|domains| domains.binder(domain, 0, at))?;
                let selected = model.expressions(|expressions| {
                    let index = expressions.at(at).binder(binder)?;
                    let one = expressions.at(at).literal(dae::DaeLiteral::Integer(1))?;
                    let index = expressions
                        .at(at)
                        .binary(dae::BinaryOperator::Add, index, one)?;
                    expressions.at(at).index(
                        u,
                        [dae::Subscript::Index {
                            expression: index,
                            provenance: at,
                        }],
                    )
                })?;
                update_nested(model, &mut loop_body, [y, z], selected, at)?;
                let mut body = model.functions(|functions| functions.finish_loop(loop_body, at))?;
                let (last_y, last_z) = model.functions(|functions| {
                    Ok((functions.read(&body, y, at)?, functions.read(&body, z, at)?))
                })?;
                let result = model.expressions(|expressions| {
                    expressions
                        .at(at)
                        .binary(dae::BinaryOperator::Add, last_y, last_z)
                })?;
                model.functions(|functions| {
                    functions.assign(&mut body, y, result, at)?;
                    functions.define(body, at)
                })
            },
        )
        .map(|(function, ())| function)
}

fn positive_model() -> dae::Dae {
    let text = "for i in 1:2 loop y:=y+z; z:=z+u[i+1]; end for; y:=y+z;";
    let mut sources = SourceMap::new();
    let source = sources.add("completed_fold.mo", text);
    let at = provenance(source, 0, text.len());
    dae::Dae::construct(sources, |model| {
        let vector = model
            .types(|types| types.derived(dae::ValueType::array(dae::ScalarType::Real, [3]), at))?;
        let scalar = model
            .types(|types| types.derived(dae::ValueType::scalar(dae::ScalarType::Real), at))?;
        let function = simple_function(model, vector, scalar, at)?;
        let variable = model.variables(|variables| {
            variables.algebraic(VarName::new("a"), vector, at, Default::default())
        })?;
        model.expressions(|expressions| {
            let argument = expressions
                .at(at)
                .coordinate(dae::CoordinateInput::Algebraic(variable))?;
            expressions.at(at).call(function, 0, [argument])?;
            Ok(())
        })
    })
    .unwrap()
}

fn checked_graph_nodes<'dae>(
    view: dae::DaeView<'dae>,
) -> [crate::projection::fold_graph::FoldNode<'dae>; 2] {
    let root = view.expression_id(view.expression_count() - 1).unwrap();
    let dae::ExpressionOperation::Call { function, .. } =
        view.expression(root).unwrap().operation()
    else {
        panic!("the fixture root is a checked call");
    };
    let fold = view.function(function).unwrap().fold_id(0).unwrap();
    let transition = view.function_fold(fold).unwrap();
    std::array::from_fn(|carried| crate::projection::fold_graph::FoldNode {
        activation: crate::projection::Activation::Guaranteed,
        integer_profile: Arc::from([]),
        fold,
        carried: carried as u32,
        field: None,
        scalar: 0,
        initial: transition.initial_values().rhs(carried).unwrap(),
        update: transition.update_values().rhs(carried).unwrap(),
        parent: Default::default(),
    })
}

// Independent exhaustive graph reachability: no worklist, cache or closure code.
fn reference_graph_parameters(edges: u32, direct: u32, root: usize) -> Vec<usize> {
    let mut reached = [false; 2];
    let mut stack = vec![root];
    while let Some(node) = stack.pop() {
        if reached[node] {
            continue;
        }
        reached[node] = true;
        for next in 0..2 {
            if edges & (1 << (2 * node + next)) != 0 {
                stack.push(next);
            }
        }
    }
    (0..2)
        .filter(|parameter| {
            (0..2).any(|node| reached[node] && direct & (1 << (2 * node + parameter)) != 0)
        })
        .collect()
}

fn check_graph_case(
    nodes: &[crate::projection::fold_graph::FoldNode<'_>; 2],
    edges: u32,
    direct: u32,
) {
    let mut graph = crate::projection::fold_graph::FoldGraph::default();
    let mut owner = crate::projection::fold_nodes::Nodes::default();
    let issued = nodes.each_ref().map(|node| owner.intern(node.clone()));
    for node in &issued {
        graph.enqueue(node.clone());
    }
    for (node, expected) in nodes.iter().enumerate() {
        assert_eq!(graph.begin_next().as_deref(), Some(expected));
        for (target, key) in issued.iter().enumerate() {
            if edges & (1 << (2 * node + target)) != 0 {
                graph.enqueue(key.clone());
            }
        }
        for scalar in 0..2 {
            if direct & (1 << (2 * node + scalar)) != 0 {
                graph.capture(&crate::projection::FunctionParameterDependency::Scalar {
                    activation: crate::projection::Activation::Guaranteed,
                    parameter: 0,
                    scalar,
                });
            }
        }
        graph.finish_node();
    }
    assert!(graph.begin_next().is_none());
    for (node, (_, closure)) in graph.completed().into_iter().enumerate() {
        let mut actual = closure
            .iter()
            .map(|dependency| {
                let crate::projection::FunctionParameterDependency::Scalar { scalar, .. } =
                    dependency
                else {
                    panic!("these checked carries read scalar parameter elements");
                };
                *scalar
            })
            .collect::<Vec<_>>();
        actual.sort_unstable();
        assert_eq!(actual, reference_graph_parameters(edges, direct, node));
    }
}

#[test]
fn graph_fixed_point_matches_every_two_node_graph_and_parameter_assignment() {
    positive_model().inspect(|view| {
        let nodes = checked_graph_nodes(view);
        for edges in 0..16 {
            for direct in 0..16 {
                check_graph_case(&nodes, edges, direct);
            }
        }
    });
}

#[test]
fn node_identity_is_issued_from_exact_values_and_never_crosses_owners() {
    positive_model().inspect(|view| {
        let [node, other] = checked_graph_nodes(view);
        let mut owner = crate::projection::fold_nodes::Nodes::default();
        let issued = owner.intern(node.clone());
        let mut equal = node.clone();
        equal.integer_profile = Arc::from(node.integer_profile.as_ref());
        equal.parent = Arc::new((*node.parent).clone());
        assert_eq!(issued, owner.intern(equal));
        assert_ne!(issued, owner.intern(other));
        let changed = [
            crate::projection::fold_graph::FoldNode {
                activation: crate::projection::Activation::Conditional,
                ..node.clone()
            },
            crate::projection::fold_graph::FoldNode {
                scalar: 1,
                ..node.clone()
            },
            crate::projection::fold_graph::FoldNode {
                integer_profile: Arc::from([crate::projection::IntegerBinding {
                    parameter: 0,
                    scalar: 0,
                    value: 2,
                }]),
                ..node.clone()
            },
            crate::projection::fold_graph::FoldNode {
                parent: Arc::new(vec![(0, vec![2])]),
                ..node.clone()
            },
        ];
        for different in changed {
            assert_ne!(issued, owner.intern(different));
        }
        let mut foreign = crate::projection::fold_nodes::Nodes::default();
        assert_ne!(issued, foreign.intern(node.clone()));
        // No external owner is needed to keep an issued allocation alive.
        drop(owner);
        assert_eq!(&*issued, &node);
        assert_eq!(issued, issued.clone());
    });
}

#[test]
fn full_node_identity_cache_keeps_existing_ids_and_exact_local_fallback() {
    positive_model().inspect(|view| {
        let [first, second] = checked_graph_nodes(view);
        let mut owner = crate::projection::fold_nodes::Nodes::default();
        let issued = owner.with_test_limit(first.clone(), 1);
        let local = owner.with_test_limit(second.clone(), 1);
        assert!(issued.retained());
        assert!(!local.retained());
        assert_eq!(issued, owner.with_test_limit(first, 1));
        assert_eq!(local, owner.with_test_limit(second.clone(), 1));
        let mut changed = second;
        changed.scalar = 1;
        assert_ne!(local, owner.with_test_limit(changed, 1));
    });
}

#[derive(Default)]
struct HashedBytes(usize);

impl std::hash::Hasher for HashedBytes {
    fn finish(&self) -> u64 {
        self.0 as u64
    }

    fn write(&mut self, bytes: &[u8]) {
        self.0 += bytes.len();
    }
}

fn node_hash_bytes(node: &crate::projection::fold_nodes::Node<'_>) -> usize {
    use std::hash::Hash;
    let mut counter = HashedBytes::default();
    node.hash(&mut counter);
    std::hash::Hasher::finish(&counter) as usize
}

#[test]
fn retained_node_hashing_is_constant_after_exact_construction() {
    positive_model().inspect(|view| {
        let [small, mut large] = checked_graph_nodes(view);
        large.parent = Arc::new(vec![(0, vec![1; 4096])]);
        let mut owner = crate::projection::fold_nodes::Nodes::default();
        let a = owner.intern(small);
        let b = owner.intern(large.clone());
        assert_eq!(node_hash_bytes(&a), node_hash_bytes(&b));
        assert_eq!(node_hash_bytes(&b), node_hash_bytes(&b.clone()));
        let mut fallback = crate::projection::fold_nodes::Nodes::default();
        let local = fallback.with_test_limit(large, 0);
        assert!(node_hash_bytes(&local) > 4096 * std::mem::size_of::<i64>());
    });
}

#[test]
fn dense_replay_requires_every_target_from_the_same_interner() {
    positive_model().inspect(check_dense_replay);
}

fn check_dense_replay(view: dae::DaeView<'_>) {
    use crate::projection::{fold_graph::FoldGraph, fold_nodes::Nodes};
    let [root, input] = checked_graph_nodes(view);
    let mut owner = Nodes::default();
    let mut foreign = Nodes::default();
    let first = owner.intern(root.clone());
    let other = foreign.intern(root);
    let targets: Vec<_> = (0..130)
        .map(|i| {
            let mut value = input.clone();
            value.parent = Arc::new(vec![(0, vec![i])]);
            (owner.intern(value.clone()), foreign.intern(value))
        })
        .collect();
    let mut source = FoldGraph::default();
    source.enqueue(first.clone());
    source.begin_next().unwrap();
    for (target, _) in targets.iter().rev() {
        source.enqueue(target.clone());
    }
    source.finish_node();
    while source.begin_next().is_some() {
        source.finish_node();
    }
    let (_, recipe) = source.recipes(1).next().unwrap();
    for (different_owner, missing_last) in [(false, false), (false, true), (true, false)] {
        let mut graph = FoldGraph::default();
        graph.enqueue(if different_owner {
            other.clone()
        } else {
            first.clone()
        });
        let keep = targets.len() - usize::from(missing_last);
        for (local, foreign) in &targets[..keep] {
            graph.enqueue(if different_owner {
                foreign.clone()
            } else {
                local.clone()
            });
        }
        graph.begin_next().unwrap();
        graph.replay_edges(&recipe);
        graph.finish_node();
        let expected = if different_owner || missing_last {
            0
        } else {
            targets.len()
        };
        assert_eq!(graph.skipped_interns, expected);
        assert_eq!(graph.ordered_edges()[0].1, source.ordered_edges()[0].1);
        let mut pending = Vec::new();
        while let Some(node) = graph.begin_next() {
            pending.push(node);
            graph.finish_node();
        }
        assert_eq!(
            pending.len(),
            if different_owner {
                2 * targets.len()
            } else {
                targets.len()
            }
        );
        if different_owner {
            assert!(
                pending[keep..]
                    .iter()
                    .eq(targets.iter().rev().map(|pair| &pair.0))
            );
        } else {
            assert!(pending.iter().eq(targets.iter().map(|pair| &pair.0)));
        }
    }
}

#[test]
fn completed_recipe_edges_reenter_queue_without_reproving_unique_membership() {
    positive_model().inspect(|view| {
        let [first, second] = checked_graph_nodes(view);
        let mut owner = crate::projection::fold_nodes::Nodes::default();
        let keys = [
            owner.with_test_limit(first, 1),
            owner.with_test_limit(second, 1),
        ];
        let mut original = crate::projection::fold_graph::FoldGraph::default();
        original.enqueue(keys[0].clone());
        assert_eq!(original.begin_next(), Some(keys[0].clone()));
        original.enqueue(keys[1].clone());
        original.enqueue(keys[1].clone());
        original.finish_node();
        assert_eq!(original.begin_next(), Some(keys[1].clone()));
        original.enqueue(keys[0].clone());
        original.finish_node();
        assert!(original.begin_next().is_none());
        assert_eq!(original.recorded_edges, 2);
        let recipes = original.recipes(usize::MAX);
        let mut replay = crate::projection::fold_graph::FoldGraph::default();
        replay.enqueue(keys[0].clone());
        for (key, recipe) in recipes {
            assert_eq!(replay.begin_next(), Some(key));
            replay.replay_edges(&recipe);
            replay.finish_node();
        }
        assert_eq!(replay.begin_next(), Some(keys[1].clone()));
        replay.enqueue(keys[0].clone());
        replay.finish_node();
        assert!(replay.begin_next().is_none());
        assert_eq!(original.ordered_edges(), replay.ordered_edges());
        assert_eq!(replay.recorded_edges, 1);
        assert_eq!(replay.replayed_edges, 1);
        assert_eq!(replay.recipes(usize::MAX).count(), 0);
    });
}

#[test]
fn recipe_construction_is_lazy_bounded_and_only_for_new_source_bodies() {
    positive_model().inspect(|view| {
        let mut owner = crate::projection::fold_nodes::Nodes::default();
        let keys = checked_graph_nodes(view).map(|node| owner.intern(node));
        let mut source = crate::projection::fold_graph::FoldGraph::default();
        for key in &keys {
            source.enqueue(key.clone());
        }
        for key in &keys {
            assert_eq!(source.begin_next(), Some(key.clone()));
            source.finish_node();
        }
        assert!(source.begin_next().is_none());
        assert_eq!(source.recipes(0).count(), 0);
        assert_eq!(source.recipe_emissions.get(), 0);
        let one = source.recipes(1).collect::<Vec<_>>();
        assert_eq!(one.len(), 1);
        assert_eq!(source.recipe_emissions.get(), 1);
        let mut mixed = crate::projection::fold_graph::FoldGraph::default();
        for key in &keys {
            mixed.enqueue(key.clone());
        }
        assert_eq!(mixed.begin_next(), Some(keys[0].clone()));
        mixed.replay_edges(&one[0].1);
        mixed.finish_node();
        assert_eq!(mixed.begin_next(), Some(keys[1].clone()));
        mixed.finish_node();
        assert!(mixed.begin_next().is_none());
        assert_eq!(mixed.ordered_edges(), source.ordered_edges());
        let fresh = mixed.recipes(usize::MAX).collect::<Vec<_>>();
        assert_eq!(fresh.len(), 1);
        assert_eq!(fresh[0].0, keys[1]);
        assert_eq!(mixed.recipe_emissions.get(), 1);
    });
}

#[test]
fn completed_replay_never_reconstructs_any_recipe() {
    positive_model().inspect(|view| {
        let mut owner = crate::projection::fold_nodes::Nodes::default();
        let key = owner.intern(checked_graph_nodes(view)[0].clone());
        let mut source = crate::projection::fold_graph::FoldGraph::default();
        source.enqueue(key.clone());
        assert_eq!(source.begin_next(), Some(key.clone()));
        source.finish_node();
        let recipe = source.recipes(1).next().unwrap().1;
        let mut replay = crate::projection::fold_graph::FoldGraph::default();
        replay.enqueue(key.clone());
        assert_eq!(replay.begin_next(), Some(key));
        replay.replay_edges(&recipe);
        replay.finish_node();
        assert_eq!(replay.recipes(usize::MAX).count(), 0);
        assert_eq!(replay.recipe_emissions.get(), 0);
    });
}
