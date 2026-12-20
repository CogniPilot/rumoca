//! A replayed fragment issues the binder reads its walk issued. A fold node
//! whose only binder read sits inside a reused fragment must still walk every
//! point of its fold: `for k in 1:2 loop a := a + u[k]; b := b + u[k] end for`
//! with `y1 := a`, `y2 := b`. The summary of `y1` completes `u[k]` at `k = 1`;
//! the summary of `y2` then reuses it at its own first point.

use super::*;

fn points() -> StructuredIndexDomain {
    StructuredIndexDomain {
        binders: vec![StructuredIndexBinder {
            provenance: rumoca_core::IndexBinderProvenance::Generated,
            id: 0,
            display_name: "k".into(),
            lower: 1,
            upper: 2,
            step: 1,
        }],
    }
}

fn function<'dae>(
    model: &mut dae::DaeConstruction<'dae>,
    vector: dae::ValueTypeId<'dae>,
    scalar: dae::ValueTypeId<'dae>,
    at: dae::DaeProvenance,
) -> Result<dae::FunctionId<'dae>, dae::DaeConstructionError> {
    model
        .function(
            dae::FunctionSignature::new(VarName::new("sums"), [vector], [scalar, scalar], at),
            |model, reservation| {
                let (u, a, b) = model.functions(|functions| {
                    Ok((
                        functions.parameter(&reservation, VarName::new("u"), 0, at)?,
                        functions.output(&reservation, VarName::new("y1"), 0, at)?,
                        functions.output(&reservation, VarName::new("y2"), 1, at)?,
                    ))
                })?;
                let u =
                    model.expressions(|expressions| expressions.at(at).function_parameter(u))?;
                let zero = model.expressions(|expressions| {
                    expressions.at(at).literal(dae::DaeLiteral::Real(0.0))
                })?;
                let mut body = model.functions(|functions| functions.begin(reservation, at))?;
                model.functions(|functions| {
                    functions.assign(&mut body, a, zero, at)?;
                    functions.assign(&mut body, b, zero, at)
                })?;
                let domain = model.domains(|domains| domains.structured(points(), at))?;
                let mut fold =
                    model.functions(|functions| functions.begin_loop(body, domain, [a, b], at))?;
                let (old_a, old_b) = model.functions(|functions| {
                    Ok((
                        functions.read(fold.body(), a, at)?,
                        functions.read(fold.body(), b, at)?,
                    ))
                })?;
                let binder = model.domains(|domains| domains.binder(domain, 0, at))?;
                let (next_a, next_b) = model.expressions(|expressions| {
                    let k = expressions.at(at).binder(binder)?;
                    let selected = expressions.at(at).index(
                        u,
                        [dae::Subscript::Index {
                            expression: k,
                            provenance: at,
                        }],
                    )?;
                    Ok((
                        expressions
                            .at(at)
                            .binary(dae::BinaryOperator::Add, old_a, selected)?,
                        expressions
                            .at(at)
                            .binary(dae::BinaryOperator::Add, old_b, selected)?,
                    ))
                })?;
                model.functions(|functions| {
                    functions.assign_loop(&mut fold, a, next_a, at)?;
                    functions.assign_loop(&mut fold, b, next_b, at)
                })?;
                let body = model.functions(|functions| functions.finish_loop(fold, at))?;
                model.functions(|functions| functions.define(body, at))
            },
        )
        .map(|(function, ())| function)
}

fn model() -> dae::Dae {
    let text = "two carried sums share one binder-indexed read";
    let mut sources = SourceMap::new();
    let source = sources.add("binder_read_replay.mo", text);
    let at = provenance(source, 0, text.len());
    dae::Dae::construct(sources, |model| {
        let vector = model
            .types(|types| types.derived(dae::ValueType::array(dae::ScalarType::Real, [2]), at))?;
        let scalar = model
            .types(|types| types.derived(dae::ValueType::scalar(dae::ScalarType::Real), at))?;
        let function = function(model, vector, scalar, at)?;
        let variable = model.variables(|variables| {
            variables.algebraic(VarName::new("x"), vector, at, Default::default())
        })?;
        model.expressions(|expressions| {
            let argument = expressions
                .at(at)
                .coordinate(dae::CoordinateInput::Algebraic(variable))?;
            expressions.at(at).call(function, 0, [argument])?;
            expressions.at(at).call(function, 1, [argument])?;
            Ok(())
        })
    })
    .unwrap()
}

fn ordered<'dae>(
    view: dae::DaeView<'dae>,
    root: dae::ExprId<'dae>,
    cache: &mut ScalarCoordinateProjectionCache<'dae>,
) -> Vec<usize> {
    let mut values = Vec::new();
    for_each_scalar_coordinate_cached(view, root, 0, None, cache, |_, scalar| values.push(scalar))
        .unwrap();
    values
}

#[test]
fn a_reused_fragment_still_reports_its_binder_reads_to_the_fold_scan() {
    model().inspect(|view| {
        let calls = (0..view.expression_count())
            .filter_map(|i| view.expression_id(i))
            .filter(|id| {
                matches!(
                    view.expression(*id).unwrap().operation(),
                    dae::ExpressionOperation::Call { .. }
                )
            })
            .collect::<Vec<_>>();
        assert_eq!(calls.len(), 2);
        let mut shared = ScalarCoordinateProjectionCache::default();
        let mut reference = ScalarCoordinateProjectionCache {
            uncached_fold_reference: true,
            ..Default::default()
        };
        for call in calls {
            assert_eq!(ordered(view, call, &mut reference), [0, 1]);
            assert_eq!(
                ordered(view, call, &mut shared),
                [0, 1],
                "every point of the fold is read through u[k]"
            );
        }
    });
}
