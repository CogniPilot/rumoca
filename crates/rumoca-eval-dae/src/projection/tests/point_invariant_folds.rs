//! A `while` loop is compacted to a fold over a fixed bound (`for w in 1:B loop
//! if c then S end if`), and its body reads no binder of that domain. Every
//! point then projects the same coordinates, so a summary walks one point,
//! not B: MSL's Brent solver (`solveOneNonlinearEquation`, B = 10000) cost
//! 2.25 s per structural analysis by walking all of them. An update that
//! reads the binder still walks every point. Both match the original walk.

use super::*;

const POINTS: i64 = 1000;

pub(super) fn points(name: &str, upper: i64) -> StructuredIndexDomain {
    StructuredIndexDomain {
        binders: vec![StructuredIndexBinder {
            provenance: rumoca_core::IndexBinderProvenance::Generated,
            id: 0,
            display_name: name.to_string(),
            lower: 1,
            upper,
            step: 1,
        }],
    }
}

/// `y := u[1]; z := u[2]; for w in 1:POINTS loop y := y + z; z := z * z (+ u[w]) end for; y := y + z`.
fn carried_function<'dae>(
    model: &mut dae::DaeConstruction<'dae>,
    vector: dae::ValueTypeId<'dae>,
    scalar: dae::ValueTypeId<'dae>,
    reads_binder: bool,
    upper: i64,
    at: dae::DaeProvenance,
) -> Result<dae::FunctionId<'dae>, dae::DaeConstructionError> {
    model
        .function(
            dae::FunctionSignature::new(VarName::new("carried"), [vector], [scalar, scalar], at),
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
                let domain = model.domains(|domains| domains.structured(points("w", upper), at))?;
                let mut fold =
                    model.functions(|functions| functions.begin_loop(body, domain, [y, z], at))?;
                let (old_y, old_z) = model.functions(|functions| {
                    Ok((
                        functions.read(fold.body(), y, at)?,
                        functions.read(fold.body(), z, at)?,
                    ))
                })?;
                let binder = model.domains(|domains| domains.binder(domain, 0, at))?;
                let (next_y, next_z) = model.expressions(|expressions| {
                    let next_y =
                        expressions
                            .at(at)
                            .binary(dae::BinaryOperator::Add, old_y, old_z)?;
                    let mut next_z =
                        expressions
                            .at(at)
                            .binary(dae::BinaryOperator::Multiply, old_z, old_z)?;
                    if reads_binder {
                        let w = expressions.at(at).binder(binder)?;
                        let selected = expressions.at(at).index(
                            u,
                            [dae::Subscript::Index {
                                expression: w,
                                provenance: at,
                            }],
                        )?;
                        next_z = expressions.at(at).binary(
                            dae::BinaryOperator::Add,
                            next_z,
                            selected,
                        )?;
                    }
                    Ok((next_y, next_z))
                })?;
                model.functions(|functions| {
                    functions.assign_loop(&mut fold, y, next_y, at)?;
                    functions.assign_loop(&mut fold, z, next_z, at)
                })?;
                let mut body = model.functions(|functions| functions.finish_loop(fold, at))?;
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

fn carried_model(reads_binder: bool) -> dae::Dae {
    carried_model_over(reads_binder, POINTS)
}

/// The carried function's loop over `1:upper`, called on a vector of `POINTS`.
fn carried_model_over(reads_binder: bool, upper: i64) -> dae::Dae {
    let text = "a function whose loop carries two values over a fixed bound";
    let mut sources = SourceMap::new();
    let source = sources.add("point_invariant_folds.mo", text);
    let at = provenance(source, 0, text.len());
    dae::Dae::construct(sources, |model| {
        let vector = model.types(|types| {
            types.derived(
                dae::ValueType::array(dae::ScalarType::Real, [POINTS as u32]),
                at,
            )
        })?;
        let scalar = model
            .types(|types| types.derived(dae::ValueType::scalar(dae::ScalarType::Real), at))?;
        let function = carried_function(model, vector, scalar, reads_binder, upper, at)?;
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

fn ordered<'dae>(
    view: dae::DaeView<'dae>,
    root: dae::ExprId<'dae>,
    cache: &mut ScalarCoordinateProjectionCache<'dae>,
) -> Dependencies {
    let mut values = Vec::new();
    for_each_scalar_coordinate_cached(view, root, 0, None, cache, |coordinate, scalar| {
        let dae::CoordinateView::Algebraic(variable) = coordinate else {
            panic!("the call reads only its algebraic argument");
        };
        values.push((variable.index(), scalar));
    })
    .unwrap();
    values
}

/// Ordered `(variable, scalar)` dependencies of one call.
type Dependencies = Vec<(u32, usize)>;

/// The call's dependencies through a summary, through the original walk, and
/// the number of fold points the summary projected.
fn summary_and_reference(view: dae::DaeView<'_>) -> (Dependencies, Dependencies, usize) {
    let root = view.expression_id(view.expression_count() - 1).unwrap();
    let mut summary = ScalarCoordinateProjectionCache::default();
    let mut reference = ScalarCoordinateProjectionCache {
        uncached_fold_reference: true,
        ..Default::default()
    };
    let summarized = ordered(view, root, &mut summary);
    (
        summarized,
        ordered(view, root, &mut reference),
        summary.fold_point_walks,
    )
}

#[test]
fn a_fold_whose_update_reads_no_binder_projects_one_point() {
    carried_model(false).inspect(|view| {
        let (summarized, reference, walks) = summary_and_reference(view);
        assert_eq!(summarized, reference);
        assert_eq!(summarized, [(0, 0), (0, 1)]);
        // One point per carried scalar node (y and z), not one per iteration.
        assert!(
            walks <= 2,
            "{walks} fold points projected for 2 carried values"
        );
    });
}

#[test]
fn a_fold_whose_update_reads_its_binder_projects_every_point() {
    carried_model(true).inspect(|view| {
        let (summarized, reference, walks) = summary_and_reference(view);
        assert_eq!(summarized, reference);
        assert_eq!(summarized.len(), POINTS as usize);
        assert!(walks >= POINTS as usize, "{walks} fold points projected");
    });
}

/// A loop bound far beyond memory (the largest extent, 2^32 - 1 points) whose
/// update reads no binder is walked one point at a time, never listed: its
/// summary still projects one point per carried value, as for a bound of 1000.
#[test]
fn a_fold_bound_beyond_memory_is_walked_without_listing_its_points() {
    carried_model_over(false, i64::from(u32::MAX)).inspect(|view| {
        let root = view.expression_id(view.expression_count() - 1).unwrap();
        let mut summary = ScalarCoordinateProjectionCache::default();
        assert_eq!(ordered(view, root, &mut summary), [(0, 0), (0, 1)]);
        assert!(summary.fold_point_walks <= 2);
    });
}
