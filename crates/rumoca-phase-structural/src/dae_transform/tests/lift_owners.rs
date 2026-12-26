use super::*;

#[test]
fn algebraic_lift_cannot_invert_its_own_defining_equation() {
    for extent in [1, 3, 4096] {
        let model = lift_model(extent, false);
        model.inspect(|view| {
            let facts = constraints::DifferentiationFacts::collect(view);
            let dae::ContinuousOwnerView::Structured { family, .. } =
                view.continuous_owner(1).unwrap()
            else {
                panic!("the vector definition retains its owner");
            };
            let root = family.bodies().get(0).unwrap();
            let block = facts.auxiliary_blocks[2]
                .as_ref()
                .expect("the defining row can solve for u through q");
            assert!(block.contains_residual(root.index()));
            let (_, definition) =
                crate::residual_normalization::equation_sides(view, root).unwrap();
            assert!(!block.contains_residual(definition.index()));
            assert!(
                constraints::index_reduction_constraints(view, &facts)
                    .iter()
                    .all(|candidate| {
                        candidate.owner_ordinal != 1 || candidate.lifted_algebraic != Some(3)
                    }),
                "lifting v must not reconstruct through the equation being replaced"
            );
        });
    }
}

#[test]
fn algebraic_lift_retains_an_independent_source_state_definition() {
    let counts = [1, 3, 4096].map(|extent| {
        let model = lift_model(extent, true);
        let source = ReductionSource::new(&model);
        let constraint = source.inspect(|view, facts| {
            constraints::index_reduction_constraints(view, facts)
                .into_iter()
                .find(|candidate| {
                    candidate.owner_ordinal == 1 && candidate.lifted_algebraic == Some(3)
                })
                .expect("u=x supplies an independent source state")
        });
        let (rebuilt, manifold) = rebuild_holonomic_constraint(&source, &constraint, &[]).unwrap();
        assert_eq!(manifold.len(), 1);
        rebuilt.inspect(|view| {
            let states = retained_states(view, manifold[0].expression);
            assert_eq!(
                states,
                [0, 3].into_iter().collect(),
                "the retained relation ties v to x, not q"
            );
            (
                view.expression_count(),
                view.variable_count(),
                view.continuous_owners().count(),
            )
        })
    });
    assert!(counts.windows(2).all(|pair| pair[0] == pair[1]));
}

fn retained_states(view: dae::DaeView<'_>, expression: u32) -> std::collections::BTreeSet<u32> {
    let mut states = std::collections::BTreeSet::new();
    dae::ExpressionTraversal::new().visit_pruned(
        view,
        [view.expression_id(expression as usize).unwrap()],
        |_, node| {
            if let dae::ExpressionOperation::Coordinate(dae::CoordinateView::State(state)) =
                node.operation()
            {
                states.insert(state.index());
            }
            true
        },
    );
    states
}

#[derive(Clone, Copy)]
enum Motion {
    Feedback,
    UnitRate,
    CoupledRate,
}

fn lift_model(extent: u32, independent: bool) -> dae::Dae {
    let motion = if independent {
        Motion::UnitRate
    } else {
        Motion::Feedback
    };
    lift_fixture(extent, motion, None)
}

/// With a start, declare `v(start = zeros(n), fixed = ...)`.
fn lift_fixture(extent: u32, motion: Motion, start: Option<bool>) -> dae::Dae {
    let stated = start.is_some();
    let independent = !matches!(motion, Motion::Feedback);
    let rhs = if independent { "x" } else { "der(x)" };
    let equation = match motion {
        Motion::Feedback => "a=-q",
        Motion::UnitRate => "der(x)=ones(n)",
        Motion::CoupledRate => "der(x)=a",
    };
    let text = format!("function shift input Real u[:],p[size(u,1)]; output Real v[size(u,1)]; algorithm v:=u+p; end shift;
        function forward input Real v[:]; output Real q[size(v,1)]; algorithm q:=v; end forward;
        model LiftOwner parameter Integer n={extent};
        Real x[n],q[n],u[n],v[n],a[n]; Real first;
        equation u={rhs}; v=shift(u,zeros(n)); q=forward(v); der(q)=a; {equation}; first=q[1]; end LiftOwner;");
    let mut sources = SourceMap::new();
    let source = sources.add("lift_owner.mo", &text);
    let at = source_provenance(source, &text, &text);
    dae::Dae::construct(sources, |model| {
        let (vector, scalar) = model.types(|types| {
            Ok((
                types.derived(dae::ValueType::array(dae::ScalarType::Real, [extent]), at)?,
                types.derived(dae::ValueType::scalar(dae::ScalarType::Real), at)?,
            ))
        })?;
        let shift = shift_function(model, vector, at)?;
        let forward = forward_function(model, vector, at)?;
        let (x, q, u, (v, v_reservation), a, first) = model.variables(|variables| {
            Ok((
                variables.state(VarName::new("x"), vector, at, Default::default())?,
                variables.state(VarName::new("q"), vector, at, Default::default())?,
                variables.algebraic(VarName::new("u"), vector, at, Default::default())?,
                reserve_v(variables, vector, at, stated)?,
                variables.algebraic(VarName::new("a"), vector, at, Default::default())?,
                variables.algebraic(VarName::new("first"), scalar, at, Default::default())?,
            ))
        })?;
        let mut v_start = None;
        let rows = model.expressions(|e| {
            let x_value = e.at(at).coordinate(dae::CoordinateInput::State(x))?;
            let q_value = e.at(at).coordinate(dae::CoordinateInput::State(q))?;
            let u = e.at(at).coordinate(dae::CoordinateInput::Algebraic(u))?;
            let v = e.at(at).coordinate(dae::CoordinateInput::Algebraic(v))?;
            let a = e.at(at).coordinate(dae::CoordinateInput::Algebraic(a))?;
            let dx = e.at(at).coordinate(dae::CoordinateInput::Derivative(x))?;
            let dq = e.at(at).coordinate(dae::CoordinateInput::Derivative(q))?;
            let n = e
                .at(at)
                .literal(dae::DaeLiteral::Integer(i64::from(extent)))?;
            let zeros = e.at(at).builtin(dae::PureBuiltin::Zeros, [n])?;
            if stated {
                v_start = Some(e.at(at).builtin(dae::PureBuiltin::Zeros, [n])?);
            }
            let call = e.at(at).call(shift, 0, [u, zeros])?;
            let forwarded = e.at(at).call(forward, 0, [v])?;
            let mut rows = vec![
                e.at(at).binary(
                    dae::BinaryOperator::Subtract,
                    u,
                    if independent { x_value } else { dx },
                )?,
                e.at(at).binary(dae::BinaryOperator::Subtract, v, call)?,
                e.at(at)
                    .binary(dae::BinaryOperator::Subtract, q_value, forwarded)?,
                e.at(at).binary(dae::BinaryOperator::Subtract, dq, a)?,
            ];
            rows.push(match motion {
                Motion::Feedback => e.at(at).binary(dae::BinaryOperator::Add, a, q_value)?,
                Motion::UnitRate => {
                    let ones = e.at(at).builtin(dae::PureBuiltin::Ones, [n])?;
                    e.at(at).binary(dae::BinaryOperator::Subtract, dx, ones)?
                }
                Motion::CoupledRate => e.at(at).binary(dae::BinaryOperator::Subtract, dx, a)?,
            });
            let first = e
                .at(at)
                .coordinate(dae::CoordinateInput::Algebraic(first))?;
            let one = e.at(at).literal(dae::DaeLiteral::Integer(1))?;
            let component = e.at(at).index(
                q_value,
                [dae::Subscript::Index {
                    expression: one,
                    provenance: at,
                }],
            )?;
            rows.push(
                e.at(at)
                    .binary(dae::BinaryOperator::Subtract, first, component)?,
            );
            Ok(rows)
        })?;
        if let Some(reservation) = v_reservation {
            define_v(model, reservation, (v_start, start), at)?;
        }
        model.continuous(|c| {
            for row in rows {
                c.value_equation(at, row)?;
            }
            Ok(())
        })
    })
    .unwrap()
}

/// No holonomic reconstruction can discard a stated initial value: an
/// algebraic declared `fixed = true` is never lifted, and a lifted algebraic
/// promoted to a state keeps its declaration's start. The holonomic residue
/// screen defers candidates on this.
#[test]
fn a_lifted_algebraic_never_loses_a_stated_initial_value() {
    let lifts_v = |model: &dae::Dae| {
        ReductionSource::new(model).inspect(|view, facts| {
            constraints::index_reduction_constraints(view, facts)
                .into_iter()
                .find(|candidate| {
                    candidate.owner_ordinal == 1 && candidate.lifted_algebraic == Some(3)
                })
        })
    };
    let fixed = lift_fixture(3, Motion::UnitRate, Some(true));
    assert!(
        fixed.inspect(stated_initial_variables).contains(&3),
        "v(fixed = true) states its initial value"
    );
    assert!(
        lifts_v(&fixed).is_none(),
        "a fixed algebraic is never lifted"
    );

    let model = lift_fixture(3, Motion::UnitRate, Some(false));
    let constraint = lifts_v(&model).expect("u=x supplies an independent source state");
    let (rebuilt, _) =
        rebuild_holonomic_constraint(&ReductionSource::new(&model), &constraint, &[]).unwrap();
    rebuilt.inspect(|view| {
        let v = view.variable(view.variable_id(3).unwrap()).unwrap();
        assert_eq!(v.role(), dae::VariableRole::State, "v is promoted");
        assert_eq!(v.fixed(), Some(&[false][..]), "fixed is carried");
        assert!(v.start().is_some(), "start is carried");
    });
}

/// Reserve `v`, to be defined with a stated start when `stated`, else complete.
fn reserve_v<'dae>(
    variables: &mut dae::Variables<'_, 'dae>,
    vector: dae::ValueTypeId<'dae>,
    at: dae::DaeProvenance,
    stated: bool,
) -> Result<
    (
        dae::AlgebraicId<'dae>,
        Option<dae::VariableReservation<'dae>>,
    ),
    dae::DaeConstructionError,
> {
    if stated {
        let (v, reservation) = variables.reserve_algebraic(VarName::new("v"), vector, at)?;
        Ok((v, Some(reservation)))
    } else {
        let v = variables.algebraic(VarName::new("v"), vector, at, Default::default())?;
        Ok((v, None))
    }
}

/// Define `v(start = start, fixed = fixed)`.
fn define_v<'dae>(
    model: &mut dae::DaeConstruction<'dae>,
    reservation: dae::VariableReservation<'dae>,
    (start, fixed): (Option<dae::ExprId<'dae>>, Option<bool>),
    at: dae::DaeProvenance,
) -> Result<(), dae::DaeConstructionError> {
    model.variables(|variables| {
        variables.define(
            reservation,
            dae::VariableAttributes {
                start,
                fixed: fixed.map(|fixed| vec![fixed]),
                ..dae::VariableAttributes::default()
            },
            at,
        )
    })
}

fn forward_function<'dae>(
    model: &mut dae::DaeConstruction<'dae>,
    vector: dae::ValueTypeId<'dae>,
    at: dae::DaeProvenance,
) -> Result<dae::FunctionId<'dae>, dae::DaeConstructionError> {
    let (function, ()) = model.function(
        dae::FunctionSignature::new(VarName::new("forward"), [vector], [vector], at),
        |model, reservation| {
            let input = model.functions(|f| f.parameter(&reservation, VarName::new("v"), 0, at))?;
            let output = model.functions(|f| f.output(&reservation, VarName::new("q"), 0, at))?;
            let value = model.expressions(|e| e.at(at).function_parameter(input))?;
            let mut body = model.functions(|f| f.begin(reservation, at))?;
            model.functions(|f| f.assign(&mut body, output, value, at))?;
            model.functions(|f| f.define(body, at))
        },
    )?;
    Ok(function)
}

fn shift_function<'dae>(
    model: &mut dae::DaeConstruction<'dae>,
    vector: dae::ValueTypeId<'dae>,
    at: dae::DaeProvenance,
) -> Result<dae::FunctionId<'dae>, dae::DaeConstructionError> {
    let (function, ()) = model.function(
        dae::FunctionSignature::new(VarName::new("shift"), [vector, vector], [vector], at),
        |model, reservation| {
            let u = model.functions(|f| f.parameter(&reservation, VarName::new("u"), 0, at))?;
            let p = model.functions(|f| f.parameter(&reservation, VarName::new("p"), 1, at))?;
            let output = model.functions(|f| f.output(&reservation, VarName::new("v"), 0, at))?;
            let value = model.expressions(|e| {
                let u = e.at(at).function_parameter(u)?;
                let p = e.at(at).function_parameter(p)?;
                e.at(at).binary(dae::BinaryOperator::Add, u, p)
            })?;
            let mut body = model.functions(|f| f.begin(reservation, at))?;
            model.functions(|f| f.assign(&mut body, output, value, at))?;
            model.functions(|f| f.define(body, at))
        },
    )?;
    Ok(function)
}

/// A lifted algebraic's replacement differentiates its lifted value, not the
/// residual: the holonomic residue bound follows that value and stays below
/// the residue of every rebuilt system, lifted or not.
#[test]
fn lifted_holonomic_candidates_are_bounded_soundly() {
    let mut bounded = 0;
    for extent in [1, 3] {
        for independent in [false, true] {
            bounded += super::demotion_bounds::assert_holonomic_bounds_sound(&lift_model(
                extent,
                independent,
            ))
            .0;
        }
    }
    assert!(bounded > 0, "the fixtures exercise the bound");
}

#[test]
fn lifting_an_owner_already_matched_by_its_algebraic_cannot_reduce_the_residue() {
    // With der(x) = a the replacement gains column a. Leaving v on its
    // other reader q = forward(v) would make a perfect match look possible.
    let model = lift_fixture(3, Motion::CoupledRate, None);
    super::demotion_bounds::assert_holonomic_bounds_sound(&model);
    let (original, reusable) = structural_analysis_capturing(&model, None, None);
    let residue = unmatched_residue(&original.err().expect("the model is singular")).unwrap();
    let reusable = reusable.expect("the fixture builds its incidence");
    let source = ReductionSource::new(&model);
    let screen = demotion_screen::DemotionScreen::new(&reusable, &source.demotion_rows);
    let bound = source.inspect(|view, facts| {
        let lift = constraints::index_reduction_constraints(view, facts)
            .into_iter()
            .find(|candidate| candidate.owner_ordinal == 1 && candidate.lifted_algebraic == Some(3))
            .expect("u=x supplies an independent source state");
        screen.holonomic_residue_bound(view, facts, &lift)
    });
    assert!(residue > 0);
    assert_eq!(bound, Some(residue), "each defining row matches its own v");
}
