use super::*;

#[derive(Clone, Copy, PartialEq)]
enum Form {
    Indirect,
    Explicit,
    TimeVarying,
}

#[test]
fn dependent_state_reconstructs_through_a_constant_offset() {
    for opposite in [false, true] {
        let counts = [vec![], vec![1], vec![3], vec![4096], vec![3, 3]].map(|shape| {
            let model = offset_model(&shape, Form::Indirect, opposite);
            let prepared = prepare_for_solve(&model).expect("independent state basis");
            prepared.inspect(|system| {
                assert_independent_basis(system.view);
                assert!(system.manifold.is_empty());
                assert_eq!(system.view.continuous_owners().count(), 4);
                system.view.expression_count()
            })
        });
        assert_eq!(counts[1], counts[2]);
        assert_eq!(counts[2], counts[3]);
    }
}

fn assert_independent_basis(view: dae::DaeView<'_>) {
    let states = view
        .variables()
        .filter(|(_, v)| v.role() == dae::VariableRole::State)
        .map(|(_, v)| v.name().to_string())
        .collect::<Vec<_>>();
    assert_eq!(states, ["x"]);
    assert_eq!(
        view.variable(view.variable_id(1).unwrap()).unwrap().role(),
        dae::VariableRole::Algebraic
    );
}

#[test]
fn explicit_offset_state_definition_already_reduces() {
    let model = offset_model(&[], Form::Explicit, false);
    let prepared = prepare_for_solve(&model).unwrap();
    prepared.inspect(|system| {
        assert_independent_basis(system.view);
        assert!(system.manifold.is_empty());
    });
}

#[test]
fn varying_offsets_cannot_supply_equal_derivatives() {
    let model = offset_model(&[], Form::TimeVarying, false);
    model.inspect(|view| {
        let facts = constraints::DifferentiationFacts::collect(view);
        let candidates = constraints::direct_state_constraints(view, &facts);
        assert!(
            candidates
                .admissible
                .iter()
                .chain(&candidates.conditional)
                .all(|candidate| candidate.state != 1)
        );
    });
}

#[test]
fn derivative_only_definition_cannot_supply_a_manifold_value() {
    let model = offset_model(&[], Form::Indirect, false);
    model.inspect(|view| {
        let facts = constraints::DifferentiationFacts::collect(view);
        let candidates = constraints::direct_state_constraints(view, &facts);
        let candidate = candidates.admissible.iter().find(|c| c.state == 1).unwrap();
        assert!(matches!(
            candidate.rhs,
            StateDefinition::DerivativeExpression(_)
        ));
        let residual = view.continuous_owners().nth(1).unwrap();
        let dae::ContinuousOwnerView::Residual { equation, .. } = residual else {
            panic!()
        };
        let manifold = [ManifoldConstraint {
            expression: equation.residual().index(),
            lifted: None,
            redundant: false,
        }];
        assert!(constraints::demotion_preserves_manifold_values(
            view,
            &facts,
            candidate,
            &[]
        ));
        assert!(!constraints::demotion_preserves_manifold_values(
            view, &facts, candidate, &manifold
        ));
    });
}

struct OffsetVariables<'dae> {
    x: dae::StateId<'dae>,
    q: dae::StateId<'dae>,
    length: dae::AlgebraicId<'dae>,
    rate: dae::AlgebraicId<'dae>,
    offset: dae::ParameterId<'dae>,
}

fn offset_source(shape: &[u32], form: Form, opposite: bool) -> String {
    let axes = shape
        .iter()
        .map(u32::to_string)
        .collect::<Vec<_>>()
        .join(",");
    let suffix = if axes.is_empty() {
        String::new()
    } else {
        format!("[{axes}]")
    };
    let lift = |value: &str| {
        if axes.is_empty() {
            value.to_string()
        } else {
            format!("({value})*ones({axes})")
        }
    };
    let offset = if form == Form::TimeVarying {
        lift("time")
    } else {
        "offset".to_string()
    };
    let binding = lift("0.25");
    let q = if opposite { "-q" } else { "q" };
    let norm = lift("sqrt(x*x+1)");
    let relation = match (form, opposite) {
        (Form::Explicit, false) => format!("q={norm}-{offset}"),
        (Form::Explicit, true) => format!("q={offset}-({norm})"),
        _ => format!("length={norm}"),
    };
    format!(
        "model Offset parameter Real offset{suffix}={binding};
        Real x(start=1, fixed=true), q{suffix}, length{suffix}, rate{suffix};
        equation der(x)=-x; length={q}+{offset}; {relation}; der(q)=rate; end Offset;"
    )
}

fn offset_model(shape: &[u32], form: Form, opposite: bool) -> dae::Dae {
    let text = offset_source(shape, form, opposite);
    let mut sources = SourceMap::new();
    let source = sources.add("offset.mo", &text);
    let at = source_provenance(source, &text, &text);
    dae::Dae::construct(sources, |model| {
        let (scalar, payload) = model.types(|t| {
            Ok((
                t.derived(dae::ValueType::scalar(dae::ScalarType::Real), at)?,
                t.derived(
                    dae::ValueType::array(dae::ScalarType::Real, shape.to_vec()),
                    at,
                )?,
            ))
        })?;
        let (one, offset) = model.expressions(|e| {
            let one = e.at(at).literal(dae::DaeLiteral::Real(1.0))?;
            let quarter = e.at(at).literal(dae::DaeLiteral::Real(0.25))?;
            Ok((one, broadcast(e, quarter, shape, at)?))
        })?;
        let vars = model.variables(|v| {
            Ok(OffsetVariables {
                x: v.state(
                    VarName::new("x"),
                    scalar,
                    at,
                    dae::VariableAttributes {
                        start: Some(one),
                        fixed: Some(vec![true]),
                        ..Default::default()
                    },
                )?,
                q: v.state(VarName::new("q"), payload, at, Default::default())?,
                length: v.algebraic(VarName::new("length"), payload, at, Default::default())?,
                rate: v.algebraic(VarName::new("rate"), payload, at, Default::default())?,
                offset: v.parameter(
                    VarName::new("offset"),
                    payload,
                    at,
                    dae::VariableAttributes {
                        binding: Some(offset),
                        ..Default::default()
                    },
                )?,
            })
        })?;
        let rows = model.expressions(|e| offset_rows(e, vars, shape, form, opposite, at))?;
        model.continuous(|c| {
            for row in rows {
                c.value_equation(at, row)?;
            }
            Ok(())
        })
    })
    .unwrap()
}

fn broadcast<'dae>(
    e: &mut dae::Expressions<'_, 'dae>,
    value: dae::ExprId<'dae>,
    shape: &[u32],
    at: dae::DaeProvenance,
) -> Result<dae::ExprId<'dae>, dae::DaeConstructionError> {
    if shape.is_empty() {
        return Ok(value);
    }
    let axes = shape
        .iter()
        .map(|&n| e.at(at).literal(dae::DaeLiteral::Integer(i64::from(n))))
        .collect::<Result<Vec<_>, _>>()?;
    let ones = e.at(at).builtin(dae::PureBuiltin::Ones, axes)?;
    e.at(at).binary(dae::BinaryOperator::Multiply, value, ones)
}

fn offset_rows<'dae>(
    e: &mut dae::Expressions<'_, 'dae>,
    vars: OffsetVariables<'dae>,
    shape: &[u32],
    form: Form,
    opposite: bool,
    at: dae::DaeProvenance,
) -> Result<Vec<dae::ExprId<'dae>>, dae::DaeConstructionError> {
    let x = e.at(at).coordinate(dae::CoordinateInput::State(vars.x))?;
    let q = e.at(at).coordinate(dae::CoordinateInput::State(vars.q))?;
    let length = e
        .at(at)
        .coordinate(dae::CoordinateInput::Algebraic(vars.length))?;
    let rate = e
        .at(at)
        .coordinate(dae::CoordinateInput::Algebraic(vars.rate))?;
    let offset = if form == Form::TimeVarying {
        let time = e.at(at).coordinate(dae::CoordinateInput::Time)?;
        broadcast(e, time, shape, at)?
    } else {
        e.at(at)
            .coordinate(dae::CoordinateInput::Parameter(vars.offset))?
    };
    let dx = e
        .at(at)
        .coordinate(dae::CoordinateInput::Derivative(vars.x))?;
    let dq = e
        .at(at)
        .coordinate(dae::CoordinateInput::Derivative(vars.q))?;
    let nx = e.at(at).unary(dae::UnaryOperator::Negate, x)?;
    let signed_q = if opposite {
        e.at(at).unary(dae::UnaryOperator::Negate, q)?
    } else {
        q
    };
    let shifted = e
        .at(at)
        .binary(dae::BinaryOperator::Add, signed_q, offset)?;
    let one = e.at(at).literal(dae::DaeLiteral::Real(1.0))?;
    let square = e.at(at).binary(dae::BinaryOperator::Multiply, x, x)?;
    let sum = e.at(at).binary(dae::BinaryOperator::Add, square, one)?;
    let norm = e.at(at).builtin(dae::PureBuiltin::Sqrt, [sum])?;
    let norm = broadcast(e, norm, shape, at)?;
    let relation = if form == Form::Explicit {
        let (lhs, rhs) = if opposite {
            (offset, norm)
        } else {
            (norm, offset)
        };
        (q, e.at(at).binary(dae::BinaryOperator::Subtract, lhs, rhs)?)
    } else {
        (length, norm)
    };
    [(dx, nx), (length, shifted), relation, (dq, rate)]
        .into_iter()
        .map(|(lhs, rhs)| e.at(at).binary(dae::BinaryOperator::Subtract, lhs, rhs))
        .collect()
}

/// The residue a demotion by `candidate` really rebuilds.
pub(super) fn rebuilt_residue(
    source: &ReductionSource<'_>,
    candidate: DirectStateConstraint,
) -> usize {
    let (rebuilt, _) = rebuild_with_state_demotion_and_manifold(source, candidate, &[]).unwrap();
    match structural_analysis(&rebuilt) {
        Ok(_) => 0,
        Err(error) => unmatched_residue(&error).expect("an ordinary singularity"),
    }
}

/// A definition up to a constant offset is rebuilt as an exact one is, so the
/// structural residue bound answers for it and never exceeds the residue of
/// the system its demotion rebuilds.
#[test]
fn a_derivative_only_definition_has_a_sound_residue_bound() {
    for opposite in [false, true] {
        for shape in [vec![], vec![1], vec![3], vec![3, 3]] {
            let model = offset_model(&shape, Form::Indirect, opposite);
            let (_, reusable) = structural_analysis_capturing(&model, None, None);
            let reusable = reusable.expect("the fixture builds its incidence");
            let source = ReductionSource::new(&model);
            let candidates = source.inspect(direct_state_constraints);
            let candidate = *candidates
                .admissible
                .iter()
                .find(|candidate| matches!(candidate.rhs, StateDefinition::DerivativeExpression(_)))
                .expect("the offset relation defines q up to a constant");
            let screen = demotion_screen::DemotionScreen::new(&reusable, &source.demotion_rows);
            let bound = source
                .inspect(|view, facts| screen.residue_bound(view, facts, &candidate))
                .expect("a derivative-only definition is bounded");
            let actual = rebuilt_residue(&source, candidate);
            assert!(
                bound <= actual,
                "bound {bound} exceeds rebuilt residue {actual} for shape {shape:?}"
            );
        }
    }
}

/// `length = q + offset` ties `length` to state `q` up to a constant, so
/// `length = sqrt(s*s + 1)` defines `q` up to that constant. Demoting `q`
/// turns `der(q) = wq` into an equation between states, a row without an
/// unknown, where the second `length` row was unmatched before: the residue
/// holds at 4. The block pinned by `a = p` is independent of it, and demoting
/// `a` lowers the residue to 2. `q` is declared first, so its candidate
/// stands before the one that reduces.
fn coupled_offset_beside_a_pinned_block(opposite: bool) -> dae::Dae {
    let text = "parameter Real p, offset=0.25; Real q, wq, s, ws, a, length, tau, va; equation \
        der(q)=wq; der(wq)=tau; length=q+offset; length=sqrt(s*s+1); der(s)=ws; \
        der(ws)=-tau; a=p; der(a)=va;";
    let mut sources = SourceMap::new();
    let source = sources.add("coupled_offset.mo", text);
    let at = source_provenance(source, text, text);
    dae::Dae::construct(sources, |model| {
        let real = model.types(|t| t.derived(dae::ValueType::scalar(dae::ScalarType::Real), at))?;
        let quarter = model.expressions(|e| e.at(at).literal(dae::DaeLiteral::Real(0.25)))?;
        let variables = model.variables(|v| {
            let mut state = |name: &str| v.state(VarName::new(name), real, at, Default::default());
            let states = [
                state("q")?,
                state("wq")?,
                state("s")?,
                state("ws")?,
                state("a")?,
            ];
            let mut algebraic =
                |name: &str| v.algebraic(VarName::new(name), real, at, Default::default());
            let algebraics = [algebraic("length")?, algebraic("tau")?, algebraic("va")?];
            let p = v.parameter(VarName::new("p"), real, at, Default::default())?;
            let bound = dae::VariableAttributes {
                binding: Some(quarter),
                ..Default::default()
            };
            let offset = v.parameter(VarName::new("offset"), real, at, bound)?;
            Ok((states, algebraics, [p, offset]))
        })?;
        let rows = model.expressions(|e| coupled_offset_rows(e, variables, opposite, at))?;
        model.continuous(|c| {
            for row in rows {
                c.value_equation(at, row)?;
            }
            Ok(())
        })
    })
    .unwrap()
}

type CoupledVariables<'dae> = (
    [dae::StateId<'dae>; 5],
    [dae::AlgebraicId<'dae>; 3],
    [dae::ParameterId<'dae>; 2],
);

fn coupled_offset_rows<'dae>(
    e: &mut dae::Expressions<'_, 'dae>,
    (states, algebraics, parameters): CoupledVariables<'dae>,
    opposite: bool,
    at: dae::DaeProvenance,
) -> Result<Vec<dae::ExprId<'dae>>, dae::DaeConstructionError> {
    let [q, wq, s, ws, a] = states;
    let [length, tau, va] = algebraics;
    let [p, offset] = parameters;
    let mut read = |input| e.at(at).coordinate(input);
    let dq = read(dae::CoordinateInput::Derivative(q))?;
    let dwq = read(dae::CoordinateInput::Derivative(wq))?;
    let ds = read(dae::CoordinateInput::Derivative(s))?;
    let dws = read(dae::CoordinateInput::Derivative(ws))?;
    let da = read(dae::CoordinateInput::Derivative(a))?;
    let q = read(dae::CoordinateInput::State(q))?;
    let wq = read(dae::CoordinateInput::State(wq))?;
    let s = read(dae::CoordinateInput::State(s))?;
    let ws = read(dae::CoordinateInput::State(ws))?;
    let a = read(dae::CoordinateInput::State(a))?;
    let length = read(dae::CoordinateInput::Algebraic(length))?;
    let tau = read(dae::CoordinateInput::Algebraic(tau))?;
    let va = read(dae::CoordinateInput::Algebraic(va))?;
    let p = read(dae::CoordinateInput::Parameter(p))?;
    let offset = read(dae::CoordinateInput::Parameter(offset))?;
    let signed_q = if opposite {
        e.at(at).unary(dae::UnaryOperator::Negate, q)?
    } else {
        q
    };
    let shifted = e
        .at(at)
        .binary(dae::BinaryOperator::Add, signed_q, offset)?;
    let one = e.at(at).literal(dae::DaeLiteral::Real(1.0))?;
    let square = e.at(at).binary(dae::BinaryOperator::Multiply, s, s)?;
    let sum = e.at(at).binary(dae::BinaryOperator::Add, square, one)?;
    let norm = e.at(at).builtin(dae::PureBuiltin::Sqrt, [sum])?;
    let reaction = e.at(at).unary(dae::UnaryOperator::Negate, tau)?;
    [
        (dq, wq),
        (dwq, tau),
        (length, shifted),
        (length, norm),
        (ds, ws),
        (dws, reaction),
        (a, p),
        (da, va),
    ]
    .into_iter()
    .map(|(lhs, rhs)| e.at(at).binary(dae::BinaryOperator::Subtract, lhs, rhs))
    .collect()
}

/// The derivative-only candidate of the coupled fixture and the candidates
/// of the round, in pass order.
fn coupled_offset_candidates(
    source: &ReductionSource<'_>,
) -> (DirectStateConstraint, Vec<DirectStateConstraint>) {
    let candidates = source.inspect(direct_state_constraints);
    assert!(candidates.conditional.is_empty());
    let offset = candidates.admissible[0];
    assert_eq!(offset.state, 0, "q's candidate stands first");
    assert!(matches!(
        offset.rhs,
        StateDefinition::DerivativeExpression(_)
    ));
    assert!(
        candidates.admissible[1..]
            .iter()
            .all(|candidate| candidate.state == 4),
        "the other candidates demote the pinned state"
    );
    (offset, candidates.admissible)
}

/// The bound of a derivative-only definition that cannot reduce is the residue
/// its demotion really rebuilds.
#[test]
fn a_derivative_only_definition_that_holds_the_residue_is_bounded_by_it() {
    for opposite in [false, true] {
        let model = coupled_offset_beside_a_pinned_block(opposite);
        let (analysis, reusable) = structural_analysis_capturing(&model, None, None);
        let residue = unmatched_residue(&analysis.err().expect("the fixture is singular"));
        assert_eq!(residue, Some(4));
        let reusable = reusable.expect("the fixture builds its incidence");
        let source = ReductionSource::new(&model);
        let (offset, _) = coupled_offset_candidates(&source);
        let screen = demotion_screen::DemotionScreen::new(&reusable, &source.demotion_rows);
        let bound = source.inspect(|view, facts| screen.residue_bound(view, facts, &offset));
        assert_eq!(
            bound,
            Some(4),
            "the bound answers for the offset definition"
        );
        assert_eq!(rebuilt_residue(&source, offset), 4, "its demotion holds");
    }
}

/// A pass does not rebuild a derivative-only definition its residue bound
/// excludes, and takes the candidate it takes when every candidate is
/// rebuilt.
#[test]
fn a_pass_defers_a_derivative_only_definition_that_cannot_reduce() {
    for opposite in [false, true] {
        let model = coupled_offset_beside_a_pinned_block(opposite);
        let (_, reusable) = structural_analysis_capturing(&model, None, None);
        let reusable = reusable.expect("the fixture builds its incidence");
        let source = ReductionSource::new(&model);
        let (_, candidates) = coupled_offset_candidates(&source);
        let pass = |reuse, observer: &mut ReductionRecorder| {
            let policy = DemotionPassPolicy {
                group: CandidateGroup::DirectAdmissible,
                allow_held: true,
                reuse,
            };
            let round =
                demotion_pass_with_observer(&source, 4, &[], &candidates, &[], policy, observer)
                    .unwrap();
            let Some(DemotionStep::Reduced { dae, residue, .. }) = round.step else {
                panic!("demoting the pinned state reduces the residue");
            };
            assert_eq!(residue, 2);
            serde_json::to_vec(&dae).unwrap()
        };
        let mut screened = ReductionRecorder::default();
        let taken = pass(Some(&reusable), &mut screened);
        // Without a prior incidence the pass has no screen and rebuilds all.
        let every = pass(None, &mut ReductionRecorder::default());
        assert_eq!(taken, every, "the screen leaves the choice unchanged");
        let offset_outcomes: Vec<_> = screened
            .finish(false)
            .records
            .into_iter()
            .filter_map(|record| match record {
                ReductionRecord::Attempt {
                    identity: ReductionIdentity::DerivativeDefinition { .. },
                    outcome,
                    ..
                } => Some(outcome),
                _ => None,
            })
            .collect();
        assert!(
            matches!(
                offset_outcomes.as_slice(),
                [ReductionOutcome::CannotReduce { bound: 4 }]
            ),
            "the offset definition is excluded, not rebuilt: {offset_outcomes:?}"
        );
    }
}
