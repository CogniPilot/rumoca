//! The residue bound follows an algebraic with a component definition
//! through the definition's leaves, as the differentiator builds its
//! derivative from the derivatives of those leaves.

use super::scalar_state_offsets::rebuilt_residue;
use super::*;

/// `array[index]`, a literal subscript of a vector.
fn element<'dae>(
    e: &mut dae::Expressions<'_, 'dae>,
    array: dae::ExprId<'dae>,
    index: i64,
    at: dae::DaeProvenance,
) -> Result<dae::ExprId<'dae>, dae::DaeConstructionError> {
    let expression = e.at(at).literal(dae::DaeLiteral::Integer(index))?;
    e.at(at).index(
        array,
        [dae::Subscript::Index {
            expression,
            provenance: at,
        }],
    )
}

/// The residuals `q - 2*w`, `w[1] - s*s` and `w[2] - s*s*s`: state `q` is
/// defined by the whole array `w`, and `w` element by element from state `s`.
fn elementwise_definition<'dae>(
    e: &mut dae::Expressions<'_, 'dae>,
    (q, s): (dae::StateId<'dae>, dae::StateId<'dae>),
    w: dae::AlgebraicId<'dae>,
    at: dae::DaeProvenance,
) -> Result<[dae::ExprId<'dae>; 3], dae::DaeConstructionError> {
    let q = e.at(at).coordinate(dae::CoordinateInput::State(q))?;
    let s = e.at(at).coordinate(dae::CoordinateInput::State(s))?;
    let w = e.at(at).coordinate(dae::CoordinateInput::Algebraic(w))?;
    let two = e.at(at).literal(dae::DaeLiteral::Real(2.0))?;
    let doubled = e.at(at).binary(dae::BinaryOperator::Multiply, two, w)?;
    let square = e.at(at).binary(dae::BinaryOperator::Multiply, s, s)?;
    let cube = e.at(at).binary(dae::BinaryOperator::Multiply, square, s)?;
    let first = element(e, w, 1, at)?;
    let second = element(e, w, 2, at)?;
    Ok([
        e.at(at).binary(dae::BinaryOperator::Subtract, q, doubled)?,
        e.at(at)
            .binary(dae::BinaryOperator::Subtract, first, square)?,
        e.at(at)
            .binary(dae::BinaryOperator::Subtract, second, cube)?,
    ])
}

/// `der(q) = {u, 0}; q = 2*w; w[1] = s*s; w[2] = s*s*s`, with no equation for
/// `der(s)`. Demoting `q` turns the first equation into two rows that read
/// `der(s)` through the elements of `w`, and one of them needs that column:
/// the rebuilt system sorts. A walk that stopped at `w` without following
/// its elements would miss the column and bound the residue at 2.
fn elementwise_definition_with_a_free_rate() -> dae::Dae {
    let text = "Real q[2], s, w[2], u; equation der(q)={u,0}; q=2*w; w[1]=s*s; w[2]=s*s*s;";
    let mut sources = SourceMap::new();
    let source = sources.add("elementwise_free_rate.mo", text);
    let at = source_provenance(source, text, text);
    dae::Dae::construct(sources, |model| {
        let (real, pair) = model.types(|t| {
            Ok((
                t.derived(dae::ValueType::scalar(dae::ScalarType::Real), at)?,
                t.derived(dae::ValueType::array(dae::ScalarType::Real, [2]), at)?,
            ))
        })?;
        let (q, s, w, u) = model.variables(|v| {
            Ok((
                v.state(VarName::new("q"), pair, at, Default::default())?,
                v.state(VarName::new("s"), real, at, Default::default())?,
                v.algebraic(VarName::new("w"), pair, at, Default::default())?,
                v.algebraic(VarName::new("u"), real, at, Default::default())?,
            ))
        })?;
        let rows = model.expressions(|e| {
            let dq = e.at(at).coordinate(dae::CoordinateInput::Derivative(q))?;
            let u = e.at(at).coordinate(dae::CoordinateInput::Algebraic(u))?;
            let zero = e.at(at).literal(dae::DaeLiteral::Real(0.0))?;
            let rate = e.at(at).array([u, zero])?;
            let mut rows = vec![e.at(at).binary(dae::BinaryOperator::Subtract, dq, rate)?];
            rows.extend(elementwise_definition(e, (q, s), w, at)?);
            Ok(rows)
        })?;
        model.continuous(|c| {
            for row in rows {
                c.value_equation(at, row)?;
            }
            Ok(())
        })
    })
    .unwrap()
}

/// `der(q) = wq; der(wq) = tau; q = 2*w; w[1] = s*s; w[2] = s*s*s;
/// der(s) = ws; der(ws) = -(tau[1] + tau[2])`, beside a block pinned by
/// `a = p`. Demoting `q` turns `der(q) = wq` into two equations between
/// states, rows without an unknown, where two of the four rows on `w` were
/// unmatched before: the residue holds at 6. Demoting `a` lowers it to 4.
/// `q` is declared first, so its candidate stands before the one that
/// reduces.
fn elementwise_definition_beside_a_pinned_block() -> dae::Dae {
    let text = "parameter Real p; Real q[2], wq[2], s, ws, a, w[2], tau[2], va; equation \
        der(q)=wq; der(wq)=tau; q=2*w; w[1]=s*s; w[2]=s*s*s; der(s)=ws; \
        der(ws)=-(tau[1]+tau[2]); a=p; der(a)=va;";
    let mut sources = SourceMap::new();
    let source = sources.add("elementwise_held.mo", text);
    let at = source_provenance(source, text, text);
    dae::Dae::construct(sources, |model| {
        let (real, pair) = model.types(|t| {
            Ok((
                t.derived(dae::ValueType::scalar(dae::ScalarType::Real), at)?,
                t.derived(dae::ValueType::array(dae::ScalarType::Real, [2]), at)?,
            ))
        })?;
        let variables = model.variables(|v| {
            let q = v.state(VarName::new("q"), pair, at, Default::default())?;
            let wq = v.state(VarName::new("wq"), pair, at, Default::default())?;
            let s = v.state(VarName::new("s"), real, at, Default::default())?;
            let ws = v.state(VarName::new("ws"), real, at, Default::default())?;
            let a = v.state(VarName::new("a"), real, at, Default::default())?;
            let w = v.algebraic(VarName::new("w"), pair, at, Default::default())?;
            let tau = v.algebraic(VarName::new("tau"), pair, at, Default::default())?;
            let va = v.algebraic(VarName::new("va"), real, at, Default::default())?;
            let p = v.parameter(VarName::new("p"), real, at, Default::default())?;
            Ok(([q, wq, s, ws, a], [w, tau, va], p))
        })?;
        let rows = model.expressions(|e| held_rows(e, variables, at))?;
        model.continuous(|c| {
            for row in rows {
                c.value_equation(at, row)?;
            }
            Ok(())
        })
    })
    .unwrap()
}

type HeldVariables<'dae> = (
    [dae::StateId<'dae>; 5],
    [dae::AlgebraicId<'dae>; 3],
    dae::ParameterId<'dae>,
);

fn held_rows<'dae>(
    e: &mut dae::Expressions<'_, 'dae>,
    (states, algebraics, p): HeldVariables<'dae>,
    at: dae::DaeProvenance,
) -> Result<Vec<dae::ExprId<'dae>>, dae::DaeConstructionError> {
    let [q, wq, s, ws, a] = states;
    let [w, tau, va] = algebraics;
    let mut read = |input| e.at(at).coordinate(input);
    let dq = read(dae::CoordinateInput::Derivative(q))?;
    let dwq = read(dae::CoordinateInput::Derivative(wq))?;
    let ds = read(dae::CoordinateInput::Derivative(s))?;
    let dws = read(dae::CoordinateInput::Derivative(ws))?;
    let da = read(dae::CoordinateInput::Derivative(a))?;
    let wq = read(dae::CoordinateInput::State(wq))?;
    let ws = read(dae::CoordinateInput::State(ws))?;
    let a = read(dae::CoordinateInput::State(a))?;
    let tau = read(dae::CoordinateInput::Algebraic(tau))?;
    let va = read(dae::CoordinateInput::Algebraic(va))?;
    let p = read(dae::CoordinateInput::Parameter(p))?;
    let first = element(e, tau, 1, at)?;
    let second = element(e, tau, 2, at)?;
    let total = e.at(at).binary(dae::BinaryOperator::Add, first, second)?;
    let reaction = e.at(at).unary(dae::UnaryOperator::Negate, total)?;
    let mut rows = Vec::new();
    for (lhs, rhs) in [
        (dq, wq),
        (dwq, tau),
        (ds, ws),
        (dws, reaction),
        (a, p),
        (da, va),
    ] {
        rows.push(e.at(at).binary(dae::BinaryOperator::Subtract, lhs, rhs)?);
    }
    rows.extend(elementwise_definition(e, (q, s), w, at)?);
    Ok(rows)
}

/// The fixture's incidence, its residue, and its candidates in pass order:
/// the one that demotes `q` through `w` first.
fn screened(
    model: &dae::Dae,
) -> (
    crate::incidence::ReusableIncidence,
    usize,
    Vec<DirectStateConstraint>,
) {
    let (analysis, reusable) = structural_analysis_capturing(model, None, None);
    let residue = unmatched_residue(&analysis.err().expect("the fixture is singular"))
        .expect("an ordinary singularity");
    let candidates = ReductionSource::new(model).inspect(direct_state_constraints);
    assert!(candidates.conditional.is_empty());
    let through_array = candidates.admissible[0];
    assert_eq!(through_array.state, 0, "q's candidate stands first");
    assert!(matches!(through_array.rhs, StateDefinition::Expression(_)));
    (
        reusable.expect("the fixture builds its incidence"),
        residue,
        candidates.admissible,
    )
}

/// The elements of the array read a state whose derivative is an unknown of
/// its own, and the rebuilt rows need that column. The bound has it: it is
/// the residue the demotion rebuilds, not above it.
#[test]
fn a_definition_through_an_array_defined_by_elements_follows_the_elements() {
    let model = elementwise_definition_with_a_free_rate();
    let (reusable, residue, candidates) = screened(&model);
    assert_eq!(residue, 4);
    let source = ReductionSource::new(&model);
    let screen = demotion_screen::DemotionScreen::new(&reusable, &source.demotion_rows);
    let bound = source.inspect(|view, facts| screen.residue_bound(view, facts, &candidates[0]));
    assert_eq!(bound, Some(0), "the walk follows the elements of w");
    assert_eq!(rebuilt_residue(&source, candidates[0]), 0, "it sorts");
}

/// The bound of a definition through such an array that cannot reduce is the
/// residue its demotion really rebuilds.
#[test]
fn a_definition_through_an_array_defined_by_elements_is_bounded_by_its_residue() {
    let model = elementwise_definition_beside_a_pinned_block();
    let (reusable, residue, candidates) = screened(&model);
    assert_eq!(residue, 6);
    let source = ReductionSource::new(&model);
    let screen = demotion_screen::DemotionScreen::new(&reusable, &source.demotion_rows);
    let bound = source.inspect(|view, facts| screen.residue_bound(view, facts, &candidates[0]));
    assert_eq!(bound, Some(6), "the bound answers through the array");
    assert_eq!(
        rebuilt_residue(&source, candidates[0]),
        6,
        "its demotion holds"
    );
}

/// `r = {p, z}; r = 2*{s1, s2}; der(r) = {u, 0}`, with no equation for the
/// rates of `s1` and `s2`. The first equation defines the state array `r`
/// through the scalar `z`, and the second isolates `z` in its second
/// component: `z = (2*{s1, s2})[2]`. Demoting `r` through `{p, z}` turns the
/// third equation into rows that read those rates through that component,
/// and one of them needs such a column: the residue falls from 6 to 2. A
/// walk that stopped at `z` without following the isolated component would
/// miss the columns and bound the residue at 4.
fn isolated_scalar_with_free_rates() -> dae::Dae {
    let text = "parameter Real p; Real r[2], s1, s2, z, u; equation r={p,z}; r=2*{s1,s2}; \
        der(r)={u,0};";
    let mut sources = SourceMap::new();
    let source = sources.add("isolated_scalar.mo", text);
    let at = source_provenance(source, text, text);
    dae::Dae::construct(sources, |model| {
        let (real, pair) = model.types(|t| {
            Ok((
                t.derived(dae::ValueType::scalar(dae::ScalarType::Real), at)?,
                t.derived(dae::ValueType::array(dae::ScalarType::Real, [2]), at)?,
            ))
        })?;
        let (r, [s1, s2], [z, u], p) = model.variables(|v| {
            let r = v.state(VarName::new("r"), pair, at, Default::default())?;
            let s1 = v.state(VarName::new("s1"), real, at, Default::default())?;
            let s2 = v.state(VarName::new("s2"), real, at, Default::default())?;
            let z = v.algebraic(VarName::new("z"), real, at, Default::default())?;
            let u = v.algebraic(VarName::new("u"), real, at, Default::default())?;
            let p = v.parameter(VarName::new("p"), real, at, Default::default())?;
            Ok((r, [s1, s2], [z, u], p))
        })?;
        let rows = model.expressions(|e| {
            let mut read = |input| e.at(at).coordinate(input);
            let dr = read(dae::CoordinateInput::Derivative(r))?;
            let r = read(dae::CoordinateInput::State(r))?;
            let s1 = read(dae::CoordinateInput::State(s1))?;
            let s2 = read(dae::CoordinateInput::State(s2))?;
            let z = read(dae::CoordinateInput::Algebraic(z))?;
            let u = read(dae::CoordinateInput::Algebraic(u))?;
            let p = read(dae::CoordinateInput::Parameter(p))?;
            let through_z = e.at(at).array([p, z])?;
            let two = e.at(at).literal(dae::DaeLiteral::Real(2.0))?;
            let states = e.at(at).array([s1, s2])?;
            let doubled = e
                .at(at)
                .binary(dae::BinaryOperator::Multiply, two, states)?;
            let zero = e.at(at).literal(dae::DaeLiteral::Real(0.0))?;
            let rate = e.at(at).array([u, zero])?;
            [(r, through_z), (r, doubled), (dr, rate)]
                .into_iter()
                .map(|(lhs, rhs)| e.at(at).binary(dae::BinaryOperator::Subtract, lhs, rhs))
                .collect::<Result<Vec<_>, _>>()
        })?;
        model.continuous(|c| {
            for row in rows {
                c.value_equation(at, row)?;
            }
            Ok(())
        })
    })
    .unwrap()
}

/// The walk follows a scalar isolated from one component of an array
/// equation through the sources of that component. They read states whose
/// rates are unknowns of their own, and the bound has those columns: it is
/// the residue the demotion rebuilds, not above it.
#[test]
fn a_definition_through_an_isolated_scalar_follows_its_sources() {
    let model = isolated_scalar_with_free_rates();
    let (reusable, residue, candidates) = screened(&model);
    assert_eq!(residue, 6);
    let source = ReductionSource::new(&model);
    // `z` is the fourth variable. A scalar has no element definitions, so
    // its component definition is the isolated one.
    let isolated = source.inspect(|_, facts| {
        facts.component_definitions[3]
            .as_ref()
            .is_some_and(|definition| definition.indexed_element(0).is_none())
    });
    assert!(isolated, "z is isolated from r = 2*{{s1, s2}}");
    let through_z = *candidates
        .iter()
        .find(|candidate| {
            let StateDefinition::Expression(rhs) = candidate.rhs else {
                return false;
            };
            source.inspect(|view, _| {
                view.expression_id(rhs as usize)
                    .and_then(|rhs| view.expression(rhs))
                    .is_some_and(|rhs| {
                        matches!(rhs.operation(), dae::ExpressionOperation::Array(_))
                    })
            })
        })
        .expect("the array of p and z defines r");
    let screen = demotion_screen::DemotionScreen::new(&reusable, &source.demotion_rows);
    let bound = source.inspect(|view, facts| screen.residue_bound(view, facts, &through_z));
    assert_eq!(bound, Some(2), "the walk follows the sources of z");
    assert_eq!(rebuilt_residue(&source, through_z), 2);
}

/// A pass does not rebuild such a candidate when its bound excludes it, and
/// takes the candidate it takes when every candidate is rebuilt.
#[test]
fn a_pass_defers_a_definition_through_an_array_defined_by_elements() {
    let model = elementwise_definition_beside_a_pinned_block();
    let (reusable, residue, candidates) = screened(&model);
    let source = ReductionSource::new(&model);
    let pass = |reuse, observer: &mut ReductionRecorder| {
        let policy = DemotionPassPolicy {
            group: CandidateGroup::DirectAdmissible,
            allow_held: true,
            reuse,
        };
        let round =
            demotion_pass_with_observer(&source, residue, &[], &candidates, &[], policy, observer)
                .unwrap();
        let Some(DemotionStep::Reduced { dae, residue, .. }) = round.step else {
            panic!("demoting the pinned state reduces the residue");
        };
        assert_eq!(residue, 4);
        serde_json::to_vec(&dae).unwrap()
    };
    let mut screened = ReductionRecorder::default();
    let taken = pass(Some(&reusable), &mut screened);
    // Without a prior incidence the pass has no screen and rebuilds all.
    let every = pass(None, &mut ReductionRecorder::default());
    assert_eq!(taken, every, "the screen leaves the choice unchanged");
    let through_array: Vec<_> = screened
        .finish(false)
        .records
        .into_iter()
        .filter_map(|record| match record {
            ReductionRecord::Attempt {
                identity:
                    ReductionIdentity::Direct {
                        state_ordinal: 0, ..
                    },
                outcome,
                ..
            } => Some(outcome),
            _ => None,
        })
        .collect();
    assert!(
        matches!(
            through_array.as_slice(),
            [ReductionOutcome::CannotReduce { bound: 6 }]
        ),
        "the candidate is excluded, not rebuilt: {through_array:?}"
    );
}
