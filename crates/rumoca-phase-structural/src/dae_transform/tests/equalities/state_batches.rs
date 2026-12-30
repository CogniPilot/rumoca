//! Three signed state aliases and their independent derivative observations.

use super::*;

const TEXT: &str = "Real a; Real b; Real c; Real v; Real w; equation a = b; b + c = 0; der(a) = 1; der(b) = v; der(c) = w;";
const EQUATIONS: &[&str] = &[
    "a = b",
    "b + c = 0",
    "der(a) = 1",
    "der(b) = v",
    "der(c) = w",
];

fn chain(names: &'static [&'static str]) -> dae::Dae {
    connector_fixture(TEXT, names, EQUATIONS, register_chain::<true>)
}

fn register_chain<'dae, const DISTINCT: bool>(
    model: &mut dae::DaeConstruction<'dae>,
    declared: &[Declared<'dae>],
    spans: &[dae::DaeProvenance],
) -> Result<(), dae::DaeConstructionError> {
    let [a, b, c, v, w] = *declared else {
        unreachable!("fixture declares five variables")
    };
    let rows = model.expressions(|e| {
        let av = coordinate(e, spans[0], a.value())?;
        let bv = coordinate(e, spans[0], b.value())?;
        let cv = coordinate(e, spans[1], c.value())?;
        let balance = e.at(spans[1]).binary(dae::BinaryOperator::Add, bv, cv)?;
        let zero = e.at(spans[1]).literal(dae::DaeLiteral::Real(0.0))?;
        let da = coordinate(e, spans[2], a.derivative())?;
        let one = e.at(spans[2]).literal(dae::DaeLiteral::Real(1.0))?;
        let db = coordinate(e, spans[3], b.derivative())?;
        let vv = coordinate(e, spans[3], v.value())?;
        let dc = coordinate(e, spans[4], c.derivative())?;
        let wv = coordinate(e, spans[4], if DISTINCT { w } else { v }.value())?;
        residuals(
            e,
            [
                (spans[0], av, bv),
                (spans[1], balance, zero),
                (spans[2], da, one),
                (spans[3], db, vv),
                (spans[4], dc, wv),
            ],
        )
    })?;
    register(model, spans, rows)
}

#[test]
fn joint_matching_keeps_the_derivative_of_the_retained_state_with_its_sign() {
    let model = chain(&["sa", "sb", "sc", "av", "aw"]);
    let (prepared, report) = inspect_prepare_for_solve(&model);
    let PreparedDae::Transformed { dae, .. } = prepared.expect("chain is reducible") else {
        panic!("chain needs two state demotions")
    };
    assert!(
        matches!(
            report.records.first(),
            Some(ReductionRecord::EqualStates { members, residue_before: 4, residue_after: 0 }) if members.len() == 2
        ),
        "{:?}",
        report.records
    );
    assert_eq!(role(&dae, "a"), dae::VariableRole::State);
    assert_eq!(role(&dae, "b"), dae::VariableRole::Algebraic);
    assert_eq!(role(&dae, "c"), dae::VariableRole::Algebraic);
    dae.inspect(assert_signed_derivatives);
}

fn assert_signed_derivatives(view: dae::DaeView<'_>) {
    assert!(sort(view).is_ok());
    let a = variable_index(view, "a");
    for (row, negated) in [(3, false), (4, true)] {
        let Some(dae::ContinuousOwnerView::Residual { equation, .. }) =
            view.continuous_owners().nth(row)
        else {
            panic!("each derivative observation keeps its owner")
        };
        let dae::ExpressionOperation::Binary { lhs, .. } =
            view.expression(equation.residual()).unwrap().operation()
        else {
            panic!("observation remains a subtractive residual")
        };
        let derivative = if negated {
            let dae::ExpressionOperation::Unary {
                operator: dae::UnaryOperator::Negate,
                operand,
            } = view.expression(lhs).unwrap().operation()
            else {
                panic!("the balance reverses the derivative of c")
            };
            operand
        } else {
            lhs
        };
        assert!(matches!(view.expression(derivative).unwrap().operation(),
                dae::ExpressionOperation::Coordinate(dae::CoordinateView::Derivative(state)) if state.index() == a));
    }
}

#[test]
fn multiple_mandatory_states_prevent_joint_demotion() {
    let model = chain(&["sa", "Sb", "Sc", "av", "aw"]);
    let (_, report) = inspect_prepare_for_solve(&model);
    assert!(
        !report
            .records
            .iter()
            .any(|record| matches!(record, ReductionRecord::EqualStates { .. }))
    );
}

/// Each derivative can relinquish its column separately. Once both are
/// removed the three derivative equations compete for just two columns.
/// The spare unknown w cannot provide the missing match.
#[test]
fn individually_promising_demotions_must_also_gain_both_matches_together() {
    let model = connector_fixture(
        "Real a; Real b; Real c; Real v; Real w; equation a = b; b + c = 0; der(a) = 1; der(b) = v; der(c) = v;",
        &["sa", "sb", "sc", "av", "aw"],
        &[
            "a = b",
            "b + c = 0",
            "der(a) = 1",
            "der(b) = v",
            "der(c) = v",
        ],
        register_chain::<false>,
    );
    let first = structural_analysis_capturing(&model, None, None);
    assert_eq!(unmatched_residue(first.0.as_ref().err().unwrap()), Some(4));
    let source = ReductionSource::new(&model);
    let screen =
        demotion_screen::DemotionScreen::new(first.1.as_ref().unwrap(), &source.demotion_rows);
    source.inspect(|view, facts| {
        let candidates = constraints::redundant_state_constraints(view, facts);
        assert_eq!(candidates.len(), 2);
        for candidate in &candidates {
            assert_eq!(screen.residue_bound(view, facts, candidate), Some(2));
        }
    });
    let analysis = SourceStructuralAnalysis::from_round(&model, first);
    assert!(equal_states::reduce(&analysis, &mut ()).is_none());
    let (_, report) = inspect_prepare_for_solve(&model);
    assert!(
        !report
            .records
            .iter()
            .any(|record| matches!(record, ReductionRecord::EqualStates { .. }))
    );
}
