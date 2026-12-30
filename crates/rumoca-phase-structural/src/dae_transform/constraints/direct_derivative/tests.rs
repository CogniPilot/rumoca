use super::*;
use crate::dae_transform::constraints::ZERO_PROOFS;
use crate::dae_transform::tests::{definition_chain, independent_constraint_model};

#[test]
fn failed_chain_is_proved_once_in_either_root_order() {
    let (model, roots) = definition_chain();
    model.inspect(|view| {
        let facts = DifferentiationFacts::collect(view);
        let x = states(view)[0];
        let expressions = roots
            .iter()
            .map(|&i| view.expression_id(i as usize).unwrap())
            .collect::<Vec<_>>();
        let mut longest = DirectDerivatives::new(view, &facts);
        assert!(
            !longest
                .for_state(x)
                .expression(*expressions.last().unwrap())
        );
        let expected = longest.for_state(x).proved.clone();
        assert!(roots.iter().all(|i| expected.get(i) == Some(&false)));

        for reverse in [false, true] {
            let mut proofs = DirectDerivatives::new(view, &facts);
            let mut order = expressions.clone();
            if reverse {
                order.reverse();
            }
            for &expression in &order {
                assert!(!proofs.for_state(x).expression(expression));
            }
            assert_eq!(proofs.for_state(x).proved, expected);
            let reads = ZERO_PROOFS.get();
            for &expression in order.iter().rev() {
                assert!(!proofs.for_state(x).expression(expression));
            }
            assert_eq!(ZERO_PROOFS.get(), reads, "no definition is read twice");
        }
    });
}

#[test]
fn changing_the_demoted_state_invalidates_both_answers() {
    independent_constraint_model(false).inspect(|view| {
        let facts = DifferentiationFacts::collect(view);
        let mut proofs = DirectDerivatives::new(view, &facts);
        let states = states(view);
        let (x, y) = (states[0], states[1]);
        let driver = (0..view.expression_count())
            .filter_map(|index| view.expression_id(index))
            .find(|&id| {
                matches!(view.expression(id).unwrap().operation(),
                dae::ExpressionOperation::Coordinate(dae::CoordinateView::State(s)) if s == y)
            })
            .unwrap();
        for (state, expected) in [(x, true), (y, false), (x, true)] {
            assert_eq!(proofs.for_state(state).expression(driver), expected);
        }
    });
}

fn states(view: dae::DaeView<'_>) -> Vec<dae::StateId<'_>> {
    view.variables()
        .filter_map(|(_, variable)| match variable.identity() {
            dae::VariableIdentity::State(state) => Some(state),
            _ => None,
        })
        .collect()
}
