use std::collections::BTreeSet;

use super::*;

/// Compare the compact support to ordinary sets for every pair of subsets.
/// A product of two variable terms is nonlinear even for equal supports.
#[test]
fn support_preserves_all_source_keys_and_rejects_nonlinear_products() {
    let subsets = (0_u32..16)
        .map(|mask| {
            let keys: BTreeSet<_> = (0..4).filter(|&bit| mask & (1_u32 << bit) != 0).collect();
            let terms = keys.iter().rev().fold(Terms::Empty, |terms, &key| {
                terms
                    .combine(dae::BinaryOperator::Add, &Terms::One(key))
                    .unwrap()
            });
            (keys, terms)
        })
        .collect::<Vec<_>>();
    for (left, lhs) in &subsets {
        for (right, rhs) in &subsets {
            let union: Vec<_> = left.union(right).copied().collect();
            for operator in [dae::BinaryOperator::Add, dae::BinaryOperator::Subtract] {
                assert_eq!(lhs.combine(operator, rhs).unwrap().keys(), union);
            }
            let product = lhs.combine(dae::BinaryOperator::Multiply, rhs);
            let allowed = left.is_empty() || right.is_empty();
            assert_eq!(
                product.as_ref().map(Terms::keys),
                allowed.then_some(union.as_slice())
            );
        }
    }
}
