use super::{PinTerm, reduced};

#[test]
fn cancellations_keep_the_same_order_as_pairing_the_earliest_opposite() {
    // Exhaust short sums over three different expression/scalar pairs and
    // both signs, including duplicates on either side of an unrelated term.
    let alphabet = [(0, 0), (0, 1), (1, 0)]
        .into_iter()
        .flat_map(|(expression, scalar)| {
            [false, true].map(|negated| PinTerm {
                expression,
                scalar,
                negated,
            })
        })
        .collect::<Vec<_>>();
    check_sums(&mut Vec::new(), &alphabet, 6);
}

fn check_sums(sum: &mut Vec<PinTerm>, alphabet: &[PinTerm], remaining: usize) {
    let mut expected = Vec::new();
    for &term in sum.iter() {
        let opposite = PinTerm {
            negated: !term.negated,
            ..term
        };
        if let Some(i) = expected.iter().position(|term| *term == opposite) {
            expected.remove(i);
        } else {
            expected.push(term);
        }
    }
    assert_eq!(reduced(sum.clone()), expected, "{sum:?}");
    if remaining > 0 {
        for &term in alphabet {
            sum.push(term);
            check_sums(sum, alphabet, remaining - 1);
            sum.pop();
        }
    }
}
