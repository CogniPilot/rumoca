use super::{SignatureEntry, assignment::maximum_weight_matching, offsets};

fn signature(matrix: &[&[i64]]) -> Vec<Vec<SignatureEntry>> {
    matrix
        .iter()
        .map(|row| {
            row.iter()
                .enumerate()
                .filter_map(|(column, &order)| {
                    u32::try_from(order)
                        .ok()
                        .map(|order| SignatureEntry { column, order })
                })
                .collect()
        })
        .collect()
}

// Independent enumeration includes unmatched rows, so singular graphs exercise
// the cardinality objective as well as the derivative-order objective.
fn oracle(rows: &[Vec<SignatureEntry>], row: usize, used: u32) -> (usize, u64) {
    if row == rows.len() {
        return (0, 0);
    }
    let mut best = oracle(rows, row + 1, used);
    for entry in &rows[row] {
        let bit = 1 << entry.column;
        if used & bit == 0 {
            let (count, weight) = oracle(rows, row + 1, used | bit);
            best = best.max((count + 1, weight + u64::from(entry.order)));
        }
    }
    best
}

fn decode_signature(mut remaining: u32) -> Vec<Vec<SignatureEntry>> {
    let mut rows = vec![Vec::new(); 3];
    for row in &mut rows {
        for column in 0..3 {
            let digit = remaining % 3;
            remaining /= 3;
            if digit != 0 {
                row.push(SignatureEntry {
                    column,
                    order: digit - 1,
                });
            }
        }
    }
    rows
}

#[test]
fn every_three_by_three_signature_agrees_with_enumeration() {
    for encoded in 0..3_u32.pow(9) {
        let rows = decode_signature(encoded);
        let matching = maximum_weight_matching(&rows, 3).unwrap();
        let actual =
            matching
                .iter()
                .enumerate()
                .fold((0, 0_u64), |(count, weight), (row, column)| {
                    column.map_or((count, weight), |column| {
                        let entry = rows[row]
                            .iter()
                            .find(|entry| entry.column == column)
                            .unwrap();
                        (count + 1, weight + u64::from(entry.order))
                    })
                });
        assert_eq!(actual, oracle(&rows, 0, 0), "signature {encoded}");
        if actual.0 == 3 {
            let matching: Vec<_> = matching.into_iter().map(Option::unwrap).collect();
            let (c, d) = offsets::least_offsets(&rows, &matching).unwrap();
            assert_eq!(
                offsets::certify_scalar(&rows, &matching, &c, &d),
                Some(actual.1 as usize)
            );
        }
    }
}

#[test]
fn independent_derivative_pairs_require_no_shortest_path_searches() {
    const COUNT: usize = 4096;
    let rows = (0..COUNT)
        .map(|column| vec![SignatureEntry { column, order: 1 }])
        .collect::<Vec<_>>();
    super::assignment::SEARCHES.with(|count| count.set(0));
    let matching = maximum_weight_matching(&rows, COUNT).unwrap();
    assert_eq!(matching, (0..COUNT).map(Some).collect::<Vec<_>>());
    super::assignment::SEARCHES.with(|count| assert_eq!(count.get(), 0));
    let matching = matching.into_iter().map(Option::unwrap).collect::<Vec<_>>();
    let (c, d) = offsets::least_offsets(&rows, &matching).unwrap();
    assert_eq!(
        offsets::certify_scalar(&rows, &matching, &c, &d),
        Some(COUNT)
    );
}

#[test]
fn disjoint_alternating_paths_share_one_search() {
    const PAIRS: usize = 128;
    let rows = (0..PAIRS)
        .flat_map(|pair| {
            let first = SignatureEntry {
                column: 2 * pair,
                order: 1,
            };
            let second = SignatureEntry {
                column: 2 * pair + 1,
                order: 1,
            };
            [vec![first, second], vec![first]]
        })
        .collect::<Vec<_>>();
    super::assignment::SEARCHES.with(|count| count.set(0));
    let matching = maximum_weight_matching(&rows, rows.len()).unwrap();
    let expected = (0..rows.len()).map(|row| Some(row ^ 1)).collect::<Vec<_>>();
    assert_eq!(matching, expected);
    super::assignment::SEARCHES.with(|count| assert_eq!(count.get(), 1));
}

#[test]
fn shared_predecessor_restarts_search_before_breaking_a_tie() {
    // Columns 2 and 3 first settle via row 0. Once it takes column 2, row 1
    // can take column 3. Skipping the shared path would give it column 4.
    let rows = signature(&[
        &[0, -1, 0, 0, -1],
        &[-1, 0, -1, 0, 0],
        &[0, -1, -1, -1, -1],
        &[-1, 0, -1, -1, -1],
    ]);
    let matching = maximum_weight_matching(&rows, 5).unwrap();
    assert_eq!(matching, [Some(2), Some(3), Some(0), Some(1)]);
}

#[test]
fn weighted_augmentations_can_reassign_directly_matched_columns() {
    // Taking row 0's zero-cost column first must not strand row 1 or discard
    // the maximum-weight objective when an alternating path is required.
    let rows = signature(&[&[2, 1, -1], &[2, -1, -1], &[-1, 2, 0]]);
    let matching = maximum_weight_matching(&rows, 3).unwrap();
    assert_eq!(matching, [Some(1), Some(0), Some(2)]);
    let matching = matching.into_iter().map(Option::unwrap).collect::<Vec<_>>();
    let (c, d) = offsets::least_offsets(&rows, &matching).unwrap();
    assert_eq!(offsets::certify_scalar(&rows, &matching, &c, &d), Some(3));
}

#[test]
fn pendulum_offsets_account_for_hidden_velocity_constraint() {
    // x'=u, y'=v, u'=-lambda*x, v'=-lambda*y-g, x^2+y^2=L^2.
    let rows = signature(&[
        &[1, -1, 0, -1, -1],
        &[-1, 1, -1, 0, -1],
        &[0, -1, 1, -1, 0],
        &[-1, 0, -1, 1, 0],
        &[0, 0, -1, -1, -1],
    ]);
    let matching: Vec<_> = maximum_weight_matching(&rows, 5)
        .unwrap()
        .into_iter()
        .map(Option::unwrap)
        .collect();
    let (c, d) = offsets::least_offsets(&rows, &matching).unwrap();
    assert_eq!(c, [1, 1, 0, 0, 2]);
    assert_eq!(d, [2, 2, 1, 1, 0]);
    assert_eq!(offsets::certify_scalar(&rows, &matching, &c, &d), Some(2));
}

#[test]
fn second_order_form_has_the_same_formal_dimension() {
    let rows = signature(&[&[2, -1, 0], &[-1, 2, 0], &[0, 0, -1]]);
    let matching: Vec<_> = maximum_weight_matching(&rows, 3)
        .unwrap()
        .into_iter()
        .map(Option::unwrap)
        .collect();
    let (c, d) = offsets::least_offsets(&rows, &matching).unwrap();
    assert_eq!(c, [0, 0, 2]);
    assert_eq!(d, [2, 2, 0]);
    assert_eq!(offsets::certify_scalar(&rows, &matching, &c, &d), Some(2));
}

#[test]
fn a_state_derivative_lower_bound_prolongs_its_defining_equation() {
    // phi'=v, j*v'=-c*phi, w=phi': the derivative alias w carries a state slot
    // whose derivative appears only in an initial equation, so the continuous
    // signature alone leaves w at offset zero.
    let rows = signature(&[&[1, 0, -1], &[0, 1, -1], &[1, -1, 0]]);
    let matching = vec![0, 1, 2];

    // Without the state obligation the alias stays algebraic: no equation is
    // differentiated and w keeps offset zero.
    let (c, d) = offsets::least_offsets(&rows, &matching).unwrap();
    assert_eq!(c, [0, 0, 0]);
    assert_eq!(d, [1, 1, 0]);

    // Marking w a state (lower bound one) forces its defining equation `w = phi'`
    // to be differentiated once, which lifts phi to second order and supplies the
    // missing `w'` through the ordinary prolongation. The certificate still holds.
    let (c, d) = offsets::least_offsets_bounded(&rows, &matching, &[0, 0, 1]).unwrap();
    assert_eq!(c, [1, 0, 1]);
    assert_eq!(d, [2, 1, 1]);
    assert_eq!(offsets::certify_scalar(&rows, &matching, &c, &d), Some(2));
}

#[test]
fn a_state_lower_bound_is_non_binding_when_the_derivative_already_appears() {
    // phi'=v, v'=-phi: both states already carry their derivative in a continuous
    // row, so seeding every column at one changes nothing.
    let rows = signature(&[&[1, 0], &[0, 1]]);
    let matching = vec![0, 1];
    let unbounded = offsets::least_offsets(&rows, &matching).unwrap();
    let bounded = offsets::least_offsets_bounded(&rows, &matching, &[1, 1]).unwrap();
    assert_eq!(unbounded, bounded);
    assert_eq!(bounded, (vec![0, 0], vec![1, 1]));
}

#[test]
fn certificate_rejects_corrupt_matching_and_offsets() {
    let rows = signature(&[&[1, 0, -1], &[0, 1, -1], &[-1, -1, 0]]);
    assert_eq!(
        offsets::certify_scalar(&rows, &[0, 1, 2], &[0; 3], &[1, 1, 0]),
        Some(2)
    );
    for matching in [&[0, 0, 2][..], &[2, 1, 0], &[0, 1, 3], &[0, 1]] {
        assert_eq!(
            offsets::certify_scalar(&rows, matching, &[0; 3], &[1, 1, 0]),
            None
        );
    }
    for variables in [&[0, 1, 0][..], &[2, 1, 0], &[1, 1]] {
        assert_eq!(
            offsets::certify_scalar(&rows, &[0, 1, 2], &[0; 3], variables),
            None
        );
    }
    // Every selected edge is tight, but the off-diagonal inequalities fail.
    assert_eq!(
        offsets::certify_scalar(&rows, &[1, 0, 2], &[0; 3], &[0; 3]),
        None
    );
    assert_eq!(
        offsets::certify_scalar(&rows, &[0, 1, 2], &[2, 0, 0], &[1, 1, 0]),
        None
    );
}

#[test]
fn nonoptimal_assignment_cannot_issue_offsets() {
    let rows = signature(&[&[0, 1], &[1, 0]]);
    assert_eq!(
        offsets::least_offsets(&rows, &[0, 1]),
        Err("differential offsets exceed the simple-path bound")
    );
}

#[test]
fn offset_arithmetic_cannot_wrap() {
    let rows = signature(&[&[0, i64::from(u32::MAX)], &[0, -1]]);
    assert_eq!(
        offsets::least_offsets(&rows, &[1, 0]).unwrap(),
        (vec![0, 0], vec![0, u32::MAX])
    );
    let rows = signature(&[&[0, i64::from(u32::MAX)], &[1, 0]]);
    assert_eq!(
        offsets::least_offsets(&rows, &[0, 1]),
        Err("differential order overflow")
    );
}

#[test]
fn rectangular_and_empty_graphs_preserve_maximum_cardinality() {
    for (rows, columns) in [
        (signature(&[&[1, 0], &[0, -1], &[-1, 1]]), 2),
        (signature(&[&[0, 1, -1]]), 3),
        (vec![], 0),
        (vec![vec![]], 0),
        (vec![], 2),
    ] {
        let matching = maximum_weight_matching(&rows, columns).unwrap();
        assert_eq!(matching.iter().flatten().count(), oracle(&rows, 0, 0).0);
        assert_eq!(matching, maximum_weight_matching(&rows, columns).unwrap());
    }
}

/// A row holding each column with probability 3/5, at an order below 4.
fn generated_row(columns: usize, next: &mut impl FnMut(u64) -> u64) -> Vec<SignatureEntry> {
    let mut row = Vec::new();
    for column in 0..columns {
        if next(5) < 3 {
            let order = next(4) as u32;
            row.push(SignatureEntry { column, order });
        }
    }
    row
}

#[test]
fn generated_signatures_needing_repeated_searches_agree_with_enumeration() {
    // Each search stops once the sink is settled and leaves the potentials of
    // the nodes it did not settle raised by the sink's distance; later
    // searches must still find the optimum from those potentials.
    let mut state = 0x2545_f491_4f6c_dd1d_u64;
    let mut next = |bound: u64| {
        state ^= state << 13;
        state ^= state >> 7;
        state ^= state << 17;
        state % bound
    };
    super::assignment::SEARCHES.with(|count| count.set(0));
    for case in 0..400 {
        let (row_count, columns) = (3 + next(5) as usize, 3 + next(5) as usize);
        let rows = (0..row_count)
            .map(|_| generated_row(columns, &mut next))
            .collect::<Vec<_>>();
        let matching = maximum_weight_matching(&rows, columns).unwrap();
        let mut used = vec![false; columns];
        let mut actual = (0, 0_u64);
        for (row, column) in matching.iter().enumerate() {
            let Some(column) = *column else { continue };
            assert!(!std::mem::replace(&mut used[column], true), "case {case}");
            let entry = rows[row].iter().find(|entry| entry.column == column);
            actual = (actual.0 + 1, actual.1 + u64::from(entry.unwrap().order));
        }
        assert_eq!(actual, oracle(&rows, 0, 0), "case {case}: {rows:?}");
    }
    super::assignment::SEARCHES.with(|count| {
        assert!(
            count.get() > 400,
            "the cases exercise {} searches",
            count.get()
        );
    });
}
