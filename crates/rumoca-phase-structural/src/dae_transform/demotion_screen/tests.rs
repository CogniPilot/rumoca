//! Compare path certificates with explicit superset matchings.

use super::*;

fn members(mask: usize, count: usize) -> Vec<usize> {
    (0..count).filter(|&i| mask & (1 << i) != 0).collect()
}

fn explicit_residue(
    screen: &DemotionScreen<'_>,
    mut extend: impl FnMut(usize, &mut Vec<usize>),
) -> usize {
    let mut rows = IncidenceRowsBuilder::with_row_capacity(screen.base.rows().len());
    for (row, entries) in screen.base.rows().iter().enumerate() {
        let mut columns = entries.to_vec();
        extend(row, &mut columns);
        rows.push_unsorted(columns);
    }
    screen.superset_residue(&rows.finish())
}

fn check_state(screen: &DemotionScreen<'_>, state: usize, closure: &[usize]) -> usize {
    let base = screen.base.rows();
    let readers = (0..base.len())
        .filter(|&row| base.contains(row, state))
        .collect::<Vec<_>>();
    let mut deferred = 0;
    for mask in 0..1 << base.len() {
        let touched = members(mask, base.len());
        if !readers.iter().all(|row| touched.contains(row)) {
            continue;
        }
        let expected = explicit_residue(screen, |row, columns| {
            if touched.contains(&row) {
                columns.push(state);
            }
            if readers.contains(&row) {
                columns.extend_from_slice(closure);
            }
        });
        match screen.scalar_demotion_residue(&touched, state, readers.len(), closure) {
            Some(actual) => assert_eq!(
                actual, expected,
                "{base:?}, state {state}, touched {touched:?}, closure {closure:?}",
            ),
            None => {
                assert!(readers.len() > 1 && closure.len() > 1);
                deferred += usize::from(expected + 2 < screen.base_residue());
            }
        }
    }
    deferred
}

fn check_single_rows(screen: &DemotionScreen<'_>, closure: &[usize]) {
    for row in 0..screen.base.rows().len() {
        let expected = explicit_residue(screen, |r, columns| {
            if r == row {
                columns.extend_from_slice(closure);
            }
        });
        assert_eq!(screen.single_row_residue(row, closure), Some(expected));
    }
}

fn check_graph(base: &ReusableIncidence, bounds: &DemotionRowBounds) -> usize {
    let n_var = bounds.unknown_count();
    let mut deferred = 0;
    let screen = DemotionScreen::new(base, bounds);
    for mask in 0..1 << n_var {
        let closure = members(mask, n_var);
        check_single_rows(&screen, &closure);
        for state in 0..n_var {
            deferred += check_state(&screen, state, &closure);
        }
    }
    deferred
}

#[test]
fn path_bounds_agree_with_rematching_every_small_superset() {
    let mut deferred = 0;
    for (n_eq, n_var) in [(3, 3), (2, 3), (3, 2)] {
        let bounds = DemotionRowBounds::with_unknown_count(n_var);
        for graph in 0..1 << (n_eq * n_var) {
            let rows = IncidenceRows::from_sorted_rows(
                (0..n_eq).map(|row| members(graph >> (row * n_var), n_var)),
            );
            let base = ReusableIncidence::from_owner_rows(rows, (0..=n_eq).collect());
            deferred += check_graph(&base, &bounds);
        }
    }
    assert!(
        deferred > 0,
        "multi-path cases still require a full matching"
    );
}
