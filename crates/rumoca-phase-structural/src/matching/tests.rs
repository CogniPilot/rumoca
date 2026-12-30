use super::*;
use std::collections::HashSet;

thread_local! {
    pub(super) static DESCENTS: std::cell::Cell<usize> = const { std::cell::Cell::new(0) };
}

#[test]
fn each_exhausted_predecessor_in_a_triangular_chain_is_visited_once() {
    const N: usize = 128;
    let rows = IncidenceRows::from_sorted_rows((0..N).map(|i| (i.saturating_sub(1)..=i).collect()));
    DESCENTS.set(0);
    let (equations, variables) = maximum_matching_with_structured(N, N, &rows, &[], &[]);
    assert_eq!(equations, (0..N).map(Some).collect::<Vec<_>>());
    assert_eq!(variables, equations);
    assert_eq!(DESCENTS.get(), N - 1);
}

#[test]
fn a_nested_failure_can_reach_a_free_column_after_its_ancestor_moves() {
    // The third search reaches row 0 through row 1 and backtracks. Row 1
    // moves to 2. The last search must still be able to displace row 0.
    let rows = IncidenceRows::from_sorted_rows([vec![0, 1], vec![0, 1, 2], vec![0, 3], vec![1]]);
    let (equations, variables) = maximum_matching_with_structured(4, 4, &rows, &[], &[]);
    assert_eq!(equations, [0, 2, 3, 1].map(Some));
    assert_eq!(variables, [0, 3, 1, 2].map(Some));
}

/// Every bipartite graph on four equations and four variables, grown
/// from an empty seed and from a greedy seed, reaches the size Kuhn's
/// search finds, with a matching that uses only row edges.
#[test]
fn grown_matchings_are_maximum_on_every_small_graph() {
    for encoded in 0..1_u32 << 16 {
        let sets: Vec<HashSet<usize>> = (0..4)
            .map(|eq| {
                (0..4)
                    .filter(|var| encoded >> (eq * 4 + var) & 1 == 1)
                    .collect()
            })
            .collect();
        let rows = IncidenceRows::from_sets(sets);
        let (reference, _) = maximum_matching_with_structured(4, 4, &rows, &[], &[]);
        let expected = reference.iter().flatten().count();
        let mut taken = [false; 4];
        let greedy = (0..4)
            .map(|eq| {
                let var = rows.row(eq).iter().copied().find(|var| !taken[*var])?;
                taken[var] = true;
                Some(var)
            })
            .collect();
        for seed in [vec![None; 4], greedy] {
            let matching = grow_maximum_matching(4, &rows, seed);
            assert_eq!(matching.size(), expected, "graph {encoded}");
            assert_eq!(valid_matching_size(&rows, matching.by_row()), expected);
            for (column, &row) in matching.by_column().iter().enumerate() {
                assert_eq!(
                    row,
                    matching.by_row().iter().position(|&c| c == Some(column))
                );
            }
        }
    }
}

/// The size of `matching`, asserting it pairs distinct variables through
/// row edges only.
fn valid_matching_size(rows: &IncidenceRows, matching: &[Option<usize>]) -> usize {
    let mut used = HashSet::new();
    for (eq, var) in matching
        .iter()
        .enumerate()
        .filter_map(|(eq, var)| Some((eq, (*var)?)))
    {
        assert!(rows.row(eq).contains(&var) && used.insert(var));
    }
    used.len()
}
