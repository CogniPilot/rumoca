use super::*;
use crate::{PatternDerivation, PatternProvenance};
use rumoca_core::{SourceId, Span};

fn pattern(rows: &[&[usize]]) -> StructuralPattern {
    let span = Span::from_offsets(SourceId::from_source_name("elimination.mo"), 0, 1);
    let provenance =
        PatternProvenance::derived(PatternDerivation::DependencyPropagation, span).unwrap();
    let rows = rows
        .iter()
        .map(|columns| columns.to_vec())
        .collect::<Vec<_>>();
    StructuralPattern::from_row_dependencies(rows.len(), rows.len(), &rows, provenance).unwrap()
}

#[test]
fn admits_interleaved_branches_and_disconnected_roots() {
    let pattern = pattern(&[
        &[0],
        &[0, 1],
        &[0, 2],
        &[3],
        &[0, 1, 4],
        &[0, 2, 5],
        &[3, 6],
    ]);
    let plan = AncestryElimination::of(&pattern).unwrap();
    assert_eq!(plan.levels(), &[vec![0, 3], vec![1, 2, 6], vec![4, 5]]);
    let contributions = plan.contributions(0);
    assert_eq!(
        contributions
            .iter()
            .map(EliminationContribution::pivot)
            .collect::<Vec<_>>(),
        [5, 4, 2, 1]
    );
    let branch = &plan.contributions(1)[0];
    assert_eq!(branch.pivot(), 4);
    assert_eq!(branch.prefix(), 6..8);
    assert_eq!(branch.coefficient(), 7);
    let stages = plan.forward_chains();
    assert_eq!(stages.len(), 2);
    assert_eq!(stages[0][0].parent(), None);
    assert_eq!(stages[0][0].rows(), &[0]);
    assert_eq!(stages[0][1].parent(), None);
    assert_eq!(stages[0][1].rows(), &[3, 6]);
    assert_eq!(stages[1][0].parent(), Some(0));
    assert_eq!(stages[1][0].rows(), &[1, 4]);
    assert_eq!(stages[1][1].parent(), Some(0));
    assert_eq!(stages[1][1].rows(), &[2, 5]);
}

#[test]
fn chain_stages_preserve_all_forward_dependencies_at_nested_forks() {
    let pattern = pattern(&[
        &[0],
        &[0, 1],
        &[0, 1, 2],
        &[0, 1, 3],
        &[0, 1, 3, 4],
        &[0, 1, 2, 5],
        &[0, 1, 3, 6],
        &[0, 1, 3, 6, 7],
    ]);
    let plan = AncestryElimination::of(&pattern).unwrap();
    let stages = plan.forward_chains();
    assert_eq!(stages.len(), 3);
    let mut completed = vec![false; plan.layout().rows()];
    for stage in stages {
        let mut written = Vec::new();
        for chain in stage {
            assert!(chain.parent().is_none_or(|parent| completed[parent]));
            for (position, &row) in chain.rows().iter().enumerate() {
                let columns = plan.layout().row(row).1;
                assert!(!completed[row] && !written.contains(&row));
                let prior = &chain.rows()[..position];
                let available = |a: &usize| completed[*a] || prior.contains(a);
                assert!(columns[..columns.len() - 1].iter().all(available));
                written.push(row);
            }
        }
        for row in written {
            completed[row] = true;
        }
    }
    assert!(completed.into_iter().all(|row| row));
}

#[test]
fn root_fronts_preserve_descendant_order_and_disjoint_destinations() {
    let pattern = pattern(&[
        &[0],
        &[1],
        &[0, 2],
        &[0, 2, 3],
        &[1, 4],
        &[0, 2, 5],
        &[0, 2, 3, 6],
        &[1, 4, 7],
    ]);
    let plan = AncestryElimination::of(&pattern).unwrap();
    let fronts = plan.root_fronts();
    assert_eq!(fronts.len(), 2);
    assert_eq!(fronts[0].rows(), &[0, 2]);
    assert_eq!(
        fronts[0].matrix_cells().collect::<Vec<_>>(),
        [((0, 0), 0), ((2, 0), 2), ((2, 2), 3)]
    );
    assert_eq!(fronts[0].descendant_pivots().collect::<Vec<_>>(), [6, 5, 3]);
    assert_eq!(fronts[1].rows(), &[1, 4, 7]);
    assert_eq!(
        fronts[1].matrix_cells().collect::<Vec<_>>(),
        [
            ((1, 1), 1),
            ((4, 1), 7),
            ((4, 4), 8),
            ((7, 1), 16),
            ((7, 4), 17),
            ((7, 7), 18),
        ]
    );
    assert_eq!(fronts[1].descendant_pivots().count(), 0);
    for front in &fronts {
        let pivots = front.descendant_pivots().collect::<Vec<_>>();
        for &row in front.rows() {
            let outside_front = plan
                .contributions(row)
                .iter()
                .map(EliminationContribution::pivot)
                .filter(|pivot| !front.rows().contains(pivot))
                .collect::<Vec<_>>();
            assert_eq!(outside_front, pivots);
        }
    }
}

#[test]
fn refuses_to_schedule_patterns_with_fill_or_missing_diagonals() {
    let fill = pattern(&[&[0], &[1], &[0, 1, 2]]);
    let missing_diagonal = pattern(&[&[0], &[0]]);
    let upper_entry = pattern(&[&[0], &[1, 2], &[2]]);
    let skipped_ancestor = pattern(&[&[0], &[0, 1], &[1, 2]]);
    let dense = StructuralPattern::full(1 << 20, 1 << 20, fill.provenance()).unwrap();
    for layout in [
        &fill,
        &missing_diagonal,
        &upper_entry,
        &skipped_ancestor,
        &dense,
    ] {
        assert!(AncestryElimination::of(layout).is_none());
    }
}

#[test]
fn rank_updates_keep_tensor_rows_inside_their_original_ancestry() {
    let mass = pattern(&[&[0], &[0, 1], &[0, 2], &[0, 1, 3], &[0, 2, 4]]);
    let plan = AncestryElimination::of(&mass).unwrap();
    let jacobian = StructuralPattern::from_row_dependencies(
        4,
        5,
        &[vec![0, 3], vec![2, 4], vec![], vec![0, 1, 3]],
        mass.provenance(),
    )
    .unwrap();
    let updates = plan.rank_updates(&jacobian).unwrap();
    assert!(std::ptr::eq(updates.jacobian(), &jacobian));
    assert!(std::ptr::eq(updates.lower_layout(), plan.layout()));
    assert_eq!(updates.ancestry_prefix(0), Some(&[0, 1, 3][..]));
    assert_eq!(updates.ancestry_prefix(1), Some(&[0, 2, 4][..]));
    assert_eq!(updates.ancestry_prefix(2), Some(&[][..]));
    assert_eq!(updates.ancestry_prefix(4), None);
    assert_eq!(
        updates.contributing_rows(3, 0).unwrap().collect::<Vec<_>>(),
        [0, 3]
    );
    assert_eq!(updates.contributing_rows(4, 0).unwrap().next(), None);
    assert!(updates.contributing_rows(4, 1).is_none());
    assert!(updates.contributing_rows(5, 0).is_none());

    for row in 0..jacobian.rows() as usize {
        let mut support = Vec::new();
        jacobian.visit_row_columns(row, &mut |column| support.push(column));
        for (position, &coordinate) in support.iter().enumerate() {
            for &earlier in &support[..=position] {
                assert!(updates.lower_layout().slot(coordinate, earlier).is_some());
            }
        }
    }

    let crosses_fork =
        StructuralPattern::from_row_dependencies(1, 5, &[vec![1, 4]], mass.provenance()).unwrap();
    assert!(plan.rank_updates(&crosses_fork).is_none());
    assert!(plan.rank_updates(&pattern(&[&[0]])).is_none());
}

fn descending_factor(plan: &AncestryElimination, source: &[f64]) -> Vec<f64> {
    let layout = plan.layout();
    let mut values = source.to_vec();
    for pivot in (0..layout.rows()).rev() {
        let (slots, columns) = layout.row(pivot);
        let diagonal = slots.end - 1;
        let inverse = 1.0 / values[diagonal];
        for (&row, coefficient) in columns[..columns.len() - 1]
            .iter()
            .zip(slots.start..diagonal)
            .rev()
        {
            let strength = -values[coefficient] * inverse;
            for (target, source) in layout.row(row).0.zip(slots.clone()) {
                values[target] += strength * values[source];
            }
        }
        for value in &mut values[slots.start..diagonal] {
            *value *= inverse;
        }
    }
    values
}

fn row_owned_factor(plan: &AncestryElimination, source: &[f64]) -> Vec<f64> {
    let layout = plan.layout();
    let mut unnormalized = source.to_vec();
    let mut result = source.to_vec();
    let mut inverse = vec![0.0; layout.rows()];
    for &row in plan.levels().iter().rev().flatten() {
        let (slots, _) = layout.row(row);
        for update in plan.contributions(row) {
            let strength = -unnormalized[update.coefficient()] * inverse[update.pivot()];
            for (target, source) in slots.clone().zip(update.prefix()) {
                unnormalized[target] += strength * unnormalized[source];
            }
        }
        let diagonal = slots.end - 1;
        inverse[row] = 1.0 / unnormalized[diagonal];
        result[diagonal] = unnormalized[diagonal];
        for slot in slots.start..diagonal {
            result[slot] = unnormalized[slot] * inverse[row];
        }
    }
    result
}

#[test]
fn row_ownership_preserves_every_destination_rows_arithmetic_order() {
    let pattern = pattern(&[
        &[0],
        &[0, 1],
        &[0, 2],
        &[0, 1, 3],
        &[0, 2, 4],
        &[0, 1, 3, 5],
    ]);
    let plan = AncestryElimination::of(&pattern).unwrap();
    let layout = plan.layout();
    for seed in 0..64 {
        let mut source = vec![0.0; layout.len()];
        for row in 0..layout.rows() {
            let (slots, _) = layout.row(row);
            for (offset, value) in source[slots.start..slots.end - 1].iter_mut().enumerate() {
                let slot = slots.start + offset;
                *value = (((31 * slot + 13 * seed) % 127) as f64 - 58.0) / 256.0;
            }
            source[slots.end - 1] = 2.0 + row as f64;
        }
        let exact = descending_factor(&plan, &source);
        let scheduled = row_owned_factor(&plan, &source);
        assert!(
            exact
                .iter()
                .zip(scheduled)
                .all(|(a, b)| a.to_bits() == b.to_bits())
        );
    }
}
