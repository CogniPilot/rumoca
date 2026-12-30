use super::*;
use rumoca_ir_solve::{PatternDerivation, PatternProvenance, StructuralPattern};

fn layout() -> Arc<CompactPatternLayout> {
    row_layout(&[vec![0, 2], vec![1], vec![0, 2]])
}

fn row_layout(rows: &[Vec<usize>]) -> Arc<CompactPatternLayout> {
    let span = rumoca_core::Span::from_offsets(
        rumoca_core::SourceId::from_source_name("block_jacobian.mo"),
        0,
        1,
    );
    let provenance =
        PatternProvenance::derived(PatternDerivation::DependencyPropagation, span).unwrap();
    let pattern =
        StructuralPattern::from_row_dependencies(rows.len(), rows.len(), rows, provenance).unwrap();
    Arc::new(CompactPatternLayout::of(&pattern))
}

#[test]
fn compact_changes_cover_first_and_last_modified_slots() {
    let rows: Vec<_> = (0..21)
        .map(|row| (0..row % 5 * 2).collect::<Vec<_>>())
        .collect();
    let owners: Vec<_> = rows
        .iter()
        .enumerate()
        .flat_map(|(row, columns)| std::iter::repeat_n(row, columns.len()))
        .collect();
    let layout = row_layout(&rows);
    let mut held = BlockJacobian::compact(&layout);
    let values = held.storage_mut();
    for slot in values.iter_mut().step_by(3) {
        *slot = f64::NAN;
    }
    let mut next = BlockJacobian::compact(&row_layout(&rows));
    next.storage_mut().copy_from_slice(values);
    assert_eq!(next.changed_rows(&held).unwrap().next(), None);
    let (_, values) = held.compact_storage().unwrap();
    let edited = |slot: usize| {
        if values[slot].is_nan() {
            f64::from_bits(values[slot].to_bits() ^ 1)
        } else {
            -0.0
        }
    };
    for (first, &start) in owners.iter().enumerate() {
        for (last, &end) in owners.iter().enumerate().skip(first) {
            let current = next.storage_mut();
            current.copy_from_slice(values);
            current[first] = edited(first);
            current[last] = edited(last);
            assert_eq!(changed_row_span(&layout, values, current), start..end + 1);
            let mut changed = next.changed_rows(&held).unwrap();
            assert_eq!(changed.next(), Some(start));
            assert_eq!(changed.next(), (start != end).then_some(end));
            assert_eq!(changed.next(), None);
        }
    }
}

#[test]
fn compact_comparison_requires_the_same_placement() {
    let matrix = BlockJacobian::compact(&layout());
    let other = row_layout(&[vec![0, 1], vec![1], vec![0, 2]]);
    assert_eq!(layout().len(), other.len());
    assert!(
        matrix
            .changed_rows(&BlockJacobian::compact(&other))
            .is_none()
    );
    assert!(matrix.changed_rows(&BlockJacobian::zeros(3, 3)).is_none());
}

#[test]
fn compact_storage_reads_and_multiplies_as_its_dense_form() {
    let mut compact = BlockJacobian::compact(&layout());
    assert_eq!(
        compact.storage_mut().len(),
        5,
        "one value per pattern entry"
    );
    for (row, column, value) in [
        (0, 0, 2.0),
        (0, 2, -1.0),
        (1, 1, 3.0),
        (2, 0, 0.5),
        (2, 2, 4.0),
    ] {
        compact[(row, column)] = value;
    }
    let dense = compact.as_dense().into_owned();
    let reference = BlockJacobian::dense(dense.clone());
    for row in 0..3 {
        for column in 0..3 {
            assert_eq!(compact[(row, column)], reference[(row, column)]);
        }
    }
    assert_eq!(
        compact[(1, 0)],
        0.0,
        "an entry outside the pattern reads zero"
    );
    let vector = vec![1.0, -2.0, 0.25];
    assert_eq!(compact.mul_vector(&vector), dense.mul_vector(&vector));
    compact.clear();
    assert!(compact.storage_mut().iter().all(|&value| value == 0.0));
    assert!(compact.is_stored_in(&layout()));
    assert!(!reference.is_stored_in(&layout()));
}

#[test]
#[should_panic(expected = "pattern entries")]
fn a_compact_write_outside_the_pattern_is_a_construction_defect() {
    let mut compact = BlockJacobian::compact(&layout());
    compact[(1, 0)] = 1.0;
}
