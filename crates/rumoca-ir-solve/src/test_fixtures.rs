use rumoca_core::{SourceId, Span};

use crate::{PatternDerivation, PatternProvenance, StructuralPattern};

pub(crate) fn fixture_pattern(rows: usize, columns: usize, diagonal: bool) -> StructuralPattern {
    let dependencies = (0..rows)
        .map(|row| {
            if diagonal {
                (row < columns).then_some(row).into_iter().collect()
            } else {
                (0..columns).collect()
            }
        })
        .collect::<Vec<_>>();
    let provenance = PatternProvenance::derived(
        PatternDerivation::TensorOperand,
        Span::from_offsets(
            SourceId::from_source_name("solve_ir_pattern_fixture.mo"),
            0,
            1,
        ),
    )
    .expect("fixture provenance");
    StructuralPattern::from_row_dependencies(rows, columns, &dependencies, provenance)
        .expect("fixture pattern")
}
