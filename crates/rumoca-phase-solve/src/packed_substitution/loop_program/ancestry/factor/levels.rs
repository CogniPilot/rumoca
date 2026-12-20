//! Destination-owned factor updates for arbitrary checked ancestry layouts.

use rumoca_ir_solve::{AncestryElimination, SolveBinaryOperator as B};

use super::{CHILD, pivot_row};
use crate::packed_substitution::loop_program::ancestry::{buffer, index, program, real};
use crate::packed_substitution::loop_program::{Index, IndexTable, LoopProgram, Real, Step, range};

pub(in crate::packed_substitution) fn factor_levels(
    ancestry: &AncestryElimination,
    lower: f64,
    upper: f64,
    signed_update: bool,
) -> LoopProgram {
    let layout = ancestry.layout();
    let mut stages = Vec::new();
    let mut cells = Vec::with_capacity(layout.len());
    let mut rows = Vec::with_capacity(layout.rows());
    let mut cell_rows = vec![0; layout.len()];
    for level in ancestry.levels().iter().rev() {
        let first = cells.len();
        for &row in level {
            let slots = layout.row(row).0;
            cell_rows[slots.clone()].fill(row);
            cells.extend(slots);
        }
        stages.push(parallel(
            "job",
            first..cells.len(),
            update_cells(signed_update),
        ));
        let first = rows.len();
        rows.extend(level);
        let row = Index::Local("row");
        let mut pivots = vec![index("row", Index::Local("job").lookup("level_rows"))];
        pivots.extend(pivot_row(row, CHILD, (lower, upper), Vec::new()));
        stages.push(parallel("job", first..rows.len(), pivots));
    }
    stages.push(parallel("cell", 0..layout.len(), normalize()));
    let buffers = vec![
        buffer("matrix", layout.len(), Some(0), Some(0)),
        buffer("inverse", layout.rows(), None, Some(1)),
    ];
    let mut result = program(layout, buffers, stages, Some(2));
    result.symbol_hint = "level_ancestry_factor";
    result.tables.extend([
        table("level_cells", cells),
        table("level_rows", rows),
        table("cell_rows", cell_rows),
    ]);
    result.tables.extend(contribution_tables(ancestry));
    result
}

fn contribution_tables(ancestry: &AncestryElimination) -> [IndexTable; 4] {
    let mut offsets = vec![0];
    let mut pivots = Vec::new();
    let mut coefficients = Vec::new();
    let mut sources = Vec::new();
    for row in 0..ancestry.layout().rows() {
        for entry in ancestry.contributions(row) {
            pivots.push(entry.pivot());
            coefficients.push(entry.coefficient());
            sources.push(entry.prefix().start);
        }
        offsets.push(pivots.len());
    }
    [
        table("contribution_offsets", offsets),
        table("contribution_pivots", pivots),
        table("contribution_coefficients", coefficients),
        table("contribution_sources", sources),
    ]
}

fn update_cells(signed_update: bool) -> Vec<Step> {
    let cell = Index::Local("cell");
    let row = Index::Local("row");
    let contribution = Index::Local("contribution");
    let relative = cell.clone().minus(row.clone().lookup("offsets"));
    let pivot = contribution.clone().lookup("contribution_pivots");
    let coefficient = contribution.clone().lookup("contribution_coefficients");
    let source = contribution.lookup("contribution_sources").add(relative);
    let coefficient = coefficient.read("matrix");
    let scaled = coefficient.binary(B::Multiply, pivot.read("inverse"));
    let (operator, multiplier) = if signed_update {
        (B::Add, scaled.negate())
    } else {
        (B::Subtract, scaled)
    };
    let value = Real::Local("value");
    // Each destination retains the serial descending pivot order. The raw
    // pivot row stays available until every ancestor has consumed it.
    vec![
        index("cell", Index::Local("job").lookup("level_cells")),
        index("row", cell.clone().lookup("cell_rows")),
        real("value", cell.clone().read("matrix")),
        range(
            "contribution",
            row.clone().lookup("contribution_offsets"),
            row.plus(1).lookup("contribution_offsets"),
            false,
            1,
            vec![Step::SetReal {
                name: "value",
                value: value.clone().binary(
                    operator,
                    multiplier.binary(B::Multiply, source.read("matrix")),
                ),
            }],
        ),
        cell.store("matrix", value),
    ]
}

fn normalize() -> Vec<Step> {
    let cell = Index::Local("cell");
    let row = Index::Local("row");
    let diagonal = row
        .clone()
        .plus(1)
        .lookup("offsets")
        .minus(Index::Literal(1));
    vec![
        index("row", cell.clone().lookup("cell_rows")),
        Step::IfIndexLess {
            left: cell.clone(),
            right: diagonal,
            body: vec![cell.clone().store(
                "matrix",
                cell.read("matrix").binary(B::Multiply, row.read("inverse")),
            )],
            otherwise: Vec::new(),
        },
    ]
}

fn parallel(name: &'static str, jobs: std::ops::Range<usize>, body: Vec<Step>) -> Step {
    Step::Range {
        name,
        first: Index::Literal(jobs.start),
        end: Index::Literal(jobs.end),
        stride: 1,
        reverse: false,
        independent: true,
        staged: false,
        body,
    }
}

fn table(name: &'static str, values: Vec<usize>) -> IndexTable {
    IndexTable { name, values }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::packed_substitution::{expression::Expressions, loop_program::evaluate};
    use rumoca_ir_solve::{CompactPatternLayout, SolveRealFormat};

    #[test]
    fn interleaved_branches_preserve_binary32_arithmetic_and_pivot_guards() {
        let offsets = [0, 1, 3, 5, 8, 11, 15];
        let columns = [0, 0, 1, 0, 2, 0, 1, 3, 0, 2, 4, 0, 1, 3, 5];
        let layout = CompactPatternLayout::packed_square(Box::new(offsets), Box::new(columns))
            .expect("packed layout");
        let ancestry = AncestryElimination::from_packed(layout).expect("ancestor closure");
        let (lo, hi) = (1.0e-300, 1.0e300);
        assert!(super::super::factor_separated(ancestry.layout(), lo, hi).is_none());
        let serial =
            super::super::factor(ancestry.layout(), lo, hi).in_format(SolveRealFormat::Binary32);
        let levels = factor_levels(&ancestry, lo, hi, false).in_format(SolveRealFormat::Binary32);
        let mut arena = Expressions::new(1_000_000);
        let matrix = [arena.real_inputs(0, ancestry.layout().len())];
        let expected = evaluate(&serial, &matrix, None, &mut arena).expect("serial factor");
        let actual = evaluate(&levels, &matrix, None, &mut arena).expect("disjoint level passes");
        assert_eq!(actual.outputs, expected.outputs);
        assert_eq!(actual.guards.len(), expected.guards.len());
        assert!(
            expected
                .guards
                .iter()
                .all(|guard| actual.guards.contains(guard))
        );
    }

    #[test]
    fn deferred_signed_updates_preserve_binary64_arithmetic_and_pivot_guards() {
        let offsets = [0, 1, 3, 5, 8, 11, 15];
        let columns = [0, 0, 1, 0, 2, 0, 1, 3, 0, 2, 4, 0, 1, 3, 5];
        let layout = CompactPatternLayout::packed_square(Box::new(offsets), Box::new(columns))
            .expect("packed layout");
        let ancestry = AncestryElimination::from_packed(layout).expect("ancestor closure");
        let (lo, hi) = (1.0e-300, 1.0e300);
        let serial = super::super::factor_signed(ancestry.layout(), lo, hi);
        let levels = factor_levels(&ancestry, lo, hi, true);
        let mut arena = Expressions::new(1_000_000);
        let matrix = [arena.real_inputs(0, ancestry.layout().len())];
        let expected = evaluate(&serial, &matrix, None, &mut arena).expect("signed serial factor");
        let actual = evaluate(&levels, &matrix, None, &mut arena).expect("signed level passes");
        assert_eq!(actual.outputs, expected.outputs);
        assert_eq!(actual.guards.len(), expected.guards.len());
        assert!(
            expected
                .guards
                .iter()
                .all(|guard| actual.guards.contains(guard))
        );
    }
}
