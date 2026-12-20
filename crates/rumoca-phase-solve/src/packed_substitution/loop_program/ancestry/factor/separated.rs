//! The ancestry elimination split at its branching rows.
//!
//! Rows that branch, and all their ancestors, form the separator. Every other
//! row belongs to one chain hanging from it, and a chain's passes write only
//! its own rows. Its updates of separator cells are products staged in
//! `staged`. The chains run as passes of one independent range. Each
//! separator cell then subtracts its staged products in the serial row order,
//! and the separator rows finish serially. Every cell sees the same operations
//! on the same operands in the same order as the serial factor.

use rumoca_ir_solve::{CompactPatternLayout, SolveBinaryOperator as B};

use super::{CHILD, pivot_row, update};
use crate::packed_substitution::loop_program::ancestry::{buffer, index, program, real};
use crate::packed_substitution::loop_program::{
    Index, IndexTable, LoopProgram, Real, Step, independent_range, range,
};

/// The split, or `None` when the layout has no two chains to run apart.
struct Split {
    /// The separator is rows `0..separator`.
    separator: usize,
    /// Chain rows in descending order, chains in descending order.
    chain_rows: Vec<usize>,
    chain_starts: Vec<usize>,
}

impl Split {
    fn of(layout: &CompactPatternLayout) -> Option<Self> {
        let rows = layout.rows();
        let parent = |row: usize| match layout.row(row).1 {
            [.., parent, _] => Some(*parent),
            _ => None,
        };
        let mut children = vec![0usize; rows];
        for row in 0..rows {
            if let Some(parent) = parent(row) {
                *children.get_mut(parent)? += 1;
            }
        }
        let mut inside = vec![false; rows];
        for row in (0..rows).filter(|&row| children[row] >= 2) {
            let mut next = Some(row);
            while let Some(row) = next {
                inside[row] = true;
                next = parent(row);
            }
        }
        let separator = inside.iter().take_while(|&&inside| inside).count();
        if separator == 0 || inside[separator..].iter().any(|&inside| inside) {
            return None;
        }
        // Outside the separator no row branches, so each chain is the
        // descending run of rows down to the one whose parent separates.
        let mut chain_rows = Vec::new();
        let mut chain_starts = vec![0];
        for row in (separator..rows).rev() {
            chain_rows.push(row);
            if parent(row).is_none_or(|parent| parent < separator) {
                chain_starts.push(chain_rows.len());
            } else if parent(row) != Some(row - 1) {
                return None;
            }
        }
        (chain_starts.len() > 2).then_some(Self {
            separator,
            chain_rows,
            chain_starts,
        })
    }
}

/// The staged products of the separator cells, in the order each cell
/// subtracts them.
struct Staging {
    /// Per matrix entry of a chain row with a separator column: its first slot.
    slots: Vec<usize>,
    /// Per chain row: how many of its entries have a separator column.
    separated: Vec<usize>,
    cell_starts: Vec<usize>,
    cell_slots: Vec<usize>,
    cell_rows: Vec<usize>,
    length: usize,
}

impl Staging {
    fn of(layout: &CompactPatternLayout, split: &Split) -> Self {
        let cells = layout.row(split.separator - 1).0.end;
        let mut slots = vec![0; layout.len()];
        let mut separated = vec![0; layout.rows()];
        let mut by_cell = vec![Vec::new(); cells];
        let mut length = 0;
        for &row in &split.chain_rows {
            let (entries, columns) = layout.row(row);
            let leading = columns
                .iter()
                .take_while(|&&column| column < split.separator);
            for (position, &column) in leading.enumerate() {
                separated[row] += 1;
                slots[entries.start + position] = length;
                let target = layout.row(column).0.start;
                // Lane `k` of this entry stages the product for cell
                // `target + k` of the separator row `column`.
                let staged = (0..=position).map(|lane| (target + lane, (row, length + lane)));
                staged.for_each(|(cell, slot)| by_cell[cell].push(slot));
                length += position + 1;
            }
        }
        let mut cell_starts = vec![0];
        let mut cell_slots = Vec::new();
        let mut cell_rows = Vec::new();
        for mut staged in by_cell {
            staged.sort_by_key(|&(row, _)| std::cmp::Reverse(row));
            cell_rows.extend(staged.iter().map(|&(row, _)| row));
            cell_slots.extend(staged.iter().map(|&(_, slot)| slot));
            cell_starts.push(cell_slots.len());
        }
        Self {
            slots,
            separated,
            cell_starts,
            cell_slots,
            cell_rows,
            length,
        }
    }
}

pub(in crate::packed_substitution) fn factor_separated(
    layout: &CompactPatternLayout,
    lower: f64,
    upper: f64,
) -> Option<LoopProgram> {
    let split = Split::of(layout)?;
    let staging = Staging::of(layout, &split);
    let bounds = (lower, upper);
    let cells = staging.cell_starts.len() - 1;
    let chains = split.chain_starts.len() - 1;
    let body = vec![
        independent_range(
            "chain",
            Index::Literal(chains),
            vec![range(
                "position",
                Index::Local("chain").lookup("chain_starts"),
                Index::Local("chain").plus(1).lookup("chain_starts"),
                false,
                1,
                chain_pass(bounds, cells),
            )],
        ),
        independent_range("cell", Index::Literal(cells), apply_staged(None)),
        range(
            "row",
            Index::Literal(0),
            Index::Literal(split.separator),
            true,
            1,
            separator_pass(bounds),
        ),
    ];
    let mut result = program(
        layout,
        vec![
            buffer("matrix", layout.len(), Some(0), Some(0)),
            buffer("inverse", layout.rows(), None, Some(1)),
            buffer("staged", staging.length.max(1), None, None),
        ],
        body,
        Some(2),
    );
    result.symbol_hint = "separated_ancestry_factor";
    let targets = (0..layout.rows())
        .flat_map(|row| layout.row(row).1)
        .map(|&column| layout.row(column).0.start)
        .collect();
    result.tables[1] = IndexTable {
        name: "targets",
        values: targets,
    };
    result.tables.extend([
        table("chain_rows", split.chain_rows),
        table("chain_starts", split.chain_starts),
        table("separated", staging.separated),
        table("slots", staging.slots),
        table("cell_starts", staging.cell_starts),
        table("cell_slots", staging.cell_slots),
        table("cell_rows", staging.cell_rows),
    ]);
    Some(result)
}

fn table(name: &'static str, values: Vec<usize>) -> IndexTable {
    IndexTable { name, values }
}

/// One chain row: its own rows update in place, separator cells are staged.
/// A failed pivot first applies what the earlier rows staged, which leaves
/// the matrix as the serial factor leaves it at that row.
fn chain_pass(bounds: (f64, f64), cells: usize) -> Vec<Step> {
    let row = Index::Local("row");
    let split = Index::Local("split");
    let entry = Index::Local("entry");
    let mut steps = vec![index("row", Index::Local("position").lookup("chain_rows"))];
    steps.extend(pivot_row(
        row.clone(),
        CHILD,
        bounds,
        vec![range(
            "cell",
            Index::Literal(0),
            Index::Literal(cells),
            false,
            1,
            apply_staged(Some(row.clone())),
        )],
    ));
    steps.extend([
        index("split", CHILD.first().add(row.lookup("separated"))),
        range(
            "entry",
            split.clone(),
            CHILD.diagonal(),
            true,
            1,
            update(CHILD, entry.clone(), None),
        ),
        range("entry", CHILD.first(), split, true, 1, stage(entry)),
    ]);
    steps
}

fn stage(entry: Index) -> Vec<Step> {
    let slot = Index::Local("slot");
    let lane = Index::Local("lane");
    let multiplier = Real::Local("multiplier");
    vec![
        index("slot", entry.clone().lookup("slots")),
        real(
            "multiplier",
            entry
                .clone()
                .read("matrix")
                .binary(B::Multiply, CHILD.scale()),
        ),
        independent_range(
            "lane",
            entry.clone().minus(CHILD.first()).plus(1),
            vec![
                slot.add(lane.clone()).store(
                    "staged",
                    multiplier
                        .clone()
                        .binary(B::Multiply, CHILD.first().add(lane).read("matrix")),
                ),
            ],
        ),
        entry.store("matrix", multiplier),
    ]
}

/// Subtract each staged product of a separator cell in serial row order;
/// with `below`, only the products of rows above it.
fn apply_staged(below: Option<Index>) -> Vec<Step> {
    let cell = Index::Local("cell");
    let staged = Index::Local("staged_entry");
    let subtract = cell.clone().store(
        "matrix",
        cell.clone().read("matrix").binary(
            B::Subtract,
            staged.clone().lookup("cell_slots").read("staged"),
        ),
    );
    let body = match below {
        Some(row) => vec![Step::IfIndexLess {
            left: row,
            right: staged.lookup("cell_rows"),
            body: vec![subtract],
            otherwise: Vec::new(),
        }],
        None => vec![subtract],
    };
    vec![range(
        "staged_entry",
        cell.clone().lookup("cell_starts"),
        cell.plus(1).lookup("cell_starts"),
        false,
        1,
        body,
    )]
}

fn separator_pass(bounds: (f64, f64)) -> Vec<Step> {
    let row = Index::Local("row");
    let mut steps = pivot_row(row, CHILD, bounds, Vec::new());
    steps.push(range(
        "entry",
        CHILD.first(),
        CHILD.diagonal(),
        true,
        1,
        update(CHILD, Index::Local("entry"), None),
    ));
    steps
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::packed_substitution::expression::Expressions;
    use crate::packed_substitution::loop_program::evaluate;

    /// Rows 0 and 1 are the separator; rows 2-3 and 4-5 are two chains.
    fn two_chains() -> CompactPatternLayout {
        let rows: [&[usize]; 6] = [
            &[0],
            &[0, 1],
            &[0, 1, 2],
            &[0, 1, 2, 3],
            &[0, 1, 4],
            &[0, 1, 4, 5],
        ];
        let mut offsets = vec![0];
        let mut columns = Vec::new();
        for row in rows {
            columns.extend_from_slice(row);
            offsets.push(columns.len());
        }
        CompactPatternLayout::packed_square(offsets.into(), columns.into()).unwrap()
    }

    #[test]
    fn the_split_runs_chains_in_descending_row_order() {
        let split = Split::of(&two_chains()).unwrap();
        assert_eq!(split.separator, 2);
        assert_eq!(split.chain_rows, [5, 4, 3, 2]);
        assert_eq!(split.chain_starts, [0, 2, 4]);
    }

    #[test]
    fn the_separated_factor_matches_the_serial_factor_in_every_outcome() {
        let layout = two_chains();
        let serial = super::super::factor(&layout, 1.0e-300, 1.0e300);
        let separated = factor_separated(&layout, 1.0e-300, 1.0e300).unwrap();
        let mut arena = Expressions::new(1_000_000);
        let matrix = arena.real_inputs(0, layout.len());
        for failure in (0..layout.rows()).map(Some).chain([None]) {
            let inputs = std::slice::from_ref(&matrix);
            let expected = evaluate(&serial, inputs, failure, &mut arena).unwrap();
            let actual = evaluate(&separated, inputs, failure, &mut arena).unwrap();
            assert_eq!(actual.outputs, expected.outputs, "failure {failure:?}");
            assert_eq!(actual.guards, expected.guards, "failure {failure:?}");
        }
    }

    #[test]
    fn a_single_chain_has_nothing_to_separate() {
        let rows: [&[usize]; 3] = [&[0], &[0, 1], &[0, 1, 2]];
        let mut offsets = vec![0];
        let mut columns = Vec::new();
        for row in rows {
            columns.extend_from_slice(row);
            offsets.push(columns.len());
        }
        let layout = CompactPatternLayout::packed_square(offsets.into(), columns.into()).unwrap();
        assert!(factor_separated(&layout, 1.0e-300, 1.0e300).is_none());
    }
}
