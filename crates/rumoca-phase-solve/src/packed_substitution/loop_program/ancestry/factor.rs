use rumoca_ir_solve::{CompactPatternLayout, SolveBinaryOperator as B, SolveCompareOperator as C};

use super::{buffer, index, program, real};
use crate::packed_substitution::loop_program::{
    Index, IndexTable, LoopProgram, Predicate, Real, Step, independent_range, range,
};

mod levels;
mod separated;
mod signed;
mod tile;

pub(in crate::packed_substitution) use levels::factor_levels;
pub(in crate::packed_substitution) use separated::factor_separated;
pub(in crate::packed_substitution) use signed::factor_signed;

pub(in crate::packed_substitution) fn factor(
    layout: &CompactPatternLayout,
    lower: f64,
    upper: f64,
) -> LoopProgram {
    let bounds = (lower, upper);
    let (last, first) = pivot_blocks(layout);
    let block = Index::Local("block");
    let row = Index::Local("row");
    let parent = Index::Local("parent");
    let mut body = vec![
        index("row", block.clone().lookup("last_rows")),
        index("parent", block.lookup("first_rows")),
    ];
    body.extend(pivot_row(row.clone(), CHILD, bounds, Vec::new()));
    body.push(Step::IfIndexLess {
        left: parent.clone(),
        right: row,
        body: paired(parent, bounds),
        otherwise: tile::update_ancestors(CHILD, CHILD.diagonal(), None),
    });
    let mut result = program(
        layout,
        vec![
            buffer("matrix", layout.len(), Some(0), Some(0)),
            buffer("inverse", layout.rows(), None, Some(1)),
        ],
        vec![range(
            "block",
            Index::Literal(0),
            Index::Literal(last.len()),
            false,
            1,
            body,
        )],
        Some(2),
    );
    result.symbol_hint = "ancestry_factor";
    let targets = (0..layout.rows())
        .flat_map(|row| layout.row(row).1)
        .map(|&column| layout.row(column).0.start)
        .collect();
    result.tables[1] = IndexTable {
        name: "targets",
        values: targets,
    };
    result.tables.extend([
        IndexTable {
            name: "last_rows",
            values: last,
        },
        IndexTable {
            name: "first_rows",
            values: first,
        },
    ]);
    result
}

fn pivot_blocks(layout: &CompactPatternLayout) -> (Vec<usize>, Vec<usize>) {
    let mut last = Vec::new();
    let mut first = Vec::new();
    let mut remaining = layout.rows();
    while remaining > 0 {
        let row = remaining - 1;
        let (_, columns) = layout.row(row);
        remaining = match columns {
            [.., parent, _] if parent.checked_add(1) == Some(row) => *parent,
            _ => row,
        };
        last.push(row);
        first.push(remaining);
    }
    (last, first)
}

fn paired(parent: Index, bounds: (f64, f64)) -> Vec<Step> {
    let coupling = Index::Local("coupling");
    let mut steps = vec![index("coupling", CHILD.diagonal().minus(Index::Literal(1)))];
    steps.extend(update(CHILD, coupling.clone(), None));
    steps.extend(pivot_row(
        parent,
        PARENT,
        bounds,
        tile::update_ancestors(CHILD, coupling.clone(), None),
    ));
    steps.extend(tile::update_ancestors(CHILD, coupling, Some(PARENT)));
    steps
}

#[derive(Clone, Copy)]
struct Row {
    first: &'static str,
    diagonal: &'static str,
    pivot: &'static str,
    scale: &'static str,
}

impl Row {
    fn first(self) -> Index {
        Index::Local(self.first)
    }
    fn diagonal(self) -> Index {
        Index::Local(self.diagonal)
    }
    fn scale(self) -> Real {
        Real::Local(self.scale)
    }
}

const CHILD: Row = Row {
    first: "first",
    diagonal: "diagonal",
    pivot: "pivot",
    scale: "scale",
};
const PARENT: Row = Row {
    first: "parent_first",
    diagonal: "parent_diagonal",
    pivot: "parent_pivot",
    scale: "parent_scale",
};

fn pivot_row(row: Index, name: Row, (lower, upper): (f64, f64), rejected: Vec<Step>) -> Vec<Step> {
    let pivot = Real::Local(name.pivot);
    vec![
        index(name.first, row.clone().lookup("offsets")),
        index(
            name.diagonal,
            row.clone()
                .plus(1)
                .lookup("offsets")
                .minus(Index::Literal(1)),
        ),
        real(name.pivot, name.diagonal().read("matrix")),
        Step::Require {
            test: Predicate::And(
                Box::new(pivot.clone().compare(C::Greater, Real::Literal(lower))),
                Box::new(pivot.clone().compare(C::Less, Real::Literal(upper))),
            ),
            rejected,
        },
        real(name.scale, Real::Literal(1.0).binary(B::Divide, pivot)),
        row.store("inverse", name.scale()),
    ]
}

fn update(row: Row, entry: Index, paired: Option<Row>) -> Vec<Step> {
    let target = Index::Local("target");
    let length = Index::Local("length");
    let lane = Index::Local("lane");
    let destination = target.clone().add(lane.clone());
    let multiplier = Real::Local("multiplier");
    let mut steps = vec![
        index("target", entry.clone().lookup("targets")),
        index("length", entry.clone().minus(row.first()).plus(1)),
        real(
            "multiplier",
            entry
                .clone()
                .read("matrix")
                .binary(B::Multiply, row.scale()),
        ),
    ];
    let mut value = subtract_product(
        destination.clone().read("matrix"),
        row,
        lane.clone(),
        multiplier.clone(),
    );
    let mut publish = vec![entry.store("matrix", multiplier)];
    if let Some(parent) = paired {
        let parent_entry = Index::Local("parent_entry");
        let parent_multiplier = Real::Local("parent_multiplier");
        steps.push(index(
            "parent_entry",
            parent.first().add(length.clone().minus(Index::Literal(1))),
        ));
        steps.push(real(
            "parent_multiplier",
            parent_entry
                .clone()
                .read("matrix")
                .binary(B::Multiply, parent.scale()),
        ));
        value = subtract_product(value, parent, lane, parent_multiplier.clone());
        publish.push(parent_entry.store("matrix", parent_multiplier));
    }
    // The checked ancestry layout puts every destination in an earlier,
    // disjoint row. Each lane writes a different cell of that row.
    steps.push(independent_range(
        "lane",
        length,
        vec![destination.store("matrix", value)],
    ));
    steps.extend(publish);
    steps
}

fn subtract_product(value: Real, row: Row, lane: Index, multiplier: Real) -> Real {
    value.binary(
        B::Subtract,
        multiplier.binary(B::Multiply, row.first().add(lane).read("matrix")),
    )
}
