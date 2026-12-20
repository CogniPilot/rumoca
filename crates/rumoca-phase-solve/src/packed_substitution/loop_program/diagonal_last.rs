//! The ordered schedule for a packed substitution with the diagonal last.

use rumoca_ir_solve::{CompactPatternLayout, SolveBinaryOperator as B, SolveCompareOperator as C};

use super::{Buffer, Index, LoopProgram, Real, Step};

pub(in crate::packed_substitution) fn substitute_diagonal_last(
    layout: &CompactPatternLayout,
) -> LoopProgram {
    let rows = layout.rows();
    let xs = (0..rows).map(Index::Literal);
    let mut body = (0..rows)
        .rev()
        .filter_map(|row| descending(layout, row))
        .collect::<Vec<_>>();
    body.extend(xs.clone().map(|index| {
        index.clone().store(
            "x",
            index
                .clone()
                .read("x")
                .binary(B::Multiply, index.read("inverse")),
        )
    }));
    body.extend((0..rows).filter_map(|row| ascending(layout, row)));
    LoopProgram {
        symbol_hint: "substitution",
        real_format: rumoca_ir_solve::SolveRealFormat::Binary64,
        direct_result: false,
        tables: Vec::new(),
        buffers: vec![
            buffer("factor", layout.len(), 0, None),
            buffer("inverse", rows, 3, None),
            buffer("x", rows, 4, Some(0)),
        ],
        body,
        status_output: None,
        tile: Vec::new(),
    }
}

fn buffer(name: &'static str, length: usize, input: usize, output: Option<usize>) -> Buffer {
    Buffer {
        name,
        length,
        input: Some(input),
        output,
    }
}

fn off_diagonal(layout: &CompactPatternLayout, row: usize) -> impl Iterator<Item = (Index, Index)> {
    let (entries, columns) = layout.row(row);
    entries
        .zip(columns.iter().copied())
        .take(columns.len() - 1)
        .map(|(entry, column)| (Index::Literal(entry), Index::Literal(column)))
}

fn descending(layout: &CompactPatternLayout, row: usize) -> Option<Step> {
    let pivot = Index::Literal(row).read("x");
    let body: Vec<_> = off_diagonal(layout, row)
        .map(|(entry, column)| {
            let delta = entry.read("factor").binary(B::Multiply, pivot.clone());
            update(column, delta)
        })
        .collect();
    (!body.is_empty()).then(|| Step::If {
        test: pivot.compare(C::NotEqual, Real::Literal(0.0)),
        body,
    })
}

fn ascending(layout: &CompactPatternLayout, row: usize) -> Option<Step> {
    let destination = Index::Literal(row);
    let terms: Vec<_> = off_diagonal(layout, row)
        .map(|(entry, column)| entry.read("factor").binary(B::Multiply, column.read("x")))
        .collect();
    match terms.as_slice() {
        [] => None,
        [a] => Some(update(destination, a.clone())),
        [a, b] => Some(update(destination, a.clone().binary(B::Add, b.clone()))),
        _ => Some(Step::Scope {
            body: grouped_update(destination, &terms),
        }),
    }
}

fn grouped_update(destination: Index, terms: &[Real]) -> Vec<Step> {
    let lanes = ["lane0", "lane1", "lane2", "lane3"];
    let mut groups = terms.chunks_exact(lanes.len());
    let first = groups.next();
    let mut body: Vec<_> = lanes
        .iter()
        .enumerate()
        .map(|(lane, &name)| Step::LetReal {
            name,
            value: first.map_or(Real::Literal(0.0), |group| group[lane].clone()),
        })
        .collect();
    for group in groups.by_ref() {
        body.extend(
            lanes
                .into_iter()
                .zip(group)
                .map(|(name, term)| Step::SetReal {
                    name,
                    value: Real::Local(name).binary(B::Add, term.clone()),
                }),
        );
    }
    let pair = |a, b| Real::Local(lanes[a]).binary(B::Add, Real::Local(lanes[b]));
    let total = pair(0, 2).binary(B::Add, pair(1, 3));
    body.push(Step::LetReal {
        name: "total",
        value: total,
    });
    body.extend(groups.remainder().iter().map(|term| Step::SetReal {
        name: "total",
        value: Real::Local("total").binary(B::Add, term.clone()),
    }));
    body.push(update(destination, Real::Local("total")));
    body
}

fn update(index: Index, delta: Real) -> Step {
    index
        .clone()
        .store("x", index.read("x").binary(B::Subtract, delta))
}
