use rumoca_ir_solve::{CompactPatternLayout, SolveBinaryOperator as B, SolveCompareOperator as C};

use super::{Buffer, Index, IndexTable, LoopProgram, Real, Step, independent_range, range};

mod factor;
pub(in crate::packed_substitution) use factor::{
    factor, factor_levels, factor_separated, factor_signed,
};

pub(in crate::packed_substitution) fn substitute(layout: &CompactPatternLayout) -> LoopProgram {
    let rows = layout.rows();
    let row = Index::Local("row");
    let descending = descending(row.clone());
    let diagonal = vec![
        row.clone().store(
            "x",
            row.clone()
                .read("x")
                .binary(B::Multiply, row.read("inverse")),
        ),
    ];
    let mut plan = program(
        layout,
        vec![
            buffer("factor", layout.len(), Some(0), None),
            buffer("inverse", rows, Some(2), None),
            buffer("x", rows, Some(1), Some(0)),
        ],
        vec![
            rows_range(rows, true, descending),
            rows_range(rows, false, diagonal),
            rows_range(rows, false, ascending()),
        ],
        None,
    );
    plan.tables.push(IndexTable {
        name: "prefix_lengths",
        values: (0..rows)
            .map(|row| {
                let (_, columns) = layout.row(row);
                columns[..columns.len() - 1]
                    .iter()
                    .enumerate()
                    .take_while(|&(index, &column)| column == columns[0] + index)
                    .count()
            })
            .collect(),
    });
    plan
}

fn descending(row: Index) -> Vec<Step> {
    let first = Index::Local("first");
    let prefix = Index::Local("prefix");
    let end = Index::Local("diagonal");
    let lane = Index::Local("lane");
    let entry = Index::Local("entry");
    let value = Real::Local("value");
    let contiguous_column = Index::Local("first_column").add(lane.clone());
    let contiguous_entry = first.clone().add(lane);
    let scattered_column = entry.clone().lookup("columns");
    vec![
        real("value", row.clone().read("x")),
        Step::If {
            test: value.compare(C::NotEqual, Real::Literal(0.0)),
            body: start_row(
                row.clone(),
                vec![
                    index("prefix", row.lookup("prefix_lengths")),
                    index("first_column", first.clone().lookup("columns")),
                    independent_range(
                        "lane",
                        prefix.clone(),
                        vec![subtract(contiguous_entry, contiguous_column)],
                    ),
                    range(
                        "entry",
                        first.add(prefix),
                        end,
                        false,
                        1,
                        vec![subtract(entry, scattered_column)],
                    ),
                ],
            ),
        },
    ]
}

fn subtract(entry: Index, column: Index) -> Step {
    let value = Real::Local("value");
    column.clone().store(
        "x",
        column
            .read("x")
            .binary(B::Subtract, entry.read("factor").binary(B::Multiply, value)),
    )
}

fn ascending() -> Vec<Step> {
    let row = Index::Local("row");
    let first = Index::Local("first");
    let end = Index::Local("diagonal");
    let group_end = Index::Local("group_end");
    let entry = Index::Local("entry");
    let l0 = Real::Local("lane0");
    let l1 = Real::Local("lane1");
    let l2 = Real::Local("lane2");
    let l3 = Real::Local("lane3");
    let lanes = ["lane0", "lane1", "lane2", "lane3"];
    let prefix = Index::Local("prefix");
    let prefix_end = Index::Local("prefix_end");
    let column = Index::Local("first_column");
    let direct = group_terms(|offset| {
        let entry = entry.clone().plus(offset);
        let coordinate = column.clone().add(entry.clone().minus(first.clone()));
        product(entry, coordinate)
    });
    let scattered = group_terms(|offset| term(entry.clone().plus(offset)));
    let mut body = vec![
        index(
            "group_end",
            end.clone()
                .minus(end.clone().minus(first.clone()).remainder(4)),
        ),
        index("prefix", row.clone().lookup("prefix_lengths")),
        index(
            "prefix_end",
            first.clone().add(prefix.clone().minus(prefix.remainder(4))),
        ),
        index("first_column", first.clone().lookup("columns")),
    ];
    body.extend(lanes.into_iter().map(|lane| real(lane, Real::Literal(0.0))));
    body.extend([
        range("entry", first, prefix_end.clone(), false, 4, direct),
        range("entry", prefix_end, group_end.clone(), false, 4, scattered),
        real(
            "dot",
            l0.binary(B::Add, l2).binary(B::Add, l1.binary(B::Add, l3)),
        ),
        range(
            "entry",
            group_end,
            end,
            false,
            1,
            vec![set("dot", Real::Local("dot").binary(B::Add, term(entry)))],
        ),
        row.clone().store(
            "x",
            row.clone()
                .read("x")
                .binary(B::Subtract, Real::Local("dot")),
        ),
    ]);
    start_row(row, body)
}

fn group_terms(terms: impl Fn(usize) -> Real) -> Vec<Step> {
    ["lane0", "lane1", "lane2", "lane3"]
        .into_iter()
        .enumerate()
        .map(|(offset, lane)| set(lane, Real::Local(lane).binary(B::Add, terms(offset))))
        .collect()
}

fn term(entry: Index) -> Real {
    product(entry.clone(), entry.lookup("columns"))
}

fn product(entry: Index, column: Index) -> Real {
    entry.read("factor").binary(B::Multiply, column.read("x"))
}

fn start_row(row: Index, body: Vec<Step>) -> Vec<Step> {
    let mut steps = vec![
        index("first", row.clone().lookup("offsets")),
        index(
            "diagonal",
            row.plus(1).lookup("offsets").minus(Index::Literal(1)),
        ),
    ];
    steps.extend(body);
    steps
}

fn rows_range(rows: usize, reverse: bool, body: Vec<Step>) -> Step {
    range(
        "row",
        Index::Literal(0),
        Index::Literal(rows),
        reverse,
        1,
        body,
    )
}

fn program(
    layout: &CompactPatternLayout,
    buffers: Vec<Buffer>,
    body: Vec<Step>,
    status_output: Option<usize>,
) -> LoopProgram {
    LoopProgram {
        symbol_hint: "ancestry_solve",
        real_format: rumoca_ir_solve::SolveRealFormat::Binary64,
        direct_result: true,
        tables: vec![
            IndexTable {
                name: "offsets",
                values: std::iter::once(0)
                    .chain((0..layout.rows()).map(|row| layout.row(row).0.end))
                    .collect(),
            },
            IndexTable {
                name: "columns",
                values: (0..layout.rows())
                    .flat_map(|row| layout.row(row).1.iter().copied())
                    .collect(),
            },
        ],
        buffers,
        body,
        status_output,
        tile: Vec::new(),
    }
}

fn buffer(
    name: &'static str,
    length: usize,
    input: Option<usize>,
    output: Option<usize>,
) -> Buffer {
    Buffer {
        name,
        length,
        input,
        output,
    }
}

fn index(name: &'static str, value: Index) -> Step {
    Step::LetIndex { name, value }
}
fn real(name: &'static str, value: Real) -> Step {
    Step::LetReal { name, value }
}
fn set(name: &'static str, value: Real) -> Step {
    Step::SetReal { name, value }
}
