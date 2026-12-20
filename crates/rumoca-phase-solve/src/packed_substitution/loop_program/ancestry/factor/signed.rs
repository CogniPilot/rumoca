//! Ordered elimination with signed updates and normalization after each row.

use rumoca_ir_solve::{CompactPatternLayout, SolveBinaryOperator as B};

use super::{
    CHILD, Index, LoopProgram, Real, Step, buffer, index, pivot_row, program, range, real,
};

pub(in crate::packed_substitution) fn factor_signed(
    layout: &CompactPatternLayout,
    lower: f64,
    upper: f64,
) -> LoopProgram {
    let mut row = pivot_row(Index::Local("row"), CHILD, (lower, upper), Vec::new());
    let slot = Index::Local("slot");
    row.push(range(
        "slot",
        CHILD.first(),
        CHILD.diagonal(),
        true,
        1,
        update_ancestor(),
    ));
    row.push(range(
        "slot",
        CHILD.first(),
        CHILD.diagonal(),
        false,
        1,
        vec![slot.clone().store(
            "matrix",
            slot.read("matrix").binary(B::Multiply, CHILD.scale()),
        )],
    ));
    let mut plan = program(
        layout,
        vec![
            buffer("matrix", layout.len(), Some(0), Some(0)),
            buffer("inverse", layout.rows(), None, Some(1)),
        ],
        vec![range(
            "row",
            Index::Literal(0),
            Index::Literal(layout.rows()),
            true,
            1,
            row,
        )],
        Some(2),
    );
    plan.symbol_hint = "ancestry_factor";
    plan
}

fn update_ancestor() -> Vec<Step> {
    let slot = Index::Local("slot");
    let ancestor = Index::Local("ancestor");
    let target_first = Index::Local("target_first");
    let target = Index::Local("target");
    let source = CHILD
        .first()
        .add(target.clone().minus(target_first.clone()));
    let product = Real::Local("multiplier").binary(B::Multiply, source.read("matrix"));
    let value = target.clone().read("matrix").binary(B::Add, product);
    vec![
        index("ancestor", slot.clone().lookup("columns")),
        index("target_first", ancestor.clone().lookup("offsets")),
        real(
            "multiplier",
            slot.read("matrix")
                .binary(B::Multiply, CHILD.scale())
                .negate(),
        ),
        range(
            "target",
            target_first,
            ancestor.plus(1).lookup("offsets"),
            false,
            1,
            vec![target.store("matrix", value)],
        ),
    ]
}
