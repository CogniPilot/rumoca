use super::*;
use rumoca_ir_solve::CompareOp;

fn y(dst: Reg, index: usize) -> LinearOp {
    LinearOp::LoadY { dst, index }
}

fn p(dst: Reg, index: usize) -> LinearOp {
    LinearOp::LoadP { dst, index }
}

fn constant(dst: Reg, value: f64) -> LinearOp {
    LinearOp::Const { dst, value }
}

fn binary_op(dst: Reg, op: BinaryOp, lhs: Reg, rhs: Reg) -> LinearOp {
    LinearOp::Binary { dst, op, lhs, rhs }
}

fn unary_op(dst: Reg, op: UnaryOp, arg: Reg) -> LinearOp {
    LinearOp::Unary { dst, op, arg }
}

fn store(src: Reg) -> LinearOp {
    LinearOp::StoreOutput { src }
}

fn tensor_load(
    dst_start: Reg,
    input: TensorInputKind,
    input_start: usize,
    count: usize,
) -> LinearOp {
    LinearOp::TensorLoad {
        dst_start,
        input,
        input_start,
        count,
        seed_start: None,
        lanes: 1,
    }
}

fn entry(column: usize, source: StoredSource, negated: bool) -> StoredEntry {
    StoredEntry {
        column,
        source,
        negated,
    }
}

/// The gradient of a one-output program; `None` when the output is opaque.
fn single(program: &[LinearOp], unknowns: &[usize]) -> Option<Vec<StoredEntry>> {
    let outputs = stored_y_gradients(program, unknowns).expect("modelled vocabulary");
    assert_eq!(outputs.len(), 1);
    outputs.into_iter().next().expect("one output")
}

/// `aic[0] * g0 + aic[1] * g1 + aic[2] * g2 - rhs`: the coordinates of `aic`
/// are 10, 11 and 12, `g` is 0, 1 and 2, and `rhs` is 20.
fn influence_row() -> Vec<LinearOp> {
    vec![
        y(0, 10),
        y(1, 0),
        binary_op(2, BinaryOp::Mul, 0, 1),
        y(3, 11),
        y(4, 1),
        binary_op(5, BinaryOp::Mul, 3, 4),
        binary_op(6, BinaryOp::Add, 2, 5),
        y(7, 2),
        y(8, 12),
        binary_op(9, BinaryOp::Mul, 7, 8),
        binary_op(10, BinaryOp::Add, 6, 9),
        y(11, 20),
        binary_op(12, BinaryOp::Sub, 10, 11),
        store(12),
    ]
}

/// `aic * gamma - rhs` as the compiler emits it for `aic * unitGamma =
/// unitRhs`: `aic` is 2x2 at coordinates 10..14, `gamma` is 2x2 at 0..4 and
/// `rhs` is 2x2 at 20..24, all row-major; four outputs, row-major.
fn matrix_rows() -> Vec<LinearOp> {
    vec![
        tensor_load(0, TensorInputKind::Y, 10, 4),
        tensor_load(4, TensorInputKind::Y, 0, 4),
        tensor_load(8, TensorInputKind::Y, 20, 4),
        LinearOp::MatrixMultiply {
            dst_start: 12,
            lhs_start: 0,
            rhs_start: 4,
            rows: 2,
            inner: 2,
            columns: 2,
            lanes: 1,
        },
        LinearOp::TensorBinary {
            dst_start: 16,
            op: BinaryOp::Sub,
            lhs_start: 12,
            rhs_start: 8,
            count: 4,
            lhs_stride: 1,
            rhs_stride: 1,
            lanes: 1,
        },
        LinearOp::StoreOutputRange {
            start: 16,
            count: 4,
            stride: 1,
        },
    ]
}

#[test]
fn an_influence_row_reads_each_entry_from_the_matrix_coordinate() {
    assert_eq!(
        single(&influence_row(), &[0, 1, 2]),
        Some(vec![
            entry(0, StoredSource::Y(10), false),
            entry(1, StoredSource::Y(11), false),
            entry(2, StoredSource::Y(12), false),
        ])
    );
}

#[test]
fn a_block_differentiates_only_by_its_own_unknowns() {
    // Solving g1 alone: g0 and g2 are known values, so their terms are part
    // of the row's known part.
    assert_eq!(
        single(&influence_row(), &[1]),
        Some(vec![entry(1, StoredSource::Y(11), false)])
    );
}

#[test]
fn each_column_of_a_matrix_right_hand_side_is_its_own_block() {
    // The block of gamma's first column (coordinates 0 and 2) reads
    // `aic[i, j]` at the outputs of that column and nothing at the others.
    let first = vec![
        Some(vec![
            entry(0, StoredSource::Y(10), false),
            entry(2, StoredSource::Y(11), false),
        ]),
        Some(Vec::new()),
        Some(vec![
            entry(0, StoredSource::Y(12), false),
            entry(2, StoredSource::Y(13), false),
        ]),
        Some(Vec::new()),
    ];
    assert_eq!(stored_y_gradients(&matrix_rows(), &[0, 2]), Some(first));
    // The second column's block (1 and 3) reads the same matrix entries.
    let second = vec![
        Some(Vec::new()),
        Some(vec![
            entry(1, StoredSource::Y(10), false),
            entry(3, StoredSource::Y(11), false),
        ]),
        Some(Vec::new()),
        Some(vec![
            entry(1, StoredSource::Y(12), false),
            entry(3, StoredSource::Y(13), false),
        ]),
    ];
    assert_eq!(stored_y_gradients(&matrix_rows(), &[1, 3]), Some(second));
}

#[test]
fn subtracted_and_negated_terms_negate_their_source() {
    // rhs - p3 * g0 + (-(2 * g1))
    let program = vec![
        y(0, 20),
        p(1, 3),
        y(2, 0),
        binary_op(3, BinaryOp::Mul, 1, 2),
        binary_op(4, BinaryOp::Sub, 0, 3),
        constant(5, 2.0),
        y(6, 1),
        binary_op(7, BinaryOp::Mul, 5, 6),
        unary_op(8, UnaryOp::Neg, 7),
        binary_op(9, BinaryOp::Add, 4, 8),
        store(9),
    ];
    assert_eq!(
        single(&program, &[0, 1]),
        Some(vec![
            entry(0, StoredSource::P(3), true),
            entry(1, StoredSource::Constant(2.0_f64.to_bits()), true),
        ])
    );
}

#[test]
fn a_bare_unknown_has_the_unit_entry() {
    let program = vec![
        y(0, 4),
        y(1, 9),
        binary_op(2, BinaryOp::Sub, 0, 1),
        store(2),
    ];
    assert_eq!(
        single(&program, &[4]),
        Some(vec![entry(
            4,
            StoredSource::Constant(1.0_f64.to_bits()),
            false
        )])
    );
}

#[test]
fn an_output_independent_of_the_unknowns_has_no_entries() {
    let program = vec![y(0, 4), unary_op(1, UnaryOp::Sin, 0), store(1)];
    assert_eq!(single(&program, &[7]), Some(Vec::new()));
}

#[test]
fn a_known_part_may_use_any_arithmetic() {
    // c * g0 + sin(c) / d, with c and d known coordinates.
    let program = vec![
        y(0, 10),
        y(1, 0),
        binary_op(2, BinaryOp::Mul, 0, 1),
        unary_op(3, UnaryOp::Sin, 0),
        y(4, 11),
        binary_op(5, BinaryOp::Div, 3, 4),
        binary_op(6, BinaryOp::Add, 2, 5),
        store(6),
    ];
    assert_eq!(
        single(&program, &[0]),
        Some(vec![entry(0, StoredSource::Y(10), false)])
    );
}

fn assert_opaque(cases: Vec<(&str, Vec<LinearOp>)>) {
    for (case, program) in cases {
        assert_eq!(
            stored_y_gradients(&program, &[0, 1]),
            Some(vec![None]),
            "{case}"
        );
    }
}

#[test]
fn a_coefficient_that_is_not_one_source_is_opaque() {
    assert_opaque(vec![
        (
            "a coefficient scaled again",
            vec![
                y(0, 10),
                y(1, 0),
                binary_op(2, BinaryOp::Mul, 0, 1),
                y(3, 11),
                binary_op(4, BinaryOp::Mul, 2, 3),
                store(4),
            ],
        ),
        (
            "a computed coefficient",
            vec![
                y(0, 10),
                unary_op(1, UnaryOp::Sin, 0),
                y(2, 0),
                binary_op(3, BinaryOp::Mul, 1, 2),
                store(3),
            ],
        ),
        (
            "a product of two sources",
            vec![
                y(0, 10),
                y(1, 11),
                binary_op(2, BinaryOp::Mul, 0, 1),
                y(3, 0),
                binary_op(4, BinaryOp::Mul, 2, 3),
                store(4),
            ],
        ),
        (
            "two terms in one unknown",
            vec![
                y(0, 10),
                y(1, 0),
                binary_op(2, BinaryOp::Mul, 0, 1),
                y(3, 11),
                binary_op(4, BinaryOp::Mul, 3, 1),
                binary_op(5, BinaryOp::Add, 2, 4),
                store(5),
            ],
        ),
    ]);
}

#[test]
fn arithmetic_beyond_affine_on_an_unknown_is_opaque() {
    assert_opaque(vec![
        (
            "product of unknowns",
            vec![
                y(0, 0),
                y(1, 1),
                binary_op(2, BinaryOp::Mul, 0, 1),
                store(2),
            ],
        ),
        (
            "division of an unknown",
            vec![
                y(0, 0),
                y(1, 10),
                binary_op(2, BinaryOp::Div, 0, 1),
                store(2),
            ],
        ),
        (
            "division by an unknown",
            vec![
                y(0, 10),
                y(1, 0),
                binary_op(2, BinaryOp::Div, 0, 1),
                store(2),
            ],
        ),
        (
            "function of an unknown",
            vec![y(0, 0), unary_op(1, UnaryOp::Sin, 0), store(1)],
        ),
        (
            "branch on an unknown",
            vec![
                y(0, 0),
                constant(1, 0.0),
                LinearOp::Compare {
                    dst: 2,
                    op: CompareOp::Gt,
                    lhs: 0,
                    rhs: 1,
                },
                LinearOp::Select {
                    dst: 3,
                    cond: 2,
                    if_true: 0,
                    if_false: 1,
                },
                store(3),
            ],
        ),
    ]);
}

#[test]
fn an_opaque_output_leaves_the_others_proved() {
    // outputs: g0 * g0, then 3 * g0 at once
    let program = vec![
        y(0, 0),
        binary_op(1, BinaryOp::Mul, 0, 0),
        store(1),
        p(2, 3),
        binary_op(3, BinaryOp::Mul, 2, 0),
        store(3),
    ];
    assert_eq!(
        stored_y_gradients(&program, &[0]),
        Some(vec![None, Some(vec![entry(0, StoredSource::P(3), false)])])
    );
}

#[test]
fn an_operation_outside_the_vocabulary_declines_the_program() {
    let unmodelled = [
        // a dual-number load carries a tangent lane
        vec![
            LinearOp::TensorLoad {
                dst_start: 0,
                input: TensorInputKind::Y,
                input_start: 0,
                count: 1,
                seed_start: Some(0),
                lanes: 2,
            },
            store(0),
        ],
        // a register read before it is written
        vec![store(4)],
    ];
    for program in unmodelled {
        assert_eq!(stored_y_gradients(&program, &[0]), None);
    }
}

type Dual = (f64, f64);

fn arithmetic(op: BinaryOp, (a, da): Dual, (b, db): Dual) -> Dual {
    match op {
        BinaryOp::Add => (a + b, da + db),
        BinaryOp::Sub => (a - b, da - db),
        BinaryOp::Mul => (a * b, da * b + a * db),
        _ => unreachable!("outside the modelled arithmetic"),
    }
}

/// A row-major matrix product of dual numbers, summed from the first term.
fn dual_matrix(
    registers: &BTreeMap<Reg, Dual>,
    (lhs_start, rhs_start): (Reg, Reg),
    (rows, inner, columns): (usize, usize, usize),
) -> Vec<Dual> {
    let element = |row: usize, col: usize| {
        (0..inner)
            .map(|t| {
                arithmetic(
                    BinaryOp::Mul,
                    registers[&(lhs_start + (row * inner + t) as Reg)],
                    registers[&(rhs_start + (t * columns + col) as Reg)],
                )
            })
            .reduce(|total, term| arithmetic(BinaryOp::Add, total, term))
            .unwrap_or((0.0, 0.0))
    };
    (0..rows * columns)
        .map(|k| element(k / columns, k % columns))
        .collect()
}

/// Forward-mode evaluation of the modelled vocabulary: each output's value
/// and derivative by `column`.
fn dual(program: &[LinearOp], y_values: &[f64], p_values: &[f64], column: usize) -> Vec<Dual> {
    let seed = |index: usize| if index == column { 1.0 } else { 0.0 };
    let mut registers: BTreeMap<Reg, Dual> = BTreeMap::new();
    let mut outputs = Vec::new();
    for op in program {
        match *op {
            LinearOp::Const { dst, value } => {
                registers.insert(dst, (value, 0.0));
            }
            LinearOp::LoadP { dst, index } => {
                registers.insert(dst, (p_values[index], 0.0));
            }
            LinearOp::LoadY { dst, index } => {
                registers.insert(dst, (y_values[index], seed(index)));
            }
            LinearOp::Unary {
                dst,
                op: UnaryOp::Neg,
                arg,
            } => {
                let (value, derivative) = registers[&arg];
                registers.insert(dst, (-value, -derivative));
            }
            LinearOp::Binary { dst, op, lhs, rhs } => {
                let value = arithmetic(op, registers[&lhs], registers[&rhs]);
                registers.insert(dst, value);
            }
            LinearOp::TensorLoad {
                dst_start,
                input,
                input_start,
                count,
                ..
            } => {
                for k in 0..count {
                    let index = input_start + k;
                    let value = match input {
                        TensorInputKind::Y => (y_values[index], seed(index)),
                        TensorInputKind::P => (p_values[index], 0.0),
                    };
                    registers.insert(dst_start + k as Reg, value);
                }
            }
            LinearOp::MatrixMultiply {
                dst_start,
                lhs_start,
                rhs_start,
                rows,
                inner,
                columns,
                ..
            } => {
                let product =
                    dual_matrix(&registers, (lhs_start, rhs_start), (rows, inner, columns));
                for (k, value) in product.into_iter().enumerate() {
                    registers.insert(dst_start + k as Reg, value);
                }
            }
            LinearOp::TensorBinary {
                dst_start,
                op,
                lhs_start,
                rhs_start,
                count,
                lhs_stride,
                rhs_stride,
                ..
            } => {
                for k in 0..count {
                    let value = arithmetic(
                        op,
                        registers[&(lhs_start + (k * lhs_stride) as Reg)],
                        registers[&(rhs_start + (k * rhs_stride) as Reg)],
                    );
                    registers.insert(dst_start + k as Reg, value);
                }
            }
            LinearOp::StoreOutput { src } => outputs.push(registers[&src]),
            LinearOp::StoreOutputRange {
                start,
                count,
                stride,
            } => outputs.extend((0..count).map(|k| registers[&(start + (k * stride) as Reg)])),
            _ => unreachable!("outside the modelled vocabulary"),
        }
    }
    outputs
}

fn read(entry: &StoredEntry, y_values: &[f64], p_values: &[f64]) -> f64 {
    let value = match entry.source {
        StoredSource::Y(index) => y_values[index],
        StoredSource::P(index) => p_values[index],
        StoredSource::Constant(bits) => f64::from_bits(bits),
    };
    if entry.negated { -value } else { value }
}

#[test]
fn every_stored_entry_equals_the_forward_derivative() {
    let y_values: Vec<f64> = (0..24)
        .map(|k| (f64::from(k) * 0.37).sin() * 3.0 - 0.5)
        .collect();
    let p_values = [0.25, -1.5, 3.0, 0.875];
    let rows = [
        (influence_row(), vec![0, 1, 2]),
        (influence_row(), vec![2]),
        (matrix_rows(), vec![0, 2]),
        (matrix_rows(), vec![1, 3]),
        (
            vec![
                y(0, 20),
                p(1, 3),
                y(2, 0),
                binary_op(3, BinaryOp::Mul, 2, 1),
                binary_op(4, BinaryOp::Sub, 0, 3),
                constant(5, 2.0),
                y(6, 1),
                binary_op(7, BinaryOp::Mul, 5, 6),
                unary_op(8, UnaryOp::Neg, 7),
                binary_op(9, BinaryOp::Sub, 8, 4),
                store(9),
            ],
            vec![0, 1],
        ),
    ];
    for (program, unknowns) in rows {
        let outputs = stored_y_gradients(&program, &unknowns).expect("modelled vocabulary");
        for &column in &unknowns {
            let derivatives = dual(&program, &y_values, &p_values, column);
            assert_eq!(derivatives.len(), outputs.len());
            for (output, (entries, &(_, derivative))) in
                outputs.iter().zip(&derivatives).enumerate()
            {
                let entries = entries.as_ref().expect("proved");
                let stored = entries
                    .iter()
                    .find(|entry| entry.column == column)
                    .map_or(0.0, |entry| read(entry, &y_values, &p_values));
                assert_eq!(
                    stored.to_bits(),
                    derivative.to_bits(),
                    "output {output} column {column}"
                );
            }
        }
    }
}
