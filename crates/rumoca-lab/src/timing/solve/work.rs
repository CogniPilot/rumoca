//! Count only operations with a corresponding probe. Unsupported semantics
//! stay visible in the graph so a planner cannot price them as zero.
use rumoca_ir_solve::{BinaryOp, IntegerPowerStep, LinearOp, ScalarProgramBlock, UnaryOp};
use rumoca_phase_schedule::graph::{Op, Work};

pub(super) fn product(left: u64, right: usize) -> Result<u64, String> {
    left.checked_mul(right as u64)
        .ok_or_else(|| "Solve work size overflows u64".into())
}

pub(super) fn byte_count(evaluations: u64, width: usize, bits: u32) -> Result<u64, String> {
    product(product(evaluations, width)?, (bits / 8) as usize)
}

pub(super) fn width(op: &LinearOp) -> Result<usize, String> {
    match op.dst_register() {
        Some(_) => Ok(op.dst_register_count()),
        None => ScalarProgramBlock::checked_program_output_count(std::slice::from_ref(op))
            .ok_or_else(|| "Solve store width overflow".into()),
    }
}

fn binary(op: BinaryOp) -> Op {
    match op {
        BinaryOp::Add | BinaryOp::Sub => Op::Add,
        BinaryOp::Mul => Op::Multiply,
        BinaryOp::Div => Op::Divide,
        BinaryOp::Min => Op::Min,
        BinaryOp::Max => Op::Max,
        _ => Op::Unknown,
    }
}

fn unary(op: UnaryOp) -> Op {
    match op {
        UnaryOp::Neg => Op::Add,
        UnaryOp::Not => Op::Not,
        UnaryOp::Abs => Op::Abs,
        UnaryOp::Sqrt => Op::Sqrt,
        UnaryOp::Sin => Op::Sin,
        UnaryOp::Exp => Op::Exp,
        _ => Op::Unknown,
    }
}

pub(super) fn matrix(
    rows: usize,
    inner: usize,
    columns: usize,
    count: u64,
    bits: u32,
) -> Result<Vec<Work>, String> {
    if rows == inner
        && inner == columns
        && rows > 0
        && let Ok(side) = u32::try_from(rows)
    {
        return Ok(vec![Work {
            op: Op::Matmul { side },
            count,
            bits,
        }]);
    }
    // A rectangular product (including matrix–vector) is not a square
    // matrix benchmark. Count the actual scalar dot products instead.
    let cells = product(product(count, rows)?, columns)?;
    if cells == 0 || inner == 0 {
        return Ok(vec![Work {
            op: Op::Unknown,
            count,
            bits,
        }]);
    }
    let mut work = vec![Work {
        op: Op::Multiply,
        count: product(cells, inner)?,
        bits,
    }];
    if inner > 1 {
        work.push(Work {
            op: Op::Add,
            count: product(cells, inner - 1)?,
            bits,
        });
    }
    Ok(work)
}

pub(super) fn label(op: &LinearOp) -> String {
    match op {
        LinearOp::Unary { op, .. } => op.kind_name().into(),
        LinearOp::PureCall { site, .. } => format!("PureCall({})", site.owner().index()),
        LinearOp::Binary { op, .. } => op.kind_name().into(),
        LinearOp::TensorBinary { op, .. } => format!("Tensor{}", op.kind_name()),
        LinearOp::LoadY { index, .. } => format!("Y[{index}]"),
        LinearOp::LoadP { index, .. } => format!("P[{index}]"),
        LinearOp::LoadSeed { index, .. } => format!("Seed[{index}]"),
        LinearOp::TensorLoad {
            input,
            input_start,
            count,
            ..
        } => format!(
            "{input:?}[{input_start}..{}]",
            input_start.saturating_add(*count)
        ),
        _ => op.kind_name().into(),
    }
}

pub(super) fn count(op: &LinearOp, evaluations: u64, bits: u32) -> Result<Vec<Work>, String> {
    let scalar = |kind| Work {
        op: kind,
        count: evaluations,
        bits,
    };
    let elementwise = |kind, n| -> Result<Work, String> {
        Ok(Work {
            op: kind,
            count: product(evaluations, n)?,
            bits,
        })
    };
    let work = match op {
        LinearOp::Const { .. } => return Ok(Vec::new()),
        LinearOp::Binary { op, .. } => scalar(binary(*op)),
        LinearOp::Unary { op, .. } => scalar(unary(*op)),
        LinearOp::Compare { .. } => scalar(Op::Compare),
        LinearOp::Select { .. } => scalar(Op::Select),
        LinearOp::TensorCross { lanes: 1, .. } => {
            return Ok(vec![
                elementwise(Op::Multiply, 6)?,
                elementwise(Op::Add, 3)?,
            ]);
        }
        LinearOp::Move { .. }
        | LinearOp::StoreOutput { .. }
        | LinearOp::StoreOutputRange { .. }
        | LinearOp::TensorFill { .. } => elementwise(Op::Read, width(op)?)?,
        LinearOp::TensorBinary {
            op,
            count,
            lanes: 1,
            ..
        } => elementwise(binary(*op), *count)?,
        LinearOp::MatrixMultiply {
            rows,
            inner,
            columns,
            lanes: 1,
            ..
        } => return matrix(*rows, *inner, *columns, evaluations, bits),
        LinearOp::DotProduct { count, .. } => {
            return Ok(vec![
                elementwise(Op::Multiply, *count)?,
                elementwise(Op::Sum, *count)?,
            ]);
        }
        LinearOp::TensorIntegerPower {
            count,
            power,
            lanes: 1,
            ..
        } => {
            let factors = power
                .steps()
                .filter(|step| !matches!(step, IntegerPowerStep::Seed))
                .count();
            let mut products = elementwise(Op::Multiply, *count)?;
            products.count = product(products.count, factors)?;
            let mut work = vec![products];
            if power.exponent() < 0 {
                work.push(elementwise(Op::Divide, *count)?);
            }
            return Ok(work);
        }
        _ => scalar(Op::Unknown),
    };
    Ok(vec![work])
}
