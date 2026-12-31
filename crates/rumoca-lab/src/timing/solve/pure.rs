//! A pure call is one deployment unit. Count its straight-line arithmetic from
//! the checked owner table. Dynamic control flow needs separate observations.
use rumoca_ir_solve::{
    FunctionConditionalProgram, LinearOp, SolveBinaryOperator as Binary, SolveCompareOperator,
    SolveConversionOperator, SolveOperation as Instruction, SolvePureCallOwnerId as Owner,
    SolvePureCallTable, SolveRegisterId, SolveScalarType, SolveUnaryOperator as Unary,
    TypedProgram,
};
use rumoca_phase_schedule::graph::{Op, Work};
use std::collections::BTreeMap;

type Counts = BTreeMap<Op, u64>;

fn input(row: &[LinearOp]) -> Option<usize> {
    match row {
        [
            LinearOp::LoadP { dst, index },
            LinearOp::StoreOutput { src },
        ] if dst == src => Some(*index),
        _ => None,
    }
}

// Only admit a single Boolean guard, one stateless scalar integer-equality
// call and a direct fallback. Any other lazy region remains unpriced.
pub(super) fn guarded_integer_equal(
    program: &FunctionConditionalProgram,
    table: &SolvePureCallTable,
) -> Option<[usize; 3]> {
    if program.capture_count != 0 || program.result_count != 1 {
        return None;
    }
    let [arm] = program.arms.as_ref() else {
        return None;
    };
    let [
        LinearOp::LoadP { dst, index },
        LinearOp::PureCall {
            dst_start,
            input_starts,
            site,
        },
        LinearOp::StoreOutput { src },
    ] = arm.result.as_slice()
    else {
        return None;
    };
    if dst_start != src || input_starts.as_ref() != [*dst] {
        return None;
    }
    let body = table.owner(site.owner())?.body();
    let [load, constant, test, store] = body.operations() else {
        return None;
    };
    let Instruction::Load {
        destination: value, ..
    } = load.operation()
    else {
        return None;
    };
    let Instruction::Constant {
        destination: literal,
        ..
    } = constant.operation()
    else {
        return None;
    };
    let Instruction::Compare {
        operator: SolveCompareOperator::Equal,
        destination,
        lhs,
        rhs,
    } = test.operation()
    else {
        return None;
    };
    let Instruction::Store { source, .. } = store.operation() else {
        return None;
    };
    let ty = &body.register_types()[value.index()];
    if lhs != value
        || rhs != literal
        || source != destination
        || ty.scalar_count() != 1
        || !matches!(ty.element_type(), SolveScalarType::Integer(_))
    {
        return None;
    }
    Some([input(&arm.condition)?, *index, input(&program.fallback)?])
}

fn add(counts: &mut Counts, op: Op, n: u64) -> Result<(), String> {
    let value = counts.entry(op).or_default();
    *value = value
        .checked_add(n)
        .ok_or("Pure-call operation count overflow")?;
    Ok(())
}

fn unary(operator: Unary) -> Op {
    match operator {
        Unary::Negate => Op::Add,
        Unary::Abs => Op::Abs,
        Unary::Sqrt => Op::Sqrt,
        Unary::Sin => Op::Sin,
        Unary::Exp => Op::Exp,
        _ => Op::Unknown,
    }
}

fn binary(operator: Binary) -> Op {
    match operator {
        Binary::Add | Binary::Subtract => Op::Add,
        Binary::Multiply => Op::Multiply,
        Binary::Divide => Op::Divide,
        Binary::Min => Op::Min,
        Binary::Max => Op::Max,
        _ => Op::Unknown,
    }
}

fn instruction(body: &TypedProgram, op: &Instruction) -> Option<(Op, u64)> {
    let real = |id: SolveRegisterId, kind| {
        let shape = &body.register_types()[id.index()];
        let op = match shape.element_type() {
            SolveScalarType::Real { .. } => kind,
            _ => Op::Unknown,
        };
        (op, u64::from(shape.scalar_count()))
    };
    Some(match *op {
        Instruction::Constant { .. } | Instruction::Load { .. } | Instruction::Store { .. } => {
            return None;
        }
        Instruction::Binary {
            destination,
            operator,
            ..
        } => real(destination, binary(operator)),
        Instruction::Unary {
            destination,
            operator,
            ..
        } => real(destination, unary(operator)),
        Instruction::Compare { lhs, .. } => real(lhs, Op::Compare),
        Instruction::Select { destination, .. } => real(destination, Op::Select),
        Instruction::ProjectElement { destination, .. }
        | Instruction::ConstructAggregate { destination, .. }
        | Instruction::UpdateSlice { destination, .. }
        | Instruction::Fill { destination, .. } => real(destination, Op::Read),
        _ => (Op::Unknown, 1),
    })
}

/// Memoize by owner so repeated calls share analysis, while their work is
/// still charged at every call site. No recursion on the host stack.
fn arithmetic(table: &SolvePureCallTable, root: Owner) -> Result<Counts, String> {
    let mut stack = vec![(root, false)];
    let mut totals = BTreeMap::<u32, Counts>::new();
    while let Some((id, visited)) = stack.pop() {
        if totals.contains_key(&id.index()) {
            continue;
        }
        if table.recursive_group(id).is_some() {
            totals.insert(id.index(), BTreeMap::from([(Op::Unknown, 1)]));
            continue;
        }
        let body = table.owner(id).ok_or("Unknown Solve call owner")?.body();
        if !visited {
            stack.push((id, true));
            for op in body.operations() {
                if let Instruction::Call { owner, .. } = op.operation() {
                    stack.push((*owner, false));
                }
            }
            continue;
        }
        let mut counts = Counts::new();
        let mut constant = vec![false; body.register_types().len()];
        for op in body.operations() {
            match op.operation() {
                Instruction::Constant { destination, .. } => constant[destination.index()] = true,
                // Issued register values are immutable. A real literal formed
                // from an integer literal has no input-dependent conversion.
                Instruction::Convert {
                    operator: SolveConversionOperator::IntegerToReal,
                    operand,
                    ..
                } if constant[operand.index()] => {}
                Instruction::Call { owner, .. } => {
                    for (&kind, &n) in &totals[&owner.index()] {
                        add(&mut counts, kind, n)?;
                    }
                }
                other => {
                    if let Some((kind, n)) = instruction(body, other) {
                        add(&mut counts, kind, n)?;
                    }
                }
            }
        }
        if counts.is_empty() {
            add(&mut counts, Op::Unknown, 1)?;
        }
        totals.insert(id.index(), counts);
    }
    totals
        .remove(&root.index())
        .ok_or_else(|| "Missing Solve call owner".into())
}

pub(super) fn count(
    table: &SolvePureCallTable,
    owner: Owner,
    invocations: u64,
    bits: u32,
) -> Result<Vec<Work>, String> {
    arithmetic(table, owner)?
        .into_iter()
        .map(|(op, n)| {
            let count = invocations
                .checked_mul(n)
                .ok_or("Pure-call work size overflow")?;
            Ok(Work { op, count, bits })
        })
        .collect()
}
