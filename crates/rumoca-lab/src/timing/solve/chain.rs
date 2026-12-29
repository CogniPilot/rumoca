//! Cost a repeated multiply followed by add as a measured map only if
//! its coefficients are invariant literals and no intermediate escapes.
use rumoca_ir_solve::{BinaryOp, LinearOp, RegisterVersionProgram};

#[derive(Clone, Copy)]
pub(super) enum Action {
    Normal,
    Inlined,
    Chain { source: usize, depth: u32 },
}

fn operand(
    row: &[LinearOp],
    versions: &RegisterVersionProgram,
    index: usize,
    operation: BinaryOp,
) -> Option<(usize, u64)> {
    let LinearOp::Binary { op, lhs, rhs, .. } = row[index] else {
        return None;
    };
    if op != operation {
        return None;
    }
    let inputs = &versions.operations()[index];
    let a = inputs.source(lhs)?.0;
    let b = inputs.source(rhs)?.0;
    match (&row[a], &row[b]) {
        (LinearOp::Const { value, .. }, _) => Some((b, value.to_bits())),
        (_, LinearOp::Const { value, .. }) => Some((a, value.to_bits())),
        _ => None,
    }
}

pub(super) fn recognize(row: &[LinearOp], versions: &RegisterVersionProgram) -> Vec<Action> {
    let mut uses = vec![0usize; row.len()];
    for op in versions.operations() {
        for input in op.operands() {
            uses[input.producer()] += 1;
        }
    }
    let mut actions = vec![Action::Normal; row.len()];
    let mut coefficients = vec![None; row.len()];
    for i in 0..row.len() {
        let Some((mul, offset)) = operand(row, versions, i, BinaryOp::Add) else {
            continue;
        };
        if uses[mul] != 1 {
            continue;
        }
        let Some((prev, scale)) = operand(row, versions, mul, BinaryOp::Mul) else {
            continue;
        };
        coefficients[i] = Some((scale, offset));
        actions[mul] = Action::Inlined;
        actions[i] = if let Action::Chain { source, depth } = actions[prev]
            && uses[prev] == 1
            && coefficients[prev] == coefficients[i]
            && depth < 128
        {
            actions[prev] = Action::Inlined;
            Action::Chain {
                source,
                depth: depth + 1,
            }
        } else {
            Action::Chain {
                source: prev,
                depth: 1,
            }
        };
    }
    actions
}
