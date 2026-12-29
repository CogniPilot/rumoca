//! Exact scalar residuals packed by original immutable copy operations.

#[cfg(test)]
mod tests;

use super::*;

pub(super) fn is_packed(prefix: ProgramPrefix<'_>, output: Reg) -> bool {
    prefix
        .producer_position(output)
        .is_some_and(|position| copied_register(prefix, output, position).is_some())
}

fn copied_register(prefix: ProgramPrefix<'_>, output: Reg, position: usize) -> Option<Reg> {
    match prefix.operation(position)? {
        LinearOp::Move { dst, src } if *dst == output => Some(*src),
        LinearOp::TensorConcatenate { .. } => {
            crate::refresh::assignment_shape::concatenate::source_register(prefix, output)
        }
        _ => None,
    }
}

pub(super) fn derive(
    prefix: ProgramPrefix<'_>,
    output: Reg,
    targets: &Range<usize>,
    dependencies: &dependency::Dependencies,
) -> Checked<Vec<Option<Reg>>> {
    targets
        .clone()
        .enumerate()
        .map(|(offset, target)| {
            let register = u32::try_from(offset)
                .ok()
                .and_then(|offset| output.checked_add(offset))
                .ok_or(NativeRefreshAssignmentRefusal(
                    "native scalar tuple output registers overflow",
                ))?;
            if !is_packed(prefix, register) {
                return refused("native scalar tuple has mixed output producers");
            }
            isolated(prefix, register, target, dependencies)
        })
        .collect()
}

fn definition<'a>(
    mut prefix: ProgramPrefix<'a>,
    mut register: Reg,
) -> Checked<(ProgramPrefix<'a>, Reg, usize)> {
    loop {
        let position = prefix
            .producer_position(register)
            .ok_or(NativeRefreshAssignmentRefusal(
                "native scalar tuple has no exact producer",
            ))?;
        let before = prefix
            .before(position)
            .ok_or(NativeRefreshAssignmentRefusal(
                "invalid native scalar tuple prefix",
            ))?;
        let Some(source) = copied_register(prefix, register, position) else {
            return Ok((prefix, register, position));
        };
        prefix = before;
        register = source;
    }
}

fn is_target_load(
    prefix: ProgramPrefix<'_>,
    register: Reg,
    position: usize,
    target: usize,
) -> bool {
    matches!(
        prefix.operation(position),
        Some(
            LinearOp::LoadY { .. }
                | LinearOp::TensorLoad {
                    input: TensorInputKind::Y,
                    seed_start: None,
                    lanes: 1,
                    ..
                }
        )
    ) && crate::refresh::assignment_shape::target_load_index(prefix, register) == Some(target)
}

fn isolated(
    prefix: ProgramPrefix<'_>,
    output: Reg,
    target: usize,
    dependencies: &dependency::Dependencies,
) -> Checked<Option<Reg>> {
    let (prefix, register, position) = definition(prefix, output)?;
    // Folding y - (+0) leaves just the owned target load.
    if is_target_load(prefix, register, position, target) {
        return Ok(None);
    }
    let Some(LinearOp::Binary {
        dst,
        op: BinaryOp::Sub,
        lhs,
        rhs,
    }) = prefix.operation(position)
    else {
        return refused("native scalar tuple has no direct scalar isolator");
    };
    if *dst != register {
        return refused("native scalar tuple selects a partial producer");
    }
    let before = prefix
        .before(position)
        .ok_or(NativeRefreshAssignmentRefusal(
            "invalid native scalar tuple prefix",
        ))?;
    for (load, value) in [(*lhs, *rhs), (*rhs, *lhs)] {
        let (source, load, position) = definition(before, load)?;
        if is_target_load(source, load, position, target)
            && !dependencies.depends_on(before, value, 1, 1)?
        {
            return Ok(Some(value));
        }
    }
    refused("native scalar tuple couples its owned target range")
}

pub(super) fn pack(operations: &mut Vec<LinearOp>, registers: &[Option<Reg>]) -> Checked<Reg> {
    let start = next_register(operations)?;
    let last = registers
        .len()
        .checked_sub(1)
        .and_then(|last| u32::try_from(last).ok());
    if last.and_then(|last| start.checked_add(last)).is_none() {
        return refused("native scalar tuple materialization overflows");
    }
    operations.extend(registers.iter().enumerate().map(|(offset, &source)| {
        let dst = start + offset as u32;
        match source {
            Some(src) => LinearOp::Move { dst, src },
            None => LinearOp::Const { dst, value: 0.0 },
        }
    }));
    Ok(start)
}
