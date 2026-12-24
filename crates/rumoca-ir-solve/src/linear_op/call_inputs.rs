//! Pure-call input ranges a renderer may pass without materializing them.
//!
//! A scalar program loads every input of a typed pure call into its register
//! file and passes the address of each range. A rendered program whose call
//! takes such an address keeps the whole register file in addressable memory,
//! so every value the program forms is written there: a table read from the
//! parameters is copied word by word before each call, and the zero tangent
//! of such a table in a directional call is written as well. When the range
//! is defined by one operation whose values the call alone reads, the call
//! can read the same words where they already are. Scalarized adjacent
//! model-storage loads have the same proof as one tensor load.

use super::{LinearOp, Reg, TensorInputKind, op_read_registers};
use std::ops::Range;

/// Where a passed input range already holds its values.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum PassedCallInputSource {
    /// The parameter slots `[start, start + count)`, which the range's
    /// `TensorLoad` copied: a scalar program writes no parameter slot (it
    /// writes registers and outputs; a binding run commits its outputs after
    /// the program), so at the call they hold the values the load read.
    Parameters { start: usize },
    /// A contiguous read of model coordinates at entry, passed to a call
    /// that cannot invoke an observer while it is reading them.
    Coordinates { start: usize },
    /// `count` positive zeros, which the range's `TensorFill` of a `+0.0`
    /// constant wrote.
    Zeros,
}

/// One input range of a top-level pure call that a renderer may pass as the
/// address of its source instead of its registers, and the defining
/// operation it then need not emit.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct PassedCallInput {
    /// Index of the call (`PureCall`, `PureCallDirectional` or
    /// `PureCallObservation`) in the program.
    pub call: usize,
    /// Index of the input in the call's `input_starts`.
    pub input: usize,
    /// Width of the range.
    pub count: usize,
    pub source: PassedCallInputSource,
    /// Operations defining the range, read by the call alone.
    pub definitions: Range<usize>,
}

/// The inputs of the pure calls of a single scalar program whose range is
/// defined by a tensor load of stable model storage, a fill of positive
/// zeros, or a contiguous run of scalar model-storage loads. The call alone
/// reads those definitions. Conditional arms and fold regions have separate
/// register files and are checked with their own operations. Empty when an
/// operation's reads cannot be validated.
#[must_use]
pub fn passed_pure_call_inputs(program: &[LinearOp]) -> Vec<PassedCallInput> {
    let Some(reads) = program
        .iter()
        .map(op_read_registers)
        .collect::<Option<Vec<_>>>()
    else {
        return Vec::new();
    };
    let mut passed = Vec::new();
    // A renderer can defer committing scalar outputs. At entry there are
    // no pending stores that could change Y between staging and the call.
    let first_non_load = program.iter().position(|op| {
        !matches!(
            op,
            LinearOp::TensorLoad { .. }
                | LinearOp::Const { .. }
                | LinearOp::LoadY { .. }
                | LinearOp::LoadP { .. }
                | LinearOp::LoadSeed { .. }
                | LinearOp::LoadTime { .. }
        )
    });
    for (call, op) in program.iter().enumerate() {
        let (starts, types, observable) = match op {
            LinearOp::PureCall {
                input_starts, site, ..
            } => (
                input_starts,
                site.inputs(),
                site.has_execution_obligations(),
            ),
            LinearOp::PureCallDirectional {
                input_starts, site, ..
            } => (
                input_starts,
                site.inputs(),
                site.has_execution_obligations(),
            ),
            // An observation reports every assertion to its observer.
            LinearOp::PureCallObservation {
                input_starts, site, ..
            } => (input_starts, site.value_site().inputs(), true),
            _ => continue,
        };
        let widths: Vec<_> = types.iter().map(|ty| ty.scalar_count() as usize).collect();
        let stable_coordinates = Some(call) == first_non_load && !observable;
        for (input, (&start, &count)) in starts.iter().zip(&widths).enumerate() {
            if count == 0 || overlaps_other_input(starts, &widths, input) {
                continue;
            }
            let Some(defined_by) = last_overlapping_definition(program, call, start, count) else {
                continue;
            };
            let Some((definitions, source)) =
                definitions_and_source(program, defined_by, start, count, stable_coordinates)
            else {
                continue;
            };
            if read_elsewhere(program, &reads, (defined_by, call), start, count) {
                continue;
            }
            passed.push(PassedCallInput {
                call,
                input,
                count,
                source,
                definitions,
            });
        }
    }
    passed
}

/// One input range of a top-level pure call whose registers each hold one
/// literal: the `Const` that last writes each register before the call, read
/// by the call alone. A renderer may pass an immutable table of the values
/// and emit none of the definitions.
#[derive(Debug, Clone, PartialEq)]
pub struct PassedConstantInput {
    /// Index of the call (`PureCall` or `PureCallDirectional`) in the program.
    pub call: usize,
    /// Index of the input in the call's `input_starts`.
    pub input: usize,
    /// The value of each register of the range, in order.
    pub values: Vec<f64>,
    /// The defining `Const` of each register of the range, in order.
    pub definitions: Vec<usize>,
}

/// The inputs of the pure calls of a single scalar program whose every
/// register is last written by its own `Const` before the call, when no
/// other operation reads a register of the range from the first of those
/// definitions until it is written again (nor another input of the same
/// call). Inputs that [`passed_pure_call_inputs`] already passes are not
/// repeated. Empty when an operation's reads cannot be validated.
#[must_use]
pub fn passed_constant_call_inputs(program: &[LinearOp]) -> Vec<PassedConstantInput> {
    let Some(reads) = program
        .iter()
        .map(op_read_registers)
        .collect::<Option<Vec<_>>>()
    else {
        return Vec::new();
    };
    let already: Vec<_> = passed_pure_call_inputs(program)
        .into_iter()
        .map(|input| (input.call, input.input))
        .collect();
    let mut passed = Vec::new();
    for (call, op) in program.iter().enumerate() {
        let (starts, types) = match op {
            LinearOp::PureCall {
                input_starts, site, ..
            } => (input_starts, site.inputs()),
            LinearOp::PureCallDirectional {
                input_starts, site, ..
            } => (input_starts, site.inputs()),
            _ => continue,
        };
        let widths: Vec<_> = types.iter().map(|ty| ty.scalar_count() as usize).collect();
        for (input, (&start, &count)) in starts.iter().zip(&widths).enumerate() {
            if count == 0
                || already.contains(&(call, input))
                || overlaps_other_input(starts, &widths, input)
            {
                continue;
            }
            let Some((values, definitions)) = constant_definitions(program, call, start, count)
            else {
                continue;
            };
            if constant_read_elsewhere(program, &reads, call, start, &definitions) {
                continue;
            }
            passed.push(PassedConstantInput {
                call,
                input,
                values,
                definitions,
            });
        }
    }
    passed
}

/// Per register of the range, the value and index of the `Const` that last
/// writes it before `call`, when every last writer is such a `Const`.
fn constant_definitions(
    program: &[LinearOp],
    call: usize,
    start: Reg,
    count: usize,
) -> Option<(Vec<f64>, Vec<usize>)> {
    let mut values = Vec::with_capacity(count);
    let mut definitions = Vec::with_capacity(count);
    for offset in 0..count {
        let register = start.checked_add(Reg::try_from(offset).ok()?)?;
        let last = program[..call]
            .iter()
            .rposition(|op| writes(op, register))?;
        match program[last] {
            LinearOp::Const { dst, value } if dst == register => {
                values.push(value);
                definitions.push(last);
            }
            _ => return None,
        }
    }
    Some((values, definitions))
}

/// Whether any operation other than the call reads a register of the range
/// while it holds the value of its own defining `Const`: from that definition
/// until the register is written again.
fn constant_read_elsewhere(
    program: &[LinearOp],
    reads: &[Vec<Reg>],
    call: usize,
    start: Reg,
    definitions: &[usize],
) -> bool {
    definitions.iter().enumerate().any(|(offset, &defined_by)| {
        let Some(register) = Reg::try_from(offset)
            .ok()
            .and_then(|offset| start.checked_add(offset))
        else {
            return true;
        };
        for (index, op) in program.iter().enumerate().skip(defined_by + 1) {
            if index != call && reads[index].contains(&register) {
                return true;
            }
            if writes(op, register) {
                return false;
            }
        }
        false
    })
}

fn writes(op: &LinearOp, register: Reg) -> bool {
    op.dst_register()
        .is_some_and(|dst| register >= dst && ((register - dst) as usize) < op.dst_register_count())
}

/// Search once for the newest write. The caller still verifies that its
/// definition, or its contiguous load group, covers the full argument.
fn last_overlapping_definition(
    program: &[LinearOp],
    call: usize,
    start: Reg,
    count: usize,
) -> Option<usize> {
    let start = start as usize;
    let end = start.checked_add(count)?;
    program[..call].iter().rposition(|op| {
        op.dst_register().is_some_and(|dst| {
            let dst = dst as usize;
            dst < end && start < dst.saturating_add(op.dst_register_count())
        })
    })
}

fn definitions_and_source(
    program: &[LinearOp],
    defined_by: usize,
    start: Reg,
    count: usize,
    stable_coordinates: bool,
) -> Option<(Range<usize>, PassedCallInputSource)> {
    let scalar_source = match program[defined_by] {
        LinearOp::LoadP { index, .. } => Some((TensorInputKind::P, index)),
        LinearOp::LoadY { index, .. } if stable_coordinates => Some((TensorInputKind::Y, index)),
        _ => None,
    };
    if let Some((kind, index)) = scalar_source {
        if count < 2 {
            return None;
        }
        let end = defined_by + 1;
        let first = end.checked_sub(count)?;
        let source_start = index.checked_sub(count - 1)?;
        // These are consecutive scalar loads. No operation can overwrite or
        // observe one of the registers between the first and last definition.
        let contiguous = program[first..end].iter().enumerate().all(|(offset, op)| {
            let (dst, index) = match (kind, op) {
                (TensorInputKind::P, LinearOp::LoadP { dst, index })
                | (TensorInputKind::Y, LinearOp::LoadY { dst, index }) => (*dst, *index),
                _ => return false,
            };
            dst.checked_sub(start).map(|i| i as usize) == Some(offset)
                && index.checked_sub(source_start) == Some(offset)
        });
        let source = match kind {
            TensorInputKind::P => PassedCallInputSource::Parameters {
                start: source_start,
            },
            TensorInputKind::Y => PassedCallInputSource::Coordinates {
                start: source_start,
            },
        };
        return contiguous.then_some((first..end, source));
    }
    let source = source_of(program, defined_by, start, count, stable_coordinates)?;
    Some((defined_by..defined_by + 1, source))
}

fn source_of(
    program: &[LinearOp],
    defined_by: usize,
    start: Reg,
    count: usize,
    stable_coordinates: bool,
) -> Option<PassedCallInputSource> {
    match &program[defined_by] {
        LinearOp::TensorLoad {
            dst_start,
            input,
            input_start,
            count: loaded,
            seed_start: None,
            lanes: 1,
        } if *dst_start == start && *loaded == count => match input {
            TensorInputKind::P => Some(PassedCallInputSource::Parameters {
                start: *input_start,
            }),
            TensorInputKind::Y if stable_coordinates => Some(PassedCallInputSource::Coordinates {
                start: *input_start,
            }),
            TensorInputKind::Y => None,
        },
        LinearOp::TensorFill {
            dst_start,
            value_start,
            count: filled,
            lanes: 1,
        } if *dst_start == start && *filled == count => {
            let constant = program[..defined_by]
                .iter()
                .rposition(|op| writes(op, *value_start))?;
            match program[constant] {
                LinearOp::Const { dst, value }
                    if dst == *value_start && value.to_bits() == 0.0f64.to_bits() =>
                {
                    Some(PassedCallInputSource::Zeros)
                }
                _ => None,
            }
        }
        _ => None,
    }
}

/// Whether any operation after the definition, other than the call, reads a
/// register of the range before that register is written again.
fn read_elsewhere(
    program: &[LinearOp],
    reads: &[Vec<Reg>],
    (defined_by, call): (usize, usize),
    start: Reg,
    count: usize,
) -> bool {
    let mut live: Vec<bool> = vec![true; count];
    let mut remaining = count;
    let reads_live = |live: &[bool], register: Reg| {
        let offset = (register as usize).wrapping_sub(start as usize);
        offset < count && live[offset]
    };
    for (index, op) in program.iter().enumerate().skip(defined_by + 1) {
        if index != call
            && reads[index]
                .iter()
                .any(|&register| reads_live(&live, register))
        {
            return true;
        }
        if let Some(dst) = op.dst_register() {
            let write_start = (dst as usize).saturating_sub(start as usize).min(count);
            let write_end = (dst as usize)
                .saturating_add(op.dst_register_count())
                .saturating_sub(start as usize)
                .min(count);
            for alive in &mut live[write_start..write_end] {
                remaining -= usize::from(std::mem::take(alive));
            }
        }
        if remaining == 0 {
            return false;
        }
    }
    false
}

fn overlaps_other_input(starts: &[Reg], widths: &[usize], input: usize) -> bool {
    let (start, end) = (
        starts[input] as usize,
        starts[input] as usize + widths[input],
    );
    starts
        .iter()
        .zip(widths)
        .enumerate()
        .any(|(other, (&s, &w))| other != input && (s as usize) < end && start < s as usize + w)
}

#[cfg(test)]
mod tests;
