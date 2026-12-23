//! Register packing of a straight-line program by value lifetime.
//!
//! Lowering numbers registers so every value has its own: a program of many
//! short-lived values needs a register file as wide as all of them at once,
//! which a generated C function holds as one stack array. Packing lets values
//! whose lifetimes do not meet share registers, so the array is as wide as the
//! values live at one time.
//!
//! Registers an operation reads or writes as one range must keep their
//! relative offsets, so overlapping ranges are merged into one chunk that
//! moves as a whole. A chunk lives from the first to the last operation that
//! touches it, and two chunks whose lifetimes meet, even at one operation,
//! never share a register, so no operation reads a register it also writes
//! unless the original program did.
//!
//! Only single registers share: a chunk of several registers, a range the C
//! code walks in a loop, keeps registers no other chunk takes. A C compiler
//! that sees a range's slots reused by later values can no longer rule out
//! an overlap between the loop and those accesses, and reloads and stores
//! values it would keep in machine registers.

use std::collections::BTreeSet;

use super::*;
use crate::tangent_lanes::operands::{Operand, destination, visit_operands};
use crate::workspace_ranges::{WorkspaceLifetime, check_ranges};

/// The checked lifetimes of contiguous scalar-program register chunks.
pub struct RegisterPackingRequest<'a> {
    program: &'a [LinearOp],
    omitted: Omitted,
    chunks: Chunks,
    lifetimes: Vec<WorkspaceLifetime>,
}

impl<'a> RegisterPackingRequest<'a> {
    /// A stream with nested programs, folds or random streams is outside the
    /// register operand inventory this request can relocate.
    pub fn new(program: &'a [LinearOp]) -> Option<Self> {
        Self::owning(program, Omitted::default())
    }

    /// The registers of `program` as a renderer emits it that passes each
    /// of `passed` (`passed_pure_call_inputs`) where its values already are
    /// and does not emit the operation that defines it. Neither that
    /// operation nor that call operand owns a register: both keep the
    /// registers they were issued, which such a renderer never names.
    /// `None` also when an entry names no input of a pure call.
    pub fn passing(program: &'a [LinearOp], passed: &[PassedCallInput]) -> Option<Self> {
        let mut omitted = Omitted::default();
        for input in passed {
            let inputs = match program.get(input.call)? {
                LinearOp::PureCall { input_starts, .. }
                | LinearOp::PureCallDirectional { input_starts, .. }
                | LinearOp::PureCallObservation { input_starts, .. } => input_starts.len(),
                _ => return None,
            };
            if input.input >= inputs
                || input.definitions.is_empty()
                || input.definitions.end > input.call
            {
                return None;
            }
            omitted.operations.extend(input.definitions.clone());
            omitted.operands.insert((input.call, input.input));
        }
        Self::owning(program, omitted)
    }

    fn owning(program: &'a [LinearOp], omitted: Omitted) -> Option<Self> {
        let touches = program
            .iter()
            .enumerate()
            .map(|(index, op)| register_spans(&omitted, index, op))
            .collect::<Option<Vec<_>>>()?;
        let chunks = Chunks::merge(touches.iter().flatten().copied());
        let lifetimes = chunks.lifetimes(&touches)?;
        Some(Self {
            program,
            omitted,
            chunks,
            lifetimes,
        })
    }

    pub fn lifetimes(&self) -> &[WorkspaceLifetime] {
        &self.lifetimes
    }

    /// One past the highest register an owned operand names as issued: the
    /// register file the program needs unpacked.
    pub fn issued_extent(&self) -> usize {
        self.chunks.ends.last().copied().unwrap_or(0)
    }

    /// Relocate only a complete placement which fits and narrows the program.
    /// Every other operation field and the execution order stay the same.
    pub fn check(&self, bases: &[usize], extent: usize) -> Option<Vec<LinearOp>> {
        check_ranges(&self.lifetimes, bases, extent)?;
        if extent >= self.issued_extent() {
            return None;
        }
        let relocate = |register: &mut Reg| {
            let chunk = self.chunks.of(*register as usize);
            let packed = bases[chunk] + (*register as usize - self.chunks.starts[chunk]);
            if let Ok(packed) = Reg::try_from(packed) {
                *register = packed;
            }
        };
        let mut packed = self.program.to_vec();
        for (index, op) in packed.iter_mut().enumerate() {
            visit_owned(&self.omitted, index, op, &mut |register, _| {
                relocate(register)
            });
        }
        Some(packed)
    }
}

/// The operations a renderer does not emit and the call operands, as
/// (call, input), it does not read from registers.
#[derive(Default)]
struct Omitted {
    operations: BTreeSet<usize>,
    operands: BTreeSet<(usize, usize)>,
}

/// Visit every register range `op`, at `index`, owns: its operands, then
/// its destination with the registers it writes. `false` when they are not
/// enumerable.
fn visit_owned(
    omitted: &Omitted,
    index: usize,
    op: &mut LinearOp,
    visit: &mut impl FnMut(&mut Reg, Operand),
) -> bool {
    if omitted.operations.contains(&index) {
        return true;
    }
    let count = op.dst_register_count();
    let mut ordinal = 0;
    let mut operand = |register: &mut Reg, shape: Operand| {
        if !omitted.operands.contains(&(index, ordinal)) {
            visit(register, shape);
        }
        ordinal += 1;
    };
    let (enumerated, dst) = match op {
        // An observation reads its inputs as a pure call does and writes
        // one register per assertion predicate.
        LinearOp::PureCallObservation {
            dst_start,
            input_starts,
            site,
        } => {
            for (start, ty) in input_starts.iter_mut().zip(site.value_site().inputs()) {
                operand(start, range(ty.scalar_count() as usize));
            }
            (true, Some(dst_start))
        }
        _ => {
            let enumerated = visit_operands(op, &mut operand);
            (enumerated, destination(op))
        }
    };
    if let Some(dst) = dst {
        visit(dst, range(count));
    }
    enumerated
}

const fn range(count: usize) -> Operand {
    Operand::Strided {
        count,
        stride: 1,
        lanes: 1,
    }
}

/// The register ranges `[start, end)` `op` owns, or `None` when they are not
/// enumerable, overflow, or are empty: an empty range covers no register,
/// so its start belongs to no chunk.
fn register_spans(omitted: &Omitted, index: usize, op: &LinearOp) -> Option<Vec<(usize, usize)>> {
    let mut op = op.clone();
    let mut spans = Vec::new();
    let mut valid = true;
    let enumerated = visit_owned(
        omitted,
        index,
        &mut op,
        &mut |register, operand| match operand.span().and_then(|len| span(*register, len)) {
            Some(Some(range)) => spans.push(range),
            Some(None) | None => valid = false,
        },
    );
    (enumerated && valid).then_some(spans)
}

/// `[start, start + len)`, `None` inside when empty, or `None` on overflow.
fn span(start: Reg, len: usize) -> Option<Option<(usize, usize)>> {
    if len == 0 {
        return Some(None);
    }
    let start = start as usize;
    let end = start.checked_add(len)?;
    Reg::try_from(end - 1).ok()?;
    Some(Some((start, end)))
}

/// Disjoint register chunks `[starts[k], ends[k])`, ascending.
struct Chunks {
    starts: Vec<usize>,
    ends: Vec<usize>,
}

impl Chunks {
    /// Merge every overlapping range into one chunk.
    fn merge(ranges: impl Iterator<Item = (usize, usize)>) -> Self {
        let mut ranges = ranges.collect::<Vec<_>>();
        ranges.sort_unstable();
        let mut chunks = Self {
            starts: Vec::new(),
            ends: Vec::new(),
        };
        for (start, end) in ranges {
            match chunks.ends.last_mut() {
                Some(last) if start < *last => *last = (*last).max(end),
                _ => {
                    chunks.starts.push(start);
                    chunks.ends.push(end);
                }
            }
        }
        chunks
    }

    /// The chunk holding `register`, which some range of the program covers.
    fn of(&self, register: usize) -> usize {
        self.starts.partition_point(|&start| start <= register) - 1
    }

    /// Wide ranges stay live across the full stream, so a compiler can keep
    /// scalar and array storage independent. Scalars retain exact last uses.
    fn lifetimes(&self, touches: &[Vec<(usize, usize)>]) -> Option<Vec<WorkspaceLifetime>> {
        let count = self.starts.len();
        let mut first = vec![usize::MAX; count];
        let mut last = vec![0usize; count];
        for (index, spans) in touches.iter().enumerate() {
            for &(start, _) in spans {
                let chunk = self.of(start);
                first[chunk] = first[chunk].min(index);
                last[chunk] = last[chunk].max(index);
            }
        }
        (0..count)
            .map(|chunk| {
                let width = self.ends[chunk] - self.starts[chunk];
                let (first, last) = if width == 1 {
                    (first[chunk].checked_add(1)?, last[chunk].checked_add(1)?)
                } else {
                    (0, touches.len())
                };
                Some(WorkspaceLifetime { width, first, last })
            })
            .collect()
    }
}

#[cfg(test)]
mod tests;
