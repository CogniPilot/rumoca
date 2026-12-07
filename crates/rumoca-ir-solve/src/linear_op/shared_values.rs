//! Shared-value segments of an ordered assignment-program sequence
//! (SPEC_0043 §6a).
//!
//! The programs of one exact refresh schedule or causal chain run in order,
//! each storing its outputs into solver slots later programs may read.
//! Consecutive fusible programs are concatenated into one segment: each
//! program's registers are offset into one register file, a value an earlier
//! operation of the segment already computed is read from its register
//! instead of recomputed, and a load of a slot the segment already stored
//! reads the stored register. A closed segment keeps only the registers it
//! uses, renumbered in order. The checker evaluates the original programs and
//! the segments over one hash-consed term table and requires identical output
//! and final slot terms.

mod checking;
pub(super) mod operation_identity;
mod registers;
mod shape;
mod symbolic;
#[cfg(test)]
mod tests;

use std::collections::{HashMap, HashSet};

use registers::{
    RegisterSet, RegisterTable, Role, compact_registers, read_registers, renamable, visit_registers,
};
use shape::{ShapeKey, ValueShape, value_shape};
use symbolic::{SymbolicSlots, Term, Terms, ValueKey};

use super::*;

/// Compare outputs under the existing exact, register-independent term proof.
/// Each program reads the same entry slots; neither program commits into the
/// other's symbolic environment. An unsupported operation cannot prove equality.
pub(crate) fn check_same_output(
    left: &[LinearOp],
    left_output: usize,
    right: &[LinearOp],
    right_output: usize,
) -> Result<(), SharedValueError> {
    check_same_output_transformed(left, left_output, right, right_output, |_, op| {
        Some(std::borrow::Cow::Borrowed(op))
    })
}

/// Stream an affine view into the same checker. It retains one transient op,
/// never a pointwise program or a second symbolic evaluator.
pub(crate) fn check_same_output_transformed<'a>(
    left: &'a [LinearOp],
    left_output: usize,
    right: &[LinearOp],
    right_output: usize,
    transform: impl FnMut(usize, &'a LinearOp) -> Option<std::borrow::Cow<'a, LinearOp>>,
) -> Result<(), SharedValueError> {
    let mut terms = Terms::default();
    let evaluate = |terms: &mut Terms, ops: &[LinearOp], output: usize| {
        ScalarProgramRegisterFlow::derive(ops).ok()?;
        let targets = (0..crate::ScalarProgramBlock::program_output_count(ops)).collect::<Vec<_>>();
        SymbolicSlots::value_proof()
            .run(terms, ops, &targets)?
            .get(output)
            .copied()
    };
    ScalarProgramRegisterFlow::derive(left).map_err(|_| SharedValueError::Unevaluable)?;
    let targets = (0..crate::ScalarProgramBlock::program_output_count(left)).collect::<Vec<_>>();
    let a = SymbolicSlots::value_proof()
        .run_transformed(&mut terms, left, &targets, transform)
        .and_then(|outputs| outputs.get(left_output).copied())
        .ok_or(SharedValueError::Unevaluable)?;
    let b = evaluate(&mut terms, right, right_output).ok_or(SharedValueError::Unevaluable)?;
    if a != b {
        return Err(SharedValueError::Output {
            index: right_output,
        });
    }
    Ok(())
}

/// Most registers one segment's register file may hold. A program that would
/// exceed it starts the next segment, and every value that segment recomputes
/// because the earlier one is closed is recorded.
pub const SHARED_VALUE_REGISTER_CAP: usize = 8192;

/// One program of an ordered assignment sequence: its operations and the
/// solver slot each output stores into, in output order.
#[derive(Clone, Copy, Debug)]
pub struct AssignmentProgram<'a> {
    pub ops: &'a [LinearOp],
    pub targets: &'a [usize],
}

/// One segment: a program storing into `targets` in output order.
#[derive(Clone, Debug, PartialEq)]
pub struct SharedValueSegment {
    ops: Vec<LinearOp>,
    targets: Vec<usize>,
    first_program: usize,
}

impl SharedValueSegment {
    #[must_use]
    pub fn ops(&self) -> &[LinearOp] {
        &self.ops
    }

    #[must_use]
    pub fn targets(&self) -> &[usize] {
        &self.targets
    }

    /// The sequence position of the first program the segment holds.
    #[must_use]
    pub const fn first_program(&self) -> usize {
        self.first_program
    }
}

/// A value a segment recomputes because an earlier segment holding it was
/// closed at [`SHARED_VALUE_REGISTER_CAP`].
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct CappedValue {
    pub segment: usize,
    pub operation: &'static str,
}

/// The shared-value segments of one ordered assignment sequence.
#[derive(Clone, Debug, Default, PartialEq)]
pub struct SharedValueSegments {
    segments: Vec<SharedValueSegment>,
    shared: usize,
    capped: Vec<CappedValue>,
}

/// Why segments are not an equivalent form of their programs.
#[derive(Clone, Debug, PartialEq, Eq)]
pub enum SharedValueError {
    /// A program or segment cannot be evaluated symbolically.
    Unevaluable,
    /// The segments store a different number of outputs.
    OutputCount,
    /// Output `index`, in sequence order, is a different value.
    Output { index: usize },
    /// A solver slot ends with a different value.
    FinalSlot { slot: usize },
}

impl SharedValueSegments {
    /// The segments of `programs`, in order.
    #[must_use]
    pub fn derive(programs: &[AssignmentProgram<'_>]) -> Self {
        let mut builder = Builder::default();
        for (index, program) in programs.iter().enumerate() {
            match FusibleProgram::classify(program.ops) {
                Some(fusible) => builder.append(index, program.targets, &fusible),
                None => builder.push_opaque(index, program),
            }
        }
        if builder.violated {
            return Self::unshared(programs);
        }
        builder.finish()
    }

    /// Every program as its own unchanged segment: the sharing a violated
    /// construction invariant declines to, which shares nothing and so
    /// proves itself.
    fn unshared(programs: &[AssignmentProgram<'_>]) -> Self {
        Self {
            segments: programs
                .iter()
                .enumerate()
                .map(|(index, program)| SharedValueSegment {
                    ops: program.ops.to_vec(),
                    targets: program.targets.to_vec(),
                    first_program: index,
                })
                .collect(),
            shared: 0,
            capped: Vec::new(),
        }
    }

    /// Evaluate `programs` and the segments symbolically and require every
    /// output, in order, and every final slot to be the identical term.
    fn check_symbolically(
        programs: &[AssignmentProgram<'_>],
        segments: &[SharedValueSegment],
    ) -> Result<(), SharedValueError> {
        let mut terms = Terms::default();
        let mut original = SymbolicSlots::default();
        let mut expected = Vec::new();
        for program in programs {
            let outputs = original
                .run(&mut terms, program.ops, program.targets)
                .ok_or(SharedValueError::Unevaluable)?;
            expected.extend(outputs);
        }
        let mut shared = SymbolicSlots::default();
        let mut found = Vec::new();
        for segment in segments {
            let outputs = shared
                .run(&mut terms, &segment.ops, &segment.targets)
                .ok_or(SharedValueError::Unevaluable)?;
            found.extend(outputs);
        }
        if expected.len() != found.len() {
            return Err(SharedValueError::OutputCount);
        }
        if let Some(index) = expected.iter().zip(&found).position(|(a, b)| a != b) {
            return Err(SharedValueError::Output { index });
        }
        let (before, after) = (original.final_slots(), shared.final_slots());
        if let Some(&slot) = before
            .keys()
            .find(|slot| before.get(slot) != after.get(slot))
        {
            return Err(SharedValueError::FinalSlot { slot });
        }
        if let Some(&slot) = after.keys().find(|slot| !before.contains_key(slot)) {
            return Err(SharedValueError::FinalSlot { slot });
        }
        Ok(())
    }

    #[must_use]
    pub fn segments(&self) -> &[SharedValueSegment] {
        &self.segments
    }

    /// Operations the segments no longer compute.
    #[must_use]
    pub const fn shared_operations(&self) -> usize {
        self.shared
    }

    /// Values recomputed because a segment closed at the register cap.
    #[must_use]
    pub fn capped(&self) -> &[CappedValue] {
        &self.capped
    }
}

/// One scalar program with each value computed once: the single-program
/// segment of a fusible program when it has no more operations, and the
/// program unchanged otherwise. Outputs keep their order, and no load reads
/// one back, since a program's stores commit only after it runs.
#[must_use]
pub fn share_program_values(program: Vec<LinearOp>) -> Vec<LinearOp> {
    let shared = {
        let Some(fusible) = FusibleProgram::classify(&program) else {
            return program;
        };
        let targets = (0..crate::ScalarProgramBlock::program_output_count(&program))
            .map(|output| usize::MAX - output)
            .collect::<Vec<_>>();
        let mut builder = Builder::default();
        builder.append(0, &targets, &fusible);
        if builder.violated {
            return program;
        }
        admit_proven(builder.finish(), &program, &targets)
    };
    match shared {
        Some(segment) if segment.ops.len() <= program.len() => segment.ops,
        _ => program,
    }
}

/// Sharings whose proof failed, so their program kept its unshared operations.
static SHARED_VALUE_PROOF_FAILURES: std::sync::atomic::AtomicU64 =
    std::sync::atomic::AtomicU64::new(0);

/// How many single-program sharings failed their proof in this process. Each
/// is a construction defect: the program runs unshared, and the count makes
/// that visible to the harness that reports it.
#[must_use]
pub fn shared_value_proof_failures() -> u64 {
    SHARED_VALUE_PROOF_FAILURES.load(std::sync::atomic::Ordering::Relaxed)
}

/// The single segment of `shared` when it proves equal to `program`; a failed
/// proof is counted and admits nothing, since the program as written is its
/// own proof.
fn admit_proven(
    shared: SharedValueSegments,
    program: &[LinearOp],
    targets: &[usize],
) -> Option<SharedValueSegment> {
    let proven = shared.check(&[AssignmentProgram {
        ops: program,
        targets,
    }]);
    if proven.is_err() {
        SHARED_VALUE_PROOF_FAILURES.fetch_add(1, std::sync::atomic::Ordering::Relaxed);
        return None;
    }
    shared.segments.into_iter().next()
}

/// A program a segment may absorb, classified once: every operation is a
/// load, a copy, an output store, or a renamable value, every register is
/// written once, and the program's register flow validates.
struct FusibleProgram<'a> {
    steps: Vec<Step<'a>>,
    registers: usize,
}

/// One classified operation of a fusible program.
enum Step<'a> {
    LoadSlot {
        dst: Reg,
        index: usize,
    },
    LoadSlots {
        op: &'a LinearOp,
        dst: Reg,
        first: usize,
        count: usize,
    },
    Copy {
        dst: Reg,
        src: Reg,
    },
    Store(Vec<Reg>),
    Value {
        op: &'a LinearOp,
        shape: ValueShape,
        dst: Reg,
        count: usize,
    },
}

impl<'a> FusibleProgram<'a> {
    fn classify(ops: &'a [LinearOp]) -> Option<Self> {
        // The scalar sharing construction does not own a native range's
        // lanes. Keep its canonical program intact rather than expanding a
        // range into scalar stores and rediscovering it later.
        if checking::native_range(ops) {
            return None;
        }
        let registers = ScalarProgramRegisterFlow::derive(ops)
            .ok()?
            .register_count();
        let mut written = RegisterSet::default();
        let mut steps = Vec::with_capacity(ops.len());
        for op in ops {
            let start = op.dst_register().map_or(0, |start| start as usize);
            let count = op.dst_register().map_or(0, |_| op.dst_register_count());
            if !(start..start + count).all(|register| {
                Reg::try_from(register).is_ok_and(|register| written.insert(register))
            }) {
                return None;
            }
            steps.push(Step::classify(op)?);
        }
        Some(Self { steps, registers })
    }
}

impl<'a> Step<'a> {
    fn classify(op: &'a LinearOp) -> Option<Self> {
        Some(match *op {
            LinearOp::LoadY { dst, index } => Self::LoadSlot { dst, index },
            LinearOp::Move { dst, src } => Self::Copy { dst, src },
            LinearOp::StoreOutput { src } => Self::Store(vec![src]),
            LinearOp::StoreOutputRange {
                start,
                count,
                stride,
            } => Self::Store(
                (0..count)
                    .map(|ordinal| start + (ordinal * stride) as Reg)
                    .collect(),
            ),
            _ => match y_tensor_load(op) {
                Some((dst, first, count)) => Self::LoadSlots {
                    op,
                    dst,
                    first,
                    count,
                },
                None if renamable(op) => Self::Value {
                    op,
                    shape: value_shape(op)?,
                    dst: op.dst_register()?,
                    count: op.dst_register_count(),
                },
                None => return None,
            },
        })
    }
}

/// The destination, first slot, and count of a primal solver-Y tensor load.
fn y_tensor_load(op: &LinearOp) -> Option<(Reg, usize, usize)> {
    match *op {
        LinearOp::TensorLoad {
            dst_start,
            input: TensorInputKind::Y,
            input_start,
            count,
            seed_start: None,
            lanes: 1,
        } => Some((dst_start, input_start, count)),
        _ => None,
    }
}

/// The segment under construction and the sequence's committed state.
#[derive(Default)]
struct Builder {
    terms: Terms,
    slots: SymbolicSlots,
    done: Vec<SharedValueSegment>,
    shared: usize,
    capped: Vec<CappedValue>,
    /// Values of segments closed at the cap.
    closed: HashSet<ValueKey>,
    segment: Segment,
    /// Whether a register or output the classification proved present was
    /// absent: the sharing declines as a whole.
    violated: bool,
}

/// The consecutive registers one value's outputs occupy.
#[derive(Clone, Copy, Debug)]
struct RegisterRun {
    start: Reg,
    count: usize,
}

impl RegisterRun {
    fn registers(self) -> impl Iterator<Item = Reg> {
        (0..self.count).map(move |offset| self.start + offset as Reg)
    }
}

/// One open segment: its operations, targets, and value table.
#[derive(Default)]
struct Segment {
    ops: Vec<LinearOp>,
    targets: Vec<usize>,
    first_program: usize,
    registers: usize,
    /// Value key to the registers holding its outputs.
    values: HashMap<ValueKey, RegisterRun>,
    /// Term of every register the segment wrote.
    terms: RegisterTable<Term>,
    /// Slots stored so far and the register holding each.
    stored: HashMap<usize, Reg>,
}

impl Builder {
    /// Append a fusible program to the open segment, first closing it when
    /// the registers the program may add to those the segment uses would
    /// exceed the cap, unless the program reads a call value the segment
    /// already holds: a call costs its body, which no register count bounds,
    /// while any other value costs about its registers to recompute. The
    /// program's offset must be a register.
    fn append(&mut self, index: usize, targets: &[usize], program: &FusibleProgram<'_>) {
        let fits = self.segment.terms.len() + program.registers <= SHARED_VALUE_REGISTER_CAP;
        let joins = fits || self.segment.ops.is_empty() || self.holds_call_of(program);
        let base = match Reg::try_from(self.segment.registers) {
            Ok(base) if joins => base,
            _ => {
                self.close(true);
                0
            }
        };
        if self.segment.ops.is_empty() {
            self.segment.first_program = index;
        }
        self.segment.registers += program.registers;
        let mut program_builder = ProgramBuilder {
            builder: self,
            base,
            map: RegisterTable::default(),
            output: 0,
            targets,
        };
        for step in &program.steps {
            program_builder.step(step);
        }
        self.segment.targets.extend_from_slice(targets);
    }

    /// Whether `program` calls an owner on inputs whose terms are those of a
    /// call the open segment holds: its operands are evaluated symbolically
    /// against the segment, as appending would, without changing it.
    fn holds_call_of(&mut self, program: &FusibleProgram<'_>) -> bool {
        let mut map = RegisterTable::<Term>::default();
        program
            .steps
            .iter()
            .any(|step| self.probe_held_call(step, &mut map))
    }

    /// Record the terms `step` writes in `map`; `true` when it is a call the
    /// open segment holds.
    fn probe_held_call(&mut self, step: &Step<'_>, map: &mut RegisterTable<Term>) -> bool {
        let (key, dst, count) = match *step {
            Step::LoadSlot { dst, index } => {
                let term = self.slot_term(index);
                map.insert(dst, term);
                return false;
            }
            Step::LoadSlots {
                dst, first, count, ..
            } => {
                for offset in 0..count {
                    let term = self.slot_term(first + offset);
                    map.insert(dst + offset as Reg, term);
                }
                return false;
            }
            Step::Copy { dst, src } => {
                match map.get(src) {
                    Some(term) => map.insert(dst, term),
                    None => map.remove(dst),
                }
                return false;
            }
            Step::Store(_) => return false,
            Step::Value {
                op,
                ref shape,
                dst,
                count,
            } => {
                // `FusibleProgram::classify` admits only programs whose register
                // flow defines every read first; a register with no term would
                // match nothing the segment holds.
                let Some(operands) = shape
                    .operands
                    .iter()
                    .map(|&(field, register)| Some((field, map.get(register)?)))
                    .collect::<Option<Vec<_>>>()
                else {
                    return false;
                };
                let key = self.terms.key(&shape.shape, operands, count);
                if matches!(op, LinearOp::PureCall { .. }) && self.segment.values.contains_key(&key)
                {
                    return true;
                }
                (key, dst, count)
            }
        };
        for offset in 0..count {
            let Some(term) = Terms::value(&key, offset) else {
                return false;
            };
            map.insert(dst + offset as Reg, term);
        }
        false
    }

    /// The term a load of `index` reads in the open segment: the value the
    /// segment stored there, or the slot as the sequence found it.
    fn slot_term(&mut self, index: usize) -> Term {
        match self
            .segment
            .stored
            .get(&index)
            .and_then(|&register| self.segment.terms.get(register))
        {
            Some(term) => term,
            None => self.slots.slot(&mut self.terms, index),
        }
    }

    fn push_opaque(&mut self, index: usize, program: &AssignmentProgram<'_>) {
        self.close(false);
        if checking::native_range(program.ops) {
            // A native identity barrier commits its original program. Later
            // scalar sharing proves itself for arbitrary incoming slots and
            // cannot depend on terms obtained by expanding this range.
            self.terms = Terms::default();
            self.slots = SymbolicSlots::default();
            self.closed.clear();
        } else {
            let _ = self
                .slots
                .run(&mut self.terms, program.ops, program.targets);
        }
        self.done.push(SharedValueSegment {
            ops: program.ops.to_vec(),
            targets: program.targets.to_vec(),
            first_program: index,
        });
    }

    /// Close the open segment: drop dead operations and commit its stores.
    fn close(&mut self, at_cap: bool) {
        let segment = std::mem::take(&mut self.segment);
        if segment.ops.is_empty() {
            return;
        }
        let stored = segment
            .targets
            .iter()
            .map(|target| {
                segment
                    .stored
                    .get(target)
                    .and_then(|&register| segment.terms.get(register))
            })
            .collect::<Option<Vec<_>>>();
        if let Some(stored) = stored {
            self.slots.commit(&segment.targets, &stored);
        }
        if at_cap {
            self.closed.extend(segment.values.into_keys());
        }
        self.done.push(SharedValueSegment {
            ops: compact_registers(without_dead_operations(segment.ops)),
            targets: segment.targets,
            first_program: segment.first_program,
        });
    }

    fn finish(mut self) -> SharedValueSegments {
        self.close(false);
        SharedValueSegments {
            segments: self.done,
            shared: self.shared,
            capped: self.capped,
        }
    }
}

/// One program being appended to the open segment.
struct ProgramBuilder<'a, 'p> {
    builder: &'a mut Builder,
    base: Reg,
    /// Program register to the segment register holding its value.
    map: RegisterTable<Reg>,
    output: usize,
    targets: &'p [usize],
}

impl ProgramBuilder<'_, '_> {
    fn step(&mut self, step: &Step<'_>) {
        match step {
            &Step::LoadSlot { dst, index } => self.load_slot(dst, index),
            &Step::LoadSlots {
                op,
                dst,
                first,
                count,
            } => self.load_slots(op, dst, first, count),
            // A copy names the value it copies; a range reading it gathers
            // the value into place.
            &Step::Copy { dst, src } => match self.map.get(src) {
                Some(held) => self.map.insert(dst, held),
                None => self.violate(),
            },
            Step::Store(registers) => self.store_all(registers),
            &Step::Value {
                op,
                ref shape,
                dst,
                count,
            } => self.value(op, shape, dst, count),
        }
    }

    /// Record that a register or output the classification proved present is
    /// not: the builder declines the whole sharing rather than drop the
    /// operation.
    fn violate(&mut self) {
        self.builder.violated = true;
    }

    fn segment(&mut self) -> &mut Segment {
        &mut self.builder.segment
    }

    /// Store the value each of `registers` holds, in output order.
    fn store_all(&mut self, registers: &[Reg]) {
        let Some(held) = registers
            .iter()
            .map(|register| self.map.get(*register))
            .collect::<Option<Vec<_>>>()
        else {
            return self.violate();
        };
        for register in held {
            self.store(register);
        }
    }

    fn store(&mut self, register: Reg) {
        let Some(&target) = self.targets.get(self.output) else {
            return self.violate();
        };
        self.output += 1;
        let segment = self.segment();
        segment.ops.push(LinearOp::StoreOutput { src: register });
        segment.stored.insert(target, register);
    }

    /// Emit `op` with its destination at this program's offset, recording the
    /// term of every register it writes.
    fn emit(&mut self, op: LinearOp, key: &ValueKey, dst: Reg, count: usize) {
        let Some(terms) = (0..count)
            .map(|offset| Terms::value(key, offset))
            .collect::<Option<Vec<_>>>()
        else {
            return self.violate();
        };
        let run = RegisterRun {
            start: self.base + dst,
            count,
        };
        for ((offset, register), term) in run.registers().enumerate().zip(terms) {
            self.segment().terms.insert(register, term);
            self.map.insert(dst + offset as Reg, register);
        }
        self.segment().ops.push(op);
        self.segment().values.insert(*key, run);
    }

    /// Read `dst` from the registers `run` computed earlier: nothing is
    /// emitted.
    fn reuse(&mut self, dst: Reg, run: RegisterRun) {
        for (offset, register) in run.registers().enumerate() {
            self.map.insert(dst + offset as Reg, register);
        }
        self.builder.shared += 1;
    }

    fn term(&self, register: Reg) -> Option<Term> {
        self.builder.segment.terms.get(self.map.get(register)?)
    }

    fn load_slot(&mut self, dst: Reg, index: usize) {
        if let Some(&register) = self.builder.segment.stored.get(&index) {
            self.map.insert(dst, register);
            return;
        }
        let term = self.builder.slots.slot(&mut self.builder.terms, index);
        let key = self.builder.terms.key(&ShapeKey::Slot, vec![(0, term)], 1);
        if let Some(run) = self.builder.segment.values.get(&key).copied() {
            return self.reuse(dst, run);
        }
        let op = LinearOp::LoadY {
            dst: self.base + dst,
            index,
        };
        let register = self.base + dst;
        self.segment().terms.insert(register, term);
        self.map.insert(dst, register);
        self.segment().ops.push(op);
        self.segment().values.insert(
            key,
            RegisterRun {
                start: register,
                count: 1,
            },
        );
    }

    fn load_slots(&mut self, op: &LinearOp, dst: Reg, first: usize, count: usize) {
        let terms = (0..count)
            .map(|offset| {
                match self
                    .builder
                    .segment
                    .stored
                    .get(&(first + offset))
                    .and_then(|&register| self.builder.segment.terms.get(register))
                {
                    Some(term) => term,
                    None => self
                        .builder
                        .slots
                        .slot(&mut self.builder.terms, first + offset),
                }
            })
            .collect::<Vec<_>>();
        let key = self.builder.terms.key(
            &ShapeKey::Slots,
            terms.iter().copied().enumerate().collect(),
            count,
        );
        if let Some(run) = self.builder.segment.values.get(&key).copied() {
            return self.reuse(dst, run);
        }
        self.load_slot_runs(op, dst, first, count);
        for (offset, &term) in terms.iter().enumerate() {
            let register = self.base + dst + offset as Reg;
            self.segment().terms.insert(register, term);
            self.map.insert(dst + offset as Reg, register);
        }
        let run = RegisterRun {
            start: self.base + dst,
            count,
        };
        self.segment().values.insert(key, run);
    }

    /// Fill a contiguous destination once: committed cells are moves, while
    /// only maximal runs of unknown cells load from solver storage. Loading
    /// the whole tensor and then patching it would violate the AD SSA contract.
    fn load_slot_runs(&mut self, op: &LinearOp, dst: Reg, first: usize, count: usize) {
        let mut offset = 0;
        while offset < count {
            let register = self.base + dst + offset as Reg;
            if let Some(&stored) = self.builder.segment.stored.get(&(first + offset)) {
                self.segment().ops.push(LinearOp::Move {
                    dst: register,
                    src: stored,
                });
                offset += 1;
                continue;
            }
            let begin = offset;
            offset += 1;
            while offset < count && !self.builder.segment.stored.contains_key(&(first + offset)) {
                offset += 1;
            }
            let mut load = op.clone();
            let LinearOp::TensorLoad {
                dst_start,
                input_start,
                count,
                ..
            } = &mut load
            else {
                return self.violate();
            };
            *dst_start = register;
            *input_start = first + begin;
            *count = offset - begin;
            self.segment().ops.push(load);
        }
    }

    fn value(&mut self, op: &LinearOp, shape: &ValueShape, dst: Reg, count: usize) {
        let Some(operands) = shape
            .operands
            .iter()
            .map(|&(field, register)| Some((field, self.term(register)?)))
            .collect::<Option<Vec<_>>>()
        else {
            return self.violate();
        };
        let key = self.builder.terms.key(&shape.shape, operands, count);
        // A renamed call is value-only and its owner reads only its inputs
        // (SPEC_0043 closed-input coordinate), so identical operand terms
        // prove identical results, as for every other value.
        if let Some(run) = self.builder.segment.values.get(&key).copied() {
            return self.reuse(dst, run);
        }
        if self.builder.closed.contains(&key) {
            let segment = self.builder.done.len();
            self.builder.capped.push(CappedValue {
                segment,
                operation: op.kind_name(),
            });
        }
        let Some(renamed) = self.renamed(op, shape) else {
            return self.violate();
        };
        self.emit(renamed, &key, dst, count);
    }

    /// `op` in the segment's register file: scalar operands read the register
    /// holding their value; a range operand is first gathered at this
    /// program's offset, so every range keeps its layout.
    /// `None` when a register the operation reads holds no value.
    fn renamed(&mut self, op: &LinearOp, shape: &ValueShape) -> Option<LinearOp> {
        if shape.ranged {
            for &register in &shape.reads {
                self.gather(register)?;
            }
        }
        let (base, map, ranged) = (self.base, &self.map, shape.ranged);
        let mut renamed = op.clone();
        let mut complete = true;
        visit_registers(&mut renamed, &mut |role, register| {
            *register = match role {
                Role::Scalar if !ranged => map.get(*register).unwrap_or_else(|| {
                    complete = false;
                    *register
                }),
                _ => base + *register,
            };
        });
        complete.then_some(renamed)
    }

    /// Place the value of `register` at this program's offset.
    fn gather(&mut self, register: Reg) -> Option<()> {
        let own = self.base + register;
        let held = self.map.get(register)?;
        if own == held {
            return Some(());
        }
        let term = self.builder.segment.terms.get(held)?;
        self.segment().ops.push(LinearOp::Move {
            dst: own,
            src: held,
        });
        self.segment().terms.insert(own, term);
        self.map.insert(register, own);
        Some(())
    }
}

/// `ops` without every operation whose written registers no later operation
/// reads; output stores, operations writing nothing, and calls (whose
/// numerical failures remain observable) are kept.
fn without_dead_operations(ops: Vec<LinearOp>) -> Vec<LinearOp> {
    let mut live = RegisterSet::default();
    let mut keep = vec![false; ops.len()];
    for (index, op) in ops.iter().enumerate().rev() {
        let written = match op.dst_register() {
            Some(start) => (0..op.dst_register_count())
                .map(|offset| start + offset as Reg)
                .collect::<Vec<_>>(),
            None => Vec::new(),
        };
        let needed = written.is_empty()
            || matches!(op, LinearOp::PureCall { .. })
            || written.iter().any(|&register| live.contains(register));
        for &register in &written {
            live.remove(register);
        }
        if !needed {
            continue;
        }
        keep[index] = true;
        for register in read_registers(op).unwrap_or_default() {
            live.insert(register);
        }
    }
    ops.into_iter()
        .zip(keep)
        .filter_map(|(op, keep)| keep.then_some(op))
        .collect()
}
