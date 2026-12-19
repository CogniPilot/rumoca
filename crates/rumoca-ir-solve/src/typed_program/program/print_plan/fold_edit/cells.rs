//! The registers of one pass that keep a fold's carry cells, for a target
//! whose passes share those cells rather than own a copy of the carry. A
//! register keeps them when it loads a carried input or lies on the carry's
//! checked in-place trace; every other use of one reads single cells or a
//! view of them, so a target prints each use as a cell access.
use std::collections::{BTreeMap, BTreeSet};

use serde::Serialize;

use super::{Change, FoldEdit, SolveOperation, SolveRegisterId, SolveStorageClass, TypedProgram};

/// The cells a pass body shares with the fold's carries.
#[derive(Debug, Clone, Default, PartialEq, Eq, Serialize)]
pub struct SolvePassCells {
    /// Registers that hold a carry's cells: loads of a carried input and
    /// the carry's in-place trace through updates and conditionals.
    registers: BTreeSet<usize>,
    /// Output slots that return a carry's cells.
    slots: BTreeSet<usize>,
    /// For each two-way conditional a cell passes into, the cells of its
    /// `[if_true, otherwise]` arms, keyed by operation.
    arms: BTreeMap<usize, [SolvePassCells; 2]>,
    /// For each nested fold a cell passes into as a carry, the cells of its
    /// `[transition, early exit]` (none without an exit), keyed by operation.
    folds: BTreeMap<usize, [SolvePassCells; 2]>,
}

type ArmEdits<'edit> = BTreeMap<usize, [Vec<&'edit FoldEdit>; 2]>;

impl SolvePassCells {
    /// The cells of `program`, whose inputs `arguments` (counted among its
    /// input slots) are carry cells and whose cell outputs leave through
    /// `edits`.
    ///
    /// # Errors
    /// The operation of `program` that uses a cell other than as a read of
    /// cells, a step of its in-place trace or its output.
    pub(in crate::typed_program::program::print_plan) fn of(
        program: &TypedProgram,
        arguments: &BTreeSet<usize>,
        edits: &[&FoldEdit],
    ) -> Result<Self, usize> {
        let mut traced = BTreeSet::new();
        let mut arm_edits = ArmEdits::new();
        for edit in edits {
            let trace = match (&edit.change, edit.in_place_trace()) {
                (Change::Unchanged, _) => continue,
                (_, Some(trace)) => trace,
                (_, None) => return Err(edit.producer),
            };
            traced.extend(trace.registers().iter().copied());
            for (operation, [yes, no]) in trace.conditionals() {
                let arms = arm_edits.entry(operation).or_default();
                arms[0].push(yes);
                arms[1].push(no);
            }
        }
        let inputs: Vec<_> = program
            .slots()
            .iter()
            .filter(|slot| slot.storage() == SolveStorageClass::Input)
            .map(|slot| slot.id().index())
            .collect();
        let carried: BTreeSet<_> = arguments
            .iter()
            .filter_map(|&argument| inputs.get(argument).copied())
            .collect();
        let mut cells = Self::default();
        for (at, issued) in program.operations().iter().enumerate() {
            match issued.operation() {
                SolveOperation::Load { slot, destination } if carried.contains(&slot.index()) => {
                    cells.registers.insert(destination.index());
                }
                SolveOperation::Load { .. } => {}
                op => cells.step(program, at, op, &traced, &arm_edits)?,
            }
        }
        // Every register the trace names keeps a carry's cells, so each
        // was produced from one above.
        match traced
            .iter()
            .find(|register| !cells.registers.contains(register))
        {
            Some(&register) => Err(producer(program, register).unwrap_or_default()),
            None => Ok(cells),
        }
    }

    /// Account for operation `at` of the body, which is not a load.
    fn step(
        &mut self,
        program: &TypedProgram,
        at: usize,
        op: &SolveOperation,
        traced: &BTreeSet<usize>,
        arm_edits: &ArmEdits<'_>,
    ) -> Result<(), usize> {
        let reads = self.reads(op);
        if reads == 0 {
            return Ok(());
        }
        let cell = |register: &SolveRegisterId| self.registers.contains(&register.index());
        match op {
            // A read of cells: the aggregate is the only cell it reads.
            SolveOperation::ProjectElementDynamic { aggregate, .. }
            | SolveOperation::ProjectView { aggregate, .. }
                if cell(aggregate) && reads == 1 =>
            {
                Ok(())
            }
            // A step of the trace: the update edits the cells it consumes.
            SolveOperation::UpdateElement {
                destination,
                aggregate,
                ..
            }
            | SolveOperation::UpdateView {
                destination,
                aggregate,
                ..
            } if cell(aggregate) && reads == 1 && traced.contains(&destination.index()) => {
                self.registers.insert(destination.index());
                Ok(())
            }
            // Only an output returns cells: a local slot would carry them past
            // the trace.
            SolveOperation::Store { slot, .. }
                if slot_storage(program, slot.index()) == Some(SolveStorageClass::Output) =>
            {
                self.slots.insert(slot.index());
                Ok(())
            }
            SolveOperation::Conditional {
                condition,
                captures,
                destinations,
                if_true,
                else_ifs,
                otherwise,
            } if else_ifs.is_empty() && !cell(condition) => {
                let arguments: BTreeSet<_> = captures
                    .iter()
                    .enumerate()
                    .filter(|(_, capture)| cell(capture))
                    .map(|(argument, _)| argument)
                    .collect();
                let unedited = [Vec::new(), Vec::new()];
                let [yes, no] = arm_edits.get(&at).unwrap_or(&unedited);
                let arms = [
                    Self::of(if_true.body(), &arguments, yes).map_err(|_| at)?,
                    Self::of(otherwise.body(), &arguments, no).map_err(|_| at)?,
                ];
                // Each arm returns cells exactly for the destinations the trace
                // names, so a destination is cells whichever arm ran.
                let returns_cells = |arm: &TypedProgram, cells: &Self| {
                    outputs(arm)
                        .map(|slot| cells.slots.contains(&slot))
                        .collect::<Vec<_>>()
                };
                let traced_destinations: Vec<_> = destinations
                    .iter()
                    .map(|destination| traced.contains(&destination.index()))
                    .collect();
                if returns_cells(if_true.body(), &arms[0]) != traced_destinations
                    || returns_cells(otherwise.body(), &arms[1]) != traced_destinations
                {
                    return Err(at);
                }
                self.registers.extend(
                    destinations
                        .iter()
                        .map(|destination| destination.index())
                        .filter(|destination| traced.contains(destination)),
                );
                self.arms.insert(at, arms);
                Ok(())
            }
            SolveOperation::Fold { .. } => self.fold(program, at, op, traced, reads),
            _ => Err(at),
        }
    }

    /// Account for the nested fold `op` at `at`, which reads `reads` cells:
    /// each cell it reads is a distinct initial carry that its transition
    /// edits in place along that carry's own checked trace and returns, and
    /// the carry's destination lies on the enclosing trace; its early exit
    /// only reads them. So the pass's cells pass through the nested passes
    /// in their order, as a value would.
    fn fold(
        &mut self,
        program: &TypedProgram,
        at: usize,
        op: &SolveOperation,
        traced: &BTreeSet<usize>,
        reads: usize,
    ) -> Result<(), usize> {
        let SolveOperation::Fold {
            initial,
            captures,
            state_captures,
            destinations,
            transition,
            continuation,
            ..
        } = op
        else {
            return Err(at);
        };
        let cell = |register: &SolveRegisterId| self.registers.contains(&register.index());
        let carries: BTreeSet<usize> = (0..initial.len())
            .filter(|&carry| cell(&initial[carry]))
            .collect();
        let distinct: BTreeSet<_> = carries
            .iter()
            .map(|&carry| initial[carry].index())
            .collect();
        if !state_captures.is_empty()
            || captures.iter().any(cell)
            || distinct.len() != carries.len()
            || reads != carries.len()
            || carries
                .iter()
                .any(|&carry| !traced.contains(&destinations[carry].index()))
        {
            return Err(at);
        }
        let edits = program.print_plan().fold_edits.get(&at);
        let edits = carries
            .iter()
            .map(|&carry| edits?.iter().find(|edit| edit.output() == carry))
            .collect::<Option<Vec<_>>>()
            .ok_or(at)?;
        let body = Self::of(transition.body(), &carries, &edits).map_err(|_| at)?;
        // The transition returns cells exactly for the cell carries, so a
        // destination is cells after any number of passes.
        let returns_cells: Vec<_> = outputs(transition.body())
            .map(|slot| body.slots.contains(&slot))
            .collect();
        let cell_carries: Vec<_> = (0..initial.len())
            .map(|carry| carries.contains(&carry))
            .collect();
        if returns_cells != cell_carries {
            return Err(at);
        }
        self.registers
            .extend(carries.iter().map(|&carry| destinations[carry].index()));
        // An early exit reads the carries before a pass and returns only its
        // decision: it reads cells and neither edits nor returns them.
        let exit = match continuation {
            Some(continuation) => Self::of(continuation.body(), &carries, &[]).map_err(|_| at)?,
            None => Self::default(),
        };
        if !exit.slots.is_empty() {
            return Err(at);
        }
        self.folds.insert(at, [body, exit]);
        Ok(())
    }

    /// How many of the registers `op` reads hold cells, once per read.
    fn reads(&self, op: &SolveOperation) -> usize {
        let mut reads = 0;
        op.visit_input_registers(|register| {
            reads += usize::from(self.registers.contains(&register.index()));
        });
        reads
    }
}

/// The operation of `program` that writes `register`.
fn producer(program: &TypedProgram, register: usize) -> Option<usize> {
    program.operations().iter().position(|issued| {
        let mut writes = false;
        issued
            .operation()
            .visit_output_registers(|destination| writes |= destination.index() == register);
        writes
    })
}

fn slot_storage(program: &TypedProgram, slot: usize) -> Option<SolveStorageClass> {
    program.slots().get(slot).map(|slot| slot.storage())
}

/// The output slots of `program`, in output order.
fn outputs(program: &TypedProgram) -> impl Iterator<Item = usize> + '_ {
    program
        .slots()
        .iter()
        .filter(|slot| slot.storage() == SolveStorageClass::Output)
        .map(|slot| slot.id().index())
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::{
        SolveArithmeticProfile, SolveBinaryOperator, SolveFoldHome, SolveIntegerDomain,
        SolveRealFormat, SolveScalarType, SolveSlotAccess, SolveValueType,
    };
    use rumoca_core::{
        IndexBinderProvenance, SourceId, Span, StructuredIndexBinder, StructuredIndexDomain,
    };

    fn span(start: usize) -> Span {
        Span::from_offsets(SourceId::from_source_name("cells.alg"), start, start + 1)
    }

    /// The carry's home in `transition`: its load, then its one update.
    fn home(transition: &TypedProgram) -> Vec<Option<SolveFoldHome>> {
        let operations = transition.operations();
        let root = operations.iter().find_map(|op| match op.operation() {
            SolveOperation::Load { destination, .. } => Some(*destination),
            _ => None,
        });
        let update = operations.iter().find_map(|op| match op.operation() {
            SolveOperation::UpdateElement { destination, .. } => Some(*destination),
            _ => None,
        });
        vec![
            root.zip(update)
                .map(|(root, update)| SolveFoldHome::new(root, vec![update])),
        ]
    }

    /// `y[i] := y[i] + y[i]` over `i` in `1..=3`, the carry edited in place.
    fn doubling() -> TypedProgram {
        let profile =
            SolveArithmeticProfile::construct(SolveRealFormat::Binary64, SolveIntegerDomain::FULL);
        let vector = SolveValueType::tensor(SolveScalarType::real(profile), vec![3]).unwrap();
        TypedProgram::construct(profile, |builder| {
            let input = builder.declare_slot(
                vector.clone(),
                SolveStorageClass::Input,
                SolveSlotAccess::ReadOnly,
                span(0),
            )?;
            let output = builder.declare_slot(
                vector,
                SolveStorageClass::Output,
                SolveSlotAccess::ReadWrite,
                span(1),
            )?;
            let y = builder.load(input, span(2))?;
            let domain = StructuredIndexDomain {
                binders: vec![StructuredIndexBinder {
                    provenance: IndexBinderProvenance::Generated,
                    id: 0,
                    display_name: "i".into(),
                    lower: 1,
                    upper: 3,
                    step: 1,
                }],
            };
            let carried = builder.fold(
                domain,
                &[y],
                &[],
                span(3),
                |pass, carried, _, binders, out| {
                    let y = pass.load(carried[0], span(4))?;
                    let i = pass.load(binders[0], span(5))?;
                    let own = pass.project_element_dynamic(y, &[i], span(6))?;
                    let twice = pass.binary(SolveBinaryOperator::Add, own, own, span(7))?;
                    let next = pass.update_element(y, twice, &[i], span(8))?;
                    pass.store(out[0], next, span(9))
                },
            )?;
            builder.retain_fold_homes(home);
            builder.store(output, carried[0], span(10))
        })
        .unwrap()
    }

    #[test]
    fn a_trace_through_a_register_no_carry_load_produced_names_its_producer() {
        let program = doubling();
        let (fold, edits) = program.print_plan().fold_edit_plans().next().unwrap();
        let SolveOperation::Fold { transition, .. } = program.operations()[fold].operation() else {
            panic!("operation {fold} is the fold");
        };
        let body = transition.body();
        let edits: Vec<_> = edits.iter().collect();
        assert!(edits[0].in_place_trace().is_some());
        // With the carry an argument, its load holds the cells and the
        // whole trace follows from it.
        assert!(SolvePassCells::of(body, &BTreeSet::from([0]), &edits).is_ok());
        // Without it, no register holds the cells, so the update on the trace
        // comes from no cell. The refusal names the operation that wrote it.
        let update = body
            .operations()
            .iter()
            .position(|op| matches!(op.operation(), SolveOperation::UpdateElement { .. }))
            .unwrap();
        assert_eq!(
            SolvePassCells::of(body, &BTreeSet::new(), &edits),
            Err(update)
        );
    }
}
