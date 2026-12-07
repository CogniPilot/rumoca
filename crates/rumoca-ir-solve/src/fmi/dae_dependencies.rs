//! Dependencies of the DAE mode's outputs on its knowns.
//!
//! In DAE mode the knowns are the states, the algebraic variables the
//! importer sets, the inputs, the parameters and time. A residual, an
//! initial residual or a state derivative depends on the knowns its program
//! reads. The reads are derived from the programs' structural patterns; the
//! component maps them to its FMI variables and refuses an output that reads
//! a solver coordinate no importer can set, as such a residual is no function
//! of the knowns.

use std::collections::{BTreeMap, BTreeSet};
use std::sync::Arc;

use super::{FmiCausality, FmiDaeModeError, FmiStorageColumn, FmiVariable};
use crate::{IndexIntervals, ScalarProgramBlock, SolveVariableStorageRole, StructuralPattern};

/// What one stored output reads, by storage slot. The slot sets are the
/// ones the structural pattern issued: the outputs of one call share them,
/// so an array output of a call on an array input stays linear in size.
#[derive(Clone, Debug, Default, PartialEq, Eq)]
pub struct FmiDaeReads {
    /// Solver Y slots.
    pub y: Arc<IndexIntervals>,
    /// Parameter storage slots.
    pub p: Arc<IndexIntervals>,
    pub time: bool,
}

impl FmiDaeReads {
    /// The reads of each stored output of `block`, by output index. `None`
    /// where a program has no derivable pattern; the outputs then have no
    /// stated dependencies, which FMI reads as a dependency on every known.
    #[must_use]
    pub fn of_block(block: &ScalarProgramBlock) -> Option<Vec<Self>> {
        let mut reads = vec![Self::default(); block.output_count()];
        for (index, program) in block.programs().iter().enumerate() {
            let span = block.program_span(index);
            let y = StructuralPattern::derive_output_execution_y_dependency_ranges(program, span)
                .ok()?;
            let p = StructuralPattern::derive_output_execution_p_dependency_ranges(program, span)
                .ok()?;
            let time = StructuralPattern::derive_output_time_dependencies(program, span).ok()?;
            for (local, ordinal) in block.program_output_ordinals(index)?.enumerate() {
                let output = reads.get_mut(block.output_index_at(ordinal)?)?;
                *output = Self {
                    y: Arc::clone(y.get(local)?),
                    p: Arc::clone(p.get(local)?),
                    time: *time.get(local)?,
                };
            }
        }
        Some(reads)
    }
}

/// The knowns one output depends on.
#[derive(Clone, Debug, Default, PartialEq, Eq)]
pub struct FmiDaeDependencies {
    /// Indices of the component's variables, ascending.
    pub variables: Vec<usize>,
    pub time: bool,
}

/// The knowns of the DAE mode, by storage slot.
pub(super) struct Knowns<'a> {
    variables: &'a [FmiVariable],
    /// Per solver Y slot: the state or algebraic variable an importer sets.
    y: BTreeMap<usize, usize>,
    /// Per solver Y slot of any other FMI variable: that variable.
    unset: BTreeMap<usize, usize>,
    /// Per parameter storage slot: the input or parameter.
    p: BTreeMap<usize, usize>,
    /// Parameter storage slots of calculated parameters.
    calculated: BTreeSet<usize>,
    parameters: Vec<usize>,
}

impl<'a> Knowns<'a> {
    pub(super) fn of(variables: &'a [FmiVariable], algebraic: &[usize]) -> Self {
        let mut knowns = Self {
            variables,
            y: BTreeMap::new(),
            unset: BTreeMap::new(),
            p: BTreeMap::new(),
            calculated: BTreeSet::new(),
            parameters: Vec::new(),
        };
        for (index, variable) in variables.iter().enumerate() {
            knowns.add(index, variable, algebraic.contains(&index));
        }
        knowns
    }

    fn add(&mut self, index: usize, variable: &FmiVariable, algebraic: bool) {
        let Some(run) = variable.storage() else {
            return;
        };
        let slots = (run.base()..run.base() + run.scalar_count()).map(|slot| (slot, index));
        let state = variable.role() == Some(SolveVariableStorageRole::State);
        match (run.column(), variable.causality()) {
            (FmiStorageColumn::Y, _) if state || algebraic => self.y.extend(slots),
            (FmiStorageColumn::Y, _) => self.unset.extend(slots),
            (FmiStorageColumn::P, FmiCausality::Input) => self.p.extend(slots),
            (FmiStorageColumn::P, FmiCausality::Parameter) => {
                self.parameters.push(index);
                self.p.extend(slots);
            }
            (FmiStorageColumn::P, FmiCausality::CalculatedParameter) => {
                self.calculated.extend(slots.map(|(slot, _)| slot));
            }
            _ => {}
        }
    }

    /// The knowns the outputs with these `reads` depend on. A calculated
    /// parameter stands for every parameter, so no true dependency is
    /// omitted. A read of a solver coordinate that is neither a state nor an
    /// algebraic variable is refused.
    pub(super) fn dependencies(
        &self,
        reads: &[FmiDaeReads],
        what: &str,
    ) -> Result<FmiDaeDependencies, FmiDaeModeError> {
        let mut variables = BTreeSet::new();
        // Outputs that share their slot sets are resolved once.
        let mut resolved: Option<&FmiDaeReads> = None;
        for read in reads {
            let shared = resolved
                .is_some_and(|last| Arc::ptr_eq(&last.y, &read.y) && Arc::ptr_eq(&last.p, &read.p));
            if !shared {
                self.read(read, what, &mut variables)?;
                resolved = Some(read);
            }
        }
        Ok(FmiDaeDependencies {
            variables: variables.into_iter().collect(),
            time: reads.iter().any(|read| read.time),
        })
    }

    fn read(
        &self,
        read: &FmiDaeReads,
        what: &str,
        variables: &mut BTreeSet<usize>,
    ) -> Result<(), FmiDaeModeError> {
        for slot in read.y.iter() {
            let variable = self.y.get(&slot);
            variables.insert(*variable.ok_or_else(|| self.unset_read(slot, what))?);
        }
        for slot in read.p.iter() {
            variables.extend(self.p.get(&slot));
            let calculated = self.calculated.contains(&slot);
            variables.extend(calculated.then_some(&self.parameters).into_iter().flatten());
        }
        Ok(())
    }

    fn unset_read(&self, slot: usize, what: &str) -> FmiDaeModeError {
        let coordinate = self.unset.get(&slot).map_or_else(
            || format!("solver coordinate {slot}, which is no FMI variable"),
            |&variable| self.variables[variable].name().to_string(),
        );
        FmiDaeModeError::new(format!(
            "{what} reads {coordinate}, which is neither a state nor an algebraic variable an \
             importer sets"
        ))
    }
}
