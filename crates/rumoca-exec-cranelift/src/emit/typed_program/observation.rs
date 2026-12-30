//! The assertion-observation form of a native owner (SOLVE-C25): which
//! output cells hold its predicates, how its helper is declared, and how the
//! form is told apart from the value row.

use super::super::observation_carrier::Transaction;
use super::super::owned_jit_module::OwnedJitModule;
use super::super::to_backend_err;
use super::symbols::observation_owner_symbol;
use super::{
    CompileError, CompiledPureCallTable, NativeOwnerSupport, PureCallSymbol, checked_cells,
};
use cranelift_codegen::ir::Value;
use cranelift_jit::JITModule;
use cranelift_module::{FuncId, Linkage, Module};
use rumoca_eval_solve::{EventTransactionOutcome, PureCallInvocation};
use rumoca_ir_solve as solve;
use std::rc::Rc;

/// Whether an owner publishes assertion predicates, so an observation of it
/// has a form of its own.
pub(super) fn publishes_predicates(owner: &solve::SolvePureCallOwner) -> bool {
    owner
        .outputs()
        .iter()
        .any(|output| output.assertion_level().is_some())
}

/// The owner-output cell of each predicate output, by output index.
fn predicate_cells(
    outputs: &[solve::SolvePureCallOutput],
) -> Result<Rc<[Option<u32>]>, CompileError> {
    let mut cell = 0u32;
    let mut cells = Vec::with_capacity(outputs.len());
    for output in outputs {
        cells.push(output.assertion_level().map(|_| cell));
        cell = checked_cells(
            cell,
            output.value_type().scalar_count(),
            "typed output layout",
        )?;
    }
    Ok(cells.into())
}

/// What an assertion-observation form needs beyond a value row: where the
/// owner's predicate cells are, so each executed failed assertion can clear
/// its cell and an Error-level one can stop.
#[derive(Clone)]
pub(super) struct ObservationLowering {
    /// The owner's output tape, which regions lowered inline reach through it.
    pub(super) owner_output: Value,
    pub(super) input_slots: usize,
    pub(super) cells: Rc<[Option<u32>]>,
    /// Only the owner's own program stores its predicate slots; a nested
    /// region has slots of its own.
    pub(super) root: bool,
}

impl ObservationLowering {
    pub(super) fn nested(&self) -> Self {
        Self {
            root: false,
            ..self.clone()
        }
    }

    /// Whether `slot` of the owner's own program is a predicate output, which
    /// this form publishes eagerly instead of by a final store.
    pub(super) fn publishes_slot(&self, slot: solve::SolveSlotId) -> bool {
        self.root
            && slot
                .index()
                .checked_sub(self.input_slots)
                .and_then(|output| self.cells.get(output))
                .is_some_and(Option::is_some)
    }
}

impl CompiledPureCallTable {
    pub(crate) fn bind_transaction(
        &self,
        program: &solve::EventTransactionProgram,
    ) -> Result<Transaction, CompileError> {
        let transaction = Transaction::bind(&self.source, program)?;
        let site = PureCallInvocation::Primal(transaction.site());
        let index = site.owner().index() as usize;
        if !self.executes(site)
            || (transaction.observes() && self.observation_symbols[index].is_none())
        {
            return Err(CompileError::Input(
                "required event transaction has no native pure-call helper".into(),
            ));
        }
        Ok(transaction)
    }

    pub(crate) fn call_transaction_cells(
        &self,
        transaction: &Transaction,
        input: &[u64],
        output: &mut [u64],
    ) -> Result<EventTransactionOutcome, CompileError> {
        let site = PureCallInvocation::Primal(transaction.site());
        if !transaction.observes() {
            self.call_cells(site, input, output)?;
            return Ok(EventTransactionOutcome::Returned(()));
        }
        let symbol = self.observation_symbols[site.owner().index() as usize].as_ref();
        transaction.execute(input, output, |cells| {
            self.invoke_symbol(site, symbol, input, cells)
        })
    }

    pub(super) fn declare_observation_import(
        &self,
        module: &mut JITModule,
        signature: &cranelift_codegen::ir::Signature,
        primal: &PureCallSymbol,
    ) -> Result<Option<FuncId>, CompileError> {
        let admitted = self
            .owner_support(primal.owner)
            .is_some_and(NativeOwnerSupport::observation_is_native);
        if !admitted {
            return Ok(None);
        }
        let symbol = self
            .observation_symbols
            .get(primal.owner.index() as usize)
            .and_then(Option::as_ref)
            .unwrap_or(primal);
        module
            .declare_function(&symbol.name, Linkage::Import, signature)
            .map(Some)
            .map_err(to_backend_err)
    }
}

/// The observation form's predicate cells; empty for every other form.
pub(super) fn observation_cells(
    observation: bool,
    outputs: &[solve::SolvePureCallOutput],
) -> Result<Rc<[Option<u32>]>, CompileError> {
    if !observation {
        return Ok(Rc::from([]));
    }
    predicate_cells(outputs)
}

pub(super) fn declare_observation(
    module: &mut OwnedJitModule,
    (table_id, owner): (usize, &solve::SolvePureCallOwner),
    admitted: &NativeOwnerSupport,
    signature: &cranelift_codegen::ir::Signature,
) -> Result<Option<FuncId>, CompileError> {
    if !publishes_predicates(owner) || !admitted.observation_is_native() {
        return Ok(None);
    }
    module
        .declare_function(
            &observation_owner_symbol(table_id, owner.id()),
            Linkage::Export,
            signature,
        )
        .map(Some)
        .map_err(to_backend_err)
}
