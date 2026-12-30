//! Build/load scope for complete current-build core-kernel products.
//! Loading never falls through to emitting a missing or foreign kernel.
use rumoca_exec_wasm::{
    CompiledExactAssignmentWasm, CompiledPrivateProgramWasm, CompiledRetainedEventWasm,
    PrecompiledEventTransaction, PrecompiledExactAssignments, PrecompiledPrivatePrograms,
    PrecompiledRetainedEvent,
};
use rumoca_ir_solve::{
    ComputeBlock, ContinuousRefreshOwners, ExactRefreshAssignmentSchedule, PreparedKernelSource,
    ScalarProgramBlock, SolvePureCallTable, VarLayout,
};
use serde::{Deserialize, Serialize};
use std::{cell::RefCell, collections::VecDeque, rc::Rc};

#[derive(Clone, Default, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub(crate) struct CorePrograms {
    private: Vec<PrecompiledPrivatePrograms>,
    exact: Vec<PrecompiledExactAssignments>,
    issued: Vec<PrecompiledExactAssignments>,
    observations: Vec<PrecompiledRetainedEvent>,
    transactions: Vec<PrecompiledEventTransaction>,
    derivatives: Vec<rumoca_exec_wasm::PrecompiledFmiDerivativeOperation>,
    uncompiled: Vec<String>,
}

pub(crate) struct LoadedPrograms {
    on_initialize: RefCell<Option<Box<dyn FnOnce()>>>,
    private: RefCell<VecDeque<PrecompiledPrivatePrograms>>,
    exact: RefCell<VecDeque<PrecompiledExactAssignments>>,
    issued: RefCell<VecDeque<PrecompiledExactAssignments>>,
    observations: RefCell<VecDeque<PrecompiledRetainedEvent>>,
    transactions: RefCell<VecDeque<PrecompiledEventTransaction>>,
    derivatives: RefCell<VecDeque<rumoca_exec_wasm::PrecompiledFmiDerivativeOperation>>,
    errors: RefCell<Vec<String>>,
}

#[derive(Clone)]
pub(crate) enum ProgramMode {
    Capture(Rc<RefCell<CorePrograms>>),
    Load(Rc<LoadedPrograms>),
}

thread_local! {
    static ACTIVE: RefCell<Option<ProgramMode>> = const { RefCell::new(None) };
}

pub(crate) fn active() -> Option<ProgramMode> {
    ACTIVE.with(|slot| slot.borrow().clone())
}

pub(crate) fn initializing() {
    if let Some(ProgramMode::Load(programs)) = active()
        && let Some(report) = programs.on_initialize.take()
    {
        report();
    }
}

pub(crate) struct ProgramScope {
    mode: ProgramMode,
    active: bool,
}

impl ProgramScope {
    fn begin(mode: ProgramMode) -> Result<Self, String> {
        ACTIVE.with(|slot| {
            let mut current = slot.borrow_mut();
            if current.is_some() {
                return Err("precompiled kernel scope is reentrant".into());
            }
            *current = Some(mode.clone());
            Ok(Self { mode, active: true })
        })
    }
    pub(crate) fn capture() -> Result<Self, String> {
        Self::begin(ProgramMode::Capture(Rc::new(RefCell::new(
            CorePrograms::default(),
        ))))
    }
    pub(crate) fn load(
        programs: CorePrograms,
        on_initialize: impl FnOnce() + 'static,
    ) -> Result<Self, String> {
        if !programs.uncompiled.is_empty() {
            return Err("precompiled product has uncompiled kernel kinds".into());
        }
        Self::begin(ProgramMode::Load(Rc::new(LoadedPrograms {
            on_initialize: RefCell::new(Some(Box::new(on_initialize))),
            private: RefCell::new(programs.private.into()),
            exact: RefCell::new(programs.exact.into()),
            issued: RefCell::new(programs.issued.into()),
            observations: RefCell::new(programs.observations.into()),
            transactions: RefCell::new(programs.transactions.into()),
            derivatives: RefCell::new(programs.derivatives.into()),
            errors: RefCell::new(Vec::new()),
        })))
    }
    pub(crate) fn finish_capture(mut self) -> Result<CorePrograms, String> {
        let ProgramMode::Capture(programs) = &self.mode else {
            return Err("not an export scope".into());
        };
        if !programs.borrow().uncompiled.is_empty() {
            return Err(format!(
                "precompiled export has unsupported kernel kinds: {:?}",
                programs.borrow().uncompiled
            ));
        }
        let result = programs.borrow().clone();
        self.close();
        Ok(result)
    }
    pub(crate) fn finish_load(mut self) -> Result<(), String> {
        let ProgramMode::Load(programs) = &self.mode else {
            return Err("not a load scope".into());
        };
        if !programs.errors.borrow().is_empty() {
            return Err(format!(
                "precompiled load refused kernels: {:?}",
                programs.errors.borrow()
            ));
        }
        if !programs.private.borrow().is_empty()
            || !programs.exact.borrow().is_empty()
            || !programs.issued.borrow().is_empty()
            || !programs.observations.borrow().is_empty()
            || !programs.transactions.borrow().is_empty()
            || !programs.derivatives.borrow().is_empty()
        {
            return Err("precompiled kernel inventory has unconsumed entries".into());
        }
        self.close();
        Ok(())
    }
    fn close(&mut self) {
        ACTIVE.with(|slot| *slot.borrow_mut() = None);
        self.active = false;
    }
}
impl Drop for ProgramScope {
    fn drop(&mut self) {
        if self.active {
            self.close();
        }
    }
}

impl ProgramMode {
    pub(crate) fn unsupported(&self, kind: &str) -> bool {
        match self {
            Self::Capture(output) => {
                output.borrow_mut().uncompiled.push(kind.into());
                false
            }
            Self::Load(input) => {
                input.errors.borrow_mut().push(kind.into());
                true
            }
        }
    }

    pub(super) fn transaction(
        &self,
        key: &PreparedKernelSource,
        calls: &SolvePureCallTable,
        program: &rumoca_ir_solve::EventTransactionProgram,
    ) -> Result<rumoca_exec_wasm::PreparedEventTransactionWasm, String> {
        match self {
            Self::Capture(output) => {
                let (entry, wire) = PrecompiledEventTransaction::capture(key, calls, program)
                    .map_err(|error| error.to_string())
                    .inspect_err(|_| {
                        self.unsupported("event transaction compilation refused");
                    })?;
                output.borrow_mut().transactions.push(wire);
                Ok(entry)
            }
            Self::Load(input) => {
                let wire = input.transactions.borrow_mut().pop_front();
                wire.ok_or_else(|| {
                    "precompiled transaction inventory exhausted; compilation disabled".to_owned()
                })
                .and_then(|wire| wire.bind(key, calls, program).map_err(|e| e.to_string()))
                .inspect_err(|err| input.errors.borrow_mut().push(err.clone()))
            }
        }
    }

    pub(crate) fn observation(
        &self,
        source: rumoca_ir_solve::RetainedEventProgram,
    ) -> Result<CompiledRetainedEventWasm, String> {
        match self {
            Self::Capture(output) => {
                let compiled = CompiledRetainedEventWasm::compile(source)
                    .map_err(|error| error.to_string())
                    .inspect_err(|_| {
                        self.unsupported("event observation compilation refused");
                    })?;
                output
                    .borrow_mut()
                    .observations
                    .push(PrecompiledRetainedEvent::from_compiled(&compiled));
                Ok(compiled)
            }
            Self::Load(input) => {
                let result = input
                    .observations
                    .borrow_mut()
                    .pop_front()
                    .ok_or_else(|| {
                        "precompiled observation inventory exhausted; compilation disabled"
                            .to_owned()
                    })
                    .and_then(|wire| wire.bind(source).map_err(|error| error.to_string()));
                if let Err(error) = &result {
                    input.errors.borrow_mut().push(error.clone());
                }
                result
            }
        }
    }

    pub(crate) fn private(
        &self,
        key: &PreparedKernelSource,
        requests: &[(&ScalarProgramBlock, Option<usize>)],
        layout: &VarLayout,
    ) -> Option<Result<Vec<CompiledPrivateProgramWasm>, String>> {
        let Self::Load(programs) = self else {
            return None;
        };
        let wire = programs.private.borrow_mut().pop_front();
        let result = wire
            .ok_or_else(|| {
                "precompiled private kernel inventory is exhausted; compilation is disabled"
                    .to_owned()
            })
            .and_then(|wire| {
                wire.bind(key, requests, layout)
                    .map_err(|error| error.to_string())
            });
        if let Err(error) = &result {
            programs.errors.borrow_mut().push(error.clone());
        }
        Some(result)
    }

    pub(super) fn has_optional_private_entry(
        &self,
        slot: usize,
        key: &PreparedKernelSource,
        block: &ScalarProgramBlock,
    ) -> Result<bool, String> {
        let Self::Load(programs) = self else {
            return Ok(true);
        };
        let source_key = key.private_program(block, None)?;
        Ok(programs
            .private
            .borrow()
            .front()
            .is_some_and(|inventory| inventory.has_entry_at(slot, &source_key)))
    }

    pub(crate) fn record_private(&self, programs: &[CompiledPrivateProgramWasm]) {
        if let Self::Capture(output) = self {
            output
                .borrow_mut()
                .private
                .push(PrecompiledPrivatePrograms::from_compiled(programs));
        }
    }
    pub(crate) fn exact(
        &self,
        source: &ComputeBlock,
        owners: &ContinuousRefreshOwners,
        schedules: &[ExactRefreshAssignmentSchedule],
        layout: &VarLayout,
        calls: &SolvePureCallTable,
    ) -> Option<Result<Vec<CompiledExactAssignmentWasm>, String>> {
        let Self::Load(programs) = self else {
            return None;
        };
        let wire: Vec<_> = {
            let mut queue = programs.exact.borrow_mut();
            let count = schedules.len().min(queue.len());
            queue.drain(..count).collect()
        };
        let result = PrecompiledExactAssignments::bind_batch(
            &wire, source, owners, schedules, layout, calls,
        )
        .map_err(|error| error.to_string());
        if let Err(error) = &result {
            programs.errors.borrow_mut().push(error.clone());
        }
        Some(result)
    }
    pub(crate) fn record_exact(&self, program: &CompiledExactAssignmentWasm) {
        if let Self::Capture(output) = self {
            output
                .borrow_mut()
                .exact
                .push(PrecompiledExactAssignments::from_compiled(program));
        }
    }
    pub(crate) fn issued(
        &self,
        rows: &rumoca_ir_solve::IssuedAssignmentRows,
        layout: &VarLayout,
        calls: &SolvePureCallTable,
    ) -> Option<Result<CompiledExactAssignmentWasm, String>> {
        let Self::Load(programs) = self else {
            return None;
        };
        let wire = programs.issued.borrow_mut().pop_front();
        let result = wire
            .ok_or_else(|| {
                "precompiled issued assignment inventory is exhausted; compilation is disabled"
                    .to_owned()
            })
            .and_then(|program| {
                program
                    .bind_issued(rows, layout, calls)
                    .map_err(|error| error.to_string())
            });
        if let Err(error) = &result {
            programs.errors.borrow_mut().push(error.clone());
        }
        Some(result)
    }
    pub(crate) fn record_issued(&self, program: &CompiledExactAssignmentWasm) {
        if let Self::Capture(output) = self {
            output
                .borrow_mut()
                .issued
                .push(PrecompiledExactAssignments::from_compiled(program));
        }
    }
}

#[cfg(all(feature = "fmi-derivative-operation", target_os = "unknown"))]
impl ProgramMode {
    pub(crate) fn derivative_operation(
        &self,
        operation: &rumoca_ir_solve::fmi::FmiDerivativeCausalOperation<'_>,
    ) -> Result<rumoca_exec_wasm::BoundFmiDerivativeOperation, String> {
        use rumoca_exec_wasm::{
            PrecompiledFmiDerivativeOperation, compile_fmi_derivative_operation_wasm,
        };
        match self {
            Self::Capture(output) => {
                let compiled = compile_fmi_derivative_operation_wasm(operation)
                    .map_err(|error| error.to_string())?;
                let wire = PrecompiledFmiDerivativeOperation::from_compiled(&compiled);
                let bound = compiled.bind().map_err(|error| error.to_string())?;
                output.borrow_mut().derivatives.push(wire);
                Ok(bound)
            }
            Self::Load(input) => {
                let result = input.derivatives.borrow_mut().pop_front()
                    .ok_or_else(|| "precompiled complete derivative inventory is exhausted; compilation is disabled".to_owned())
                    .and_then(|wire| wire.bind(operation).map_err(|error| error.to_string()));
                if let Err(error) = &result {
                    input.errors.borrow_mut().push(error.clone());
                }
                result
            }
        }
    }
}
