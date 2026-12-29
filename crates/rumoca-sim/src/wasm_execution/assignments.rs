//! Complete issued refresh schedules keep tuple publication and fault order.

use super::profile::InputExtent;
use rumoca_exec_wasm::CompiledExactAssignmentWasm;
use rumoca_ir_solve::VarLayout;
use std::{borrow::Cow, cell::RefCell};

pub(super) struct WasmAssignments {
    compiled: CompiledExactAssignmentWasm,
    inputs: InputExtent,
    scratch: RefCell<Vec<f64>>,
}

impl WasmAssignments {
    #[cfg(not(all(feature = "precompiled-runtime", target_arch = "wasm32")))]
    pub(super) fn compile(
        source: &rumoca_ir_solve::ComputeBlock,
        owners: &rumoca_ir_solve::ContinuousRefreshOwners,
        schedule: &rumoca_ir_solve::ExactRefreshAssignmentSchedule,
        layout: &VarLayout,
        calls: &rumoca_ir_solve::SolvePureCallTable,
    ) -> Result<Self, String> {
        let compiled = rumoca_exec_wasm::compile_exact_assignment_schedule_wasm(
            source, owners, schedule, layout, calls,
        )
        .map_err(|error| error.to_string())?;
        Self::from_compiled(compiled, InputExtent::of(layout))
    }

    #[cfg(all(feature = "precompiled-runtime", target_arch = "wasm32"))]
    pub(super) fn compile_products(
        source: &rumoca_ir_solve::ComputeBlock,
        owners: &rumoca_ir_solve::ContinuousRefreshOwners,
        schedules: &[rumoca_ir_solve::ExactRefreshAssignmentSchedule],
        layout: &VarLayout,
        calls: &rumoca_ir_solve::SolvePureCallTable,
        mode: Option<&super::precompiled::ProgramMode>,
    ) -> Result<Vec<std::rc::Rc<dyn rumoca_solver::CompiledSolveAssignmentSchedule>>, String> {
        let programs = if let Some(result) =
            mode.and_then(|mode| mode.exact(source, owners, schedules, layout, calls))
        {
            result?
        } else {
            schedules
                .iter()
                .map(|schedule| {
                    let compiled = rumoca_exec_wasm::compile_exact_assignment_schedule_wasm(
                        source, owners, schedule, layout, calls,
                    )
                    .map_err(|error| {
                        if let Some(mode) = mode {
                            mode.unsupported("assignment compilation refused");
                        }
                        error.to_string()
                    })?;
                    if let Some(mode) = mode {
                        mode.record_exact(&compiled);
                    }
                    Ok::<_, String>(compiled)
                })
                .collect::<Result<Vec<_>, _>>()?
        };
        programs
            .into_iter()
            .map(|compiled| {
                Self::from_compiled(compiled, InputExtent::of(layout))
                    .map(|code| std::rc::Rc::new(code) as _)
            })
            .collect()
    }

    /// Issued ordered rows as one schedule call over their issued slots.
    #[cfg(not(all(feature = "precompiled-runtime", target_arch = "wasm32")))]
    pub(super) fn compile_issued(
        rows: &rumoca_ir_solve::IssuedAssignmentRows,
        layout: &VarLayout,
        calls: &rumoca_ir_solve::SolvePureCallTable,
    ) -> Result<Self, String> {
        let slots = slot_layout(rows, layout);
        let compiled = rumoca_exec_wasm::compile_issued_assignment_rows_wasm(rows, &slots, calls)
            .map_err(|error| error.to_string())?;
        Self::from_compiled(compiled, InputExtent::of(&slots))
    }

    #[cfg(all(feature = "precompiled-runtime", target_arch = "wasm32"))]
    pub(super) fn compile_issued_product(
        rows: &rumoca_ir_solve::IssuedAssignmentRows,
        layout: &VarLayout,
        calls: &rumoca_ir_solve::SolvePureCallTable,
        mode: Option<&super::precompiled::ProgramMode>,
    ) -> Result<Self, String> {
        let slots = slot_layout(rows, layout);
        if let Some(result) = mode.and_then(|mode| mode.issued(rows, &slots, calls)) {
            return Self::from_compiled(result?, InputExtent::of(&slots));
        }
        let compiled = rumoca_exec_wasm::compile_issued_assignment_rows_wasm(rows, &slots, calls)
            .map_err(|error| {
            if let Some(mode) = mode {
                mode.unsupported("issued rows compilation refused");
            }
            error.to_string()
        })?;
        if let Some(mode) = mode {
            mode.record_issued(&compiled);
        }
        Self::from_compiled(compiled, InputExtent::of(&slots))
    }

    fn from_compiled(
        compiled: CompiledExactAssignmentWasm,
        inputs: InputExtent,
    ) -> Result<Self, String> {
        let count = usize::try_from(compiled.scratch_bytes())
            .map_err(|_| "WASM ME assignment scratch exceeds usize")?
            .div_ceil(8);
        let mut scratch = Vec::new();
        scratch
            .try_reserve_exact(count)
            .map_err(|error| error.to_string())?;
        scratch.resize(count, 0.0);
        Ok(Self {
            compiled,
            inputs,
            scratch: RefCell::new(scratch),
        })
    }
}

impl rumoca_solver::CompiledSolveAssignmentSchedule for WasmAssignments {
    fn call(
        &self,
        y: &mut [f64],
        p: &[f64],
        time: f64,
        tables: &[rumoca_core::ExternalTableData],
    ) -> Result<(), rumoca_solver::RuntimeSolveError> {
        self.inputs.validate(y.len(), p.len(), tables.len())?;
        self.compiled
            .call(y, p, time, &mut self.scratch.borrow_mut())
            .map_err(rumoca_solver::runtime::native_wasm_error::execution_error)
    }
}

/// The model layout when the rows write the solver Y; otherwise the issued
/// slots as Y beside the model's P.
fn slot_layout<'a>(
    rows: &rumoca_ir_solve::IssuedAssignmentRows,
    layout: &'a VarLayout,
) -> Cow<'a, VarLayout> {
    if rows.slots() == layout.y_scalars() {
        Cow::Borrowed(layout)
    } else {
        Cow::Owned(VarLayout::from_parts(
            Default::default(),
            rows.slots(),
            layout.p_scalars(),
        ))
    }
}
