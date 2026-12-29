//! Portable scalar row execution behind the existing ME component boundary.

use super::{assignments, profile};

use rumoca_ir_solve::{ScalarProgramBlock, VarLayout};
use std::{cell::RefCell, rc::Rc};

mod selected;
#[cfg(test)]
mod tests;

pub(super) struct WasmExpression {
    pub(super) layout: Rc<VarLayout>,
    pub(super) source: ScalarProgramBlock,
    // Each source program owns its complete private output tuple.
    selected: Vec<Rc<selected::Program>>,
    scratch: RefCell<Vec<f64>>,
    directional: bool,
}

impl WasmExpression {
    #[cfg(test)]
    fn compile(
        source: &ScalarProgramBlock,
        layout: &VarLayout,
        calls: &rumoca_ir_solve::SolvePureCallTable,
    ) -> Result<Self, String> {
        Self::compile_with_seed(source, layout, calls, None)
    }

    /// Compile the block's own module now; every refusal is a compile error.
    #[cfg(test)]
    pub(super) fn compile_with_seed(
        source: &ScalarProgramBlock,
        layout: &VarLayout,
        calls: &rumoca_ir_solve::SolvePureCallTable,
        seed_len: Option<usize>,
    ) -> Result<Self, String> {
        let batch = super::batch::ModuleBatch::new(layout.clone(), Rc::new(calls.clone()));
        let compiled = Self::compile_deferred(source, layout, &batch, seed_len)
            .map_err(|refusal| refusal.to_string())?;
        batch.finish();
        let mut cells = 0;
        for program in &compiled.selected {
            cells = cells.max(selected::scratch_cells(program.0.code()?)?);
        }
        if let Some(program) = compiled.selected.first() {
            program.1.borrow_mut().resize(cells, 0.0);
        }
        Ok(compiled)
    }

    /// Request every program of the block from `batch`, which emits them with
    /// the other requests of the same preparation. A refused program is
    /// reported with its own span, also when its refusal comes from linkage
    /// cached for an earlier request. The expression shares the batch's layout,
    /// which its programs are admitted against, and keeps no copy of its own.
    pub(super) fn compile_deferred(
        source: &ScalarProgramBlock,
        layout: &VarLayout,
        batch: &super::batch::ModuleBatch,
        seed_len: Option<usize>,
    ) -> Result<Self, rumoca_solver::CompileRefusal> {
        let shared = batch.layout();
        if !std::ptr::eq(layout, &**shared) && !layout.same_execution_layout(shared) {
            return Err(rumoca_solver::CompileRefusal::new(
                "WASM expression layout differs from its module batch",
                None,
            ));
        }
        let entries = source
            .programs()
            .iter()
            .enumerate()
            .map(|(index, ops)| {
                let span = source
                    .program_span(index)
                    .ok_or("WASM source span is absent")?;
                let refused =
                    |message: String| rumoca_solver::CompileRefusal::new(message, Some(span));
                let block = ScalarProgramBlock::with_program_spans(vec![ops.clone()], vec![span])
                    .map_err(|error| refused(error.to_string()))?;
                batch.request(block, seed_len).map_err(refused)
            })
            .collect::<Result<Vec<_>, rumoca_solver::CompileRefusal>>()?;
        // A program's scratch is at least the whole Y vector wide, so one buffer
        // per program grows with the program count (20k+ on large models). Calls
        // run one program at a time and copy its outputs out before the next, so
        // the batch's one buffer, sized once its module is emitted, serves all
        // of them and every other entry of the batch.
        let private = batch.scratch();
        let selected = entries
            .into_iter()
            .map(|entry| Rc::new((entry, Rc::clone(&private))))
            .collect();
        Ok(Self {
            layout: Rc::clone(shared),
            source: source.clone(),
            selected,
            scratch: RefCell::new(vec![0.0; source.output_count()]),
            directional: seed_len.is_some(),
        })
    }

    fn selected_values(
        &self,
        program: usize,
        y: &[f64],
        p: &[f64],
        t: f64,
        tables: &[rumoca_core::ExternalTableData],
        out: &mut Vec<f64>,
    ) -> Result<(), rumoca_solver::RuntimeSolveError> {
        self.values_with_seed(
            program,
            rumoca_eval_solve::JacobianEvalInputs { y, p, t, seed: &[] },
            tables,
            out,
        )
    }

    pub(super) fn values_with_seed(
        &self,
        program: usize,
        inputs: rumoca_eval_solve::JacobianEvalInputs<'_>,
        tables: &[rumoca_core::ExternalTableData],
        out: &mut Vec<f64>,
    ) -> Result<(), rumoca_solver::RuntimeSolveError> {
        let program = self.selected.get(program).ok_or_else(|| {
            rumoca_solver::RuntimeSolveError::solve_ir(format!(
                "WASM ME source program {program} is outside the prepared expression"
            ))
        })?;
        let value = selected::invoke(program, &self.layout, inputs, tables, self.directional)?;
        let count = program.0.output_count();
        out.try_reserve(count.saturating_sub(out.len()))
            .map_err(|error| error.to_string())?;
        out.clear();
        out.extend_from_slice(&value[..count]);
        Ok(())
    }

    pub(super) fn call_with_seed(
        &self,
        inputs: rumoca_eval_solve::JacobianEvalInputs<'_>,
        tables: &[rumoca_core::ExternalTableData],
        out: &mut [f64],
    ) -> Result<(), rumoca_solver::RuntimeSolveError> {
        profile::validate_inputs(&self.layout, inputs.y.len(), inputs.p.len(), tables.len())?;
        if out.len() != self.source.output_count() {
            return Err("WASM ME output length differs from the original block".into());
        }
        let dense = self.source.uses_local_contiguous_output_indices();
        if dense && let [program] = self.selected.as_slice() {
            // The guest owns the complete packed result. Only a successful
            // call can publish it to the component.
            let values = selected::invoke(program, &self.layout, inputs, tables, self.directional)?;
            out.copy_from_slice(&values[..out.len()]);
            return Ok(());
        }
        let mut scratch = self.scratch.borrow_mut();
        if !dense {
            scratch.fill(0.0);
        }
        let mut ordinal = 0;
        for program in &self.selected {
            let values = selected::invoke(program, &self.layout, inputs, tables, self.directional)?;
            let count = program.0.output_count();
            let end = ordinal + count;
            if dense {
                scratch[ordinal..end].copy_from_slice(&values[..count]);
            } else {
                scatter(
                    &mut scratch,
                    &self.source.output_indices()[ordinal..end],
                    &values[..count],
                );
            }
            ordinal = end;
        }
        out.copy_from_slice(&scratch);
        Ok(())
    }
}

/// Write each value to the output its index names.
fn scatter(out: &mut [f64], indices: &[usize], values: &[f64]) {
    for (&index, &value) in indices.iter().zip(values) {
        out[index] = value;
    }
}

impl rumoca_solver::CompiledSolveExpression for WasmExpression {
    fn bind_program(
        &self,
        source: &ScalarProgramBlock,
        program: usize,
    ) -> Result<Option<Rc<dyn rumoca_solver::CompiledSolveExpression>>, String> {
        self.bind_numeric(source, program).map(Some)
    }

    fn call_program_outputs(
        &self,
        program: usize,
        y: &[f64],
        p: &[f64],
        t: f64,
        tables: &[rumoca_core::ExternalTableData],
        out: &mut Vec<f64>,
    ) -> Result<bool, rumoca_solver::RuntimeSolveError> {
        self.selected_values(program, y, p, t, tables, out)?;
        Ok(true)
    }

    fn call_program_output(
        &self,
        coordinate: (usize, usize),
        y: &[f64],
        p: &[f64],
        t: f64,
        tables: &[rumoca_core::ExternalTableData],
    ) -> Result<Option<f64>, rumoca_solver::RuntimeSolveError> {
        let code = self
            .selected
            .get(coordinate.0)
            .ok_or("WASM source program is absent")?;
        if coordinate.1 >= code.0.output_count() {
            return Err("WASM source output offset exceeds its original program".into());
        }
        let values = selected::invoke(
            code,
            &self.layout,
            rumoca_eval_solve::JacobianEvalInputs { y, p, t, seed: &[] },
            tables,
            self.directional,
        )?;
        Ok(Some(values[coordinate.1]))
    }

    fn call(
        &self,
        y: &[f64],
        p: &[f64],
        t: f64,
        tables: &[rumoca_core::ExternalTableData],
        out: &mut [f64],
    ) -> Result<(), rumoca_solver::RuntimeSolveError> {
        self.call_with_seed(
            rumoca_eval_solve::JacobianEvalInputs { y, p, t, seed: &[] },
            tables,
            out,
        )
    }
}

struct WasmExecutionBackend {
    calls: Rc<rumoca_ir_solve::SolvePureCallTable>,
    // Private programs requested by one preparation, emitted in shared modules;
    // it also owns the layout the preparation's products share.
    batch: Rc<super::batch::ModuleBatch>,
}

impl WasmExecutionBackend {
    fn new(layout: VarLayout, calls: Rc<rumoca_ir_solve::SolvePureCallTable>) -> Self {
        let batch = super::batch::ModuleBatch::new(layout, Rc::clone(&calls));
        Self { calls, batch }
    }

    fn layout(&self) -> &VarLayout {
        self.batch.layout()
    }
}

impl rumoca_solver::SolveExecutionBackend for WasmExecutionBackend {
    #[cfg(all(
        feature = "fmi-derivative-operation",
        target_arch = "wasm32",
        target_os = "unknown"
    ))]
    fn compile_fmi_derivative_operation(
        &self,
        root: rumoca_ir_solve::RetainedAssertionRoot,
    ) -> Result<Option<Rc<dyn rumoca_solver::CompiledSolveDerivativeOperation>>, String> {
        super::derivatives::WasmDerivative::prepare(root, self.batch.mode())
            .map(|compiled| compiled.map(|compiled| Rc::new(compiled) as Rc<_>))
    }

    #[cfg(all(
        feature = "fmi-derivative-operation",
        target_arch = "wasm32",
        target_os = "unknown"
    ))]
    fn binds_issued_operations(&self) -> bool {
        true
    }

    fn validate_model_context(&self, model: &rumoca_ir_solve::SolveModel) -> Result<(), String> {
        if !self.layout().same_execution_layout(&model.problem.layout) {
            return Err("portable kernel layout differs from the model execution layout".into());
        }
        if !self.calls.shares_table_owner(&model.pure_calls) {
            return Err("portable kernels belong to a different canonical call table".into());
        }
        Ok(())
    }

    fn finish_preparation(&self) {
        self.batch.finish();
    }

    fn compile_event_observation(
        &self,
        program: rumoca_ir_solve::RetainedEventProgram,
    ) -> Result<Rc<dyn rumoca_solver::CompiledSolveEventObservation>, String> {
        #[cfg(all(feature = "precompiled-runtime", target_arch = "wasm32"))]
        if let Some(mode) = self.batch.mode() {
            return super::observations::WasmObservations::compile_product(
                program,
                self.layout(),
                &self.calls,
                mode,
            )
            .map(|compiled| Rc::new(compiled) as Rc<_>);
        }
        super::observations::WasmObservations::compile(program, self.layout(), &self.calls)
            .map(|compiled| Rc::new(compiled) as Rc<_>)
    }

    fn compile_target_values(
        &self,
        plan: &rumoca_eval_solve::PreparedTargetValuePlan,
        context: rumoca_eval_solve::RowEvalContext<'_>,
    ) -> Result<Rc<dyn rumoca_solver::CompiledSolveTargetValues>, String> {
        super::target_values::WasmTargetValues::compile(plan, &self.calls, &self.batch, context)
            .map(|compiled| Rc::new(compiled) as Rc<_>)
    }

    fn compile_expression(
        &self,
        block: &ScalarProgramBlock,
    ) -> Result<Rc<dyn rumoca_solver::CompiledSolveExpression>, rumoca_solver::CompileRefusal> {
        WasmExpression::compile_deferred(block, self.layout(), &self.batch, None)
            .map(|compiled| Rc::new(compiled) as Rc<_>)
    }

    fn compile_expression_batch(
        &self,
        block: ScalarProgramBlock,
    ) -> Result<Option<Rc<dyn rumoca_solver::CompiledSolveExpression>>, rumoca_solver::CompileRefusal>
    {
        selected::compile_numeric_batch(block, &self.batch)
    }
    fn compile_jacobian_expression(
        &self,
        block: &ScalarProgramBlock,
    ) -> Result<Rc<dyn rumoca_solver::CompiledSolveJacobianExpression>, rumoca_solver::CompileRefusal>
    {
        super::jacobians::WasmJacobian::compile_deferred(block, self.layout(), &self.batch)
            .map(|code| Rc::new(code) as Rc<_>)
    }
    fn compile_assignment_schedule(
        &self,
        source: &rumoca_ir_solve::ComputeBlock,
        owners: &rumoca_ir_solve::ContinuousRefreshOwners,
        schedule: &rumoca_ir_solve::ExactRefreshAssignmentSchedule,
    ) -> Result<Rc<dyn rumoca_solver::CompiledSolveAssignmentSchedule>, String> {
        #[cfg(all(feature = "precompiled-runtime", target_arch = "wasm32"))]
        return self
            .compile_assignment_schedules(source, owners, std::slice::from_ref(schedule))?
            .pop()
            .ok_or_else(|| "missing compiled assignment schedule".into());
        #[cfg(not(all(feature = "precompiled-runtime", target_arch = "wasm32")))]
        let compiled = assignments::WasmAssignments::compile(
            source,
            owners,
            schedule,
            self.layout(),
            &self.calls,
        );
        #[cfg(not(all(feature = "precompiled-runtime", target_arch = "wasm32")))]
        compiled.map(|compiled| Rc::new(compiled) as Rc<_>)
    }

    #[cfg(all(feature = "precompiled-runtime", target_arch = "wasm32"))]
    fn compile_assignment_schedules(
        &self,
        source: &rumoca_ir_solve::ComputeBlock,
        owners: &rumoca_ir_solve::ContinuousRefreshOwners,
        schedules: &[rumoca_ir_solve::ExactRefreshAssignmentSchedule],
    ) -> Result<Vec<Rc<dyn rumoca_solver::CompiledSolveAssignmentSchedule>>, String> {
        assignments::WasmAssignments::compile_products(
            source,
            owners,
            schedules,
            self.layout(),
            &self.calls,
            self.batch.mode(),
        )
    }
    fn compile_issued_assignment_rows(
        &self,
        rows: &rumoca_ir_solve::IssuedAssignmentRows,
    ) -> Result<Rc<dyn rumoca_solver::CompiledSolveAssignmentSchedule>, String> {
        #[cfg(all(feature = "precompiled-runtime", target_arch = "wasm32"))]
        let compiled = assignments::WasmAssignments::compile_issued_product(
            rows,
            self.layout(),
            &self.calls,
            self.batch.mode(),
        );
        #[cfg(not(all(feature = "precompiled-runtime", target_arch = "wasm32")))]
        let compiled =
            assignments::WasmAssignments::compile_issued(rows, self.layout(), &self.calls);
        compiled.map(|compiled| Rc::new(compiled) as Rc<_>)
    }
    fn compile_event_transaction(
        &self,
        program: &rumoca_ir_solve::EventTransactionProgram,
    ) -> Result<Rc<dyn rumoca_solver::CompiledSolveEventTransaction>, String> {
        #[cfg(all(feature = "precompiled-runtime", target_arch = "wasm32"))]
        if let Some(mode) = self.batch.mode() {
            let entry = mode.transaction(self.batch.source()?, &self.calls, program)?;
            return Ok(Rc::new(
                super::transactions::WasmEventTransaction::from_entry(entry),
            ));
        }
        super::transactions::WasmEventTransaction::compile(program, &self.calls)
            .map(|compiled| Rc::new(compiled) as Rc<_>)
    }
}

pub(crate) fn execution_receipt(
    opts: &rumoca_solver::SimOptions,
    model: &rumoca_ir_solve::SolveModel,
) -> rumoca_solver::SimExecutionReceipt {
    profile::execution_receipt(
        opts.execution_policy,
        model.state_scalar_count(),
        model.external_tables.len(),
    )
}

pub(crate) fn admitted_native_execution_backend(
    opts: &rumoca_solver::SimOptions,
    model: &rumoca_ir_solve::SolveModel,
) -> Result<Option<rumoca_solver::fmi_me::MeExecutionBackend>, crate::SimulationDiagnosticError> {
    if !execution_receipt(opts, model).is_compiled() {
        return Ok(None);
    }
    Ok(Some(rumoca_solver::fmi_me::MeExecutionBackend::new(
        Rc::new(WasmExecutionBackend::new(
            model.problem.layout.clone(),
            Rc::new(model.pure_calls.clone()),
        )),
    )))
}
