//! Mechanical persisted form of the original emitted assignment module.
#[cfg(test)]
mod tampering;
#[cfg(all(test, feature = "host-engine"))]
mod tests;
use super::*;
use serde::{Deserialize, Serialize};

#[derive(Clone, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct PrecompiledExactAssignments {
    version: u32,
    source_key: String,
    payload: crate::program_payload::ProgramPayload,
    y: usize,
    p: usize,
    gather: Vec<crate::NativeGatherFault>,
    linear: Vec<crate::NativeLinearSolveFault>,
}

impl PrecompiledExactAssignments {
    pub fn from_compiled(program: &CompiledExactAssignmentWasm) -> Self {
        Self {
            version: 1,
            source_key: program.source_key.clone(),
            payload: program.artifact.clone(),
            y: program.y_count,
            p: program.p_count,
            gather: program.gather_faults.clone(),
            linear: program.linear_solve_faults.clone(),
        }
    }

    /// Bind a captured schedule to the actual source, owners and selected
    /// schedule of the current build.
    pub fn bind(
        &self,
        source: &ComputeBlock,
        owners: &ContinuousRefreshOwners,
        schedule: &ExactRefreshAssignmentSchedule,
        layout: &VarLayout,
        table: &SolvePureCallTable,
    ) -> Result<CompiledExactAssignmentWasm, WasmCompileError> {
        Self::bind_batch(
            std::slice::from_ref(self),
            source,
            owners,
            std::slice::from_ref(schedule),
            layout,
            table,
        )?
        .pop()
        .ok_or_else(|| WasmCompileError::Input("missing checked assignment".into()))
    }

    /// Replay one model's schedules in issuance order, sharing the checked
    /// layout, pure functions and schedule-owner prefix across the batch.
    pub fn bind_batch(
        programs: &[Self],
        source: &ComputeBlock,
        owners: &ContinuousRefreshOwners,
        schedules: &[ExactRefreshAssignmentSchedule],
        layout: &VarLayout,
        table: &SolvePureCallTable,
    ) -> Result<Vec<CompiledExactAssignmentWasm>, WasmCompileError> {
        if programs.len() != schedules.len() {
            return Err(WasmCompileError::Input(
                "precompiled assignment inventory length mismatch".into(),
            ));
        }
        if programs.is_empty() {
            return Ok(Vec::new());
        }
        let expected = rumoca_ir_solve::PreparedKernelSource::new(layout, table)
            .and_then(|key| key.assignment_keys(source, owners))
            .map_err(WasmCompileError::Input)?;
        let mut checked = std::collections::BTreeMap::new();
        programs
            .iter()
            .zip(schedules)
            .map(|(program, schedule)| {
                program.check_header(
                    &expected(schedule).map_err(WasmCompileError::Input)?,
                    layout,
                )?;
                // Different sequence IDs can issue the same ordered body. Only
                // this batch shares a source, owners, layout and call table.
                let key = (
                    schedule.program_ids(),
                    schedule.chunks().map(|r| r.end).collect::<Vec<_>>(),
                );
                if let Some(&first) = checked.get(&key) {
                    super::plan::Plan::verify_schedule(owners, schedule)
                        .map_err(WasmCompileError::Backend)?;
                    return program.bind_matching(first);
                }
                let emitted = crate::emit::emit_exact_assignment_module(
                    source, owners, schedule, layout, table,
                )
                .map_err(WasmCompileError::Backend)?;
                let compiled = program.bind_emitted(emitted)?;
                checked.insert(key, program);
                Ok(compiled)
            })
            .collect()
    }

    /// Bind captured issued rows to the same issued rows of the current build.
    pub fn bind_issued(
        &self,
        rows: &IssuedAssignmentRows,
        layout: &VarLayout,
        table: &SolvePureCallTable,
    ) -> Result<CompiledExactAssignmentWasm, WasmCompileError> {
        let expected = rumoca_ir_solve::PreparedKernelSource::new(layout, table)
            .and_then(|key| key.issued_assignment_rows(rows))
            .map_err(WasmCompileError::Input)?;
        self.check_header(&expected, layout)?;
        let emitted = crate::emit::emit_issued_assignment_module(rows, layout, table)
            .map_err(WasmCompileError::Backend)?;
        self.bind_emitted(emitted)
    }

    fn check_header(&self, expected: &str, layout: &VarLayout) -> Result<(), WasmCompileError> {
        if self.version != 1
            || self.source_key != expected
            || self.y != layout.y_scalars()
            || self.p != layout.p_scalars()
            || self.payload.module_bytes().len() > (8 << 20)
            || self.payload.scratch_bytes()
                > crate::CheckedNativeWasmCapacityPolicy::default().public_scratch_bytes()
        {
            return Err(WasmCompileError::Input(
                "precompiled assignments belong to another checked source or extent".into(),
            ));
        }
        Ok(())
    }

    /// Compare the saved program with the current source's emission, which
    /// activates nothing, before any saved code is linked; a difference is
    /// refused, never replaced by the fresh emission.
    fn bind_emitted(
        &self,
        emitted: crate::native_program::CompiledNativeCallProgramWasm,
    ) -> Result<CompiledExactAssignmentWasm, WasmCompileError> {
        self.link_if(
            self.payload.scratch_bytes() <= emitted.capacity_policy.public_scratch_bytes()
                && self.gather == emitted.gather_faults
                && self.linear == emitted.linear_solve_faults
                && self.payload.same_emission(&emitted.into()),
        )
    }

    fn bind_matching(
        &self,
        checked: &Self,
    ) -> Result<CompiledExactAssignmentWasm, WasmCompileError> {
        self.link_if(
            self.gather == checked.gather
                && self.linear == checked.linear
                && self.payload.same_emission(&checked.payload),
        )
    }

    fn link_if(&self, matches: bool) -> Result<CompiledExactAssignmentWasm, WasmCompileError> {
        if !matches {
            return Err(WasmCompileError::Input(
                "precompiled assignments differ from their authoritative issued emission".into(),
            ));
        }
        #[cfg(all(target_arch = "wasm32", target_os = "unknown"))]
        let runtime =
            crate::WasmKernelRuntime::new_named(self.payload.module_bytes(), "eval_assignments")?;
        #[cfg(all(host_engine, target_os = "emscripten"))]
        let runtime = crate::host_runtime::HostKernelRuntime::new_named(
            self.payload.module_bytes(),
            "eval_assignments",
        )?;
        Ok(CompiledExactAssignmentWasm {
            artifact: self.payload.clone(),
            gather_faults: self.gather.clone(),
            linear_solve_faults: self.linear.clone(),
            source_key: self.source_key.clone(),
            y_count: self.y,
            p_count: self.p,
            #[cfg(any(
                all(host_engine, target_os = "emscripten"),
                all(target_arch = "wasm32", target_os = "unknown")
            ))]
            runtime,
        })
    }
}
