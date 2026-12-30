//! Execute the emitted checked typed entry with its original fault inventory.
#[cfg(all(test, feature = "host-engine", not(target_arch = "wasm32")))]
mod tests;

use super::*;

pub struct PreparedTypedCallWasm {
    artifact: CompiledTypedCallWasm,
    #[cfg(all(target_arch = "wasm32", target_os = "unknown"))]
    runtime: crate::WasmKernelRuntime,
    #[cfg(host_engine)]
    runtime: crate::host_typed_call_runtime::HostTypedCallRuntime,
}

impl PreparedTypedCallWasm {
    pub fn compile(
        table: &solve::SolvePureCallTable,
        site: &solve::SolvePureCallSite,
    ) -> Result<Self, crate::WasmCompileError> {
        Self::prepare(table, site, link::AssertionMode::Standalone).map(|(call, _)| call)
    }

    pub fn compile_event_transaction(
        table: &solve::SolvePureCallTable,
        program: &solve::EventTransactionProgram,
    ) -> Result<Self, crate::WasmCompileError> {
        let site = program.site();
        Self::prepare(table, site, link::AssertionMode::Transaction(site.owner()))
            .map(|(call, _)| call)
    }

    pub(super) fn prepare(
        table: &solve::SolvePureCallTable,
        site: &solve::SolvePureCallSite,
        mode: link::AssertionMode,
    ) -> Result<(Self, Option<observations::ObservationPlan>), crate::WasmCompileError> {
        Self::instantiate(|| {
            compile_entry(table, site, mode).map_err(crate::WasmCompileError::TypedAdmission)
        })
    }

    pub(super) fn instantiate(
        build: impl FnOnce() -> Result<CompiledEntry, crate::WasmCompileError>,
    ) -> Result<(Self, Option<observations::ObservationPlan>), crate::WasmCompileError> {
        #[cfg(not(any(all(target_arch = "wasm32", target_os = "unknown"), host_engine)))]
        {
            let _ = build;
            Err(crate::WasmCompileError::Input(
                "compiled typed calls have no admitted engine on this target".into(),
            ))
        }
        #[cfg(any(all(target_arch = "wasm32", target_os = "unknown"), host_engine))]
        {
            let (artifact, carrier) = build()?;
            #[cfg(all(target_arch = "wasm32", target_os = "unknown"))]
            let runtime =
                crate::WasmKernelRuntime::new_named(artifact.module_bytes(), "eval_typed_call")?;
            #[cfg(host_engine)]
            let runtime = crate::host_typed_call_runtime::HostTypedCallRuntime::new(&artifact)?;
            Ok((Self { artifact, runtime }, carrier))
        }
    }

    pub fn artifact(&self) -> &CompiledTypedCallWasm {
        &self.artifact
    }

    pub fn call(
        &self,
        input: &[u64],
        output: &mut [u64],
        scratch: &mut [u64],
    ) -> Result<(), crate::WasmCompileError> {
        let layout = self.artifact.layout();
        if input.len().checked_mul(8) != Some(layout.input_bytes as usize)
            || output.len().checked_mul(8) != Some(layout.output_bytes as usize)
            || scratch.len().checked_mul(8) != Some(layout.scratch_bytes as usize)
        {
            return Err(crate::WasmCompileError::Input(
                "typed invocation buffer footprint differs".into(),
            ));
        }
        #[cfg(any(all(target_arch = "wasm32", target_os = "unknown"), host_engine))]
        {
            let status = self.runtime.call_typed(input, output, scratch)?;
            if status == 0 {
                return Ok(());
            }
            let fault = self
                .artifact
                .faults()
                .iter()
                .find(|fault| fault.status == status)
                .ok_or_else(|| {
                    crate::WasmCompileError::Backend(format!(
                        "unknown typed invocation status {status}"
                    ))
                })?;
            Err(crate::WasmCompileError::TypedSource(fault.clone()))
        }
        #[cfg(not(any(all(target_arch = "wasm32", target_os = "unknown"), host_engine)))]
        Err(crate::WasmCompileError::Input(
            "compiled typed calls have no admitted engine on this target".into(),
        ))
    }
}
