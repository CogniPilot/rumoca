//! Retain a checked transaction entry. The wire never chooses the site's layout or imports.
use super::super::entry_layout;
use super::{
    PreparedEventTransactionWasm, PreparedTypedCallWasm, TypedCallFault, assertion_mode, solve,
};
use crate::WasmCompileError;
use serde::{Deserialize, Serialize};

#[derive(Clone, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct PrecompiledEventTransaction {
    source_key: String,
    #[serde(with = "serde_bytes")]
    module: Vec<u8>,
    faults: Vec<TypedCallFault>,
}

impl PrecompiledEventTransaction {
    pub fn capture(
        key: &solve::PreparedKernelSource,
        table: &solve::SolvePureCallTable,
        program: &solve::EventTransactionProgram,
    ) -> Result<(PreparedEventTransactionWasm, Self), WasmCompileError> {
        let source_key = key
            .event_transaction(program)
            .map_err(WasmCompileError::Input)?;
        let prepared = PreparedEventTransactionWasm::compile(table, program)?;
        let artifact = prepared.artifact();
        let wire = Self {
            source_key,
            module: artifact.module_bytes.clone(),
            faults: artifact.faults.clone(),
        };
        Ok((prepared, wire))
    }

    pub fn bind(
        self,
        key: &solve::PreparedKernelSource,
        table: &solve::SolvePureCallTable,
        program: &solve::EventTransactionProgram,
    ) -> Result<PreparedEventTransactionWasm, WasmCompileError> {
        let expected = key
            .event_transaction(program)
            .map_err(WasmCompileError::Input)?;
        if self.source_key != expected || self.module.len() > (8 << 20) {
            return Err(WasmCompileError::Input(
                "precompiled transaction source or extent differs".into(),
            ));
        }
        let entry = entry_layout(table, program.site(), assertion_mode(program))
            .map_err(WasmCompileError::TypedAdmission)?;
        for (index, fault) in self.faults.iter().enumerate() {
            if fault.status as usize != index + 1 || entry.linked.plan(fault.owner).is_err() {
                return Err(WasmCompileError::Input(
                    "precompiled transaction fault inventory differs".into(),
                ));
            }
        }
        let (call, carrier) =
            PreparedTypedCallWasm::instantiate(|| Ok(entry.finish(self.module, self.faults)))?;
        Ok(PreparedEventTransactionWasm { call, carrier })
    }
}
