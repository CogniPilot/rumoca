//! Direct Wasm-to-Wasm links; exact SDK memory and math ABI are shared.
use super::call::{FmiDerivativeCall, FmiKinematicCall};
use super::{PrecompiledFmiDerivativeOperation, WasmCompileError};
use crate::wasm_runtime::{
    enter_arena, exported_function, instantiate, instantiate_with_operations, ptr_to_wasm_i32,
    status_value, take_trial_fault, trial_fault_global,
};
use wasm_bindgen::{JsCast, JsValue, prelude::wasm_bindgen};

// This is exactly the fixed signature printed by the source-issued entry.
#[wasm_bindgen]
extern "C" {
    #[wasm_bindgen(extends = js_sys::Function, js_name = Function)]
    type DerivativeEntry;
    #[wasm_bindgen(method, catch, js_name = call)]
    fn invoke(
        this: &DerivativeEntry,
        context: &JsValue,
        y: u32,
        parameters: u32,
        time: f64,
        output: u32,
        workspace: u32,
        cached: u32,
        present: u32,
        keys: u32,
        valid: u32,
    ) -> Result<JsValue, JsValue>;
    #[wasm_bindgen(extends = js_sys::Function, js_name = Function)]
    type KinematicEntry;
    #[wasm_bindgen(method, catch, js_name = call)]
    fn invoke_kinematic(
        this: &KinematicEntry,
        context: &JsValue,
        y: u32,
        parameters: u32,
        time: f64,
        output: u32,
        workspace: u32,
    ) -> Result<JsValue, JsValue>;
}

pub(super) struct DerivativeRuntime {
    entry: DerivativeEntry,
    kinematic: Option<KinematicEntry>,
    /// The trial-fault global of each helper module that declares one.
    trial_faults: Vec<js_sys::WebAssembly::Global>,
    arenas: Vec<std::rc::Rc<js_sys::WebAssembly::Memory>>,
}
impl DerivativeRuntime {
    pub(super) fn new(code: &PrecompiledFmiDerivativeOperation) -> Result<Self, WasmCompileError> {
        let operations = js_sys::Object::new();
        let mut trial_faults = Vec::new();
        let mut arenas = Vec::new();
        for (name, payload, export) in [
            (
                "static_refresh",
                code.static_program.as_ref(),
                "eval_assignments",
            ),
            (
                "dynamic_refresh",
                code.dynamic_program.as_ref(),
                "eval_assignments",
            ),
            ("values", Some(&code.values), "eval_values"),
            ("kinematic_values", code.kinematic.as_ref(), "eval_values"),
        ] {
            if let Some(payload) = payload {
                let instance = instantiate(payload.module_bytes())?;
                let entry = exported_function(&instance, export)?;
                trial_faults.extend(trial_fault_global(&instance));
                arenas.extend(instance.arena);
                js_sys::Reflect::set(&operations, &JsValue::from_str(name), &entry).map_err(
                    |e| WasmCompileError::Backend(format!("derivative import {name}: {e:?}")),
                )?;
            }
        }
        let instance = instantiate_with_operations(&code.bytes, &operations)?;
        let kinematic = code
            .kinematic
            .as_ref()
            .map(|_| exported_function(&instance, "eval_kinematic"))
            .transpose()?
            .map(JsCast::unchecked_into);
        let entry = exported_function(&instance, "eval_derivatives")?.unchecked_into();
        arenas.extend(instance.arena);
        Ok(Self {
            entry,
            kinematic,
            trial_faults,
            arenas,
        })
    }

    /// Hand any helper's recorded trial fault to the open evaluation scope, on
    /// any return path, and clear it for the next call.
    fn take_trial_faults(&self) {
        for global in &self.trial_faults {
            take_trial_fault(global);
        }
    }

    pub(super) fn call(&self, frame: &mut FmiDerivativeCall<'_>) -> Result<u32, WasmCompileError> {
        let _arena = enter_arena(!self.arenas.is_empty())?;
        let _span = rumoca_core::browser_profile::Span::new("complete_derivative_bridge_call");
        let result = self.entry.invoke(
            &JsValue::NULL,
            ptr_to_wasm_i32(frame.y.as_ptr())?,
            ptr_to_wasm_i32(frame.parameters.as_ptr())?,
            frame.time,
            ptr_to_wasm_i32(frame.output.as_ptr())?,
            ptr_to_wasm_i32(frame.workspace.as_ptr())?,
            ptr_to_wasm_i32(frame.cache_values.as_ptr())?,
            ptr_to_wasm_i32(frame.cache_present.as_ptr())?,
            ptr_to_wasm_i32(frame.cache_parameters.as_ptr())?,
            u32::from(*frame.cache_valid),
        );
        self.take_trial_faults();
        let result = result.map_err(|error| {
            WasmCompileError::Backend(format!("complete derivative call failed: {error:?}"))
        })?;
        status_value(result)
    }
    pub(super) fn call_kinematic(
        &self,
        frame: &mut FmiKinematicCall<'_>,
    ) -> Result<u32, WasmCompileError> {
        let _arena = enter_arena(!self.arenas.is_empty())?;
        let entry = self
            .kinematic
            .as_ref()
            .ok_or_else(|| WasmCompileError::Input("no issued kinematic entry".into()))?;
        let result = entry.invoke_kinematic(
            &JsValue::NULL,
            ptr_to_wasm_i32(frame.y.as_ptr())?,
            ptr_to_wasm_i32(frame.parameters.as_ptr())?,
            frame.time,
            ptr_to_wasm_i32(frame.output.as_ptr())?,
            ptr_to_wasm_i32(frame.workspace.as_ptr())?,
        );
        self.take_trial_faults();
        let result = result.map_err(|error| {
            WasmCompileError::Backend(format!("kinematic derivative call failed: {error:?}"))
        })?;
        status_value(result)
    }
}

/// The issuer's active phase is the only authority to request this recovery.
pub(super) fn restore_coordinate(
    frame: &mut FmiDerivativeCall<'_>,
    snapshot_offset: u32,
    ranges: &[std::ops::Range<u32>],
) -> Result<(), WasmCompileError> {
    use wasm_bindgen::JsCast;
    let y = ptr_to_wasm_i32(frame.y.as_ptr())?;
    let work = ptr_to_wasm_i32(frame.workspace.as_ptr())?;
    let add = |base: u32, offset: u32| {
        base.checked_add(offset)
            .ok_or_else(|| WasmCompileError::Input("rollback address overflow".into()))
    };
    let snapshot = add(work, snapshot_offset)?;
    let memory = wasm_bindgen::memory().unchecked_into::<js_sys::WebAssembly::Memory>();
    let view = js_sys::Uint8Array::new(&memory.buffer());
    for range in ranges {
        let saved = view.subarray(add(snapshot, range.start)?, add(snapshot, range.end)?);
        view.set(&saved, add(y, range.start)?);
    }
    Ok(())
}
