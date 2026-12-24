//! Direct browser-engine execution sharing the caller's wasm_bindgen memory.

mod arena;

use std::rc::Rc;

use js_sys::WebAssembly;

use crate::{WasmCompileError, emit::MathImport};

pub(crate) use arena::enter_arena;

pub(crate) struct BrowserInstance {
    instance: WebAssembly::Instance,
    pub(crate) arena: Option<Rc<WebAssembly::Memory>>,
}

pub(super) struct WasmKernelRuntime {
    eval_function: js_sys::Function,
    arena: Option<Rc<WebAssembly::Memory>>,
    /// The module's trial-fault global, when its helpers can record one.
    trial_fault: Option<js_sys::WebAssembly::Global>,
}

impl WasmKernelRuntime {
    pub(super) fn new(module_bytes: &[u8]) -> Result<Self, WasmCompileError> {
        Self::new_named(module_bytes, "eval_residual")
    }

    pub(super) fn new_named(module_bytes: &[u8], export: &str) -> Result<Self, WasmCompileError> {
        let mut entries = Self::new_entries(module_bytes, &[export])?;
        entries
            .pop()
            .ok_or_else(|| WasmCompileError::Backend(format!("missing {export} export")))
    }

    /// Instantiate once; each entry keeps the shared instance alive.
    pub(super) fn new_entries<S: AsRef<str>>(
        module_bytes: &[u8],
        exports: &[S],
    ) -> Result<Vec<Self>, WasmCompileError> {
        let instance = instantiate(module_bytes)?;
        let trial_fault = trial_fault_global(&instance);
        exports
            .iter()
            .map(|export| {
                Ok(Self {
                    eval_function: exported_function(&instance, export.as_ref())?,
                    arena: instance.arena.clone(),
                    trial_fault: trial_fault.clone(),
                })
            })
            .collect()
    }

    /// Hand the trial fault the last call recorded to the open evaluation
    /// scope, on any return path, and clear it for the next call.
    fn take_trial_fault(&self) {
        if let Some(global) = &self.trial_fault {
            take_trial_fault(global);
        }
    }

    pub(super) fn call(
        &self,
        y: &[f64],
        p: &[f64],
        t: f64,
        seed: Option<&[f64]>,
        out: &mut [f64],
    ) -> Result<(), WasmCompileError> {
        let _arena = enter_arena(self.arena.is_some())?;
        let _call = rumoca_core::browser_profile::Span::new("kernel_bridge_call");
        use wasm_bindgen::JsValue;

        let y_ptr = ptr_to_wasm_i32(y.as_ptr())?;
        let p_ptr = ptr_to_wasm_i32(p.as_ptr())?;
        let seed_ptr = match seed {
            Some(values) => ptr_to_wasm_i32(values.as_ptr())?,
            None => 0u32,
        };
        let out_ptr = ptr_to_wasm_i32(out.as_ptr())?;

        self.eval_function
            .call5(
                &JsValue::NULL,
                &JsValue::from_f64(y_ptr as f64),
                &JsValue::from_f64(p_ptr as f64),
                &JsValue::from_f64(t),
                &JsValue::from_f64(seed_ptr as f64),
                &JsValue::from_f64(out_ptr as f64),
            )
            .map_err(|err| WasmCompileError::Backend(format!("kernel call failed: {err:?}")))?;
        Ok(())
    }
    pub(super) fn call_private(
        &self,
        y: &[f64],
        p: &[f64],
        time: f64,
        scratch: &mut [f64],
    ) -> Result<u32, WasmCompileError> {
        self.call_status(y, p, time, scratch)
    }

    pub(super) fn call_assignments(
        &self,
        y: &mut [f64],
        p: &[f64],
        time: f64,
        scratch: &mut [f64],
    ) -> Result<u32, WasmCompileError> {
        self.call_status(y, p, time, scratch)
    }

    pub(super) fn call_typed(
        &self,
        input: &[u64],
        output: &mut [u64],
        scratch: &mut [u64],
    ) -> Result<u32, WasmCompileError> {
        let _arena = enter_arena(self.arena.is_some())?;
        let _call = rumoca_core::browser_profile::Span::new("kernel_bridge_call");
        use wasm_bindgen::JsValue;
        let input_ptr = ptr_to_wasm_i32(input.as_ptr())?;
        let output_ptr = ptr_to_wasm_i32(output.as_ptr())?;
        let scratch_ptr = ptr_to_wasm_i32(scratch.as_ptr())?;
        let result = self
            .eval_function
            .call3(
                &JsValue::NULL,
                &JsValue::from_f64(f64::from(input_ptr)),
                &JsValue::from_f64(f64::from(output_ptr)),
                &JsValue::from_f64(f64::from(scratch_ptr)),
            )
            .map_err(|error| WasmCompileError::Backend(format!("typed call failed: {error:?}")))?;
        status_value(result)
    }

    pub(super) fn call_native(
        &self,
        y: &mut [f64],
        p: &[f64],
        time: f64,
        scratch: &mut [u64],
        lanes: &mut [u64],
    ) -> Result<u32, WasmCompileError> {
        let _arena = enter_arena(self.arena.is_some())?;
        let _call = rumoca_core::browser_profile::Span::new("kernel_bridge_call");
        use wasm_bindgen::JsValue;
        let y_ptr = ptr_to_wasm_i32(y.as_ptr())?;
        let p_ptr = ptr_to_wasm_i32(p.as_ptr())?;
        let scratch_ptr = ptr_to_wasm_i32(scratch.as_ptr())?;
        let lanes_ptr = if lanes.is_empty() {
            0
        } else {
            ptr_to_wasm_i32(lanes.as_ptr())?
        };
        let result = self.eval_function.call5(
            &JsValue::NULL,
            &JsValue::from_f64(f64::from(y_ptr)),
            &JsValue::from_f64(f64::from(p_ptr)),
            &JsValue::from_f64(time),
            &JsValue::from_f64(f64::from(scratch_ptr)),
            &JsValue::from_f64(f64::from(lanes_ptr)),
        );
        self.take_trial_fault();
        let result = result.map_err(|error| {
            WasmCompileError::Backend(format!("native assignment call failed: {error:?}"))
        })?;
        status_value(result)
    }

    fn call_status(
        &self,
        y: &[f64],
        p: &[f64],
        time: f64,
        scratch: &mut [f64],
    ) -> Result<u32, WasmCompileError> {
        let _arena = enter_arena(self.arena.is_some())?;
        let _call = rumoca_core::browser_profile::Span::new("kernel_bridge_call");
        use wasm_bindgen::JsValue;
        let y_ptr = ptr_to_wasm_i32(y.as_ptr())?;
        let p_ptr = ptr_to_wasm_i32(p.as_ptr())?;
        let scratch_ptr = ptr_to_wasm_i32(scratch.as_ptr())?;
        let result = self.eval_function.call5(
            &JsValue::NULL,
            &JsValue::from_f64(f64::from(y_ptr)),
            &JsValue::from_f64(f64::from(p_ptr)),
            &JsValue::from_f64(time),
            &JsValue::from_f64(f64::from(scratch_ptr)),
            &JsValue::from_f64(0.0),
        );
        self.take_trial_fault();
        let result = result.map_err(|error| {
            WasmCompileError::Backend(format!("assignment call failed: {error:?}"))
        })?;
        status_value(result)
    }
}

pub(crate) fn instantiate(module_bytes: &[u8]) -> Result<BrowserInstance, WasmCompileError> {
    instantiate_imports(module_bytes, None)
}

#[cfg(feature = "precompiled-programs")]
pub(crate) fn instantiate_with_operations(
    module_bytes: &[u8],
    operations: &js_sys::Object,
) -> Result<BrowserInstance, WasmCompileError> {
    instantiate_imports(module_bytes, Some(operations))
}

fn instantiate_imports(
    module_bytes: &[u8],
    operations: Option<&js_sys::Object>,
) -> Result<BrowserInstance, WasmCompileError> {
    let _instantiate =
        rumoca_core::browser_profile::Span::new("kernel_module_compile_and_instantiate");
    use js_sys::Object;
    use js_sys::Reflect;
    use js_sys::Uint8Array;
    use wasm_bindgen::JsValue;

    let linked = crate::browser_arena::link_arena(module_bytes)
        .map_err(|err| WasmCompileError::Backend(format!("arena module link failed: {err}")))?;
    let wasm_bytes = Uint8Array::from(linked.as_ref().map_or(module_bytes, |code| &code.bytes));
    let module = WebAssembly::Module::new(&wasm_bytes.into())
        .map_err(|err| WasmCompileError::Backend(format!("module create failed: {err:?}")))?;

    let imports = Object::new();
    let env = Object::new();
    Reflect::set(&env, &JsValue::from_str("memory"), &wasm_bindgen::memory())
        .map_err(|err| WasmCompileError::Backend(format!("memory import set failed: {err:?}")))?;
    let arena = linked
        .as_ref()
        .map(|code| arena::install(&env, code.pages))
        .transpose()?;
    install_math_abi(&env)?;

    Reflect::set(&imports, &JsValue::from_str("env"), &env)
        .map_err(|err| WasmCompileError::Backend(format!("env import set failed: {err:?}")))?;

    if let Some(operations) = operations {
        Reflect::set(&imports, &JsValue::from_str("operation"), operations).map_err(|err| {
            WasmCompileError::Backend(format!("operation import set failed: {err:?}"))
        })?;
    }
    let instance = WebAssembly::Instance::new(&module, &imports)
        .map_err(|err| WasmCompileError::Backend(format!("module instantiate failed: {err:?}")))?;
    Ok(BrowserInstance { instance, arena })
}

pub(crate) fn status_value(result: wasm_bindgen::JsValue) -> Result<u32, WasmCompileError> {
    let value = result
        .as_f64()
        .filter(|value| {
            value.is_finite()
                && value.trunc() == *value
                && *value >= f64::from(i32::MIN)
                && *value <= f64::from(i32::MAX)
        })
        .ok_or_else(|| {
            WasmCompileError::Backend("WASM export returned invalid i32 status".into())
        })?;
    Ok(value as i32 as u32)
}

/// Import every math ABI symbol from this module's own exports, so the browser
/// evaluates the same `libm` routines as the native guest and not the engine's
/// `Math`, whose edge cases and last-ulp results differ.
fn install_math_abi(env: &js_sys::Object) -> Result<(), WasmCompileError> {
    use js_sys::Reflect;
    use wasm_bindgen::JsValue;

    let exports = wasm_bindgen::exports();
    for import in MathImport::ALL {
        let name = import.symbol();
        let function = Reflect::get(&exports, &JsValue::from_str(name)).map_err(|err| {
            WasmCompileError::Backend(format!("math export {name} missing: {err:?}"))
        })?;
        Reflect::set(env, &JsValue::from_str(name), &function)
            .map(|_| ())
            .map_err(|err| {
                WasmCompileError::Backend(format!("failed setting math import {name}: {err:?}"))
            })?;
    }
    Ok(())
}

pub(crate) fn ptr_to_wasm_i32<T>(ptr: *const T) -> Result<u32, WasmCompileError> {
    u32::try_from(ptr as usize)
        .map_err(|_| WasmCompileError::Backend("pointer offset does not fit wasm32".to_string()))
}

/// The function keeps its original Wasm instance alive, including direct imports.
pub(crate) fn exported_function(
    instance: &BrowserInstance,
    export: &str,
) -> Result<js_sys::Function, WasmCompileError> {
    use wasm_bindgen::{JsCast, JsValue};
    let value = js_sys::Reflect::get(&instance.instance.exports(), &JsValue::from_str(export))
        .map_err(|err| WasmCompileError::Backend(format!("missing eval export: {err:?}")))?;
    value.dyn_into::<js_sys::Function>().map_err(|_| {
        WasmCompileError::Backend(format!("{export} export is not a callable function"))
    })
}

/// The instance's exported trial-fault global, if its module declares one.
pub(crate) fn trial_fault_global(
    instance: &BrowserInstance,
) -> Option<js_sys::WebAssembly::Global> {
    use wasm_bindgen::{JsCast, JsValue};
    js_sys::Reflect::get(
        &instance.instance.exports(),
        &JsValue::from_str(crate::typed_call::TRIAL_FAULT_EXPORT),
    )
    .ok()?
    .dyn_into::<js_sys::WebAssembly::Global>()
    .ok()
}

/// Forward a nonzero code in `global` to the open evaluation scope and clear it.
pub(crate) fn take_trial_fault(global: &js_sys::WebAssembly::Global) {
    use wasm_bindgen::JsCast;
    let Ok(code) = i64::try_from(global.value().unchecked_into::<js_sys::BigInt>()) else {
        return;
    };
    if code != 0 {
        global.set_value(&js_sys::BigInt::from(0i64).into());
        rumoca_eval_solve::forward_trial_fault(code as u64);
    }
}
