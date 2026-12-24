//! Browser-VM lifetime and entry exclusion for linked register memory.

use std::cell::{Cell, RefCell};
use std::collections::BTreeMap;
use std::rc::{Rc, Weak};

use js_sys::{Object, Reflect, WebAssembly};
use wasm_bindgen::JsValue;

use crate::{WasmCompileError, browser_arena::ARENA_IMPORT};

thread_local! {
    static ARENAS: RefCell<BTreeMap<u32, Weak<WebAssembly::Memory>>> = const {
        RefCell::new(BTreeMap::new())
    };
    static ENTERED: Cell<bool> = const { Cell::new(false) };
}

pub(super) fn install(
    env: &Object,
    pages: u32,
) -> Result<Rc<WebAssembly::Memory>, WasmCompileError> {
    let memory = ARENAS.with(|arenas| {
        let mut arenas = arenas.borrow_mut();
        if let Some(memory) = arenas.get(&pages).and_then(Weak::upgrade) {
            return Ok(memory);
        }
        let descriptor = Object::new();
        for name in ["initial", "maximum"] {
            set(&descriptor, name, &JsValue::from(pages))?;
        }
        let memory = Rc::new(WebAssembly::Memory::new(&descriptor).map_err(|err| {
            WasmCompileError::Backend(format!("register arena allocation failed: {err:?}"))
        })?);
        arenas.retain(|_, arena| arena.strong_count() != 0);
        arenas.insert(pages, Rc::downgrade(&memory));
        Ok::<_, WasmCompileError>(memory)
    })?;
    set(env, ARENA_IMPORT, memory.as_ref().as_ref())?;
    Ok(memory)
}

fn set(object: &Object, name: &str, value: &JsValue) -> Result<(), WasmCompileError> {
    match Reflect::set(object, &JsValue::from_str(name), value) {
        Ok(true) => Ok(()),
        result => Err(WasmCompileError::Backend(format!(
            "register arena binding {name} failed: {result:?}"
        ))),
    }
}

pub(crate) struct ArenaEntry(());

impl Drop for ArenaEntry {
    fn drop(&mut self) {
        ENTERED.with(|entered| entered.set(false));
    }
}

/// One guard covers an outer entry and any sequential Wasm helper imports it
/// invokes. The only imports of pooled entries are the closed math ABI and
/// the two memories, so no pooled entry calls back through this boundary.
pub(crate) fn enter_arena(pooled: bool) -> Result<Option<ArenaEntry>, WasmCompileError> {
    if !pooled {
        return Ok(None);
    }
    if ENTERED.with(|entered| entered.replace(true)) {
        return Err(WasmCompileError::Backend(
            "browser register arena is already in use".into(),
        ));
    }
    Ok(Some(ArenaEntry(())))
}
