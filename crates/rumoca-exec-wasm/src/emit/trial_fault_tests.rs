use super::{ImportCatalog, add_trial_fault_global};
use std::collections::BTreeMap;
use wasm_encoder::{ExportSection, Module};

fn catalog(imported_globals: u32) -> ImportCatalog {
    ImportCatalog {
        function_indices: BTreeMap::new(),
        eval_function_index: 0,
        imported_globals,
    }
}

/// The trial-fault global is the first one the module defines, and a module
/// that records none declares none.
#[test]
fn the_trial_fault_global_follows_the_imported_globals() {
    let mut module = Module::new();
    let mut exports = ExportSection::new();
    assert_eq!(
        add_trial_fault_global(&mut module, &mut exports, &catalog(0), false),
        Ok(None)
    );
    assert!(exports.is_empty());
    assert_eq!(
        add_trial_fault_global(&mut module, &mut exports, &catalog(0), true),
        Ok(Some(crate::typed_call::TRIAL_FAULT_GLOBAL))
    );
    assert_eq!(exports.len(), 1);
}

/// An imported global would move the trial-fault global away from the index
/// the helper bodies write, so the module is refused, not emitted.
#[test]
fn an_imported_global_that_would_move_the_trial_fault_global_is_refused() {
    let mut module = Module::new();
    let mut exports = ExportSection::new();
    let refused = add_trial_fault_global(&mut module, &mut exports, &catalog(1), true)
        .expect_err("the bodies write global 0");
    assert!(refused.contains("would be global 1"), "{refused}");
    assert!(exports.is_empty());
}
