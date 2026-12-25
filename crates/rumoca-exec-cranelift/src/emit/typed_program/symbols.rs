//! The exported name of each native form of a pure-call owner. A table's
//! names are distinct per form and owner, so another module imports a form by
//! its name.

use rumoca_ir_solve as solve;

pub(super) fn owner_symbol(table: usize, owner: solve::SolvePureCallOwnerId) -> String {
    format!("rumoca_typed_pure_call_{table}_{}", owner.index())
}

pub(super) fn recursive_owner_symbol(table: usize, owner: solve::SolvePureCallOwnerId) -> String {
    format!("rumoca_typed_recursive_call_{table}_{}", owner.index())
}

pub(super) fn directional_owner_symbol(table: usize, owner: solve::SolvePureCallOwnerId) -> String {
    format!(
        "rumoca_typed_pure_call_directional_{table}_{}",
        owner.index()
    )
}

pub(super) fn observation_owner_symbol(table: usize, owner: solve::SolvePureCallOwnerId) -> String {
    format!(
        "rumoca_typed_pure_call_observation_{table}_{}",
        owner.index()
    )
}

/// The value body `source` and its invocations enter, private to the module.
pub(super) fn recording_body_symbol(table: usize, source: solve::SolvePureCallOwnerId) -> String {
    format!("rumoca_typed_recording_body_{table}_{}", source.index())
}
