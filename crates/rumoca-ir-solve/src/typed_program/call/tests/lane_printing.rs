use super::recursion::mutual_table;
use super::*;
use crate::workspace_ranges::WorkspaceLifetime;

/// Every range at its own cells, one after another.
fn side_by_side(lifetimes: &[WorkspaceLifetime]) -> Option<(Vec<usize>, usize)> {
    let mut extent = 0;
    let offsets = lifetimes
        .iter()
        .map(|lifetime| {
            let offset = extent;
            extent += lifetime.width;
            offset
        })
        .collect();
    Some((offsets, extent))
}

fn passthrough_table() -> SolvePureCallTable {
    SolvePureCallTable::construct(profile(), |table| {
        add_passthrough_owner(table, identity(9), &vector_type(), span(9))?;
        Ok(())
    })
    .unwrap()
}

/// Every kind the count-down members hold is a published kind.
#[test]
fn every_named_kind_is_published() {
    let table = mutual_table();
    assert_eq!(table.first_unprinted_operation(SOLVE_OPERATION_KINDS), None);
    let unique: std::collections::BTreeSet<_> = SOLVE_OPERATION_KINDS.iter().collect();
    assert_eq!(
        unique.len(),
        SOLVE_OPERATION_KINDS.len(),
        "no kind is listed twice"
    );
}

/// A printer that names every kind the count-down members hold prints them;
/// without `call`, the first member is named at its source.
#[test]
fn the_first_unprinted_operation_kind_is_named_at_its_owner() {
    let table = mutual_table();
    let printed = [
        "load",
        "store",
        "constant",
        "compare",
        "conditional",
        "binary",
        "call",
    ];
    assert_eq!(table.first_unprinted_operation(&printed), None);
    assert_eq!(
        table.first_unprinted_operation(&printed[..6]),
        Some(("call", table.owners()[1].provenance()))
    );
}

#[test]
fn the_first_recursive_owner_is_located() {
    let table = mutual_table();
    assert_eq!(
        table.first_recursive_owner(),
        Some(table.owners()[1].provenance())
    );
    assert_eq!(passthrough_table().first_recursive_owner(), None);
}

/// The wrapper stages the vector input and output below the owner's frame,
/// whose cells follow; an unplaced frame has no workspace.
#[test]
fn a_lane_stages_its_arrays_below_the_owner_frame() {
    let table = passthrough_table();
    assert_eq!(table.lane_workspace(), None, "the frames are not placed");
    for owner in table.owners() {
        owner
            .body()
            .prepare_host_workspace(side_by_side, 0)
            .unwrap();
    }
    let workspace = table.lane_workspace().expect("placed frames");
    assert_eq!(
        workspace.staging,
        [SolveLaneStaging {
            inputs: vec![Some(0)],
            outputs: vec![Some(3)],
        }]
    );
    assert_eq!(workspace.frame, 6);
    assert!(workspace.cells > workspace.frame, "the owner frame follows");
    assert_eq!(workspace.cell_bytes, TypedProgram::HOST_CELL_BYTES);
}
