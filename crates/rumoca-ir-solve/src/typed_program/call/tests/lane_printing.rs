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

/// The count-down members' one self-faulting operation is the Integer
/// `n - 1` inside the conditional's true arm, keyed by its place in the
/// printed function tree and located at its source.
#[test]
fn fault_sites_are_the_operations_that_fault_by_themselves() {
    let table = mutual_table();
    let sites = table.lane_fault_sites();
    let keys = sites
        .iter()
        .map(|site| site.key.as_str())
        .collect::<Vec<_>>();
    assert_eq!(
        keys,
        ["1_region_3_true_region_2", "2_region_3_true_region_2"]
    );
    assert!(sites.iter().all(|site| site.span == span(26)));
    assert!(passthrough_table().lane_fault_sites().is_empty());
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
    assert!(
        workspace.status > workspace.frame,
        "the owner frame follows"
    );
    assert_eq!(
        workspace.cells,
        workspace.status + SolveLaneWorkspace::STATUS_CELLS,
        "the lane status closes the workspace"
    );
    assert_eq!(workspace.cell_bytes, TypedProgram::HOST_CELL_BYTES);
    assert_eq!(
        workspace.call_frame_bytes,
        (workspace.status - workspace.frame) * workspace.cell_bytes,
        "direct callers reserve only the linked call frame"
    );
}
