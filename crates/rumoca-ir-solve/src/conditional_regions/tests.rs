use super::*;
use crate::ScalarProgramBlock;
use rumoca_core::{SourceId, Span};

fn literal(value: f64) -> Vec<LinearOp> {
    vec![
        LinearOp::Const { dst: 0, value },
        LinearOp::StoreOutput { src: 0 },
    ]
}

fn region(result: Vec<LinearOp>) -> Arc<FunctionConditionalProgram> {
    Arc::new(
        FunctionConditionalProgram::checked(0, vec![1], [(literal(1.0), result)], literal(2.0))
            .expect("checked region"),
    )
}

fn call(program: &Arc<FunctionConditionalProgram>) -> Vec<LinearOp> {
    vec![
        LinearOp::FunctionConditional {
            dst_start: 0,
            capture_start: 0,
            program: Arc::clone(program),
        },
        LinearOp::StoreOutput { src: 0 },
    ]
}

#[test]
fn exact_nested_regions_share_bodies_but_distinguish_signed_zero() {
    let zero = region(literal(0.0));
    let other_zero = region(literal(0.0));
    let negative_zero = region(literal(-0.0));
    let first = region(call(&zero));
    let second = region(call(&other_zero));
    let third = region(call(&negative_zero));
    let source = SourceId::from_source_name("conditional_regions.mo");
    let block = ScalarProgramBlock::with_program_spans(
        vec![call(&first), call(&second), call(&third)],
        vec![Span::from_offsets(source, 0, 1); 3],
    )
    .expect("checked rhs");
    let discrete = DiscreteSolveSystem {
        rhs: block,
        ..Default::default()
    };
    let placed = PlacedConditionalRegions::prepare(&discrete, |ranges| {
        Some(crate::workspace_ranges::fixture_first_fit(ranges))
    })
    .unwrap();
    assert_eq!(placed.extent(), 4);
    assert_eq!(
        placed
            .bodies()
            .map(|(_, frame)| frame.extent())
            .collect::<Vec<_>>(),
        [2, 4, 2, 4]
    );
    let catalog = placed.catalog;
    assert_eq!(catalog.bodies().len(), 4);
    assert_eq!(catalog.region_id(&zero), Some(0));
    assert_eq!(catalog.region_id(&other_zero), Some(0));
    assert_eq!(catalog.region_id(&first), Some(1));
    assert_eq!(catalog.region_id(&second), Some(1));
    assert_eq!(catalog.region_id(&negative_zero), Some(2));
    assert_eq!(catalog.region_id(&third), Some(3));
    assert_eq!(catalog.region_id(&region(literal(0.0))), None);
    let child = catalog.check_workspace(0, &[], &[0, 1, 0], 2).unwrap();
    let parent = catalog.check_workspace(1, &[child], &[0, 1, 2], 4).unwrap();
    assert!(
        catalog
            .check_workspace(1, &[child], &[0, 1, 1], 4)
            .is_none()
    );
    assert_eq!((child.result, child.registers, child.extent), (0, 1, 2));
    assert_eq!(
        (parent.result, parent.registers, parent.child, parent.extent),
        (0, 1, 2, 4),
    );
}
