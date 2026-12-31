use super::*;

fn expression(names: &[&str]) -> VisibleProjectionInput {
    let span = Span::from_offsets(
        rumoca_core::SourceId::from_source_name("observations.mo"),
        0,
        1,
    );
    let row = vec![
        LinearOp::LoadY { dst: 0, index: 0 },
        LinearOp::StoreOutput { src: 0 },
    ];
    VisibleProjectionInput::Expression {
        names: names.iter().map(|s| (*s).to_owned()).collect(),
        rows: ScalarProgramBlock::with_program_spans(
            vec![row; names.len()],
            vec![span; names.len()],
        )
        .unwrap(),
        metadata: None,
    }
}

#[test]
fn visible_points_skip_empty_members_and_keep_member_local_ordinals() {
    let problem = SolveProblem::default();
    let inputs = vec![
        expression(&[]),
        expression(&["a", "b"]),
        expression(&[]),
        expression(&[]),
        expression(&["c"]),
        expression(&["d", "e", "f"]),
        expression(&[]),
    ];
    assert_eq!(
        VisibleProjection::check_inputs(&problem, &inputs).unwrap(),
        6
    );
    let projection = VisibleProjection::construct(&problem, inputs).unwrap();
    let wire = serde_json::to_value(&projection).unwrap();
    assert_eq!(wire.as_object().unwrap().len(), 1);
    let replayed = VisibleProjection::construct(
        &problem,
        serde_json::from_value(wire["members"].clone()).unwrap(),
    )
    .unwrap();
    for view in [&projection, &replayed] {
        view.validate_against(&problem).unwrap();
        for (point, name) in ["a", "b", "c", "d", "e", "f"].iter().enumerate() {
            assert_eq!(view.name(&problem, point).as_deref(), Some(*name));
            assert_eq!(view.index(&problem, name), Some(point));
        }
        for point in [6, usize::MAX] {
            assert!(view.name(&problem, point).is_none());
            assert!(view.metadata(&problem, point).is_none());
            assert!(view.slot(&problem, point).is_none());
        }
    }
}
