use super::*;

/// The partial-root fact, with or without the span of the root class name, is
/// part of the checked wire: it is written for every DAE and round-trips
/// through both the JSON and the positional encoding.
#[test]
fn the_partial_root_fact_round_trips_through_both_wires() {
    let mut sources = SourceMap::new();
    let source = sources.add("Root.mo", "partial model Root end Root;");
    let class_name = Span::from_offsets(source, 14, 18);
    for partial_root in [
        None,
        Some(PartialRoot { span: None }),
        Some(PartialRoot {
            span: Some(class_name),
        }),
    ] {
        let kind = partial_root.map_or(
            DaeRootKind::Complete {
                span: Some(class_name),
            },
            DaeRootKind::Partial,
        );
        let dae = Dae::construct_with_metadata(sources.clone(), kind, Vec::new(), |_| Ok(()))
            .expect("empty DAE constructs");
        let encoded = serde_json::to_value(&dae).expect("checked DAE serializes");
        assert_eq!(encoded["root_kind"], serde_json::to_value(kind).unwrap());
        let decoded: Dae = serde_json::from_value(encoded).expect("checked JSON wire replays");
        assert_eq!(decoded.partial_root(), partial_root);
        let packed = bincode::serialize(&dae).expect("checked DAE encodes");
        let decoded: Dae = bincode::deserialize(&packed).expect("checked packed wire replays");
        assert_eq!(decoded.partial_root(), partial_root);
    }
}

#[test]
fn root_kind_is_required_and_metadata_is_checked_at_construction() {
    let mut sources = SourceMap::new();
    let source = sources.add("Partial.mo", "partial model P end P;");
    let span = Span::from_offsets(source, 14, 15);
    let dae = Dae::construct_with_metadata(
        sources.clone(),
        DaeRootKind::Partial(PartialRoot { span: Some(span) }),
        vec![],
        |_| Ok(()),
    )
    .unwrap();
    let mut encoded = serde_json::to_value(dae).unwrap();
    encoded.as_object_mut().unwrap().remove("root_kind");
    encoded["partial_root"] = serde_json::Value::Null;
    assert!(serde_json::from_value::<Dae>(encoded).is_err());
    assert!(
        Dae::construct_with_metadata(
            sources,
            DaeRootKind::Complete {
                span: Some(Span::from_offsets(source, 99, 100))
            },
            Vec::new(),
            |_| Ok(())
        )
        .is_err()
    );
    let malformed = rumoca_core::ExternalTableData {
        data: vec![vec![0.0, 1.0], vec![2.0]].into(),
        ..Default::default()
    };
    assert!(
        Dae::construct_with_metadata(
            SourceMap::new(),
            DaeRootKind::Complete { span: None },
            vec![malformed],
            |_| Ok(())
        )
        .is_err()
    );
}
