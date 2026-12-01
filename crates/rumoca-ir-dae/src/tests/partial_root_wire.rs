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
        let dae = Dae::construct(sources.clone(), |_| Ok(()))
            .expect("empty DAE constructs")
            .with_partial_root(partial_root);
        let encoded = serde_json::to_value(&dae).expect("checked DAE serializes");
        assert_eq!(
            encoded["partial_root"],
            serde_json::to_value(partial_root).unwrap()
        );
        let decoded: Dae = serde_json::from_value(encoded).expect("checked JSON wire replays");
        assert_eq!(decoded.partial_root(), partial_root);
        let packed = bincode::serialize(&dae).expect("checked DAE encodes");
        let decoded: Dae = bincode::deserialize(&packed).expect("checked packed wire replays");
        assert_eq!(decoded.partial_root(), partial_root);
    }
}
