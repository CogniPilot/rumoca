use rumoca_codec_flatbuffers::{
    bfbs::{SchemaSet, parse_bfbs},
    codec::{PackCodec, UnpackCodec},
    config::{MessageConfig, RouteEntry},
};
use rumoca_signal_frame::SignalFrame;
use std::path::Path;

const ALPHA_SCHEMA: &[u8] = include_bytes!("fixtures/alpha.bfbs");
const ALPHA: &[u8] = include_bytes!("fixtures/alpha.bin");
const BETA: &[u8] = include_bytes!("fixtures/beta.bin");

fn schemas() -> SchemaSet {
    let mut schemas = SchemaSet::new();
    for name in ["alpha.bfbs", "beta.bfbs", "unsupported.bfbs"] {
        schemas
            .load_bfbs(
                &Path::new(env!("CARGO_MANIFEST_DIR"))
                    .join("tests/fixtures")
                    .join(name),
            )
            .unwrap();
    }
    schemas
}

fn message(root: &str, routes: &[(&str, &str)]) -> MessageConfig {
    MessageConfig {
        root_type: root.into(),
        route: routes
            .iter()
            .map(|(path, name)| (path.to_string(), RouteEntry::Simple(name.to_string())))
            .collect(),
    }
}

#[test]
fn declared_roots_bind_distinct_identifiers_and_reference_packets() {
    let schemas = schemas();
    let alpha = message(
        "demo.alpha.Sample",
        &[("value", "v"), ("pair.x", "x"), ("pair.y", "y")],
    );
    let beta = message("demo.beta.Sample", &[("value", "v")]);
    let a = UnpackCodec::compile(&schemas, &alpha).unwrap();
    let b = UnpackCodec::compile(&schemas, &beta).unwrap();
    let frame = a.unpack(ALPHA).unwrap();
    assert_eq!(frame["v"], 12.5);
    assert_eq!(frame["x"], 3.25);
    assert_eq!(frame["y"], -4.0);
    assert_eq!(b.unpack(BETA).unwrap()["v"], -9.0);
    assert!(a.unpack(BETA).is_err() && b.unpack(ALPHA).is_err());
    let encoded = PackCodec::compile(&schemas, &alpha)
        .unwrap()
        .pack(&frame)
        .unwrap();
    assert_eq!(&encoded[4..8], b"ALPH");
    assert_eq!(a.unpack(&encoded).unwrap(), frame);
    let beta_frame = b.unpack(BETA).unwrap();
    let encoded = PackCodec::compile(&schemas, &beta)
        .unwrap()
        .pack(&beta_frame)
        .unwrap();
    assert_eq!(&encoded[4..8], b"BETA");
    assert_eq!(b.unpack(&encoded).unwrap(), beta_frame);
}

#[test]
fn malformed_wire_refuses_without_partial_frame() {
    let schemas = schemas();
    let config = message(
        "demo.alpha.Sample",
        &[("value", "v"), ("pair.x", "x"), ("pair.y", "y")],
    );
    let codec = UnpackCodec::compile(&schemas, &config).unwrap();
    for len in 0..ALPHA.len() {
        // A truncated payload may remove unused padding, not actual fields.
        let _ = codec.unpack(&ALPHA[..len]);
    }
    let mut bad = ALPHA.to_vec();
    bad[0..4].copy_from_slice(&u32::MAX.to_le_bytes());
    assert!(codec.unpack(&bad).is_err());
    let root = u32::from_le_bytes(ALPHA[..4].try_into().unwrap()) as usize;
    let mut bad = ALPHA.to_vec();
    bad[root..root + 4].copy_from_slice(&i32::MIN.to_le_bytes());
    assert!(codec.unpack(&bad).is_err());
    let mut bad = ALPHA.to_vec();
    let vtable = (root as i64
        - i32::from_le_bytes(ALPHA[root..root + 4].try_into().unwrap()) as i64)
        as usize;
    bad[vtable + 4..vtable + 6].copy_from_slice(&u16::MAX.to_le_bytes());
    assert!(codec.unpack(&bad).is_err());
    let mut absent = ALPHA.to_vec();
    absent[vtable + 4..vtable + 6].fill(0);
    assert!(codec.unpack(&absent).is_err());
    assert!(
        PackCodec::compile(&schemas, &config)
            .unwrap()
            .pack(&SignalFrame::new())
            .is_err()
    );
}

#[test]
fn malformed_reflection_and_unsupported_routes_refuse() {
    assert_eq!(
        parse_bfbs(ALPHA_SCHEMA).unwrap().root_type.as_deref(),
        Some("demo.alpha.Sample")
    );
    for len in 0..ALPHA_SCHEMA.len() {
        // Presence of nonessential reflection metadata may be optional;
        // the safety contract is totality and checked reached offsets.
        let _ = parse_bfbs(&ALPHA_SCHEMA[..len]);
    }
    let mut bad = ALPHA_SCHEMA.to_vec();
    bad[0..4].copy_from_slice(&u32::MAX.to_le_bytes());
    assert!(parse_bfbs(&bad).is_err());
    let invalid = message("demo.unsupported.Sample", &[("value", "v")]);
    assert!(UnpackCodec::compile(&schemas(), &invalid).is_err());
    assert!(PackCodec::compile(&schemas(), &invalid).is_err());
}

fn load(set: &mut SchemaSet, name: &str) -> anyhow::Result<()> {
    set.load_bfbs(
        &Path::new(env!("CARGO_MANIFEST_DIR"))
            .join("tests/fixtures")
            .join(name),
    )
}

// Read the slot directly from the wire, independently of the dynamic codec.
fn present(packet: &[u8], id: usize) -> bool {
    let root = u32::from_le_bytes(packet[..4].try_into().unwrap()) as usize;
    let vtable = root - u32::from_le_bytes(packet[root..root + 4].try_into().unwrap()) as usize;
    let slot = vtable + 4 + 2 * id;
    u16::from_le_bytes(packet[slot..slot + 2].try_into().unwrap()) != 0
}

#[test]
fn omission_preserves_defaults_and_null_but_routed_zero_is_present() {
    let mut set = SchemaSet::new();
    load(&mut set, "defaults.bfbs").unwrap();
    load(&mut set, "defaults.bfbs").unwrap();
    for conflict in [
        "default_conflict.bfbs",
        "optional_conflict.bfbs",
        "float_conflict.bfbs",
    ] {
        let error = load(&mut set, conflict).unwrap_err().to_string();
        assert!(error.contains("conflicting object declaration"), "{error}");
        load(&mut set, "defaults.bfbs").unwrap();
    }
    let mut frame = SignalFrame::new();
    frame.insert("v", 3.0);
    frame.insert("opt", 0.0);
    let config = message("sample.Record", &[("value", "v")]);
    let wire = PackCodec::compile(&set, &config)
        .unwrap()
        .pack(&frame)
        .unwrap();
    assert_eq!(&wire[4..8], b"TEST");
    assert_eq!(
        (0..4).map(|id| present(&wire, id)).collect::<Vec<_>>(),
        [true, false, false, false]
    );
    let config = message("sample.Record", &[("value", "v"), ("optional", "opt")]);
    let unpack = UnpackCodec::compile(&set, &config).unwrap();
    assert!(unpack.unpack(&wire).is_err());
    let wire = PackCodec::compile(&set, &config)
        .unwrap()
        .pack(&frame)
        .unwrap();
    assert!(present(&wire, 2));
    assert_eq!(unpack.unpack(&wire).unwrap()["opt"], 0.0);
}

#[test]
fn required_inline_field_is_checked_even_without_a_read_route() {
    let mut set = SchemaSet::new();
    load(&mut set, "required.bfbs").unwrap();
    let only_count = message("sample.Payload", &[("count", "v")]);
    assert!(PackCodec::compile(&set, &only_count).is_err());
    let full = message("sample.Payload", &[("count", "v"), ("point.x", "x")]);
    let mut frame = SignalFrame::new();
    frame.insert("v", 1.0);
    frame.insert("x", 2.0);
    let mut wire = PackCodec::compile(&set, &full)
        .unwrap()
        .pack(&frame)
        .unwrap();
    let unpack = UnpackCodec::compile(&set, &only_count).unwrap();
    assert_eq!(unpack.unpack(&wire).unwrap()["v"], 1.0);
    // The identifier occupies bytes 4..8, then the four-byte vtable header.
    wire[12..14].fill(0);
    assert!(unpack.unpack(&wire).is_err());
    for len in 0..16 {
        assert!(unpack.unpack(&wire[..len]).is_err());
    }
}
