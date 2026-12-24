//! Binary transport for the canonical checked FMI construction inputs.
use super::{FmiComponent, FmiWireError, deserialize_fmi_component, retained_fmi_component_wire};
use rumoca_ir_solve::RetainedAssertionRoot;
use serde::Serialize;
use std::io::Cursor;

/// Encode the model and declaration inventory owned by this retained root.
pub fn encode_retained_fmi_capsule(root: &RetainedAssertionRoot) -> Result<Vec<u8>, FmiWireError> {
    let wire = retained_fmi_component_wire(root)?;
    let mut bytes = Vec::new();
    let mut encoder = rmp_serde::Serializer::new(&mut bytes)
        .with_struct_map()
        .with_human_readable();
    wire.serialize(&mut encoder)
        .map_err(FmiWireError::BinaryEncode)?;
    Ok(bytes)
}

/// Consume exactly one capsule through the canonical component checker.
pub fn decode_fmi_capsule(bytes: &[u8]) -> Result<FmiComponent, FmiWireError> {
    // Internally tagged Serde values buffer fields, including SourceId, and
    // replay them with Serde's human-readable mode. Keep identifier encodings
    // consistent within those values while the capsule itself is binary.
    let mut cursor = Cursor::new(bytes);
    let mut reader = rmp_serde::Deserializer::new(&mut cursor).with_human_readable();
    let component = deserialize_fmi_component(&mut reader).map_err(FmiWireError::BinaryDecode)?;
    if cursor.position() != bytes.len() as u64 {
        return Err(FmiWireError::TrailingBinaryInput);
    }
    Ok(component)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn binary_capsule_replays_and_rejects_an_extra_value() {
        let original =
            FmiComponent::construct(rumoca_ir_solve::SolveModel::default(), vec![]).unwrap();
        let root = original.runtime_view().retain_assertion_root();
        let mut capsule = encode_retained_fmi_capsule(&root).unwrap();
        let replay = decode_fmi_capsule(&capsule).unwrap();
        let replay_root = replay.runtime_view().retain_assertion_root();
        assert_eq!(encode_retained_fmi_capsule(&replay_root).unwrap(), capsule);
        assert!(!replay_root.shares_root_owner(&root));
        capsule.push(0);
        assert!(matches!(
            decode_fmi_capsule(&capsule),
            Err(FmiWireError::TrailingBinaryInput)
        ));
    }
}
