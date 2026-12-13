use super::*;

#[test]
fn missing_call_provenance_cannot_mint_a_shape_certificate() {
    let function = rumoca_core::Function::new("f", Span::DUMMY);
    let key = FunctionSpecializationKey {
        function: VarName::new("f"),
        inputs: Vec::new(),
        input_values: Vec::new(),
    };

    let flat = flat::Model::default();
    let analysis = FunctionShapeAnalysis::analyze(&flat, &EvalContext::new()).unwrap();
    assert!(matches!(
        resolve_certificate(&flat, &function, key, Span::DUMMY, &analysis),
        Err(certificate::CertificateError::Invalid(ToDaeError::MissingProvenance { owner }))
            if owner == "function specialization call"
    ));
}
