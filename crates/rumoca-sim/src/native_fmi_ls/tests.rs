use super::*;
use rumoca_compile::compile::{Session, SessionConfig};

fn prepare(source: &str, model: &str) -> PreparedNativeFmiLsModel {
    let mut session = Session::new(SessionConfig::default());
    session.add_document("Fixture.mo", source).unwrap();
    let dae = session.compile_model(model).unwrap().dae;
    let component = crate::lower_fmi_export_component(&dae).unwrap();
    let root = component.runtime_view().retain_assertion_root();
    let code = rumoca_exec_wasm::compile_retained_native_preparation_wasm(
        root.fmi_native_preparation().unwrap(),
    )
    .unwrap();
    let deployment = component
        .into_codegen_view()
        .try_deployment(Default::default())
        .unwrap();
    PreparedNativeFmiLsModel::from_library(
        NativeModelLibrary::from_preparation(code, deployment).unwrap(),
    )
    .unwrap()
}

#[test]
fn the_prepared_pair_encodes_the_source_root_its_library_retains() {
    let prepared = prepare(
        include_str!("../../../rumoca/tests/fixtures/native_return_predicates.mo"),
        "ReturnPredicates",
    );
    let root = prepared.library().inputs().root();
    let source = rumoca_eval_solve::fmi_wire::encode_retained_fmi_capsule(root).unwrap();
    assert_eq!(prepared.capsule_bytes(), source);
    assert!(
        !source
            .windows(b"storage_layout".len())
            .any(|field| field == b"storage_layout")
    );
    let replayed = rumoca_eval_solve::fmi_wire::decode_fmi_capsule(&source).unwrap();
    let replayed = replayed.runtime_view().retain_assertion_root();
    assert!(!root.shares_root_owner(&replayed));
    assert_eq!(
        rumoca_eval_solve::fmi_wire::encode_retained_fmi_capsule(&replayed).unwrap(),
        source,
    );
}

#[test]
fn a_continuous_capsule_rebuilds_the_same_derivatives_with_its_own_source() {
    let prepared = prepare(
        "model Oscillator
          Real x(start=1, fixed=true); Real v(start=0, fixed=true);
        equation der(x)=v; der(v)=-x; end Oscillator;",
        "Oscillator",
    );
    let inputs = prepared.library().inputs();
    assert_eq!(inputs.schedule().derivative_count(), 2);
    let component =
        rumoca_eval_solve::fmi_wire::decode_fmi_capsule(prepared.capsule_bytes()).unwrap();
    let replayed = component.runtime_view().retain_assertion_root();
    assert!(!inputs.root().shares_root_owner(&replayed));
    assert!(replayed.native_preparation().is_err());
    let own = replayed.fmi_native_preparation().unwrap();
    assert_eq!(own.schedule().derivative_count(), 2);
    rumoca_exec_wasm::compile_retained_native_preparation_wasm(own).unwrap();
}
