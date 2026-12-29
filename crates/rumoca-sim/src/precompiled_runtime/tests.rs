use super::*;
use crate::SimSolverMode;

#[test]
fn borrowed_reader_requires_exactly_one_complete_runtime() {
    let mut payload = rmp_serde::to_vec(&vec!["hello", "world"]).unwrap();
    let decode = |data: &[u8]| decode_runtime::<Vec<String>>(data);
    assert_eq!(decode(&payload).unwrap(), ["hello", "world"]);
    for end in 0..payload.len() {
        assert!(decode(&payload[..end]).is_err());
    }
    for marker in 0..=u8::MAX {
        payload.push(marker);
        assert!(
            decode(&payload)
                .unwrap_err()
                .to_string()
                .contains("trailing runtime bytes"),
            "trailing marker {marker:#x}"
        );
        payload.pop();
    }
}

#[test]
fn only_the_explicit_derivative_only_profiles_are_admitted() {
    for mode in [SimSolverMode::RkLike, SimSolverMode::FixedStep] {
        assert!(admits_solver_profile(mode), "{mode:?}");
    }
    for mode in [
        SimSolverMode::Auto,
        SimSolverMode::Bdf,
        SimSolverMode::VelImplicit,
    ] {
        assert!(!admits_solver_profile(mode), "{mode:?}");
    }
}

#[test]
fn native_build_refuses_browser_export_and_load_before_runtime_fallback() {
    let dae = rumoca_ir_dae::Dae::construct(Default::default(), |_| Ok(())).unwrap();
    let export = export_precompiled_runtime(&dae, SimOptions::default(), ()).unwrap_err();
    assert!(
        export
            .to_string()
            .contains("requires the wasm32 rk-like build")
    );
    let load = load_precompiled_runtime::<()>(b"untrusted browser payload", |_| {
        panic!("an unavailable browser runtime must not run the configuration or fallback")
    })
    .err()
    .unwrap();
    assert!(
        load.to_string()
            .contains("requires the wasm32 rk-like build")
    );
}
