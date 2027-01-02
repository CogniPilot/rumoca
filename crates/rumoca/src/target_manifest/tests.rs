#[cfg(feature = "fmi")]
mod device_arithmetic;
#[cfg(feature = "fmi")]
mod fmi_device_pass_schedule;
#[cfg(feature = "fmi")]
mod fmi_diagnostics;
mod product_helpers;

use rumoca_compile::codegen::targets::validate_solve_tensor_inventory;

use super::*;
use crate::Compiler;

fn parse_manifest(source: &str) -> TargetManifest {
    rumoca_compile::codegen::targets::parse_target_manifest(source)
        .expect("target manifest should parse")
}

fn solve_manifest(capabilities: &str) -> TargetManifest {
    parse_manifest(&format!(
        r#"
version = 1
ir = "solve"
reads = ["solve"]
name = "test-solve-target"

{capabilities}

[[files]]
path = "model.out"
template = "model.out.jinja"
"#
    ))
}

fn compile_tensor_target_demo() -> CompilationResult {
    let source = r#"
model TensorTargetDemo
  Real omega[2](start={0, 0});
  parameter Real J[2,2] = [2, 0; 0, 4];
  parameter Real tau[2] = {8, 20};
equation
  J * der(omega) = tau;
end TensorTargetDemo;
"#;

    Compiler::new()
        .model("TensorTargetDemo")
        .compile_str(source, "TensorTargetDemo.mo")
        .expect("tensor target demo should compile")
}

fn compile_matmul_derivative_target_demo() -> CompilationResult {
    let source = r#"
model MatMulDerivativeTargetDemo
  Real x[2](start={1, 2});
  parameter Real A[2,2] = [1, 0; 0, 2];
equation
  der(x) = A * x;
end MatMulDerivativeTargetDemo;
"#;

    Compiler::new()
        .model("MatMulDerivativeTargetDemo")
        .compile_str(source, "MatMulDerivativeTargetDemo.mo")
        .expect("MatMul derivative target demo should compile")
}

fn compile_scalar_cuda_smoke_demo() -> CompilationResult {
    let source = r#"
model ScalarCudaSmoke
  Real x(start=1);
equation
  der(x) = -2 * x;
end ScalarCudaSmoke;
"#;

    Compiler::new()
        .model("ScalarCudaSmoke")
        .compile_str(source, "ScalarCudaSmoke.mo")
        .expect("scalar CUDA smoke demo should compile")
}

fn compile_clocked_target_demo() -> CompilationResult {
    let source = r#"
model ClockedTargetDemo
  discrete Real y(start=0, fixed=true);
equation
  when sample(0, 0.1) then
    y = pre(y) + 1;
  end when;
end ClockedTargetDemo;
"#;

    Compiler::new()
        .model("ClockedTargetDemo")
        .compile_str(source, "ClockedTargetDemo.mo")
        .expect("clocked target demo should compile")
}

/// A model whose delay history the generated FMI C does not implement.
///
/// Both built-in FMI targets declare `runtime_events = false`, so this is
/// the shape their capability gate exists to stop (SPEC_0044 §8, dated
/// disposition 2026-08-18).
fn compile_delayed_target_demo() -> CompilationResult {
    let source = r#"
model FmiDelayedDecay
  Real x(start = 1.0);
equation
  der(x) = -delay(x, 0.5);
end FmiDelayedDecay;
"#;

    Compiler::new()
        .model("FmiDelayedDecay")
        .compile_str(source, "FmiDelayedDecay.mo")
        .expect("delayed target demo should compile")
}

/// A model with one state event and its relation memory.
#[cfg(feature = "fmi")]
fn compile_switched_target_demo() -> CompilationResult {
    let source = r#"
model FmiSwitchedDecay
  Real x(start = 1.0);
equation
  der(x) = if x > 0.5 then -1.0 else 1.0;
end FmiSwitchedDecay;
"#;

    Compiler::new()
        .model("FmiSwitchedDecay")
        .compile_str(source, "FmiSwitchedDecay.mo")
        .expect("switched target demo should compile")
}

/// A model whose time event lies outside the generated FMI C profile.
#[cfg(feature = "fmu-packaging")]
fn compile_time_event_target_demo() -> CompilationResult {
    let source = r#"
model FmiDynamicTimeEvent
  Real deadline(start = 1.0, fixed = true);
  Integer n(start = 0, fixed = true);
equation
  when time > 0.3 then
    deadline = time + 1.0;
  end when;
  when time >= pre(deadline) then
    n = pre(n) + 1;
  end when;
end FmiDynamicTimeEvent;
"#;

    Compiler::new()
        .model("FmiDynamicTimeEvent")
        .compile_str(source, "FmiDynamicTimeEvent.mo")
        .expect("time-event target demo should compile")
}

#[cfg(feature = "fmi")]
fn compile_undelayed_target_demo() -> CompilationResult {
    let source = r#"
model FmiUndelayedDecay
  output Real x(start = 1.0);
equation
  der(x) = -x;
end FmiUndelayedDecay;
"#;

    Compiler::new()
        .model("FmiUndelayedDecay")
        .compile_str(source, "FmiUndelayedDecay.mo")
        .expect("undelayed target demo should compile")
}

fn command_available(command: &str) -> bool {
    Command::new(command).arg("--version").output().is_ok()
}

/// The in-memory render entry point rejects a delayed model at the
/// capability gate, before a renderer for it exists.
///
/// The gate's typed feature id is what proves the ordering: the checked FMI
/// component of such a model has no event-free type-state either, so if the
/// renderer had been resolved first the failure would carry that narrowing
/// rejection instead.
#[test]
fn fmi_targets_reject_a_delayed_model_before_constructing_a_renderer() {
    assert_gate_refuses_first(
        &compile_delayed_target_demo(),
        "FmiDelayedDecay",
        "unsupported-feature:runtime_events",
    );
}

/// ME-EVENT-002: a state event with relation memory is admitted to the
/// scalar event profile, and the component renders its indicator table.
#[cfg(feature = "fmi")]
#[test]
fn fmi_targets_render_state_events_in_the_scalar_event_profile() {
    let result = compile_switched_target_demo();
    for target in ["fmi2", "fmi3"] {
        let files = match render_target_files(&result, "FmiSwitchedDecay", target, None) {
            Ok(files) => files,
            Err(error) => panic!("{target}: {error:#}"),
        };
        let Some(model) = files.iter().find(|file| file.path.ends_with("model.c")) else {
            panic!("{target} renders model.c");
        };
        assert!(model.content.contains("rmc_event_indicators"), "{target}");
    }
}

/// Both FMI targets must refuse `model` with exactly `feature`, and must do
/// it at the manifest capability gate rather than at the checked
/// component's narrowing, whose refusals all name a semantic event class.
fn assert_gate_refuses_first(result: &CompilationResult, model: &str, feature: &str) {
    for target in ["fmi2", "fmi3"] {
        let error = render_target_files(result, model, target, None)
            .expect_err("an FMI target must reject a model outside its capabilities");
        let message = format!("{error:#}");
        assert!(message.contains(feature), "{target}: {message}");
        assert!(
            !message.contains("semantic events"),
            "{target} must fail the capability gate before the component is narrowed: {message}"
        );
    }
}

/// The same rejection on the packaging entry point, with nothing written.
#[cfg(feature = "fmu-packaging")]
#[test]
fn native_and_prepared_packages_refuse_per_file_modes_before_writes() {
    let result = prepared_package_tests::decay();
    for target in ["fmi3", "fmi-ls-wasm"] {
        let (bundle, mut manifest, identity, renderer) =
            resolve_packaged_context(&result, "Decay", target).unwrap();
        manifest.files[0].mode = Some("644".into());
        let error = prepare_manifest_package(
            &result,
            &bundle,
            &manifest,
            &identity.artifact_stem,
            &renderer,
        )
        .err()
        .expect("prepared package must reject per-file modes");
        assert!(error.to_string().contains("do not support per-file `mode`"));
        let work = tempfile::tempdir().unwrap();
        let error = compile_manifest_package(
            &result,
            renderer,
            &bundle,
            &manifest,
            work.path(),
            &identity.artifact_stem,
        )
        .unwrap_err();
        assert!(error.to_string().contains("do not support per-file `mode`"));
        assert_eq!(std::fs::read_dir(work.path()).unwrap().count(), 0);
    }
}

#[cfg(feature = "fmu-packaging")]
#[test]
fn fmi_packaging_rejects_a_delayed_model_before_writing_any_output() {
    let result = compile_delayed_target_demo();

    for target in ["fmi2", "fmi3"] {
        let out_dir = tempfile::tempdir().expect("temp output dir");
        let error = compile_packaged_target(
            &result,
            "FmiDelayedDecay",
            target,
            out_dir.path().to_path_buf(),
        )
        .expect_err("an FMI package must reject a delay-bearing model");
        let message = format!("{error:#}");
        assert!(
            message.contains("unsupported-feature:runtime_events"),
            "{target}: {message}"
        );
        assert_eq!(
            std::fs::read_dir(out_dir.path())
                .expect("read temp output dir")
                .count(),
            0,
            "{target} must reject a delay-bearing model before writing any artifact"
        );
    }
}

#[cfg(feature = "fmu-packaging")]
#[test]
fn fmi_packaging_rejects_out_of_profile_events_before_writing_any_output() {
    let result = compile_time_event_target_demo();
    for target in ["fmi2", "fmi3"] {
        let out_dir = tempfile::tempdir().expect("temp output dir");
        let error = compile_packaged_target(
            &result,
            "FmiDynamicTimeEvent",
            target,
            out_dir.path().to_path_buf(),
        )
        .expect_err("an FMI package must reject events outside its C profile");
        assert!(
            error
                .downcast_ref::<rumoca_ir_solve::fmi::FmiCCodegenError>()
                .is_some(),
            "{target}: {error:#}"
        );
        assert!(
            format!("{error:#}")
                .contains("the C profile cannot execute dynamic or scheduled-root time events"),
            "{target}: {error:#}"
        );
        assert_eq!(
            std::fs::read_dir(out_dir.path())
                .expect("read temp output dir")
                .count(),
            0,
            "{target} must reject an out-of-profile event before writing any artifact"
        );
    }
}

/// The positive control for both cases above: an event-free model still
/// renders both descriptions through the same public entry point.
#[cfg(feature = "fmi")]
#[test]
fn fmi_targets_render_an_event_free_model_through_the_same_entry_point() {
    let result = compile_undelayed_target_demo();

    for target in ["fmi2", "fmi3"] {
        let files = render_target_files(&result, "FmiUndelayedDecay", target, None)
            .map_err(|error| format!("{target}: {error:#}"))
            .expect("an FMI target renders an event-free model");
        let description = files
            .iter()
            .find(|file| file.path == "modelDescription.xml")
            .ok_or(target)
            .expect("an FMI target renders a model description");
        assert!(
            description.content.contains("name=\"x\"")
                || description.content.contains("name=\"x[1]\""),
            "{target}: {}",
            description.content
        );
        assert!(
            !description
                .content
                .contains(rumoca_ir_solve::fmi::MAX_STEP_DURATION_NAME),
            "{target} must not name a local an event-free component never publishes: {}",
            description.content
        );
    }
}

/// The FMI capability gate proves the checked component the renderer then
/// consumes: the validated Solve problem is the lowering of the DAE, and
/// the renderer has no path that lowers the model a second time.
#[cfg(feature = "fmi")]
#[test]
fn fmi_target_validation_hands_its_component_to_the_renderer() {
    let result = compile_undelayed_target_demo();
    let identity = TargetModelIdentity::new("FmiUndelayedDecay");
    let independent = rumoca_sim::lower_solve_problem(&result.dae).expect("undelayed demo lowers");
    for target in ["fmi2", "fmi3"] {
        let (_, manifest) = resolve_manifest_target(target, None).expect("FMI manifest");
        let validated =
            validate_target_requirements(&result, &manifest).expect("FMI gate admits demo");
        let component = validated
            .fmi_component
            .as_ref()
            .expect("an FMI gate carries the component it validated");
        // Compare canonical source data, independently of derived cache warmth.
        assert_eq!(
            serde_json::to_value(component.problem())
                .expect("the validated Solve problem serializes"),
            serde_json::to_value(&independent).expect("the independent Solve problem serializes"),
            "{target}: the validated problem must be the DAE's Solve lowering"
        );
        resolve_manifest_renderer(
            TargetSource::Compiled(&result),
            &manifest,
            &identity,
            EmissionPolicy::reviewable(),
            validated,
        )
        .expect("the renderer consumes the validated component");

        let unvalidated = resolve_manifest_renderer(
            TargetSource::Compiled(&result),
            &manifest,
            &identity,
            EmissionPolicy::reviewable(),
            ValidatedTarget::default(),
        );
        assert!(
            unvalidated.is_err(),
            "{target}: an FMI renderer must not lower a component of its own"
        );
    }
}

#[test]
fn target_model_identity_keeps_semantics_separate_from_artifact_paths() {
    let identity = TargetModelIdentity::new("Package.Controller");

    assert_eq!(identity.semantic_name, "Package.Controller");
    assert_eq!(identity.artifact_stem, "Package_Controller");
}

#[test]
fn solve_target_capabilities_allow_scalar_tensor_fallback() {
    let result = compile_tensor_target_demo();
    let manifest = solve_manifest(
        r#"
[capabilities]
scalar_fallback = true

[capabilities.tensor]
linsolve = "scalar"
"#,
    );

    validate_target_requirements(&result, &manifest)
        .expect("scalar tensor fallback target should accept LinSolve Solve IR");
}

#[test]
fn solve_target_capabilities_reject_clocked_model_before_rendering() {
    let result = compile_clocked_target_demo();
    let manifest = solve_manifest(
        r#"
[capabilities]
events = false
runtime_events = false
clocks = false
"#,
    );

    let error = validate_target_requirements(&result, &manifest)
        .expect_err("an event-free Solve target must reject a clocked model");
    assert!(
        error.to_string().contains("unsupported-feature:events"),
        "{error}"
    );
}

#[test]
fn solve_target_capabilities_reject_missing_native_tensor_without_fallback() {
    let result = compile_tensor_target_demo();
    let manifest = solve_manifest(
        r#"
[capabilities]
scalar_fallback = false

[capabilities.tensor]
matmul = "native"
"#,
    );

    let err = validate_target_requirements(&result, &manifest)
        .expect_err("LinSolve without native support or scalar fallback should fail");
    let message = err.to_string();
    assert!(message.contains("tensor.linsolve"), "{message}");
    assert!(message.contains("scalar fallback is disabled"), "{message}");
}

#[test]
fn solve_target_capabilities_fail_closed_for_map_and_affine_stencil() {
    let manifest = solve_manifest(
        r#"
[capabilities]
scalar_fallback = false
"#,
    );
    let capabilities = manifest.capabilities.as_ref().expect("capabilities");
    let cases = [
        (
            rumoca_ir_solve::ComputeNodeCounts {
                map: 1,
                ..Default::default()
            },
            "tensor.elementwise",
        ),
        (
            rumoca_ir_solve::ComputeNodeCounts {
                affine_stencil: 1,
                ..Default::default()
            },
            "tensor.stencil",
        ),
    ];

    for (inventory, expected_feature) in cases {
        let error = validate_solve_tensor_inventory(&manifest, capabilities, inventory, false)
            .expect_err("undeclared native tensor node must be rejected");
        let message = error.to_string();
        assert!(
            message.contains(&format!("unsupported-feature:{expected_feature}")),
            "{message}"
        );
        assert!(message.contains("scalar fallback is disabled"), "{message}");
    }
}

#[test]
fn solve_target_capabilities_accept_declared_native_map_and_affine_stencil() {
    let manifest = solve_manifest(
        r#"
[capabilities]
scalar_fallback = false

[capabilities.tensor]
elementwise = "native"
stencil = "native"
"#,
    );
    let capabilities = manifest.capabilities.as_ref().expect("capabilities");
    let inventory = rumoca_ir_solve::ComputeNodeCounts {
        map: 1,
        affine_stencil: 1,
        ..Default::default()
    };

    validate_solve_tensor_inventory(&manifest, capabilities, inventory, false)
        .expect("declared native Map and AffineStencil support should be accepted");
}

#[test]
fn rust_fixed_ode_builtin_target_accepts_scalarized_matmul() {
    let result = compile_matmul_derivative_target_demo();
    let bundle = TargetBundle::load("rust-fixed-ode").expect("load built-in rust-fixed-ode target");
    let manifest = bundle
        .parse_manifest()
        .expect("parse rust-fixed-ode manifest");
    let out_dir = tempfile::tempdir().expect("temp output dir");

    compile_manifest_target(
        &result,
        "MatMulDerivativeTargetDemo",
        &bundle,
        &manifest,
        Some(out_dir.path().to_path_buf()),
        EmissionPolicy::reviewable(),
        None,
    )
    .expect("rust-fixed-ode should render scalarized MatMul derivative sources");

    let generated = std::fs::read_to_string(
        out_dir
            .path()
            .join("MatMulDerivativeTargetDemo_fixed_ode.rs"),
    )
    .expect("read generated fixed Rust source");
    assert!(generated.contains("pub type State = [Scalar; Y_LEN];"));
    assert!(generated.contains("pub fn derivative_rhs_into"));
    assert!(!generated.contains("Vec<"));
}

#[test]
fn rust_fixed_ode_builtin_target_rejects_linsolve_before_writing_source() {
    let result = compile_tensor_target_demo();
    let bundle = TargetBundle::load("rust-fixed-ode").expect("load built-in rust-fixed-ode target");
    let manifest = bundle
        .parse_manifest()
        .expect("parse rust-fixed-ode manifest");
    let out_dir = tempfile::tempdir().expect("temp output dir");

    let err = compile_manifest_target(
        &result,
        "TensorTargetDemo",
        &bundle,
        &manifest,
        Some(out_dir.path().to_path_buf()),
        EmissionPolicy::reviewable(),
        None,
    )
    .expect_err("rust-fixed-ode must reject LinSolve before writing source");
    let message = format!("{err:#}");
    assert!(
        message.contains("unsupported-feature:tensor.linsolve"),
        "{message}"
    );
    assert!(
        !out_dir
            .path()
            .join("TensorTargetDemo_fixed_ode.rs")
            .exists(),
        "target validation must fail before rendering an uncompilable source file"
    );
}

#[test]
fn solve_target_capabilities_reject_tensor_ir_when_fallback_disabled_without_tensor_table() {
    let result = compile_tensor_target_demo();
    let manifest = solve_manifest(
        r#"
[capabilities]
scalar_fallback = false
"#,
    );

    let err = validate_target_requirements(&result, &manifest)
        .expect_err("tensor Solve IR should require native support or scalar fallback");
    let message = err.to_string();
    assert!(message.contains("tensor.linsolve"), "{message}");
    assert!(message.contains("scalar fallback is disabled"), "{message}");
}

fn compile_checked_gear_model() -> CompilationResult {
    let source = r#"
model K
  parameter Real ratio = 1.2;
  Real phi_a(start = 0, fixed = true);
  Real w_a(start = 0, fixed = true);
  Real phi_b;
  Real w_b;
equation
  der(phi_a) = w_a;
  der(w_a) = 1 + time;
  phi_a = ratio*phi_b;
  w_b = der(phi_b);
end K;
"#;
    Compiler::new()
        .model("K")
        .compile_str(source, "K.mo")
        .expect("gear model should compile")
}

#[test]
fn casadi_ode_renders_checked_gear_initialization() {
    let result = compile_checked_gear_model();
    let bundle = TargetBundle::load("casadi-ode").expect("built-in CasADi target");
    let manifest = bundle.parse_manifest().expect("CasADi manifest");
    let out_dir = tempfile::tempdir().expect("temp output dir");

    compile_manifest_target(
        &result,
        "K",
        &bundle,
        &manifest,
        Some(out_dir.path().to_path_buf()),
        EmissionPolicy::reviewable(),
        None,
    )
    .expect("checked gear initialization should render");
    let generated = std::fs::read_to_string(out_dir.path().join("K_casadi_ode.py"))
        .expect("read generated CasADi source");
    assert!(generated.contains("return _project_initial_state(y, P)"));
    assert!(generated.contains("def _build_rhs():"));
}

#[test]
fn casadi_ode_keeps_unbound_input_in_rhs_signature() {
    let result = Compiler::new()
        .model("Driven")
        .compile_str(
            "model Driven input Real u; Real x(start=2, fixed=true); equation der(x)=u; end Driven;",
            "Driven.mo",
        )
        .expect("input-driven model should compile");
    let bundle = TargetBundle::load("casadi-ode").expect("built-in CasADi target");
    let manifest = bundle.parse_manifest().expect("CasADi manifest");
    let out_dir = tempfile::tempdir().expect("temp output dir");

    compile_manifest_target(
        &result,
        "Driven",
        &bundle,
        &manifest,
        Some(out_dir.path().to_path_buf()),
        EmissionPolicy::reviewable(),
        None,
    )
    .expect("CasADi receives an unbound input from the caller");
    let generated = std::fs::read_to_string(out_dir.path().join("Driven_casadi_ode.py"))
        .expect("read generated CasADi source");
    assert!(generated.contains("N_U = 1"));
    assert!(generated.contains("def _build_rhs():"));
}

#[test]
fn c_ode_builtin_target_renders_checked_gear_initialization() {
    let result = compile_checked_gear_model();
    let bundle = TargetBundle::load("c-ode").expect("built-in C ODE target");
    let manifest = bundle.parse_manifest().expect("C ODE manifest");
    let out_dir = tempfile::tempdir().expect("temp output dir");
    compile_manifest_target(
        &result,
        "K",
        &bundle,
        &manifest,
        Some(out_dir.path().to_path_buf()),
        EmissionPolicy::reviewable(),
        None,
    )
    .expect("built-in C ODE should render checked gear initialization");
    let generated =
        std::fs::read_to_string(out_dir.path().join("K_ode.c")).expect("read generated C");
    assert!(generated.contains("rmc_initialize(instance, 0.0)"));
}

#[test]
fn cuda_ode_builtin_target_generates_level_one_scalar_matmul_skeleton() {
    let result = compile_matmul_derivative_target_demo();
    let bundle = TargetBundle::load("cuda-ode").expect("load built-in cuda-ode target");
    let manifest = bundle.parse_manifest().expect("parse cuda-ode manifest");
    let out_dir = tempfile::tempdir().expect("temp output dir");

    compile_manifest_target(
        &result,
        "MatMulDerivativeTargetDemo",
        &bundle,
        &manifest,
        Some(out_dir.path().to_path_buf()),
        EmissionPolicy::reviewable(),
        None,
    )
    .expect("cuda-ode target should render its declared scalar MatMul fallback");

    let generated =
        std::fs::read_to_string(out_dir.path().join("MatMulDerivativeTargetDemo_ode.cu"))
            .expect("read generated CUDA C source");
    assert!(generated.contains("MatMulDerivativeTargetDemo_derivative_rhs_batch"));
    assert!(generated.contains("Readiness level 1"));
    assert!(
        generated.contains("MatMul"),
        "tensor inventory should be visible in generated source: {generated}"
    );
}

#[test]
fn cuda_ode_builtin_target_rejects_linsolve_before_writing_source() {
    let result = compile_tensor_target_demo();
    let bundle = TargetBundle::load("cuda-ode").expect("load built-in cuda-ode target");
    let manifest = bundle.parse_manifest().expect("parse cuda-ode manifest");
    let out_dir = tempfile::tempdir().expect("temp output dir");
    let source = out_dir.path().join("TensorTargetDemo_ode.cu");

    let error = compile_manifest_target(
        &result,
        "TensorTargetDemo",
        &bundle,
        &manifest,
        Some(out_dir.path().to_path_buf()),
        EmissionPolicy::reviewable(),
        None,
    )
    .expect_err("cuda-ode must reject LinSolve without a device linear-solve ABI");
    let message = format!("{error:#}");
    assert!(
        message.contains("unsupported-feature:tensor.linsolve"),
        "{message}"
    );
    assert!(
        message.contains("target declares tensor.linsolve unsupported"),
        "{message}"
    );
    assert!(
        !source.exists(),
        "capability validation must reject LinSolve before writing {}",
        source.display()
    );
}

#[test]
fn cuda_ode_builtin_target_nvcc_smoke_for_scalar_model_when_available() {
    if !command_available("nvcc") {
        eprintln!("skipping cuda-ode NVCC smoke: nvcc is not installed");
        return;
    }

    let result = compile_scalar_cuda_smoke_demo();
    let bundle = TargetBundle::load("cuda-ode").expect("load built-in cuda-ode target");
    let manifest = bundle.parse_manifest().expect("parse cuda-ode manifest");
    let out_dir = tempfile::tempdir().expect("temp output dir");

    compile_manifest_target(
        &result,
        "ScalarCudaSmoke",
        &bundle,
        &manifest,
        Some(out_dir.path().to_path_buf()),
        EmissionPolicy::reviewable(),
        None,
    )
    .expect("cuda-ode target should render scalar smoke source");

    let source = out_dir.path().join("ScalarCudaSmoke_ode.cu");
    let object = out_dir.path().join("ScalarCudaSmoke_solve.o");
    let output = Command::new("nvcc")
        .arg("-c")
        .arg(&source)
        .arg("-o")
        .arg(&object)
        .output()
        .expect("run nvcc");
    assert!(
        output.status.success(),
        "nvcc failed for {}:\nstdout:\n{}\nstderr:\n{}",
        source.display(),
        String::from_utf8_lossy(&output.stdout),
        String::from_utf8_lossy(&output.stderr)
    );
}

/// The shared GALEC C templates interpolate the conformance header
/// inside C block comments (one ` * <line>` per `lines` entry, the
/// `summary` spliced into an existing comment line): every entry must
/// stay a single comment-safe line or the emitted sources would break
/// under `cc -Wall -Werror`. The claim text itself is pinned end-to-end
/// by the CLI honesty test
/// (`export_self_describes_as_not_an_efmi_production_code_container`).
#[test]
fn embedded_c_galec_conformance_header_is_c_comment_safe() {
    let source = rumoca_phase_codegen::templates::builtin_template_source(
        "embedded-c-galec",
        "model.h.jinja",
    )
    .expect("embedded C header template");
    assert!(source.contains("GALEC-derived embedded C export"));
    assert!(source.contains("Target syntax and layout are owned by this template"));
}

const TWO_FUNCTIONS: &str = r#"
function Twice
  input Real u;
  output Real y;
algorithm
  y := 2*u;
end Twice;
function Half
  input Real u;
  output Real y;
algorithm
  y := u/2;
end Half;
model TwoFunctions
  Real x(start = 1, fixed = true);
equation
  der(x) = -Twice(x) + Half(x);
end TwoFunctions;
"#;

/// A directory target with one `each = "function"` file at `path`, rendering
/// each function's name.
fn each_function_target(dir: &Path, path: &str) -> String {
    let manifest = format!(
        "version = 1\nir = \"dae\"\nreads = [\"dae\"]\n\n[capabilities]\n\n[[files]]\npath = \"{path}\"\n\
         template = \"fn.out.jinja\"\neach = \"function\"\n"
    );
    std::fs::write(dir.join("target.toml"), manifest).expect("write target.toml");
    std::fs::write(dir.join("fn.out.jinja"), "{{ function.name }}\n").expect("write template");
    dir.to_str().expect("utf-8 target dir").to_string()
}

fn compile_two_functions() -> CompilationResult {
    Compiler::new()
        .model("TwoFunctions")
        .compile_str(TWO_FUNCTIONS, "TwoFunctions.mo")
        .expect("compile TwoFunctions")
}

#[test]
fn each_function_target_writes_one_file_per_function() {
    let result = compile_two_functions();
    let target_dir = tempfile::tempdir().expect("target dir");
    let target = each_function_target(target_dir.path(), "fn/{{ function.name }}.out");
    let out_dir = tempfile::tempdir().expect("output dir");
    compile_target(
        &result,
        "TwoFunctions",
        &target,
        Some(out_dir.path().to_path_buf()),
        None,
        EmissionPolicy::reviewable(),
        None,
    )
    .expect("render the each target");
    let mut written: Vec<(String, String)> = std::fs::read_dir(out_dir.path().join("fn"))
        .expect("per-function directory")
        .map(|entry| {
            let path = entry.expect("dir entry").path();
            let stem = path.file_stem().unwrap().to_string_lossy().into_owned();
            let content = std::fs::read_to_string(&path).expect("read file");
            (stem, content.trim().to_string())
        })
        .collect();
    written.sort();
    assert_eq!(written.len(), 2, "one file per function: {written:?}");
    for (stem, content) in &written {
        assert_eq!(stem, content, "each file renders its own function");
    }
}

#[test]
fn each_function_target_refuses_files_that_share_a_path() {
    let result = compile_two_functions();
    let target_dir = tempfile::tempdir().expect("target dir");
    let target = each_function_target(
        target_dir.path(),
        "fn/x{{ function.name | length * 0 }}.out",
    );
    let out_dir = tempfile::tempdir().expect("output dir");
    let error = compile_target(
        &result,
        "TwoFunctions",
        &target,
        Some(out_dir.path().to_path_buf()),
        None,
        EmissionPolicy::reviewable(),
        None,
    )
    .expect_err("two functions render to one path");
    assert!(format!("{error:#}").contains("render to"), "{error:#}");
    assert!(!out_dir.path().join("fn").exists(), "nothing written");
}

#[test]
fn each_outputs_are_invalidated_by_their_publication_record() {
    let out_dir = tempfile::tempdir().expect("output dir");
    let config = tempfile::tempdir().expect("target config dir");
    let destination = out_dir.path().join("product");
    let target = each_function_target(config.path(), "fn/{{ function.name }}.out");
    let source = config.path().join("TwoFunctions.mo");
    let record = compile_products::OutputRecord::target(&source, &target, None, Some(&destination))
        .expect("prepare record");
    let products = compile_target(
        &compile_two_functions(),
        "TwoFunctions",
        &target,
        Some(destination.clone()),
        None,
        EmissionPolicy::reviewable(),
        Some(&record),
    )
    .expect("publish target");
    assert_eq!(products.len(), 2);
    let owned = products
        .iter()
        .map(|product| product.path.clone())
        .collect::<Vec<_>>();
    assert_eq!(owned.len(), 2);
    let neighbor = destination.join("fn/neighbor.out");
    std::fs::write(&neighbor, "user notes").expect("write a matching but unowned file");
    let next = compile_products::OutputRecord::target(&source, &target, None, Some(&destination))
        .expect("open the published record for a new invocation");
    next.invalidate().expect("invalidate prior products");
    assert!(owned.iter().all(|path| !path.exists()));
    assert_eq!(std::fs::read_to_string(neighbor).unwrap(), "user notes");
}

#[cfg(feature = "fmu-packaging")]
#[test]
fn package_targets_refuse_each_files() {
    let manifest = parse_manifest(
        "version = 1\nir = \"dae\"\nreads = [\"dae\"]\n\n[capabilities]\n\n[package]\nroot = \"pkg\"\n\n\
         [[files]]\npath = \"fn/{{ function.name }}.out\"\ntemplate = \"fn.out.jinja\"\n\
         each = \"function\"\n",
    );
    let error = validate_manifest_package_policy(&manifest).expect_err("no `each` in packages");
    assert!(
        format!("{error:#}").contains("per-item `each`"),
        "{error:#}"
    );
}

#[test]
fn product_api_keeps_scalar_workspace_compact_without_enabling_tile_candidates() {
    use rumoca_ir_galec::package::ProductChoice;
    use rumoca_phase_galec::AlgorithmCodeProjections;

    let source = r#"
within;
function pair
  input Real A[3,3];
  input Real B[3,3];
  output Real C[3,3];
protected
  Real X[3,3];
algorithm
  X := A * B;
  C := X * A;
  annotation(Inline=false);
end pair;
block ProductApi
  parameter Real samplePeriod = 0.01;
  input Real A[3,3];
  input Real B[3,3];
  output Real C[3,3](each start=0.0, each fixed=true);
algorithm
  when sample(0.0, samplePeriod) then
    C := pair(A,B);
  end when;
end ProductApi;
"#;
    let result = Compiler::new()
        .model("ProductApi")
        .compile_str(source, "ProductApi.mo")
        .unwrap();
    let input = GalecInput::new(&result.dae, "ProductApi");
    let lower = |choices: &[ProductChoice]| {
        AlgorithmCodeProjections::lower_products(&input, &GalecOptions::default(), choices)
    };
    let choices = [ProductChoice::Scalar; 2];
    let (pair, sites) = lower(&choices).unwrap();
    assert_eq!(sites.len(), 2);
    assert!(sites.iter().all(|site| site.scalar && !site.tiled));
    assert_eq!(pair.production().product_choices(), choices);
    assert!(pair.production().emission_policy().tile_contractions);
    assert!(pair.reference().product_choices().is_empty());
    assert!(!pair.reference().emission_policy().tile_contractions);
    assert!(lower(&[ProductChoice::Tiled; 2]).is_err());
    assert!(lower(&[ProductChoice::Scalar]).is_err());
}
