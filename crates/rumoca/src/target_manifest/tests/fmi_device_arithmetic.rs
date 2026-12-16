use super::*;

#[test]
fn clocked_ptx_arithmetic_requires_explicit_device_admission() {
    let name = "ClockedDeviceArithmetic";
    let result = Compiler::new()
        .model(name)
        .compile_str(
            r#"
model ClockedDeviceArithmetic
  pure function inverseRoot
    input Real x;
    output Real y;
    external "C" y = rumoca_ptx_rsqrt_approx_f32(x);
  end inverseRoot;
  function evaluate
    input Real x;
    output Real y;
  algorithm
    y := inverseRoot(x);
  end evaluate;
  input Real x;
  output Real y;
protected
  Clock tick = Clock(1, 1000);
equation
  when tick then
    y = evaluate(sample(x));
  end when;
end ClockedDeviceArithmetic;
"#,
            "ClockedDeviceArithmetic.mo",
        )
        .expect("clocked Modelica call compiles");
    let bundle = TargetBundle::builtin("fmi3").unwrap();
    let TargetBundle::Builtin { target } = &bundle else {
        unreachable!("fmi3 is a built-in target")
    };
    let binary32 = target
        .manifest
        .replace("ir = \"fmi\"", "ir = \"fmi\"\nfmi_call_precision = \"f32\"")
        .replace("dtypes = [\"f64\"]", "dtypes = [\"f64\", \"f32\"]");
    let identity = TargetModelIdentity::new(name);
    let resolve = |manifest: &TargetManifest| {
        let source = TargetSource::Compiled(&result);
        let validated = validate_target_bundle_requirements(source, manifest, &bundle)?;
        resolve_manifest_renderer(
            source,
            manifest,
            &identity,
            EmissionPolicy::reviewable(),
            validated,
        )
    };
    let portable = parse_manifest(&binary32);
    let refusal = resolve(&portable)
        .err()
        .expect("portable target refuses PTX");
    assert!(
        refusal
            .to_string()
            .contains("unsupported-feature:ptx-arithmetic")
    );

    let device = parse_manifest(&binary32.replace(
        "[specialization]",
        "[specialization]\ndevice_arithmetic = \"nvptx-f32\"",
    ));
    let renderer = resolve(&device).expect("the selected device profile admits PTX");
    let files = render_manifest_files(&result, &renderer, &bundle, &device, name).unwrap();
    let functions = files
        .iter()
        .find(|file| file.path == "sources/rmc_functions.c")
        .unwrap();
    assert!(functions.content.contains("rsqrt.approx.f32"));
    assert!(functions.content.contains("!defined(__NVPTX__)"));
}
