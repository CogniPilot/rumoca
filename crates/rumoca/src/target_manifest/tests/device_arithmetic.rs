use super::*;

/// A loop over the input keeps the call a typed function, as the MuJoCo
/// Warp factorization's pivot is.
const DEVICE_ARITHMETIC_MODEL: &str = r#"
model DeviceArithmetic
  pure function inverseRoot
    input Real x;
    output Real y;
    external "C" y = rumoca_ptx_rsqrt_approx_f32(x);
  end inverseRoot;
  function evaluate
    input Real x[:];
    output Real y = 0;
  algorithm
    for k in 1:size(x, 1) loop
      y := y + inverseRoot(x[k]);
    end for;
  end evaluate;
  parameter Real x[3] = {4, 9, 16};
  discrete Real y(start = 0, fixed = true);
equation
  when sample(0.001, 0.001) then
    y = evaluate(x) + pre(y);
  end when;
end DeviceArithmetic;
"#;

/// The built-in manifest of `name` with Binary32 calls, and optionally the
/// NVIDIA device arithmetic.
fn binary32_manifest(name: &str, nvptx: bool) -> (TargetBundle, String) {
    let bundle = TargetBundle::builtin(name).unwrap();
    let TargetBundle::Builtin { target } = &bundle else {
        unreachable!("{name} is a built-in target")
    };
    let mut manifest = target
        .manifest
        .replacen("\nname = ", "\ncall_precision = \"f32\"\nname = ", 1)
        .replace("dtypes = [\"f64\"]", "dtypes = [\"f64\", \"f32\"]");
    if nvptx {
        let profile = "device_arithmetic = \"nvptx-f32\"";
        manifest = if manifest.contains("[specialization]") {
            manifest.replace("[specialization]", &format!("[specialization]\n{profile}"))
        } else {
            manifest.replace(
                "[capabilities]",
                &format!(
                    "[specialization]\nschema_version = 2\nname = \"{name}-nvptx\"\nlayout = \"dense-host-v1\"\n\
                     max_unrolled_passes = 32\nmax_unrolled_operations = 1024\nadmits_nested_map_frames = false\n\
                     max_call_partition_operations = 256\nlocal_budget_bytes = 4096\ninteger_deployment = \"compact\"\n\
                     {profile}\n\n[capabilities]"
                ),
            )
        };
    }
    (bundle, manifest)
}

#[test]
fn an_fmu_refuses_the_nvidia_device_arithmetic() {
    let (_, manifest) = binary32_manifest("fmi3", true);
    let refusal = rumoca_compile::codegen::targets::parse_target_manifest(&manifest).unwrap_err();
    assert!(
        refusal
            .to_string()
            .contains("device_arithmetic = \"nvptx-f32\""),
        "{refusal}"
    );
}

#[test]
fn device_arithmetic_prints_only_under_the_selected_device_profile() {
    let name = "DeviceArithmetic";
    let result = Compiler::new()
        .model(name)
        .compile_str(DEVICE_ARITHMETIC_MODEL, "DeviceArithmetic.mo")
        .expect("device arithmetic model compiles");
    let identity = TargetModelIdentity::new(name);
    let render = |target: &str, nvptx: bool| {
        let (bundle, text) = binary32_manifest(target, nvptx);
        let manifest = parse_manifest(&text);
        let source = TargetSource::Compiled(&result);
        let validated = validate_target_bundle_requirements(source, &manifest, &bundle)?;
        let renderer = resolve_manifest_renderer(
            source,
            &manifest,
            &identity,
            EmissionPolicy::reviewable(),
            validated,
        )?;
        render_manifest_files(&result, &renderer, &bundle, &manifest, name)
    };
    for (target, nvptx) in [("fmi3", false), ("cuda-ode", false)] {
        let refusal = render(target, nvptx)
            .err()
            .unwrap_or_else(|| panic!("{target} without the device profile refuses PTX"));
        assert!(
            refusal.to_string().contains("unsupported-feature:"),
            "{target}: {refusal}"
        );
    }
    let files = render("cuda-ode", true).expect("cuda-ode admits PTX under nvptx-f32");
    let source = files
        .iter()
        .find(|file| file.path.ends_with("_ode.cu"))
        .unwrap();
    assert!(source.content.contains("rsqrt.approx.f32"));
}
