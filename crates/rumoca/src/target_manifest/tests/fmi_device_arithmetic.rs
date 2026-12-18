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

const ORDERED_LANE_MODEL: &str = r#"
model OrderedLaneStage
  function addLanes
    input Real data[32, 2];
    output Real result[2];
  protected
    Real half[16, 2], quarter[8, 2], eighth[4, 2], sixteenth[2, 2];
  algorithm
    half := data[1:16, :] + data[17:32, :];
    quarter := half[1:8, :] + half[9:16, :];
    eighth := quarter[1:4, :] + quarter[5:8, :];
    sixteenth := eighth[1:2, :] + eighth[3:4, :];
    result := sixteenth[1, :] + sixteenth[2, :];
  end addLanes;
  function evaluate
    input Real x[32];
    input Integer indices[32];
    output Real result[2];
  protected
    Real data[32, 2];
  algorithm
    for k in 1:32 loop
      data[k, :] := {x[indices[k]], x[k]};
    end for;
    result := addLanes(data);
  end evaluate;
  input Real x[32];
  input Integer indices[32];
  output Real y[2];
protected
  Clock tick = Clock(1, 1000);
equation
  when tick then
    y = evaluate(sample(x), sample(indices));
  end when;
end OrderedLaneStage;
"#;

#[test]
fn publishes_only_checked_ordered_lane_stages_for_the_device_profile() {
    let name = "OrderedLaneStage";
    let result = Compiler::new()
        .model(name)
        .compile_str(ORDERED_LANE_MODEL, "OrderedLaneStage.mo")
        .expect("clocked reduction model compiles");
    let bundle = TargetBundle::builtin("fmi3").unwrap();
    let TargetBundle::Builtin { target } = &bundle else {
        unreachable!("fmi3 is a built-in target")
    };
    let binary32 = target
        .manifest
        .replace("ir = \"fmi\"", "ir = \"fmi\"\nfmi_call_precision = \"f32\"")
        .replace("dtypes = [\"f64\"]", "dtypes = [\"f64\", \"f32\"]");
    let render = |manifest: &TargetManifest| {
        let source = TargetSource::Compiled(&result);
        let validated = validate_target_bundle_requirements(source, manifest, &bundle).unwrap();
        let renderer = resolve_manifest_renderer(
            source,
            manifest,
            &TargetModelIdentity::new(name),
            EmissionPolicy::reviewable(),
            validated,
        )
        .unwrap();
        render_manifest_files(&result, &renderer, &bundle, manifest, name).unwrap()
    };
    let portable = render(&parse_manifest(&binary32));
    let manifest_path = "sources/rmc_ordered_lane_stages.json";
    assert!(!portable.iter().any(|file| file.path == manifest_path));
    let device = render(&parse_manifest(&binary32.replace(
        "[specialization]",
        "[specialization]\ndevice_arithmetic = \"nvptx-f32\"",
    )));
    let stages = device
        .iter()
        .find(|file| file.path == manifest_path)
        .unwrap();
    let manifest: serde_json::Value = serde_json::from_str(&stages.content).unwrap();
    assert_eq!(manifest["version"], 2);
    let [stage] = manifest["stages"].as_array().unwrap().as_slice() else {
        panic!("expected one checked stage");
    };
    assert_eq!(stage["threadsPerBlock"], 32);
    assert_eq!(stage["domain"]["lower"], "1");
    assert_eq!(stage["domain"]["step"], "1");
    assert_eq!(stage["columns"], 2);
    assert_eq!(stage["orderedFaults"], true);
    assert_eq!(stage["captures"].as_array().unwrap().len(), 2);
    assert_eq!(stage["captures"][0]["cType"], "float");
    let integer = &stage["captures"][1];
    assert_eq!(integer["cType"], "int64_t");
    assert_eq!(
        integer["scalar"]["profile"]["minimum"],
        i64::MIN.to_string()
    );
    assert_eq!(
        integer["scalar"]["profile"]["maximum"],
        i64::MAX.to_string()
    );
    let functions = device
        .iter()
        .find(|file| file.path == "sources/rmc_functions.c")
        .unwrap();
    assert!(
        functions
            .content
            .contains(stage["kernel"].as_str().unwrap())
    );
    assert!(functions.content.contains("vote.sync.ballot.b32"));
}
