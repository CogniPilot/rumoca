use super::*;

/// One invocation with literal tables and two folds over the literal
/// `order` (SPEC_0040 SOLVE-C140). The first asserts on and rewrites the
/// element it reads, through a callee whose assertion it forwards: a pass
/// left undecided reads what passes write, so that fold stays sequential.
/// The second writes the element `order` names from tensors the trace
/// evaluates exactly (a view, a transpose, a concatenation, a matrix
/// product, a reduction, a cross product, a diagonal, a broadcast, a matrix
/// concatenation, a runtime Integer test and a callee output assigned on
/// one branch): its passes are independent, so the device profile runs it
/// as a pass schedule.
const PASS_SCHEDULE_MODEL: &str = r#"
model PassScheduledFold
  function bounded
    input Real v;
    output Real r;
  algorithm
    assert(v > -1e30, "bounded below");
    r := v;
  end bounded;
  function guarded
    input Real v;
    output Real r;
  algorithm
    if v > 0 then
      r := v;
    end if;
  end guarded;
  function mix
    input Real x[4];
    input Real A[4, 4];
    input Integer order[4];
    input Integer n;
    output Real y[4];
  protected
    Real B[4, 4];
    Real w[4];
    Real z[4];
    Real c[3];
    Real D[4, 4];
    Real v[8];
    Real s[4];
    Real M[4, 8];
    Real g;
  algorithm
    B := transpose(A);
    w := cat(1, x[1:2], B[1, 3:4]);
    z := A * w;
    c := cross(x[1:3], w[1:3]);
    D := diagonal(x);
    v := cat(1, x, w);
    s := x[4] .- w;
    M := [A, D];
    g := guarded(x[1]);
    y := x;
    for k in 1:4 loop
      assert(y[order[k]] < 1e30, "finite element");
      y[order[k]] := bounded(max(y[order[k]], 0.0));
    end for;
    for k in 1:4 loop
      y[order[k]] := B[k, :] * w + sum(A[:, k]) * z[k] + (if w[k] > x[k] then 1.0 else 0.0)
        + c[1] + D[k, k] + v[k + 4] + s[k] + g
        + M[k, k + 4] + (if n > 2 then 1.0 else 0.0);
    end for;
  end mix;
  input Real x[4];
  input Integer n;
  output Real y[4];
protected
  constant Real A[4, 4] = [1, 2, 0, 0; 0, 1, 2, 0; 0, 0, 1, 2; 2, 0, 0, 1];
  constant Integer order[4] = {2, 1, 4, 3};
  Clock tick = Clock(1, 1000);
equation
  when tick then
    y = mix(sample(x), A, order, sample(n));
  end when;
end PassScheduledFold;
"#;

#[test]
fn the_device_profile_runs_a_literal_invocations_fold_as_a_pass_schedule() {
    let name = "PassScheduledFold";
    let result = Compiler::new()
        .model(name)
        .compile_str(PASS_SCHEDULE_MODEL, "PassScheduledFold.mo")
        .expect("the clocked fold model compiles");
    let bundle = TargetBundle::builtin("fmi3").unwrap();
    let TargetBundle::Builtin { target } = &bundle else {
        unreachable!("fmi3 is a built-in target")
    };
    let binary32 = target
        .manifest
        .replace("ir = \"fmi\"", "ir = \"fmi\"\nfmi_call_precision = \"f32\"")
        .replace("dtypes = [\"f64\"]", "dtypes = [\"f64\", \"f32\"]");
    let functions = |manifest: &TargetManifest| {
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
        render_manifest_files(&result, &renderer, &bundle, manifest, name)
            .unwrap()
            .into_iter()
            .find(|file| file.path == "sources/rmc_functions.c")
            .unwrap()
            .content
    };
    let lanes = "int fold_lanes=0;";
    assert!(!functions(&parse_manifest(&binary32)).contains(lanes));
    let device = functions(&parse_manifest(&binary32.replace(
        "[specialization]",
        "[specialization]\ndevice_arithmetic = \"nvptx-f32\"",
    )));
    assert!(device.contains(lanes), "the fold runs as a pass schedule");
    // Each lane fold prints one fallback call; the asserting fold stays
    // sequential, so exactly one fold runs as lanes.
    assert_eq!(
        device.matches("rmc_lanes_fold(&").count(),
        1,
        "only the fold whose passes are independent runs as lanes"
    );
}
