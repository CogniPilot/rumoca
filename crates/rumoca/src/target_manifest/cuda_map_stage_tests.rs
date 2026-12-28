use super::*;
use crate::Compiler;
use rumoca_compile::codegen::targets::parse_target_manifest;

fn cuda_manifest() -> (TargetBundle, &'static str) {
    let bundle = TargetBundle::builtin("cuda-ode").expect("built-in CUDA target");
    let TargetBundle::Builtin { target } = &bundle else {
        unreachable!("cuda-ode is a built-in target");
    };
    let text = target.manifest;
    (bundle, text)
}

const CUDA_LOCAL_PROFILE: &str = r#"
[specialization]
schema_version = 2
name = "cuda-local-test"
layout = "dense-host-v1"
integer_deployment = "wide"
max_unrolled_passes = 32
max_unrolled_operations = 4096
max_call_partition_operations = 256
local_budget_bytes = 4096
admits_nested_map_frames = false
"#;

#[test]
fn cuda_local_arrays_require_a_cuda_profile() {
    let (_, text) = cuda_manifest();
    let selected = format!("cuda_local_arrays = true\n{text}");
    let other = selected.replace("name = \"cuda-ode\"", "name = \"other\"");
    for invalid in [selected, format!("{other}\n{CUDA_LOCAL_PROFILE}")] {
        let error = parse_target_manifest(&invalid).unwrap_err();
        assert!(error.to_string().contains("cuda_local_arrays"), "{error:#}");
    }
}

#[test]
fn cuda_local_arrays_use_the_selected_budget_for_owners_and_lane_bounds() {
    let model = "LocalArrays";
    let result = Compiler::new()
        .model(model)
        .compile_str(
            r#"
model LocalArrays
  function advance
    input Real previous[8];
    output Real next[8];
  algorithm
    next := previous;
    for i in 1:8 loop
      if previous[i] < 0 then
        break;
      end if;
      next[i] := previous[i]+1;
    end for;
  end advance;
  input Real x[8] = zeros(8);
  output Real y[8] = advance(x);
end LocalArrays;
"#,
            "LocalArrays.mo",
        )
        .unwrap();
    let (bundle, text) = cuda_manifest();
    let source = TargetSource::Compiled(&result);
    let frames = |text: &str| {
        let manifest = parse_target_manifest(text).unwrap();
        let validated = validate_target_bundle_requirements(source, &manifest, &bundle).unwrap();
        let renderer = resolve_manifest_renderer(
            source,
            &manifest,
            &TargetModelIdentity::new(model),
            EmissionPolicy::reviewable(),
            validated,
        )
        .unwrap();
        renderer
            .render(
                source,
                r#"{{ solve_blocks.lanes.workspace.call_frame_bytes }}
{% for owner in typed_pure_calls.owners if owner.symbol|default(none) is none %}
{{ owner.body.storage.host_workspace.child_offset }}
{% endfor %}"#,
                model,
            )
            .unwrap()
            .split_whitespace()
            .map(|bytes| bytes.parse::<usize>().unwrap())
            .collect::<Vec<_>>()
    };
    // Admission prepares the same frame as the renderer when a cap is declared.
    let capped = text.replace(
        "[capabilities]",
        "[capabilities]\nmax_lane_workspace_cells = 1024",
    );
    let profiled = format!("{capped}\n{CUDA_LOCAL_PROFILE}");
    let selected = format!("cuda_local_arrays = true\n{profiled}");
    let baseline = frames(&capped);
    assert_eq!(frames(&profiled), baseline);
    assert_eq!(
        frames(&selected.replace("bytes = 4096", "bytes = 8")),
        baseline
    );
    let local = frames(&selected);
    assert!(local[0] < baseline[0]);
    assert!(local[1..].iter().sum::<usize>() < baseline[1..].iter().sum::<usize>());
}

#[test]
fn solve_evaluates_the_selected_vector_call_once() {
    use rumoca_ir_solve::{ComputeNode, LinearOp};

    let model = "HeldVector";
    let compiled = Compiler::new()
        .model(model)
        .compile_str(
            r#"
model HeldVector
  function advance
    input Real previous[58];
    output Real next[58];
  algorithm
    next := previous;
    for i in 1:58 loop
      if previous[i] < 0 then
        break;
      end if;
      next[i] := previous[i]+1;
    end for;
  end advance;
  input Real previous[58] = zeros(58);
  input Boolean hold = false;
  output Real next[58] = noEvent(if hold then previous else advance(previous));
end HeldVector;
"#,
            "HeldVector.mo",
        )
        .unwrap();
    let lowered = rumoca_phase_solve::lower_solve_model(&compiled.dae, &Default::default(), |_| {})
        .unwrap()
        .into_model();
    let selected = lowered
        .problem
        .continuous
        .implicit_rhs
        .nodes
        .iter()
        .filter_map(|node| match node {
            ComputeNode::ScalarPrograms(block) => Some(block.programs()),
            _ => None,
        })
        .flatten()
        .flatten()
        .filter_map(|op| match op {
            LinearOp::FunctionConditional { program, .. } => Some(program),
            _ => None,
        })
        .collect::<Vec<_>>();
    let [program] = selected.as_slice() else {
        panic!("expected one conditional, found {}", selected.len());
    };
    assert_eq!(program.result_count, 58);
    let calls = program
        .fallback
        .iter()
        .filter(|op| matches!(op, LinearOp::PureCall { .. }))
        .count();
    assert_eq!(calls, 1);
}

#[test]
fn cuda_map_schedule_keeps_the_ordinary_lane_entry() {
    let model = "PointwiseStage";
    let result = Compiler::new()
        .model(model)
        .compile_str(
            r#"
model PointwiseStage
  function rowSums
    input Real source[:,2];
    output Real result[size(source, 1)];
  algorithm
    result := {sum(source[i,:]) for i in 1:size(source, 1)};
  end rowSums;
  input Real x[8,2] = zeros(8,2);
  output Real y[8] = rowSums(x);
end PointwiseStage;
"#,
            "PointwiseStage.mo",
        )
        .unwrap();
    let (bundle, text) = cuda_manifest();
    let source = TargetSource::Compiled(&result);
    let identity = TargetModelIdentity::new(model);
    for (minimum, threads, inline, unroll) in [
        (0, None, 0, 1),
        (0, None, 512, 8),
        (8, Some(4), 512, 16),
        (9, None, 0, 4),
    ] {
        let configured = format!(
            "{text}\n[cuda_maps]\nmin_points = {minimum}\npoints_per_thread = 2\nblock_threads = 64\ninline_copy_bytes = {inline}\ncopy_unroll = {unroll}"
        );
        let manifest = parse_target_manifest(&configured).unwrap();
        let validated = validate_target_bundle_requirements(source, &manifest, &bundle).unwrap();
        let renderer = resolve_manifest_renderer(
            source,
            &manifest,
            &identity,
            EmissionPolicy::reviewable(),
            validated,
        )
        .unwrap();
        let files = render_manifest_files(&result, &renderer, &bundle, &manifest, model).unwrap();
        let code = &files
            .iter()
            .find(|file| file.path.ends_with("_ode.cu"))
            .unwrap()
            .content;
        assert!(code.contains("PointwiseStage_refresh_batch"));
        assert!(!code.contains("PointwiseStage_refresh_stage_"));
        assert_eq!(code.contains("PointwiseStage_map_"), threads.is_some());
        assert_eq!(code.contains("if (bytes <= 512u)"), inline == 512);
        assert!(code.contains(&format!(
            "#pragma unroll {unroll}\n        while (bytes >= 4u)"
        )));
        if let Some(threads) = threads {
            assert!(code.contains("__launch_bounds__(64)"));
            assert!(code.contains(&format!("world = worker / {threads}u")));
        }
    }
}

#[test]
fn cuda_can_launch_the_exact_refresh_run_as_a_stage() {
    let model = "RefreshStage";
    let result = Compiler::new()
        .model(model)
        .compile_str(
            "model RefreshStage input Real u = 0; Real twice = 2*u; output Real y = twice + 1; end RefreshStage;",
            "RefreshStage.mo",
        )
        .unwrap();
    let (bundle, text) = cuda_manifest();
    let manifest = parse_target_manifest(text).unwrap();
    let source = TargetSource::Compiled(&result);
    let validated = validate_target_bundle_requirements(source, &manifest, &bundle).unwrap();
    let renderer = resolve_manifest_renderer(
        source,
        &manifest,
        &TargetModelIdentity::new(model),
        EmissionPolicy::reviewable(),
        validated,
    )
    .unwrap();
    let code = renderer
        .render(
            source,
            "{% set export_refresh_stages = true %}{% include 'cuda-model-ode.cu.jinja' %}",
            model,
        )
        .unwrap();
    assert!(code.contains("void RefreshStage_refresh_stage_0("));
    assert!(code.contains("void RefreshStage_refresh_batch("));
    assert_eq!(
        code.matches("    RefreshStage_refresh_run_0(time, batch_y, batch_p);")
            .count(),
        2
    );
}

#[test]
fn cuda_cooperative_map_preserves_the_ordered_fault_path() {
    let model = "PackedProjection";
    let result = Compiler::new()
        .model(model)
        .compile_str(
            r#"
model PackedProjection
  function pick
    input Real data[8];
    input Integer column;
    output Real result;
  algorithm
    result := data[column];
  end pick;
  function gather
    input Real data[8];
    input Integer columns[64];
    output Real result[64];
  algorithm
    result := {pick(data, columns[k]) for k in 1:64};
  end gather;
  input Real x[8] = zeros(8);
  input Integer columns[64] = fill(1,64);
  output Real y[64] = gather(x, columns);
end PackedProjection;
"#,
            "PackedProjection.mo",
        )
        .unwrap();
    let (bundle, text) = cuda_manifest();
    let source = TargetSource::Compiled(&result);
    let binary32 = format!(
        "call_precision = \"f32\"\n{}\n{}",
        text.replace("dtypes = [\"f64\"]", "dtypes = [\"f64\", \"f32\"]"),
        r#"
[specialization]
schema_version = 2
name = "cuda-map-test"
layout = "dense-host-v1"
integer_deployment = "wide"
device_arithmetic = "nvptx-f32"
max_unrolled_passes = 32
max_unrolled_operations = 4096
max_call_partition_operations = 256
local_budget_bytes = 4096
admits_nested_map_frames = false
"#
    );
    let private_calls = format!("cuda_local_arrays = true\n{binary32}");
    for (target, bytes, local, result_type) in [
        (text, 0, "", None),
        (text, 256, "", None),
        (text, 4096, "", Some("double")),
        (text, 4096, "\nwarp_local_bytes = 0", None),
        (&binary32, 4096, "", Some("float")),
        (&private_calls, 4096, "", None),
    ] {
        let manifest = parse_target_manifest(&format!(
            "{target}\n[cuda_maps]\nmin_points = 32\nwarp_scratch_bytes = {bytes}{local}"
        ))
        .unwrap();
        let validated = validate_target_bundle_requirements(source, &manifest, &bundle).unwrap();
        let renderer = resolve_manifest_renderer(
            source,
            &manifest,
            &TargetModelIdentity::new(model),
            EmissionPolicy::reviewable(),
            validated,
        )
        .unwrap();
        let files = render_manifest_files(&result, &renderer, &bundle, &manifest, model).unwrap();
        let code = &files[0].content;
        let admitted = result_type.is_some();
        if let Some(result_type) = result_type {
            assert!(code.contains(&format!("auto* result = reinterpret_cast<{result_type}*>")));
        }
        assert_eq!(
            code.contains("PackedProjection_refresh_warp_batch"),
            admitted
        );
        assert_eq!(code.contains("_map_try_warp("), admitted);
        assert_eq!(code.contains("point < 64u; point += 32"), admitted);
        assert!(code.contains("if (status) return status;"));
        assert!(!code.contains("#endifRMC_UNUSED"));
        assert!(!code.contains("PackedProjection_map_"));
    }
}

#[test]
fn cuda_dispatch_links_the_producer_and_consumer_from_modelica() {
    let model = "RowPipeline";
    let fixture = include_str!("../../../../examples/benchmarks/cuda_map_stages/RowPipeline.mo");
    let result = Compiler::new()
        .model(model)
        .compile_str(fixture, "RowPipeline.mo")
        .unwrap();
    let (bundle, text) = cuda_manifest();
    let manifest =
        parse_target_manifest(&format!("{text}\n[cuda_maps]\nblock_threads = 64\n")).unwrap();
    let source = TargetSource::Compiled(&result);
    let validated = validate_target_bundle_requirements(source, &manifest, &bundle).unwrap();
    let renderer = resolve_manifest_renderer(
        source,
        &manifest,
        &TargetModelIdentity::new(model),
        EmissionPolicy::reviewable(),
        validated,
    )
    .unwrap();
    let dispatch = renderer
        .render(
            source,
            "{% include 'cuda-map-dispatch.json.jinja' %}",
            model,
        )
        .unwrap();
    let dispatch: serde_json::Value = serde_json::from_str(&dispatch).unwrap();
    let maps = dispatch["maps"].as_array().unwrap();
    let compositions = dispatch["compositions"].as_array().unwrap();
    let [composition] = compositions.as_slice() else {
        panic!("expected one checked composition in {dispatch}");
    };
    let stages = composition["stages"].as_array().unwrap();
    let [producer, consumer] = stages.as_slice() else {
        panic!("expected two ordered stages in {dispatch}");
    };
    let find = |invocation: &serde_json::Value| {
        maps.iter()
            .find(|stage| stage["family"] == invocation["family"])
            .unwrap()
    };
    assert_eq!(producer["inputs"], serde_json::json!([{"argument": 0}]));
    assert_eq!(
        consumer["inputs"],
        serde_json::json!([{"stage": 0}, {"argument": 0}])
    );
    assert_eq!(composition["results"], serde_json::json!([1]));
    assert_eq!(find(producer)["stage"]["inputs"][0][1]["scalar_count"], 128);
    assert_eq!(find(consumer)["stage"]["inputs"][0][1]["scalar_count"], 64);
    assert_eq!(find(producer)["block_threads"], 64);
    assert_eq!(find(consumer)["block_threads"], 64);
    assert!(composition.get("estimated_ns").is_none());
    check_timed_pipeline(&result, model, composition, false);
    check_timed_pipeline(&result, model, composition, true);
}

fn check_timed_pipeline(
    result: &CompilationResult,
    model: &str,
    composition: &serde_json::Value,
    price_consumer: bool,
) {
    let (bundle, text) = cuda_manifest();
    let source = TargetSource::Compiled(result);
    // Synthetic device timings. Only the first family benefits from 32 threads.
    let first = composition["stages"][0]["family"].as_u64().unwrap();
    let second = composition["stages"][1]["family"].as_u64().unwrap();
    let consumer = if price_consumer {
        format!(
            r#"
  {{ family = {second}, points = 64, block_threads = 32, duration_ns = 200 }},
  {{ family = {second}, points = 64, block_threads = 64, duration_ns = 200 }},"#
        )
    } else {
        String::new()
    };
    let configured = format!(
        r#"{text}
[cuda_maps]
block_threads = 64
timings = [
  {{ family = {first}, points = 64, block_threads = 64, duration_ns = 300 }},
  {{ family = {first}, points = 64, block_threads = 32, duration_ns = 250 }},
  {{ family = {first}, points = 64, block_threads = 32, workers_per_world = 8, duration_ns = 130 }},
  {{ family = {first}, points = 64, block_threads = 32, workers_per_world = 8, occupancy_waves = 0, min_blocks_per_sm = 3, unroll = 2, duration_ns = 120 }},{consumer}
]
"#
    );
    let tuned = parse_target_manifest(&configured).unwrap();
    let validated = validate_target_bundle_requirements(source, &tuned, &bundle).unwrap();
    let renderer = resolve_manifest_renderer(
        source,
        &tuned,
        &TargetModelIdentity::new(model),
        EmissionPolicy::reviewable(),
        validated,
    )
    .unwrap();
    let dispatch = renderer
        .render(
            source,
            "{% include 'cuda-map-dispatch.json.jinja' %}",
            model,
        )
        .unwrap();
    let timed: serde_json::Value = serde_json::from_str(&dispatch).unwrap();
    assert_eq!(timed["compositions"][0]["stages"], composition["stages"]);
    let estimate = timed["compositions"][0].get("estimated_ns");
    if price_consumer {
        assert_eq!(estimate, Some(&serde_json::json!(320)));
    } else {
        assert!(estimate.is_none(), "missing costs must not count as zero");
    }
    let files = render_manifest_files(result, &renderer, &bundle, &tuned, model).unwrap();
    let code = &files
        .iter()
        .find(|file| file.path.ends_with("_ode.cu"))
        .unwrap()
        .content;
    for (family, width) in [(first, 32), (second, 64)] {
        let map = timed["maps"]
            .as_array()
            .unwrap()
            .iter()
            .find(|m| m["family"] == family)
            .unwrap();
        assert_eq!(map["block_threads"], width);
        let workers = if family == first { 8 } else { 64 };
        assert_eq!(map["threads"], workers);
        let entry = format!("void {model}_map_{family}_batch(");
        let body = code
            .split_once(&entry)
            .unwrap()
            .1
            .split_once("\n}")
            .unwrap()
            .0;
        assert!(body.contains(&format!("world = worker / {workers}u")));
        assert!(body.contains(&format!("point += {workers}u")));
        let hint = if family == first { ", 3" } else { "" };
        assert_eq!(map["occupancy_waves"], if family == first { 0 } else { 8 });
        assert_eq!(body.contains("#pragma unroll 2"), family == first);
        assert!(code.contains(&format!("__launch_bounds__({width}{hint})\n{entry}")));
    }
}

#[test]
fn cuda_map_timings_require_safe_widths_and_a_comparable_baseline() {
    let (_, text) = cuda_manifest();
    for n in [0, 33] {
        let source = format!("{text}\n[cuda_maps]\ncopy_unroll = {n}");
        assert!(parse_target_manifest(&source).is_err());
    }
    let row = |threads, ns| {
        format!("{{family = 2, points = 64, block_threads = {threads}, duration_ns = {ns}}}")
    };
    let base = row(128, 1);
    let team = |n| {
        format!(
            "{{family = 2, points = 64, block_threads = 128, workers_per_world = {n}, duration_ns = 2}}"
        )
    };
    for invalid in [
        row(128, 2),
        row(1, 5),
        row(64, 0),
        team(0),
        team(3),
        team(64),
        team(256),
    ] {
        let configured = format!("{text}\n[cuda_maps]\ntimings = [{base}, {invalid}]");
        assert!(parse_target_manifest(&configured).is_err());
    }
    let missing = format!("{text}\n[cuda_maps]\ntimings = [{}]", row(32, 1));
    assert!(parse_target_manifest(&missing).is_err());
}
