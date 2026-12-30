use super::*;
use rumoca_ir_solve as solve;

fn builtin_template(target: &str, template: &str) -> &'static str {
    crate::templates::builtin_target(target)
        .and_then(|target| target.template_source(template))
        .expect("built-in target template must exist")
}

fn single_slot_row() -> Vec<solve::LinearOp> {
    vec![
        solve::LinearOp::LoadY { dst: 0, index: 0 },
        solve::LinearOp::StoreOutput { src: 0 },
    ]
}

fn fixture_span() -> rumoca_core::Span {
    rumoca_core::Span::from_offsets(
        rumoca_core::SourceId::from_source_name("solve_template_context_fixture.mo"),
        1,
        2,
    )
}

fn scalar_block(rows: Vec<Vec<solve::LinearOp>>) -> solve::ScalarProgramBlock {
    solve::ScalarProgramBlock::with_source_span(
        rows,
        fixture_span()
            .require_provenance("solve-template fixture")
            .expect("fixture span is source-backed"),
    )
    .expect("fixture program is computable")
}

fn scalar_block_with_output_indices(
    rows: Vec<Vec<solve::LinearOp>>,
    output_indices: Vec<usize>,
) -> solve::ScalarProgramBlock {
    let row_count = rows.len();
    solve::ScalarProgramBlock::with_output_indices(
        rows,
        vec![fixture_span(); row_count],
        output_indices,
    )
    .expect("scalar fixture metadata should match output indices")
}

fn tensor_domain(count: usize) -> rumoca_core::StructuredIndexDomain {
    rumoca_core::StructuredIndexDomain {
        binders: vec![rumoca_core::StructuredIndexBinder {
            provenance: rumoca_core::IndexBinderProvenance::Generated,
            id: 0,
            display_name: "i".to_string(),
            lower: 1,
            upper: count as i64,
            step: 1,
        }],
    }
}

#[test]
fn visible_reports_do_not_materialize_scalar_rows() {
    let mut model = solve::SolveModel::default();
    let rows = scalar_block(vec![single_slot_row()]);
    model.visible_projection = solve::VisibleProjection::construct(
        &model.problem,
        vec![solve::VisibleProjectionInput::Expression {
            names: vec!["measured".to_owned()],
            rows: rows.clone(),
            metadata: None,
        }],
    )
    .unwrap();
    let context = super::solve_lazy::model_value(std::sync::Arc::new(model)).unwrap();
    let legacy = context.get_attr("visible_value_rows").unwrap();
    let projection = legacy
        .downcast_object_ref::<super::lazy_scalar_projection::LazyScalarProjection>()
        .unwrap();
    let names = context.get_attr("visible_names").unwrap();
    let meta = context.get_attr("variable_meta").unwrap();
    assert_eq!(names.len(), Some(1));
    assert_eq!(
        names.get_item_by_index(0).unwrap().as_str(),
        Some("measured")
    );
    assert!(meta.get_item_by_index(0).unwrap().is_none());
    assert!(names.get_item_by_index(1).unwrap().is_undefined());
    let plan = context.get_attr("visible_value_plan").unwrap();
    assert!(!projection.initialized());
    assert_eq!(plan.get_attr("output_count").unwrap().as_usize(), Some(1));
    assert!(projection.initialized());
    let programs = legacy.get_attr("programs").unwrap();
    let actual = programs
        .downcast_object_ref::<super::solve_lazy::SolveProgramsObject>()
        .unwrap();
    assert_eq!(actual.block.programs(), rows.programs());
}

#[test]
fn solve_artifact_aliases_share_the_same_jacobian() {
    let (problem, mut artifacts) = implicit_problem_with_artifacts();
    let rows = std::mem::take(&mut artifacts.continuous.full_jacobian_v);
    artifacts.continuous.compact_full_jacobian_v = Some(std::sync::Arc::new(
        solve::ComputeBlock::from_scalar_program_block(rows),
    ));
    let context = super::solve_render_context_value(&problem, &artifacts, None).unwrap();
    let direct = context.get_attr("solve_artifacts").unwrap();
    let nested = context
        .get_attr("solve")
        .unwrap()
        .get_attr("artifacts")
        .unwrap();
    let legacy = direct
        .get_attr("continuous")
        .unwrap()
        .get_attr("full_jacobian_v")
        .unwrap();
    let projection = legacy
        .downcast_object_ref::<super::lazy_scalar_projection::LazyScalarProjection>()
        .unwrap();
    assert!(!projection.initialized());
    let jacobian = |root: &minijinja::Value| {
        let continuous = root.get_attr("continuous").unwrap();
        let plan = continuous.get_attr("full_jacobian_plan").unwrap();
        assert_eq!(plan.get_attr("output_count").unwrap().as_usize(), Some(1));
        let rows = continuous
            .get_attr("full_jacobian_v")
            .unwrap()
            .get_attr("programs")
            .unwrap();
        rows.downcast_object_ref::<super::solve_lazy::SolveProgramsObject>()
            .unwrap()
            .block
            .clone()
    };
    assert!(std::sync::Arc::ptr_eq(
        &jacobian(&direct),
        &jacobian(&nested)
    ));
    assert!(projection.initialized());
}

fn implicit_problem_with_artifacts() -> (solve::SolveProblem, solve::SolveArtifacts) {
    let row = single_slot_row();
    let mut problem = solve::SolveProblem::default();
    problem.continuous.derivative_rhs =
        solve::ComputeBlock::from_scalar_program_block(scalar_block(vec![row.clone()]));
    problem.continuous.implicit_rhs =
        solve::ComputeBlock::from_scalar_program_block(scalar_block(vec![row.clone()]));
    problem.continuous.implicit_row_targets = vec![None].into();

    let mut artifacts = solve::SolveArtifacts::default();
    artifacts.continuous.implicit_jacobian_v_scalar = scalar_block(vec![row.clone()]);
    artifacts.continuous.full_jacobian_v = scalar_block(vec![row]);
    (problem, artifacts)
}

fn implicit_problem_with_native_residual_map() -> solve::SolveProblem {
    let domain = tensor_domain(3);
    let mut problem = solve::SolveProblem::default();
    problem.continuous.implicit_rhs = solve::ComputeBlock {
        nodes: vec![
            solve::ComputeNode::ScalarPrograms(scalar_block(vec![single_slot_row()])),
            solve::ComputeNode::Map {
                domain: domain.clone(),
                output_map: solve::TensorOutputMap::dense_contiguous(1, &domain)
                    .expect("valid dense output map"),
                base_ops: vec![
                    solve::LinearOp::LoadY { dst: 0, index: 1 },
                    solve::LinearOp::StoreOutput { src: 0 },
                ],
                load_strides: vec![solve::AffineStencilLoadStride {
                    op_position: 0,
                    terms: vec![solve::AffineStencilIndexStrideTerm {
                        dimension: 0,
                        stride: 1,
                    }],
                }],
                const_strides: Vec::new(),
                metadata: solve::TensorNodeMetadata::default(),
                span: fixture_span(),
            },
            solve::ComputeNode::ScalarPrograms(scalar_block_with_output_indices(
                vec![
                    vec![
                        solve::LinearOp::Const { dst: 0, value: 0.0 },
                        solve::LinearOp::StoreOutput { src: 0 },
                    ],
                    vec![
                        solve::LinearOp::Const { dst: 0, value: 0.0 },
                        solve::LinearOp::StoreOutput { src: 0 },
                    ],
                    vec![
                        solve::LinearOp::Const { dst: 0, value: 0.0 },
                        solve::LinearOp::StoreOutput { src: 0 },
                    ],
                ],
                vec![4, 5, 6],
            )),
        ],
    };
    problem
}

fn explicit_problem() -> solve::SolveProblem {
    let mut problem = solve::SolveProblem::default();
    problem.continuous.derivative_rhs =
        solve::ComputeBlock::from_scalar_program_block(scalar_block(vec![single_slot_row()]));
    problem
}

#[test]
fn test_solve_template_context_exposes_optional_rows_as_sequences() {
    let (problem, artifacts) = implicit_problem_with_artifacts();

    let rendered = render_solve_template_with_name(
        &problem,
        &artifacts,
        "{{ solve_implicit_rows | length }} {{ solve_jacobian_rows | length }} {{ solve_full_jacobian_rows | length }}",
        "ImplicitDemo",
    )
    .expect("solve template should render direct optional row sequences");
    assert_eq!(rendered, "1 1 1");

    let mlir = render_solve_template_with_name(
        &problem,
        &artifacts,
        builtin_template("mlir", "mlir.mlir.jinja"),
        "ImplicitDemo",
    )
    .expect("mlir template should render optional functions");
    assert!(mlir.contains("func.func @eval_implicit_rhs"));
    assert!(mlir.contains("func.func @eval_jacobian_v"));

    let rendered = render_solve_template_with_name(
        &explicit_problem(),
        &artifacts,
        "{{ solve_implicit_rows | length }} {{ solve_jacobian_rows | length }} {{ solve_full_jacobian_rows | length }}",
        "ExplicitOnlyDemo",
    )
    .expect("implicit JVP rows should be empty without an implicit residual");
    assert_eq!(rendered, "0 0 1");
}

#[test]
fn test_solve_template_context_exposes_native_implicit_rhs_families() {
    let problem = implicit_problem_with_native_residual_map();
    let artifacts = solve::SolveArtifacts::default();
    let template = r#"
{%- set block = solve_blocks.continuous.implicit_rhs -%}
{%- set st = block.native_families[0] -%}
{{ block.nodes | length }}
{{ block.tensor_node_count }}
{{ block.map_family_count }}
{{ block.scalar_fallback_rows | length }}
{{ block.scalar_programs.output_indices | join(",") }}
{{ st.kind }} {{ st.output_offset }} {{ st.count }}
{{ render_solve_native_family_output_index_wgsl(st) }}
{{ render_solve_native_family_wgsl(st, {"time": "t", "y": "y[{}]", "p": "p[{}]"}) }}
"#;

    let rendered = render_solve_template_with_name(&problem, &artifacts, template, "ImplicitMap")
        .expect("implicit rhs native-family context should render");

    assert!(rendered.contains("3\n1\n1\n4\n0,1,2,3,4,5,6"));
    assert!(rendered.contains("map 1 3"));
    assert!(rendered.contains("u32(i32(1u) + i32((r) % 3u) * 1)"));
    assert!(rendered.contains("y[u32(i32(1u) + i32((r) % 3u) * 1)]"));
}

/// Templates may walk the lazy Solve context generically: every mapping it
/// exposes enumerates only keys that resolve, and every row or node list is a
/// sequence of the declared length.
#[test]
fn test_solve_template_context_mappings_enumerate_only_resolvable_keys() {
    let template = r#"
{%- macro walk(label, value, depth) -%}
{%- if value is mapping -%}
{{ label }}:map
{% for key in value %}{% if value[key] is not defined %}{{ label }}.{{ key }}:unresolved
{% elif depth > 0 %}{{ walk(label ~ "." ~ key, value[key], depth - 1) }}{% endif %}{% endfor %}
{%- elif value is sequence and value is not string -%}
{{ label }}:seq:{{ value | length }}
{% if value | length > 0 and depth > 0 %}{{ walk(label ~ "[0]", value[0], depth - 1) }}{% endif %}
{%- endif -%}
{%- endmacro -%}
{{ walk("solve", solve, 3) }}
{{- walk("solve_artifacts", solve_artifacts, 2) }}
{{- walk("solve_derivative_nodes", solve_derivative_nodes, 1) }}
{{- walk("solve_implicit_rows", solve_implicit_rows, 1) }}
"#;
    let (problem, artifacts) = implicit_problem_with_artifacts();
    let rendered = SolveTemplateRenderer::new(&problem, &artifacts, "Introspection")
        .and_then(|renderer| renderer.render(template))
        .expect("the lazy Solve context renders generically");
    assert!(!rendered.contains("unresolved"), "{rendered}");
    for line in [
        "solve:map",
        "solve.continuous.implicit_rhs.nodes:seq:1",
        "solve.continuous.derivative_rhs.scalar_plan:map",
        "solve_artifacts.continuous.implicit_jacobian_v:map",
        "solve_derivative_nodes:seq:1",
        "solve_derivative_nodes[0]:map",
        "solve_implicit_rows:seq:1",
        "solve_implicit_rows[0]:seq:2",
    ] {
        assert!(
            rendered.lines().any(|rendered| rendered == line),
            "missing `{line}` in:\n{rendered}"
        );
    }
}

/// The state-name report is materialized only by an explicit argument-free call;
/// the report object itself identifies its state count.
#[test]
fn test_solve_template_state_names_report_is_an_explicit_argument_free_call() {
    let (problem, artifacts) = implicit_problem_with_artifacts();
    let handle = solve_lazy::SolveRenderHandle::standalone(
        std::sync::Arc::new(problem.clone()),
        std::sync::Arc::new(artifacts.clone()),
    );
    let report = solver_names::SolverStateReport(handle);
    assert!(
        format!("{report:?}").starts_with("SolverStateReport { state_scalar_count: 0"),
        "{report:?}"
    );
    let called = render_solve_template_with_name(
        &problem,
        &artifacts,
        "{{ solve.state_names() | length }}",
        "Names",
    )
    .expect("the argument-free call reports the named states");
    assert_eq!(called, "0");
    let error = render_solve_template_with_name(
        &problem,
        &artifacts,
        "{{ solve.state_names(1) }}",
        "Names",
    )
    .expect_err("the report takes no arguments");
    assert!(
        error.to_string().contains("state_names takes no arguments"),
        "{error}"
    );
}

/// Selecting the numeric CasADi affine refresh sets the one context flag the
/// CasADi template branches on, and leaves a renderer without it unchanged.
#[test]
fn casadi_affine_refresh_selection_sets_its_template_flag() {
    let (problem, artifacts) = implicit_problem_with_artifacts();
    let renderer = SolveTemplateRenderer::new(&problem, &artifacts, "AffineFlag")
        .expect("the renderer builds");
    let template = "{{ casadi_affine_derivative | default(false) }}";
    assert_eq!(renderer.render(template).unwrap().trim(), "false");
    let affine = renderer
        .with_casadi_affine_refresh()
        .expect("the scalar derivative programs are representable");
    assert_eq!(affine.render(template).unwrap().trim(), "true");
}
