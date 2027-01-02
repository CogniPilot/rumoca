//! What a built-in FMI target's templates are allowed to render.
//!
//! Their templates walk the value-reference inventory once and read, per entry,
//! the storage run that sizes their scalar loop and the per-scalar `start` they
//! emit, and they describe no semantic event instant. The checked component
//! proves both facts in Rust, as one typed narrowing, before a renderer exists;
//! these cases pin that the renderer's input is only that narrowed view, that
//! the view is its *only* input, and that a component which cannot be narrowed
//! is refused with a typed cause instead.
//!
//! A delay-bearing component is exactly such a component. Reaching that refusal
//! already means a target's `runtime_events = false` capability gate was
//! bypassed, so the outcome is never a partial description of behavior the
//! generated C does not implement.

use super::codegen_test_support::builtin_template;
use super::*;
use rumoca_core::{SourceId, Span};

fn fixture_span() -> Span {
    Span::from_offsets(
        SourceId::from_source_name("fmi_projection_fixture.mo"),
        0,
        1,
    )
}

fn one_row_block() -> solve::ScalarProgramBlock {
    solve::ScalarProgramBlock::with_source_span(
        vec![vec![
            solve::LinearOp::Const { dst: 0, value: 0.5 },
            solve::LinearOp::StoreOutput { src: 0 },
        ]],
        fixture_span()
            .require_provenance("FMI projection fixture")
            .expect("fixture span is source-backed"),
    )
    .expect("fixture delay program is computable")
}

/// One two-scalar state run, so a version template has an ordinary entry to
/// walk, plus the delay partition the caller asks for.
pub(super) fn model_with_one_state_run(delay_bearing: bool) -> solve::SolveModel {
    let mut model = solve::SolveModel::default();
    model.problem.layout = solve::VarLayout::from_parts(IndexMap::new(), 2, 1);
    model.initial_y = solve::SolveInitialValues::repeat(0.0, 2).unwrap();
    model.parameters = solve::SolveInitialValues::repeat(0.0, 1).unwrap();
    model.problem.solve_layout.variable_storage_runs = vec![solve::SolveVariableStorageRun {
        base: solve::ScalarSlot::Y {
            index: 0,
            byte_offset: 0,
        },
        scalar_count: 2,
        role: solve::SolveVariableStorageRole::State,
        value_kind: solve::SolveVariableValueKind::Real,
    }];
    model.problem.solve_layout.variable_declarations = vec![solve::SolveVariableDeclaration::new(
        solve::SolveVariableStorageRole::State,
        solve::SolveVariableValueKind::Real,
    )];
    model.problem.solve_layout.state_scalar_count = 2;
    // The fixture represents two stationary states. Their implicit FMI
    // nominals are one, and each state owns a derivative output.
    model.solver_nominals = vec![1.0; 2];
    let rhs = solve::ScalarProgramBlock::with_source_span(
        vec![vec![
            solve::LinearOp::Const { dst: 0, value: 0.0 },
            solve::LinearOp::StoreOutput { src: 0 },
            solve::LinearOp::StoreOutput { src: 0 },
        ]],
        fixture_span()
            .require_provenance("two-state FMI projection fixture")
            .unwrap(),
    )
    .unwrap();
    model.problem.continuous.derivative_rhs = solve::ComputeBlock::from_scalar_program_block(rhs);
    if delay_bearing {
        model.problem.events.delays = solve::SolveDelayPartition {
            source_rhs: one_row_block(),
            delay_time_rhs: one_row_block(),
            delay_max_rhs: one_row_block(),
            value_parameter_indices: vec![0],
            source_is_discrete: vec![false],
        };
    }
    model
}

pub(super) fn state_input() -> solve::fmi::FmiVariableInput {
    solve::fmi::FmiVariableInput {
        name: "x".to_string(),

        role: solve::SolveVariableStorageRole::State,
        value_kind: solve::SolveVariableValueKind::Real,
        dimensions: vec![2],
        start: vec![1.0, 2.0].into(),
        effective_input_default: None,
        minimum: None,
        maximum: None,
        nominal: None,
        unit: None,
        description: None,
        causality: solve::fmi::FmiCausality::Local,
        declared_causality: None,
        variability: solve::fmi::FmiVariability::Continuous,
        tunable: false,
        evaluable: false,
        declaration: fixture_span(),
        text_start: None,
        enumeration: None,
    }
}

#[test]
fn fmi_state_fixture_requires_both_derivatives_and_nominals() {
    use solve::SolveProblemShapeContractError as Shape;
    use solve::fmi::{FmiComponent, FmiComponentError};

    let mut model = model_with_one_state_run(false);
    model.problem.continuous.derivative_rhs = solve::ComputeBlock::default();
    assert!(matches!(
        model.problem.validate(),
        Err(Shape::DerivativeStateStorage { .. })
    ));
    assert!(!super::me_projection::me_refresh_admissible(&model.problem));
    assert!(matches!(
        FmiComponent::construct(model, vec![state_input()]),
        Err(FmiComponentError::InvalidSolve(_))
    ));

    let mut model = model_with_one_state_run(false);
    model.solver_nominals.clear();
    assert!(matches!(model.validate(), Err(Shape::SolverStorage { .. })));
    assert!(matches!(
        FmiComponent::construct(model, vec![state_input()]),
        Err(FmiComponentError::InvalidSolve(_))
    ));

    let mut model = model_with_one_state_run(false);
    model.solver_nominals[1] = 3.0;
    assert!(matches!(
        FmiComponent::construct(model, vec![state_input()]),
        Err(FmiComponentError::NominalMismatch { scalar: 1, .. })
    ));
    let mut input = state_input();
    input.nominal = Some(vec![1.0, 3.0].into());
    let mut model = model_with_one_state_run(false);
    model.solver_nominals[1] = 3.0;
    FmiComponent::construct(model, vec![input])
        .expect("both state derivatives and the declared scales agree");
}

fn component(delay_bearing: bool) -> solve::fmi::FmiComponent {
    solve::fmi::FmiComponent::construct(
        model_with_one_state_run(delay_bearing),
        vec![state_input()],
    )
    .expect("one state run is a complete inventory")
}

fn component_with_initialization() -> solve::fmi::FmiComponent {
    let mut model = model_with_one_state_run(false);
    let mut initialization = model.problem.initialization.clone().into_input();
    initialization.update_rhs = one_row_block();
    initialization.update_targets = vec![solve::ScalarSlot::Y {
        index: 0,
        byte_offset: 0,
    }];
    model.problem.initialization = solve::InitializationSolveSystem::construct(initialization)
        .expect("fixture initialization ownership is disjoint");
    solve::fmi::FmiComponent::construct(model, vec![state_input()])
        .expect("the initialization-bearing fixture is a checked component")
}

fn event_free_view(component: solve::fmi::FmiComponent) -> solve::fmi::FmiEventFreeCodegenView {
    component
        .into_codegen_view()
        .try_event_free()
        .expect("an event-free component narrows to the event-free view")
}

fn event_free_renderer() -> SolveTemplateRenderer {
    SolveTemplateRenderer::new_owned_with_fmi(event_free_view(component(false)))
        .expect("an event-free component renders")
}

fn artifact_identities() -> serde_json::Value {
    serde_json::json!({ "identities": { "fmu": "fmi-projection-fixture" } })
}

/// The renderer's input domain excludes a delay-bearing component: the only
/// way to reach `new_owned_with_fmi` is through the narrowing, and the
/// narrowing refuses with its own typed cause.
///
/// The cause is the kernel's event class, not the inventory entry it happens to
/// publish: what the templates cannot render is the delay behaviour itself.
#[test]
fn a_delay_bearing_component_reaches_no_renderer() {
    let component = component(true);
    assert!(component.max_step_duration().is_some());

    let rejected = component
        .into_codegen_view()
        .try_event_free()
        .map(|_| ())
        .expect_err("a runtime-event kernel has no storage-backed rendering");

    assert_eq!(
        rejected,
        solve::fmi::FmiEventFreeError::EventBearingKernel {
            class: solve::SolveEventClass::Runtime,
        }
    );
}

/// ME-PARAM-001: a state start assignment renders; the state is published
/// `initial="calculated"` without a start, since its value is assigned at
/// initialization rather than set by the environment.
#[test]
fn a_state_start_assignment_renders_as_a_calculated_state() {
    let view = event_free_view(component_with_initialization());
    let renderer = SolveTemplateRenderer::new_owned_with_fmi(view)
        .expect("a state start assignment is admitted by the C profile");
    let rendered = renderer
        .render("{{ fmi.variables[0].initial }}|{{ fmi.variables[0].start is defined }}")
        .expect("the narrowed view renders");
    assert_eq!(rendered, "calculated|false");
}

/// The positive control for the case above: an event-free component narrows,
/// and both built-in descriptions render from that one view with no predicate
/// of their own.
#[test]
fn the_builtin_fmi_descriptions_render_the_event_free_projection() {
    let component = component(false);
    assert!(component.max_step_duration().is_none());
    let renderer = SolveTemplateRenderer::new_owned_with_fmi(event_free_view(component))
        .expect("an event-free component renders");

    for target in ["fmi2", "fmi3"] {
        let rendered = renderer
            .render_with_name_and_artifact(
                builtin_template(target, "modelDescription.xml.jinja"),
                "FmiProjectionFixture",
                &artifact_identities(),
            )
            .unwrap_or_else(|error| panic!("{target} description renders: {error}"));
        assert!(
            rendered.contains("start=\"1"),
            "{target} description must emit the checked start: {rendered}"
        );
        assert!(
            !rendered.contains(solve::fmi::MAX_STEP_DURATION_NAME),
            "{target} description must not name a local this component does not publish: {rendered}"
        );
    }
}

/// FMI 2 sizes its scalar loop from each entry's storage run, so the run has to
/// survive into the render context of the narrowed view rather than being
/// rediscovered from the entry's name.
#[test]
fn the_fmi2_scalar_walk_reads_the_projected_storage_run() {
    let rendered = event_free_renderer()
        .render_with_name_and_artifact(
            builtin_template("fmi2", "modelDescription.xml.jinja"),
            "FmiProjectionFixture",
            &artifact_identities(),
        )
        .expect("FMI 2 description renders");

    assert!(rendered.contains("name=\"x[1]\""), "{rendered}");
    assert!(rendered.contains("name=\"x[2]\""), "{rendered}");
    assert!(rendered.contains("name=\"der(x[1])\""), "{rendered}");
}

fn render_description(component: solve::fmi::FmiComponent, target: &str) -> String {
    let rendered = SolveTemplateRenderer::new_owned_with_fmi(event_free_view(component))
        .expect("an event-free component renders")
        .render_with_name_and_artifact(
            builtin_template(target, "modelDescription.xml.jinja"),
            "FmiProjectionFixture",
            &artifact_identities(),
        );
    match rendered {
        Ok(description) => description,
        Err(error) => panic!("{target} description renders: {error}"),
    }
}

fn component_declaring(
    causality: solve::fmi::FmiCausality,
    declared: Option<solve::fmi::FmiDeclaredCausality>,
) -> solve::fmi::FmiComponent {
    let input = solve::fmi::FmiVariableInput {
        causality,
        declared_causality: declared,
        ..state_input()
    };
    solve::fmi::FmiComponent::construct(model_with_one_state_run(false), vec![input])
        .expect("one state run is a complete inventory")
}

/// A nested `output` exported `local` carries its declared prefix as a
/// namespaced annotation: FMI 2 after the type element of every scalar, FMI 3
/// as the first child of the tensor variable, ahead of its dimensions.
#[test]
fn a_nested_output_renders_its_declared_causality_annotation() {
    let declared = || {
        component_declaring(
            solve::fmi::FmiCausality::Local,
            Some(solve::fmi::FmiDeclaredCausality::Output),
        )
    };

    let fmi2 = render_description(declared(), "fmi2");
    let annotation = "<Annotations>\n        <Tool name=\"rumoca\">\n          \
                      <DeclaredCausality value=\"output\"/>\n        </Tool>\n      \
                      </Annotations>";
    for scalar in ["x[1]", "x[2]"] {
        let Some(start) = fmi2.find(&format!("<ScalarVariable name=\"{scalar}\"")) else {
            panic!("{scalar} is published: {fmi2}");
        };
        let variable = &fmi2[start..start + fmi2[start..].find("</ScalarVariable>").unwrap()];
        assert!(variable.contains("causality=\"local\""), "{variable}");
        let real = variable.find("<Real").expect("the type element");
        let annotated = variable.find(annotation).expect("the annotation");
        assert!(real < annotated, "{variable}");
    }
    assert_eq!(fmi2.matches(annotation).count(), 2, "{fmi2}");

    let fmi3 = render_description(declared(), "fmi3");
    assert!(
        fmi3.contains(
            "causality=\"local\" variability=\"continuous\" initial=\"exact\" \
             start=\"1.0 2.0\">\n      <Annotations>\n        \
             <Annotation type=\"rumoca.declaredCausality\">output</Annotation>\n      \
             </Annotations>\n      <Dimension start=\"2\"/>"
        ),
        "{fmi3}"
    );
    assert_eq!(fmi3.matches("<Annotations>").count(), 1, "{fmi3}");
}

/// A declaration whose exported causality states its prefix, and one with no
/// prefix, publish no annotation.
#[test]
fn an_exported_or_undeclared_causality_renders_no_annotation() {
    for (causality, declared) in [
        (solve::fmi::FmiCausality::Output, None),
        (solve::fmi::FmiCausality::Local, None),
    ] {
        for target in ["fmi2", "fmi3"] {
            let rendered = render_description(component_declaring(causality, declared), target);
            assert!(!rendered.contains("Annotation"), "{target}: {rendered}");
        }
    }
    let redundant = solve::fmi::FmiComponent::construct(
        model_with_one_state_run(false),
        vec![solve::fmi::FmiVariableInput {
            causality: solve::fmi::FmiCausality::Output,
            declared_causality: Some(solve::fmi::FmiDeclaredCausality::Output),
            ..state_input()
        }],
    );
    assert!(matches!(
        redundant,
        Err(solve::fmi::FmiComponentError::RedundantDeclaredCausality { .. })
    ));
}

/// The correlated component is the FMI path's only semantic input.
///
/// The compile-time half of this is on `new_owned_with_fmi` itself, which no
/// longer has a `Dae` parameter to mispair. This is the runtime half: the
/// render context an FMI target sees carries no DAE entry at all, so no
/// template can come to depend on one arriving beside the component.
#[test]
fn the_fmi_render_context_exposes_no_dae() {
    let renderer = event_free_renderer();

    assert_eq!(
        renderer
            .render("{{ dae is undefined }}|{{ fmi.variables | length }}")
            .expect("the probe template renders"),
        "true|1"
    );
}

/// A retained state-manifold projection is a runtime shape the shared ME
/// projection does not execute. The Solve admissibility gate refuses it, and
/// a checked component cannot even reach the renderer: the retained manifold
/// rows are initialization residuals, which the C profile narrowing refuses
/// first. The renderer's own refusal of the same shape is therefore a second,
/// independent guard behind a typed input it can no longer receive.
#[test]
fn a_state_manifold_projection_is_refused_before_any_byte() {
    let plain = model_with_one_state_run(false);
    assert!(super::me_projection::me_refresh_admissible(&plain.problem));

    let mut model = plain;
    let manifold = solve::ComputeBlock::from_scalar_program_block(
        solve::ScalarProgramBlock::with_source_span(
            vec![vec![
                solve::LinearOp::LoadY { dst: 0, index: 0 },
                solve::LinearOp::StoreOutput { src: 0 },
            ]],
            fixture_span()
                .require_provenance("FMI manifold fixture")
                .expect("fixture span is source-backed"),
        )
        .expect("fixture manifold residual is computable"),
    );
    let mut initialization = model.problem.initialization.clone().into_input();
    initialization.residual = manifold.clone();
    initialization.row_roles = vec![solve::InitializationRowRole::SurplusCheck];
    initialization.manifold_row_count = 1;
    model.problem.initialization = solve::InitializationSolveSystem::construct(initialization)
        .expect("the retained manifold row closes the initialization residual");
    model.problem.continuous.manifold_residual = manifold;
    model.problem.continuous.manifold_projection_plan = solve::AlgebraicProjectionPlan {
        blocks: (vec![solve::AlgebraicProjectionBlock {
            rows: vec![0],
            y_indices: vec![0],
            tearing: None,
            alternate_charts: Vec::new(),
        }])
        .into(),
    };
    model
        .problem
        .validate()
        .expect("the manifold-bearing fixture is a valid Solve problem");
    assert!(!super::me_projection::me_refresh_admissible(&model.problem));
    assert!(
        super::me_projection::me_refresh_admissible_with_state_manifold(&model.problem),
        "a target that projects onto the retained manifold itself admits its refresh"
    );

    let component = solve::fmi::FmiComponent::construct(model, vec![state_input()])
        .expect("the manifold-bearing fixture is a checked component");
    let error = component
        .into_codegen_view()
        .try_c()
        .expect_err("the C profile refuses the retained manifold initialization rows");
    assert!(
        error
            .to_string()
            .contains("C initialization cannot certify retained state-manifold rows"),
        "{error}"
    );
}

/// A chain of `depth` parameter bindings `p[k] = p[k-1] + 1` over one run of
/// `depth + 1` parameters, beside the state run.
fn component_with_binding_chain(depth: usize) -> solve::fmi::FmiComponent {
    chain_component(model_with_binding_chain(depth), depth)
}

/// The Solve model of [`component_with_binding_chain`].
fn model_with_binding_chain(depth: usize) -> solve::SolveModel {
    let mut model = model_with_one_state_run(false);
    let count = depth + 1;
    model.problem.layout = solve::VarLayout::from_parts(IndexMap::new(), 2, count);
    model.parameters = solve::SolveInitialValues::repeat(0.0, count).unwrap();
    model
        .problem
        .solve_layout
        .variable_storage_runs
        .push(solve::SolveVariableStorageRun {
            base: solve::ScalarSlot::P {
                index: 0,
                byte_offset: 0,
            },
            scalar_count: count,
            role: solve::SolveVariableStorageRole::Parameter,
            value_kind: solve::SolveVariableValueKind::Real,
        });
    model
        .problem
        .solve_layout
        .variable_declarations
        .push(solve::SolveVariableDeclaration::new(
            solve::SolveVariableStorageRole::Parameter,
            solve::SolveVariableValueKind::Real,
        ));
    model.problem.solve_layout.parameter_count = count;
    let programs = (1..count)
        .map(|k| {
            vec![
                solve::LinearOp::LoadP {
                    dst: 0,
                    index: k - 1,
                },
                solve::LinearOp::Const { dst: 1, value: 1.0 },
                solve::LinearOp::Binary {
                    dst: 2,
                    op: solve::BinaryOp::Add,
                    lhs: 0,
                    rhs: 1,
                },
                solve::LinearOp::StoreOutput { src: 2 },
            ]
        })
        .collect();
    let mut initialization = model.problem.initialization.clone().into_input();
    initialization.update_rhs = solve::ScalarProgramBlock::with_source_span(
        programs,
        fixture_span()
            .require_provenance("binding chain fixture")
            .expect("fixture span is source-backed"),
    )
    .expect("the chain is computable");
    initialization.update_targets = (1..count)
        .map(|index| solve::ScalarSlot::P {
            index,
            byte_offset: 8 * index,
        })
        .collect();
    model.problem.initialization = solve::InitializationSolveSystem::construct(initialization)
        .expect("each binding owns its own target");
    model
}

fn chain_component(model: solve::SolveModel, depth: usize) -> solve::fmi::FmiComponent {
    let count = depth + 1;
    let parameter = solve::fmi::FmiVariableInput {
        name: "p".to_string(),

        role: solve::SolveVariableStorageRole::Parameter,
        dimensions: vec![count as u32],
        start: vec![0.0; count].into(),
        causality: solve::fmi::FmiCausality::Parameter,
        variability: solve::fmi::FmiVariability::Fixed,
        ..state_input()
    };
    solve::fmi::FmiComponent::construct(model, vec![state_input(), parameter])
        .expect("the binding chain is a checked component")
}

/// SPEC_0044 ME-PROJ-005: the kernel of an FMI component, whose importer
/// orders its evaluations, refreshes from the committed seed; the kernel of a
/// lowered model without a component, whose target steps it, keeps its
/// integrator's warm start.
#[test]
fn the_refresh_source_names_who_orders_its_evaluations() {
    let seed_rule = |value: minijinja::Value| {
        value
            .get_attr("seed_rule")
            .expect("the refresh view states its seed rule")
            .to_string()
    };
    let model = model_with_binding_chain(1);
    let admitted = super::me_projection::AdmittedSolveModel::new(&model)
        .expect("the binding chain is admitted to the kernel");
    let lanes = super::me_projection::me_refresh_view(&admitted)
        .expect("the lane view builds")
        .value;
    assert_eq!(seed_rule(lanes), "IntegratorWarmStart");
    let view = chain_component(model_with_binding_chain(1), 1)
        .into_codegen_view()
        .try_c()
        .expect("the binding chain is a C component");
    let component = super::me_projection::me_refresh_view(&view)
        .expect("the FMI view builds")
        .value;
    assert_eq!(seed_rule(component), "CommittedAcceptedPoint");
}

/// A Solve target without an FMI component (a per-lane CUDA initialization)
/// runs the bindings in the order, with the levels and the lifecycle rows,
/// the FMI C profile admits on the same model.
#[test]
fn the_solve_binding_execution_is_the_fmi_c_profile_one() {
    for depth in [1, 3] {
        let model = model_with_binding_chain(depth);
        let lanes = solve::fmi::SolveBindingExecution::checked(&model)
            .expect("an acyclic parameter chain is admitted");
        let view = chain_component(model, depth)
            .into_codegen_view()
            .try_c()
            .expect("an acyclic parameter chain is admitted");
        assert_eq!(lanes.levels(), view.parameter_binding_levels());
        assert_eq!(
            serde_json::to_value(lanes.programs()).expect("programs serialize"),
            serde_json::to_value(view.parameter_binding_execution()).expect("programs serialize"),
        );
        let keys = serde_json::to_value(&lanes).expect("the view serializes");
        assert_eq!(keys["discrete_equations"], serde_json::json!([]));
        assert_eq!(keys["binding_levels"], serde_json::json!(depth));
    }
}

/// The runtime settles parameter bindings with at most
/// `ALGEBRAIC_REFRESH_MAX_ITERS` simultaneous sweeps; a chain deep enough to
/// exhaust them is refused rather than exported to settle where the linked
/// kernel fails (SPEC_0044 ME-PARAM-001).
#[test]
fn a_binding_chain_the_runtime_cannot_settle_is_refused() {
    let limit = rumoca_eval_solve::projection_policy::ALGEBRAIC_REFRESH_MAX_ITERS;
    let render = |depth| {
        let view = component_with_binding_chain(depth)
            .into_codegen_view()
            .try_c()
            .expect("an acyclic parameter chain is admitted");
        assert_eq!(view.parameter_binding_levels(), depth);
        SolveTemplateRenderer::new_owned_with_fmi(view)
    };
    assert!(
        render(limit - 1).is_ok(),
        "a chain within the sweep limit renders"
    );
    let error = render(limit)
        .map(|_| ())
        .expect_err("the runtime cannot settle it");
    assert!(
        error.to_string().contains(&format!(
            "parameter bindings form a dependency chain {limit} levels deep"
        )),
        "{error}"
    );
}

mod binding_execution;

#[test]
fn fmi_scalar_workspace_covers_assignments_and_all_tangent_modes() {
    let view = component(false).into_codegen_view().try_c().unwrap();
    let frames = solve::SpecializedFrames::from_linked_owners(
        view.pure_calls(),
        vec![],
        solve::SolvePureCallForms::Primal,
    )
    .unwrap();
    let workspace = |assignments, tangents| {
        view.workspace(
            assignments,
            tangents,
            &frames,
            rumoca_phase_workspace::place_workspace_ranges,
        )
    };
    for (assignments, tangents, cells) in [
        (0, [0; 3], 1u64),
        (9, [2, 4, 3], 9),
        (3, [2, 7, 5], 7),
        (1, [4, 2, 6], 6),
        (3, [8, 2, 1], 8),
    ] {
        let plan = serde_json::to_value(workspace(assignments, tangents).unwrap()).unwrap();
        assert_eq!(
            plan["step_offset"].as_u64().unwrap() - plan["scalar_offset"].as_u64().unwrap(),
            8 * cells
        );
    }
    assert!(workspace(usize::MAX, [0; 3]).is_err());
}

#[test]
fn scalar_event_workspace_keeps_the_discrete_snapshot_live_during_evaluation() {
    let mut model = model_with_one_state_run(false);
    model.problem.events.condition_memory_parameter_indices = vec![0];
    let discrete = &mut model.problem.discrete;
    discrete.rhs = one_row_block();
    discrete.update_targets = vec![solve::ScalarSlot::P {
        index: 0,
        byte_offset: 0,
    }];
    discrete.row_roles = vec![solve::DiscreteRowRole::PulseConditionMemory];
    discrete.pre_modes = vec![solve::DiscreteEventPreMode::default()];
    discrete.observation_refresh = vec![false];
    discrete.integrator_history_effects = vec![solve::IntegratorHistoryEffect::default()];
    discrete.clock_owners = vec![None];

    let view = solve::fmi::FmiComponent::construct(model, vec![state_input()])
        .unwrap()
        .into_codegen_view()
        .try_c()
        .unwrap();
    let frames = solve::SpecializedFrames::from_linked_owners(
        view.pure_calls(),
        vec![],
        solve::SolvePureCallForms::Primal,
    )
    .unwrap();
    let plan = view
        .workspace(
            0,
            [0; 3],
            &frames,
            rumoca_phase_workspace::place_workspace_ranges,
        )
        .unwrap();
    let layout = serde_json::to_value(&plan).unwrap();
    let (_, events) = plan.into_events().expect("scalar event placement");
    assert_eq!(layout["typed_offset"], events.bytes().unwrap());
    let offsets = serde_json::to_value(events).unwrap();
    assert_ne!(offsets["discrete"], offsets["registers"]);

    // Preserve the extent but force simultaneous values to share the same base.
    let overlap = view.workspace(0, [0; 3], &frames, |ranges| {
        let (_, extent) = rumoca_phase_workspace::place_workspace_ranges(ranges)?;
        Some((vec![0; ranges.len()], extent))
    });
    assert!(overlap.is_err());
}
