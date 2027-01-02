//! Reusable solve-target template renderer: one typed context, many
//! template strings (split from `codegen/mod.rs` to stay under the
//! SPEC_0021 file-size limit).

mod fixed_calls;

use std::sync::LazyLock;

use minijinja::{Environment, Value};
use rumoca_ir_dae as dae;
use rumoca_ir_solve as solve;

use super::render_solve;
use super::scalar_program_plan::RegisterNumbering;
use super::{
    CodegenError, LazyDerivativeNodesValue, LazyScalarRowsValue, create_environment,
    dae_template_json_for_solve_context, solve_template_blocks_value,
};
use crate::views::solve_variables::solve_variables;

// Shared partials and filters belong to the compiler build. Each export still
// supplies its own checked context and compiles only its requested root text.
static SOLVE_ENVIRONMENT: LazyLock<Environment<'static>> = LazyLock::new(create_environment);

fn typed_call_context(
    model: &std::sync::Arc<solve::SolveModel>,
    emit_directional: bool,
    host_forks: Option<&solve::SolveHostForks>,
    calls: crate::CudaLaneCalls<'_>,
) -> Result<Value, CodegenError> {
    let pure_calls = super::pure_call_families::PureCallFamilies::for_model(
        &model.pure_calls,
        &model.problem,
        &model.artifacts,
        emit_directional,
        host_forks,
        calls,
    )?;
    let assertions = super::fmi_c_assertions::observations(&model.problem, &model.pure_calls)?;
    Ok(minijinja::context! {
        typed_pure_calls => pure_calls.owners_value(),
        typed_directional_calls => pure_calls.directional_value(),
        typed_reverse_call => pure_calls.reverse_lookup(model.clone()),
        typed_pullback_call => pure_calls.pullback_lookup(model.clone(), calls.differentiation)?,
        typed_device_closure => pure_calls.device_closure(model.clone()),
        pure_call_symbols => pure_calls.symbols_value(),
        pure_call_variants => pure_calls.variants_value(),
        lane_call_entry => pure_calls.lane_call_entries(),
        lane_integer_tables => pure_calls.lane_integer_tables(),
        fmi_packed_scalar_callee => pure_calls.packed_scalar_callees(Default::default()),
        typed_literal_owners => pure_calls.typed_literal_owners_value(),
        fmi_bound_scalar_callee => pure_calls.bound_scalar_callees(Default::default()),
        fmi_assertion_observations => assertions,
    })
}

#[derive(Debug)]
pub struct SolveTemplateRenderer {
    context: Value,
    unlowered_derivative: Option<super::solve_lazy::UnloweredRow>,
    /// The typed sources an explicit-RHS host is admitted on: the complete
    /// model and, when this renderer was built with the refresh view
    /// (`me_projection::MeRefreshView`), that view's facts; `None` for a
    /// renderer without a complete model, so an explicit-RHS host is refused
    /// rather than admitted by default.
    host: Option<super::explicit_host::HostSources>,
}

impl SolveTemplateRenderer {
    /// Complete solver-model view for custom execution templates. Callers keep
    /// the original DAE separately for source analysis; the optional DAE view
    /// supplied here is the exact prepared source used during lowering.
    pub fn new_owned_model(
        model: std::sync::Arc<solve::SolveModel>,
        dae_model: Option<&dae::Dae>,
    ) -> Result<Self, CodegenError> {
        Self::owned_model(model, dae_model, 0)
    }

    fn owned_model(
        model: std::sync::Arc<solve::SolveModel>,
        dae_model: Option<&dae::Dae>,
        local_budget: u64,
    ) -> Result<Self, CodegenError> {
        let model_entry = super::solve_lazy::model_value(model.clone())?;
        let handle = super::solve_lazy::SolveRenderHandle::Model(model.clone());
        let renderer = solve_render_context_value_with_handles(
            handle,
            None,
            dae_model.map(checked_dae_template_value).transpose()?,
            local_budget,
        )?;
        Ok(Self {
            context: minijinja::context! { solve_model => model_entry, ..renderer.context },
            host: Some(super::explicit_host::HostSources {
                model,
                refresh: None,
            }),
            ..renderer
        })
    }

    /// [`Self::new_owned_model`] with the ME refresh view of the
    /// model (`me_refresh`), for a target that compiles the shared projection
    /// kernel for a device (`fmi-me-projection.jinja`: `device_instance` and
    /// `device_kernel`), the admitted parameter bindings its includer renders
    /// `rmc_apply_updates` from (`me_bindings`,
    /// [`solve::fmi::SolveBindingExecution`]), and the pure-call families its
    /// programs and typed functions name and the assertion observations of
    /// its pure calls, as the FMI renderer supplies them. The model is
    /// admitted to the C kernel first (`AdmittedSolveModel`), so a model the
    /// kernel refuses renders nothing.
    pub fn new_owned_model_with_me_projection(
        model: std::sync::Arc<solve::SolveModel>,
        dae_model: Option<&dae::Dae>,
        host_forks: Option<&solve::SolveHostForks>,
    ) -> Result<Self, CodegenError> {
        Self::new_owned_model_with_target_projection(model, dae_model, host_forks, None)
    }

    /// Prepare the shared projection with the target's checked call layout.
    pub fn new_owned_model_with_target_projection(
        model: std::sync::Arc<solve::SolveModel>,
        dae_model: Option<&dae::Dae>,
        host_forks: Option<&solve::SolveHostForks>,
        target: Option<&solve::SolveTargetProfile>,
    ) -> Result<Self, CodegenError> {
        Self::new_owned_model_with_projection_and_maps(model, dae_model, host_forks, target, None)
    }

    pub fn new_owned_model_with_projection_and_maps(
        model: std::sync::Arc<solve::SolveModel>,
        dae_model: Option<&dae::Dae>,
        host_forks: Option<&solve::SolveHostForks>,
        target: Option<&solve::SolveTargetProfile>,
        cuda_maps: Option<(&solve::SolveTargetProfile, &crate::CudaMapLaunch)>,
    ) -> Result<Self, CodegenError> {
        Self::new_owned_model_with_projection_calls(
            model,
            dae_model,
            host_forks,
            crate::CudaLaneCalls {
                packed: target,
                maps: cuda_maps,
                ..Default::default()
            },
        )
    }

    /// Admit the ME projection and bind its typed calls with the selected lane placement.
    pub fn new_owned_model_with_projection_calls(
        model: std::sync::Arc<solve::SolveModel>,
        dae_model: Option<&dae::Dae>,
        host_forks: Option<&solve::SolveHostForks>,
        deployment: crate::CudaLaneCalls<'_>,
    ) -> Result<Self, CodegenError> {
        let admitted = super::me_projection::AdmittedSolveModel::new(model.as_ref())?;
        let refresh = super::me_projection::me_refresh_view(&admitted)?;
        let me_refresh = refresh.value;
        let me_bindings = Value::from_serialize(admitted.bindings());
        let calls = typed_call_context(&model, refresh.emits_directional, host_forks, deployment)?;
        let renderer = Self::owned_model(model.clone(), dae_model, deployment.local_budget())?;
        let host = super::explicit_host::HostSources {
            model,
            refresh: Some(std::sync::Arc::new(refresh.admission)),
        };
        let host_shared_refresh = super::explicit_host::shared_refresh(&host)?;
        let context = minijinja::context! {
            host_shared_refresh => host_shared_refresh,
            me_refresh => me_refresh,
            me_bindings => me_bindings,
            ..renderer.context
        };
        Ok(Self {
            context: minijinja::value::merge_maps([calls, context]),
            host: Some(host),
            ..renderer
        })
    }

    /// Bind the selected typed calls for a lane with an exact assignment refresh.
    pub fn new_owned_model_with_lane_calls(
        model: std::sync::Arc<solve::SolveModel>,
        dae_model: Option<&dae::Dae>,
        deployment: crate::CudaLaneCalls<'_>,
    ) -> Result<Self, CodegenError> {
        let calls = typed_call_context(&model, false, None, deployment)?;
        let renderer = Self::owned_model(model, dae_model, deployment.local_budget())?;
        Ok(Self {
            context: minijinja::value::merge_maps([calls, renderer.context]),
            ..renderer
        })
    }

    /// Select the numeric CasADi affine refresh path on a complete model.
    /// The gate admits the issued steps and both complete plans first
    /// (`admit_casadi_host`); the template only prints them.
    pub fn with_casadi_affine_refresh(&self) -> Result<Self, CodegenError> {
        self.require_scalar_derivative_programs()?;
        Ok(Self {
            context: minijinja::context! {
                casadi_affine_derivative => true,
                ..self.context.clone()
            },
            unlowered_derivative: self.unlowered_derivative,
            host: self.host.clone(),
        })
    }

    pub fn new(
        problem: &solve::SolveProblem,
        artifacts: &solve::SolveArtifacts,
        model_name: &str,
    ) -> Result<Self, CodegenError> {
        solve_render_context_value_with_dae(problem, artifacts, Some(model_name), None)
    }

    /// Renderer over typed inputs that also exposes the (scalarized) DAE to
    /// templates and applies the external-function guard per render. This is
    /// the multi-file target path: one context, many template strings.
    pub fn new_with_dae(
        problem: &solve::SolveProblem,
        artifacts: &solve::SolveArtifacts,
        dae_model: &dae::Dae,
    ) -> Result<Self, CodegenError> {
        let dae_entry = checked_dae_template_value(dae_model)?;
        solve_render_context_value_with_dae(problem, artifacts, None, Some(dae_entry))
    }

    /// Build a renderer by taking ownership of the lowered Solve IR and the
    /// model's pure-call owners from the same Solve lowering, so scalar
    /// targets inline `PureCall` ops instead of refusing the programs that
    /// contain them. Target builders that do not reuse these values avoid
    /// cloning the complete program and artifact graphs into the context.
    pub fn new_owned_with_dae_and_calls(
        problem: solve::SolveProblem,
        artifacts: solve::SolveArtifacts,
        pure_calls: solve::SolvePureCallTable,
        dae_model: &dae::Dae,
    ) -> Result<Self, CodegenError> {
        let dae_entry = checked_dae_template_value(dae_model)?;
        let handle = super::solve_lazy::SolveRenderHandle::standalone_with_calls(
            std::sync::Arc::new(problem),
            std::sync::Arc::new(artifacts),
            std::sync::Arc::new(pure_calls),
        );
        solve_render_context_value_with_handles(handle, None, Some(dae_entry), 0)
    }

    /// [`Self::new`] with the model's pure-call owners (see
    /// [`Self::new_owned_with_dae_and_calls`]).
    pub fn new_owned_with_calls(
        problem: solve::SolveProblem,
        artifacts: solve::SolveArtifacts,
        pure_calls: solve::SolvePureCallTable,
        model_name: &str,
    ) -> Result<Self, CodegenError> {
        let handle = super::solve_lazy::SolveRenderHandle::standalone_with_calls(
            std::sync::Arc::new(problem),
            std::sync::Arc::new(artifacts),
            std::sync::Arc::new(pure_calls),
        );
        solve_render_context_value_with_handles(handle, Some(model_name), None, 0)
    }

    /// Renderer for one checked FMI component. The FMI entry is the opaque
    /// constructor-validated metadata/storage binding; Solve operations remain
    /// lazy so large tensor programs are not materialized as template maps.
    ///
    /// The correlated view is the **only** input. Its retained kernel supplies
    /// the Solve program and the artifacts, so no second argument can pair this
    /// metadata with a different model, and the FMI templates read no DAE at
    /// all, so this path builds no DAE template context and takes no `Dae`
    /// argument that could be an unrelated model:
    ///
    /// ```compile_fail
    /// # use rumoca_phase_codegen::SolveTemplateRenderer;
    /// fn pair(
    ///     component: rumoca_ir_solve::fmi::FmiEventFreeCodegenView,
    ///     foreign: &rumoca_ir_dae::Dae,
    /// ) {
    ///     let _ = SolveTemplateRenderer::new_owned_with_fmi(component, foreign);
    /// }
    /// ```
    ///
    /// Should an FMI template ever need a DAE fact, it must travel inside the
    /// correlated component rather than arrive beside it.
    ///
    /// The consuming C profile proves event freedom or parameter-dependent
    /// assertions before this renderer exists. The original event-free view
    /// converts after checking the same parameter-initialization profile.
    pub fn new_owned_with_fmi(
        component: impl TryInto<solve::fmi::FmiCCodegenView, Error: std::fmt::Display>,
    ) -> Result<Self, CodegenError> {
        let component = component
            .try_into()
            .map_err(|error| CodegenError::template(error.to_string()))?;
        // An FMU's C sources carry no device instruction sequence: a table
        // that holds one is refused here.
        component
            .admit_device_arithmetic()
            .map_err(|error| CodegenError::template(error.to_string()))?;
        require_builtin_fmi_template_domain(component.problem())?;
        let fixed_booleans = component.immutable_boolean_parameters().collect();
        let refresh = super::me_projection::me_refresh_view(&component)?;
        let requests_serialized_state =
            component.requests_serialized_state() && !refresh.admission.switching;
        let tangents = super::fmi_tangents::value(&component)?;
        let fmi_dae = super::fmi_dae::value(&component)?;
        let emit_directional =
            refresh.emits_directional || tangents.available || fmi_dae.directional;
        let (pure_calls, specialized_frames) =
            super::pure_call_families::PureCallFamilies::for_fmi_model(
                &component,
                &fixed_booleans,
                emit_directional,
                &fmi_dae.blocks,
            )?;
        let me_refresh = refresh.value;
        let fmi_tangents = tangents.value;
        let assertion_observations =
            super::fmi_c_assertions::observations(component.problem(), component.pure_calls())?;
        let assertion_messages = super::fmi_c_assertions::messages(component.problem())?;
        let assertion_message_rows = assertion_messages.rows_value(RegisterNumbering::CKernel)?;
        let assertion_messages = Value::from_serialize(&assertion_messages.parts);
        let call_real_bits = match component.pure_calls().arithmetic().real_format() {
            solve::SolveRealFormat::Binary32 => 32,
            solve::SolveRealFormat::Binary64 => 64,
        };
        let workspace = component
            .workspace(
                refresh.assignment_registers,
                tangents.registers,
                &specialized_frames,
                rumoca_phase_workspace::place_workspace_ranges,
            )
            .map_err(|span| CodegenError::UnboundedFmiWorkspace { span })?;
        let fmi_workspace = Value::from_serialize(&workspace);
        let assignment_registers_local =
            component.keeps_scalar_registers_local(refresh.assignment_registers);
        let (event_regions, event_workspace) =
            super::event_conditional_regions::event_values(workspace);
        let reusable_pure_calls = Value::from_serialize(component.reusable_pure_calls());
        let typed_literal_owners = pure_calls.typed_literal_owners_value();
        let handle = super::solve_lazy::SolveRenderHandle::fmi(component);
        let fmi = handle.fmi_value()?;
        require_dense_value_references(&fmi)?;
        let text_starts = super::fmi_c_assertions::text_starts(&fmi)?;
        let portable_state = requests_serialized_state
            && (!refresh.retains_affine_factors || text_starts.is_empty());
        let mut renderer = solve_render_context_value_with_handles(handle, None, None, 0)?;
        renderer.context = minijinja::context! {
            fmi_call_real_bits => call_real_bits,
            typed_pure_calls => pure_calls.owners_value(),
            typed_directional_calls => pure_calls.directional_value(),
            pure_call_symbols => pure_calls.symbols_value(),
            pure_call_variants => pure_calls.variants_value(),
            reusable_pure_calls => reusable_pure_calls,
            typed_literal_owners => typed_literal_owners,
            fmi_workspace => fmi_workspace,
            fmi_assignment_registers_local => assignment_registers_local,
            fmi_event_regions => event_regions,
            fmi_event_workspace => event_workspace,
            fmi_packed_scalar_callee => pure_calls.packed_scalar_callees(fixed_booleans.clone()),
            fmi_bound_scalar_callee => pure_calls.bound_scalar_callees(fixed_booleans),
            fmi_assertion_observations => assertion_observations,
            fmi_assertion_messages => assertion_messages,
            fmi_assertion_message_rows => assertion_message_rows,
            fmi_text_starts => text_starts,
            fmi_portable_state => portable_state,
            me_refresh => me_refresh,
            fmi_tangents => fmi_tangents,
            dae_mode => fmi_dae.value,
            ..renderer.context
        };
        Ok(renderer)
    }

    /// Supply the target's Integer deployment for a separately prepared scalar ABI.
    #[must_use]
    pub fn with_integer_deployment(self, deployment: solve::SolveIntegerDeployment) -> Self {
        let owners = self.host.as_ref().map(|host| host.model.pure_calls.clone());
        let floor_owners = owners.clone();
        let scalar_integer_floor_shift = Value::from_function(move |owner: usize, index: usize| {
            let shift = floor_owners
                .as_ref()
                .and_then(|table| table.owners().get(owner))
                .and_then(|owner| owner.body().integer_floor_shifts(deployment).remove(&index));
            Value::from_serialize(shift)
        });
        let mask_owners = owners.clone();
        let scalar_integer_low_mask = Value::from_function(move |owner: usize| {
            mask_owners
                .as_ref()
                .and_then(|table| table.owners().get(owner))
                .is_some_and(|owner| owner.body().proves_low_word_mask(deployment))
        });
        let word = solve::SolveIntegerDomain::construct(i32::MIN.into(), i32::MAX.into())
            .expect("the signed word domain is nonempty");
        let scalar_integer_word =
            Value::from_function(move |owner: usize, bounds: Vec<Vec<i64>>| {
                let Ok(bounds) = bounds
                    .into_iter()
                    .map(<[i64; 2]>::try_from)
                    .collect::<Result<Vec<_>, _>>()
                else {
                    return false;
                };
                deployment != solve::SolveIntegerDeployment::Wide
                    && owners
                        .as_ref()
                        .and_then(|table| table.owners().get(owner))
                        .is_some_and(|owner| {
                            owner.body().proves_scalar_integer_domain(&bounds, word)
                        })
            });
        Self {
            context: minijinja::context! {
                scalar_integer_word,
                scalar_integer_floor_shift,
                scalar_integer_low_mask,
                ..self.context
            },
            ..self
        }
    }

    /// This renderer with `source_location(span)`, which names a span of the
    /// compiled sources `sources` as `file:line:column`. A template without
    /// it keeps the span's byte range.
    #[must_use]
    pub fn with_source_map(self, sources: &rumoca_core::SourceMap) -> Self {
        let locations =
            super::source_locations::SourceLocations(std::sync::Arc::new(sources.clone()));
        Self {
            context: minijinja::context! {
                source_location => Value::from_object(locations),
                ..self.context
            },
            ..self
        }
    }

    pub fn render(&self, template: &str) -> Result<String, CodegenError> {
        Ok(SOLVE_ENVIRONMENT.render_named_str("inline", template, &self.context)?)
    }

    /// Render independent checked Solve products as one translation unit.
    /// Each entry owns its artifact metadata and state layout. One render
    /// records the union of helper calls for the entire file.
    pub fn render_collection<T: serde::Serialize>(
        template: &str,
        entries: &[(T, Self)],
    ) -> Result<String, CodegenError> {
        let units = entries
            .iter()
            .map(|(artifact, renderer)| {
                minijinja::context! {
                    artifact => Value::from_serialize(artifact),
                    ..renderer.context.clone()
                }
            })
            .collect::<Vec<_>>();
        let context = minijinja::context! { solve_units => units };
        Ok(SOLVE_ENVIRONMENT.render_named_str("inline", template, context)?)
    }

    /// Admit the issued view for the built-in C ODE target before any file is
    /// written (`explicit_host::c_ode`); the template only prints it.
    pub fn admit_c_ode_host(&self) -> Result<(), CodegenError> {
        super::explicit_host::c_ode(self.host.as_ref())
    }

    /// Admit the issued view for the built-in Rust ODE target before any file
    /// is written (`explicit_host::rust_ode`); the template only prints it.
    pub fn admit_rust_ode_host(&self) -> Result<(), CodegenError> {
        super::explicit_host::rust_ode(self.host.as_ref())
    }

    /// Admit the issued view for the built-in CasADi ODE target, with or
    /// without its numeric affine refresh, before any file is written
    /// (`explicit_host::casadi`); the template only prints it.
    pub fn admit_casadi_host(&self, affine: bool) -> Result<(), CodegenError> {
        super::explicit_host::casadi(self.host.as_ref(), affine)
    }

    /// Admit the derivative programs for a target that requests scalar fallback.
    /// The same checked scalar view is retained in this renderer and consumed
    /// by its templates; admission performs no second expansion.
    pub fn require_scalar_derivative_programs(&self) -> Result<(), CodegenError> {
        match &self.unlowered_derivative {
            Some(row) => Err(row.error("scalar.derivative_rhs")),
            None => Ok(()),
        }
    }

    pub fn render_with_name(
        &self,
        template: &str,
        model_name: &str,
    ) -> Result<String, CodegenError> {
        self.render_with_name_and_artifact(template, model_name, &())
    }

    /// Render with immutable package metadata in addition to the checked FMI
    /// and Solve products. Package identities are minted once by the generic
    /// artifact layer; FMI templates consume them without inventing a second
    /// identity source.
    pub fn render_with_name_and_artifact<T: serde::Serialize>(
        &self,
        template: &str,
        model_name: &str,
        artifact: &T,
    ) -> Result<String, CodegenError> {
        let context = minijinja::context! {
            model_name => model_name,
            artifact => Value::from_serialize(artifact),
            ..self.context.clone()
        };
        Ok(SOLVE_ENVIRONMENT.render_named_str("inline", template, context)?)
    }
}

/// Prove the complete current built-in FMI template domain before a renderer
/// exists. The event/storage inventory is already carried by the input
/// type-state, and the algebraic refresh is admitted only by its checked ME
/// refresh view; this owns the remaining Solve capabilities the C templates do
/// not implement. The state-derivative kernel evaluates a linear-solve
/// component with the kernel's dense elimination (`linear_solve_kernel`); the
/// residual, projection, and initialization blocks, whose directional
/// derivatives the C templates also render, do not.
pub(super) fn require_builtin_fmi_template_domain(
    problem: &solve::SolveProblem,
) -> Result<(), CodegenError> {
    let continuous = &problem.continuous;
    if continuous.implicit_rhs.uses_linear_solve_component()
        || continuous.residual.uses_linear_solve_component()
        || continuous.manifold_residual.uses_linear_solve_component()
        || problem
            .initialization
            .residual()
            .uses_linear_solve_component()
    {
        return Err(CodegenError::dae_preparation_failed(
            "built-in FMI templates implement tensor linear-solve components only in the \
             state-derivative kernel",
            None,
        ));
    }
    Ok(())
}

/// The C components index their value-reference table by the FMI 3 value
/// reference itself: time is 0, the variables are `1..=N` in inventory order
/// and the state derivatives start at `N + 1`. Refuse any other numbering
/// rather than emit a table that would read the wrong storage.
fn require_dense_value_references(fmi: &Value) -> Result<(), CodegenError> {
    let refuse =
        || CodegenError::template("FMI value references are not dense from 1 in inventory order");
    let mut expected = 1_i64;
    for variable in fmi.get_attr("variables")?.try_iter()? {
        if variable.get_attr("value_reference_fmi3")?.as_i64() != Some(expected) {
            return Err(refuse());
        }
        expected += 1;
    }
    if fmi
        .get_attr("derivative_value_reference_base_fmi3")?
        .as_i64()
        != Some(expected)
    {
        return Err(refuse());
    }
    Ok(())
}

fn checked_dae_template_value(dae: &dae::Dae) -> Result<Value, CodegenError> {
    Ok(Value::from_serialize(dae_template_json_for_solve_context(
        dae,
    )?))
}

pub(super) fn solve_render_context_value(
    solve_problem: &solve::SolveProblem,
    artifacts: &solve::SolveArtifacts,
    model_name: Option<&str>,
) -> Result<Value, CodegenError> {
    solve_render_context_value_with_dae(solve_problem, artifacts, model_name, None)
        .map(|renderer| renderer.context)
}

fn solve_render_context_value_with_dae(
    solve_problem: &solve::SolveProblem,
    artifacts: &solve::SolveArtifacts,
    model_name: Option<&str>,
    dae_entry: Option<Value>,
) -> Result<SolveTemplateRenderer, CodegenError> {
    solve_render_context_value_with_handles(
        super::solve_lazy::SolveRenderHandle::standalone(
            std::sync::Arc::new(solve_problem.clone()),
            std::sync::Arc::new(artifacts.clone()),
        ),
        model_name,
        dae_entry,
        0,
    )
}

/// Default value of every compiled parameter slot (`P` layout order), from
/// each parameter's statically evaluated binding (else start) values in the DAE
/// template context. `None` where no value is statically known (a parameter
/// computed by initialization, an input, a discrete or relation-memory slot),
/// so a target can emit NaN there and let `init_params` fill computed slots.
fn parameter_defaults(problem: &solve::SolveProblem, dae_entry: &Value) -> Vec<Option<f64>> {
    let mut defaults = vec![None; problem.layout.p_scalars()];
    let Ok(variables) = dae_entry.get_attr("variables").and_then(|v| v.try_iter()) else {
        return defaults;
    };
    for variable in variables {
        let Some(name) = variable
            .get_attr("name")
            .ok()
            .and_then(|n| n.as_str().map(str::to_owned))
        else {
            continue;
        };
        let Some(solve::ScalarSlot::P { index, .. }) = problem.layout.binding(&name) else {
            continue;
        };
        let Ok(attributes) = variable.get_attr("attributes") else {
            continue;
        };
        let values = ["binding_values", "start_values"]
            .into_iter()
            .filter_map(|key| attributes.get_attr(key).ok())
            .find(|values| !values.is_none() && !values.is_undefined());
        let Some(values) = values.and_then(|v| v.try_iter().ok()) else {
            continue;
        };
        for (offset, value) in values.enumerate() {
            if let Some(slot) = defaults.get_mut(index + offset) {
                *slot = f64::try_from(value).ok();
            }
        }
    }
    defaults
}

/// Whether each compiled parameter slot (`P` layout order) holds an external
/// input scalar, array elements included.
fn parameter_inputs(problem: &solve::SolveProblem) -> Vec<bool> {
    let mut inputs = vec![false; problem.layout.p_scalars()];
    for run in &problem.solve_layout.variable_storage_runs {
        if run.role != solve::SolveVariableStorageRole::ExternalInput {
            continue;
        }
        if let solve::ScalarSlot::P { index, .. } = run.base {
            for slot in inputs.iter_mut().skip(index).take(run.scalar_count) {
                *slot = true;
            }
        }
    }
    inputs
}

/// The scalar name of every compiled parameter slot (`P` layout order), from
/// the layout's scalar bindings; `None` for a slot no scalar name binds.
fn parameter_names(problem: &solve::SolveProblem) -> Vec<Option<String>> {
    let mut names = vec![None; problem.layout.p_scalars()];
    for (name, slot) in problem.layout.bindings() {
        if problem.layout.shape(name.as_str()).is_some() {
            continue; // an array base name; its scalars carry the element names
        }
        if let solve::ScalarSlot::P { index, .. } = slot
            && let Some(entry) = names.get_mut(*index)
        {
            *entry = Some(name.as_str().to_string());
        }
    }
    names
}

/// Generated code has no calling convention for a record field's assigned
/// state (#686): every Solve text target refuses a model whose calls hand one
/// across, before its template sees the call, rather than print the call
/// without the check at the read.
fn refuse_assigned_state_calls(
    handle: &super::solve_lazy::SolveRenderHandle,
) -> Result<(), CodegenError> {
    let call = [handle.inlined_pure_calls(), handle.pure_calls()]
        .into_iter()
        .flatten()
        .find_map(solve::SolvePureCallTable::first_assigned_state_call);
    match call {
        Some(span) => Err(CodegenError::dae_preparation_failed(
            "unsupported-feature:call_assigned_states: a record field checked where it is read \
             (#686) is not supported in generated code",
            Some(span),
        )),
        None => Ok(()),
    }
}

fn refuse_runtime_tensor_calls(
    handle: &super::solve_lazy::SolveRenderHandle,
) -> Result<(), CodegenError> {
    let runtime = [handle.inlined_pure_calls(), handle.pure_calls()]
        .into_iter()
        .flatten()
        .find_map(solve::SolvePureCallTable::first_runtime_tensor);
    match runtime {
        Some(span) => Err(CodegenError::dae_preparation_failed(
            "unsupported-feature:runtime_tensor: generated code requires fixed tensor shapes",
            Some(span),
        )),
        None => Ok(()),
    }
}

fn solve_render_context_value_with_handles(
    handle: super::solve_lazy::SolveRenderHandle,
    model_name: Option<&str>,
    dae_entry: Option<Value>,
    local_budget: u64,
) -> Result<SolveTemplateRenderer, CodegenError> {
    // Lazy `solve` / `solve_derivative_nodes` (see `solve_lazy`): structural
    // fields serialize on demand and op lists materialize one op at a time, so a
    // ~150k-op model costs O(one program) here instead of ~5 GB of eager `Value`
    // materialization (`from_serialize(solve_problem)` alone was ~4.7 GB).
    refuse_assigned_state_calls(&handle)?;
    refuse_runtime_tensor_calls(&handle)?;
    let fmi_entry = handle.fmi_value()?;
    let solve_problem = handle.problem();
    if solve_problem
        .discrete
        .structured_updates
        .iter()
        .any(|update| matches!(update.role, solve::DiscreteRowRole::QuotientMemory { .. }))
    {
        return Err(CodegenError::template(
            "generated Solve targets do not yet support certified structured quotient initialization".to_string()));
    }
    let artifacts = handle.artifacts();
    let (solve_value, artifacts_value) = super::solve_lazy::solve_and_artifacts(handle.clone())?;
    let prepared_blocks = solve_template_blocks_value(&handle, local_budget)?;
    let solve_events = solve_events_value(&handle);
    let unlowered_derivative = prepared_blocks.unlowered_derivative;
    let solve_blocks = prepared_blocks.value;
    let derivative_nodes = Value::from_object(LazyDerivativeNodesValue::new(
        solve_problem.continuous.derivative_rhs.clone(),
    ));
    let has_implicit_rows = solve_problem.continuous.implicit_rhs.len()? > 0;
    let implicit_rows = Value::from_object(LazyScalarRowsValue::new(
        solve_problem.continuous.implicit_rhs.clone(),
    )?);
    let implicit_jacobian_rows = if !has_implicit_rows {
        Value::from_object(render_solve::SolveRowsValue::new(Vec::new()))
    } else if artifacts
        .continuous
        .implicit_jacobian_v_scalar
        .programs()
        .is_empty()
    {
        Value::from_object(LazyScalarRowsValue::new(
            artifacts.continuous.implicit_jacobian_v.clone(),
        )?)
    } else {
        Value::from_object(render_solve::SolveRowsValue::from_block(
            &artifacts.continuous.implicit_jacobian_v_scalar,
        ))
    };
    let full_jacobian_rows = solve_full_jacobian_rows(&artifacts.continuous)?;
    let mut context = minijinja::context! {
        solve_parameter_names => Value::from(parameter_names(solve_problem)),
        solve_parameter_inputs => Value::from(parameter_inputs(solve_problem)),
        fmi => fmi_entry,
        solve => solve_value.clone(),
        solve_artifacts => artifacts_value,
        ir => solve_value,
        ir_kind => "solve",
        solve_blocks => solve_blocks,
        solve_events => solve_events,
        solve_derivative_nodes => derivative_nodes,
        solve_implicit_rows => implicit_rows,
        solve_jacobian_rows => implicit_jacobian_rows,
        solve_full_jacobian_rows => full_jacobian_rows,
    };
    if let Some(name) = model_name {
        context = minijinja::context! { model_name => name, ..context };
    }
    // The DAE and the facts derived from it are in the context only when the
    // target reads the DAE: a template that uses them without declaring it
    // reads an undefined value, which the strict environment refuses, instead
    // of silently printing empty defaults or variables.
    if let Some(dae_entry) = dae_entry {
        context = minijinja::context! {
            solve_parameter_defaults => Value::from(parameter_defaults(solve_problem, &dae_entry)),
            solve_variables => Value::from_serialize(solve_variables(solve_problem, &dae_entry)),
            dae => dae_entry,
            ..context
        };
    }
    Ok(SolveTemplateRenderer {
        context: with_row_real(context, solve_problem.row_arithmetic.real_format()),
        unlowered_derivative,
        host: None,
    })
}

fn solve_full_jacobian_rows(
    artifacts: &solve::ContinuousSolveArtifacts,
) -> Result<Value, CodegenError> {
    let rows = match &artifacts.compact_full_jacobian_v {
        Some(block) => render_solve::SolveRowsValue::from_block(
            &rumoca_eval_solve::to_scalar_program_block(block)?,
        ),
        None => render_solve::SolveRowsValue::from_block(&artifacts.full_jacobian_v),
    };
    Ok(Value::from_object(rows))
}

/// The `solve_events` render entry: the scalar event profile of a problem
/// with events (`profile`), or the reason it has none (`refusal`). Both are
/// none for an event-free problem.
fn solve_events_value(handle: &super::solve_lazy::SolveRenderHandle) -> Value {
    let problem = handle.problem();
    if !solve::solve_has_events(problem) {
        return minijinja::context! { profile => (), refusal => () };
    }
    let no_calls = solve::SolvePureCallTable::default();
    let calls = handle
        .inlined_pure_calls()
        .or_else(|| handle.pure_calls())
        .unwrap_or(&no_calls);
    let admitted = solve::fmi::admit_initial_mode(problem, handle.artifacts(), calls)
        .and_then(|()| solve::fmi::scalar_event_profile_with_initial_seeds(problem));
    match admitted {
        Ok(profile) => minijinja::context! {
            profile => Value::from_serialize(&profile),
            refusal => (),
        },
        Err(refusal) => minijinja::context! { profile => (), refusal => refusal },
    }
}

pub(super) fn c_renderable_derivative_nodes(
    block: &solve::ComputeBlock,
) -> Result<Vec<solve::ComputeNode>, CodegenError> {
    let scalar = rumoca_eval_solve::to_scalar_program_block(block)?;
    if scalar.is_empty() {
        Ok(Vec::new())
    } else {
        Ok(vec![solve::ComputeNode::ScalarPrograms(scalar)])
    }
}

/// The issued Real width of the problem's rows.
fn row_real_value(format: solve::SolveRealFormat) -> Value {
    let bits = match format {
        solve::SolveRealFormat::Binary32 => 32,
        solve::SolveRealFormat::Binary64 => 64,
    };
    minijinja::context! { bits }
}

/// `context` with the problem's issued Real type as `real`.
fn with_row_real(context: Value, format: solve::SolveRealFormat) -> Value {
    minijinja::context! { real => row_real_value(format), ..context }
}
