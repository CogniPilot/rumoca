//! Template-driven code generation and shared render helpers.

use crate::errors::{CodegenError, render_err};
use indexmap::IndexMap;
use minijinja::{Environment, UndefinedBehavior, Value};
use rumoca_ir_ast as ast;
use rumoca_ir_dae as dae;
use rumoca_ir_flat as flat;
use rumoca_ir_solve as solve;
use serde::Serialize;
use std::sync::LazyLock;

mod algorithm_code_renderer;
#[cfg(test)]
mod checked_dae_diagnostic_tests;
#[cfg(test)]
mod checked_dae_tests;
#[cfg(test)]
mod checked_function_region_tests;
#[cfg(test)]
mod codegen_test_support;
pub use lane_execution::{CudaLaneCalls, lane_workspace};
mod dae_backend;
mod dae_diagnostics;
#[cfg(test)]
mod discrete_input_render_tests;
mod discrete_render_view;
mod explicit_host;
mod expr_config;
mod flat_family_loops;
mod fmi_c_assertions;
mod fmi_dae;
#[cfg(test)]
mod fmi_projection_tests;
#[cfg(test)]
mod fmi_reduction_tests;
mod fmi_tangents;
#[cfg(test)]
mod fold_render_tests;
#[cfg(test)]
mod galec_golden_tests;
#[cfg(test)]
mod galec_manifest_template_tests;
mod lane_execution;
mod lazy_scalar_projection;
mod me_projection;
mod native_fmi_renderer;
mod packed_substitution;
mod solve_block_renderer;
mod wgsl_assignment;
pub use wgsl_assignment::render_wgsl_value_function;
#[cfg(test)]
mod solve_render_fixture_tests;
pub use native_fmi_renderer::NativeFmiTemplateRenderer;
mod event_conditional_regions;
#[cfg(test)]
mod mlir_native_family_tests;
#[cfg(test)]
mod native_range_render_tests;
#[cfg(test)]
mod native_scalar_laziness_tests;
#[cfg(test)]
mod native_start_render_tests;
mod ordered_render;
mod pure_call_families;
mod real_extremum;
mod render_expr;
mod render_solve;
mod render_solve_ops;
mod render_stmt;
mod render_when;
#[cfg(test)]
mod root_refinement_render_tests;
mod scalar_lane_inputs;
#[cfg(test)]
mod scalar_plan_template_tests;
mod scalar_program_plan;
mod scalar_region_plan;
#[cfg(test)]
mod sliding_modes_render_tests;
mod solve_lazy;
mod solve_renderer;
#[cfg(test)]
mod solve_sparse_output_tests;
#[cfg(test)]
mod solve_template_context_tests;
mod solver_names;
mod source_locations;
#[cfg(test)]
mod stencil_codegen_tests;
mod symbol_alloc;
#[cfg(test)]
mod template_function_tests;
mod typed_literal_calls;
#[cfg(test)]
mod wgsl_ode_tests;

use crate::templates;
pub(crate) use expr_config::{ExprConfig, IfStyle, get_str_attr};
use render_expr::{get_field, is_variant, render_expression};
use render_solve::{
    render_solve_row_output_wgsl_function, render_solve_row_wgsl_function,
    render_wgsl_kernel_schedule_json_function, render_wgsl_kernel_workgroup_total_function,
    render_wgsl_native_family_inventory_json_function, solve_linsolve_plan, solve_matmul_plan,
};
use render_stmt::{render_equation, render_flat_equation, render_statement, render_statements};
use symbol_alloc::{
    allocate_symbols_function, emitted_symbol, emitted_variable_symbol, lookup_symbol_value,
    symbol_function,
};

pub use me_projection::{
    lane_refresh_admissible, me_refresh_admissible, me_refresh_admissible_with_state_manifold,
};
pub use solve_lazy::{
    explicit_algebraic_assignment_complete, explicit_algebraic_assignment_complete_with_calls,
    explicit_initialization_renderable_with_calls, periodic_parameter_clock_admissible,
};

/// Result type for internal render functions.
pub(crate) type RenderResult = Result<String, minijinja::Error>;

pub(crate) fn render_vec_with_capacity<T>(
    capacity: usize,
    context: &'static str,
) -> Result<Vec<T>, minijinja::Error> {
    let mut values = Vec::new();
    reserve_render_capacity(&mut values, capacity, context)?;
    Ok(values)
}

pub(crate) fn reserve_render_capacity<T>(
    values: &mut Vec<T>,
    additional: usize,
    context: &'static str,
) -> Result<(), minijinja::Error> {
    values
        .try_reserve_exact(additional)
        .map_err(|_| render_err(format!("{context} exceeds host memory limits")))
}

fn render_string_with_capacity(
    capacity: usize,
    context: &'static str,
) -> Result<String, minijinja::Error> {
    let mut value = String::new();
    reserve_render_string_capacity(&mut value, capacity, context)?;
    Ok(value)
}

fn reserve_render_string_capacity(
    value: &mut String,
    additional: usize,
    context: &'static str,
) -> Result<(), minijinja::Error> {
    value
        .try_reserve_exact(additional)
        .map_err(|_| render_err(format!("{context} exceeds host memory limits")))
}

pub(crate) fn join_usize_values(
    values: &[usize],
    separator: &str,
    context: &'static str,
) -> Result<String, minijinja::Error> {
    let mut rendered = render_vec_with_capacity(values.len(), context)?;
    for value in values {
        rendered.push(value.to_string());
    }
    Ok(rendered.join(separator))
}

/// Supported IR roots for template rendering.
#[derive(Debug, Clone, Copy)]
pub enum CodegenInput<'a> {
    Dae(&'a dae::Dae),
    Solve {
        problem: &'a solve::SolveProblem,
        artifacts: &'a solve::SolveArtifacts,
    },
    /// With the DAE built from the model, whose checked types a template may read.
    Flat(&'a flat::Model, Option<&'a dae::Dae>),
    Ast(&'a ast::ClassTree),
}

pub fn dae_template_json(dae: &dae::Dae) -> Result<serde_json::Value, CodegenError> {
    dae_backend::project(dae).map_err(|error| {
        CodegenError::dae_preparation_failed(error.to_string(), Some(error.span()))
    })
}

fn dae_template_value(dae: &dae::Dae) -> Result<Value, CodegenError> {
    Ok(Value::from_serialize(dae_template_json(dae)?))
}

fn render_with_input_context(
    tmpl: &minijinja::Template<'_, '_>,
    input: CodegenInput<'_>,
    model_name: Option<&str>,
) -> Result<String, CodegenError> {
    let rendered = match (input, model_name) {
        (CodegenInput::Dae(dae_model), name) => render_dae_context(tmpl, dae_model, name)?,
        (CodegenInput::Solve { problem, artifacts }, name) => {
            render_solve_context(tmpl, problem, artifacts, name)?
        }
        (CodegenInput::Flat(flat_model, dae_model), name) => {
            // Only a template that reads the model can read a placeholder row
            // (a file-path template reads just the name), and one that reads
            // the loop-aware rows prints each unmaterialized `for` family as a
            // loop instead of its rows.
            let reads = tmpl.undeclared_variables(false);
            if reads.contains("flat") || reads.contains("ir") {
                require_materialized_flat_equation_view(
                    flat_model,
                    reads.contains(flat_family_loops::CONTEXT_KEY),
                )?;
            }
            render_flat_context(tmpl, flat_model, dae_model, name)?
        }
        (CodegenInput::Ast(ast_tree), name) => render_ast_context(tmpl, ast_tree, name)?,
    };
    Ok(rendered)
}

fn require_materialized_flat_equation_view(
    flat_model: &flat::Model,
    prints_loops: bool,
) -> Result<(), CodegenError> {
    for (partition, families) in [
        (
            "regular equations",
            flat_model.structured_equations.as_slice(),
        ),
        (
            "initial equations",
            flat_model.initial_structured_equations.as_slice(),
        ),
    ] {
        if let Some(family) = families.iter().find(|family| {
            let printed_as_loop = prints_loops && flat_family_loops::printable(family);
            !family.interiors_materialized() && !printed_as_loop
        }) {
            return Err(CodegenError::NonMaterializedStructuredFamily {
                partition,
                origin: family.origin.to_string(),
                span: Some(family.span),
            });
        }
    }
    Ok(())
}

fn render_dae_context(
    tmpl: &minijinja::Template<'_, '_>,
    dae_model: &dae::Dae,
    model_name: Option<&str>,
) -> Result<String, CodegenError> {
    let dae_value = dae_template_value(dae_model)?;
    let rendered = match model_name {
        Some(name) => tmpl.render(minijinja::context! {
            dae => dae_value.clone(),
            ir => dae_value,
            ir_kind => "dae",
            model_name => name,
        }),
        None => tmpl.render(minijinja::context! {
            dae => dae_value.clone(),
            ir => dae_value,
            ir_kind => "dae",
        }),
    };
    rendered.map_err(|error| dae_diagnostics::render_error(dae_model, error))
}

fn render_solve_context(
    tmpl: &minijinja::Template<'_, '_>,
    solve_problem: &solve::SolveProblem,
    artifacts: &solve::SolveArtifacts,
    model_name: Option<&str>,
) -> Result<String, CodegenError> {
    Ok(tmpl.render(solve_render_context_value(
        solve_problem,
        artifacts,
        model_name,
    )?)?)
}

/// Versioned symbolic calling convention issued from a checked source plan.
/// A status-free value ABI must not hide a retained linear-solve failure.
#[derive(serde::Serialize)]
#[serde(rename_all = "kebab-case")]
enum SymbolicRhsAbi {
    ArrayV1,
    CheckedStatusV1,
}

struct PreparedSolveBlocks {
    value: Value,
    /// The derivative program that has no scalar expansion, when one has none.
    unlowered_derivative: Option<solve_lazy::UnloweredRow>,
}

fn solve_template_blocks_value(
    handle: &solve_lazy::SolveRenderHandle,
    local_budget: u64,
) -> Result<PreparedSolveBlocks, CodegenError> {
    let solve_problem = handle.problem();
    let artifacts = handle.artifacts();
    let pure_calls = handle.inlined_pure_calls();
    let derivative_scalar =
        solve_lazy::scalar_lowered_block(&solve_problem.continuous.derivative_rhs, pure_calls)?;
    let unlowered_derivative = derivative_scalar.as_ref().err().copied();
    let rhs_abi = if solve_problem.uses_linear_solve_component()
        || derivative_scalar
            .as_ref()
            .is_ok_and(|block| block.uses_linear_solve_component())
    {
        SymbolicRhsAbi::CheckedStatusV1
    } else {
        SymbolicRhsAbi::ArrayV1
    };
    let initialization = solve_lazy::initialization_blocks(solve_problem, pure_calls)?;
    let value = minijinja::context! {
        jax_rhs_abi => Value::from_serialize(&rhs_abi),
        continuous => solve_lazy::continuous_blocks(minijinja::context! {
            implicit_rhs => solve_template_compute_block_json(&solve_problem.continuous.implicit_rhs, Some(handle.clone()))?,
            residual => solve_template_compute_block_json(&solve_problem.continuous.residual, Some(handle.clone()))?,
            derivative_rhs => solve_template_compute_block_json(&solve_problem.continuous.derivative_rhs, Some(handle.clone()))?,
            // The same rows with single-lane tensor register ops lowered to
            // scalar ops, for templates that render scalar ops only. Absent
            // (none) when a program holds an op no scalar template renders.
            derivative_rhs_scalar => match derivative_scalar {
                Ok(block) => solve_template_compute_block_json(&block, Some(handle.clone()))?,
                Err(_) => Value::from(()),
            },
        }, handle.clone()),
        // The explicit initialization's parameter assignments (computed
        // parameters such as a weight matrix built from other parameters) for
        // targets without an initialization solver: render as
        // `init_params(p)`. Absent (none) when there are none.
        parameter_initialization => match initialization.parameters {
            Some(block) => solve_template_compute_block_json(&block, Some(handle.clone()))?,
            None => Value::from(()),
        },
        // Explicit state starts computed from parameters, rendered as
        // `init_state(p)`; absent (none) when there are none.
        state_initialization => match initialization.states {
            Some(block) => solve_template_compute_block_json(&block, Some(handle.clone()))?,
            None => Value::from(()),
        },
        // Per-lane execution view (exact-assignment refresh, events, delays,
        // initialization bindings, start values, typed functions) for batched
        // targets that run one model instance per thread. Built on first read.
        lanes => lane_execution::LaneBlocks::value(handle.clone(), local_budget),
        // The projection onto the retained state manifold for targets that
        // drive it themselves after each accepted step (the shared kernel's
        // `manifold_kernel`). Built on first read.
        state_manifold => me_projection::StateManifoldBlocks::value(handle.clone()),
        artifacts => minijinja::context! {
            continuous => minijinja::context! {
                implicit_jacobian_v => solve_template_compute_block_json(&artifacts.continuous.implicit_jacobian_v, Some(handle.clone()))?,
            },
        },
    };
    Ok(PreparedSolveBlocks {
        value,
        unlowered_derivative,
    })
}

#[derive(Debug)]
pub(in crate::codegen) struct LazyScalarRowsValue {
    block: std::sync::Arc<solve::ComputeBlock>,
    row_count: usize,
    scalar: std::sync::OnceLock<Option<std::sync::Arc<Vec<Vec<solve::LinearOp>>>>>,
}

impl LazyScalarRowsValue {
    pub(in crate::codegen) fn new(
        block: impl Into<std::sync::Arc<solve::ComputeBlock>>,
    ) -> Result<Self, CodegenError> {
        let block = block.into();
        let row_count = block.len()?;
        Ok(Self {
            block,
            row_count,
            scalar: std::sync::OnceLock::new(),
        })
    }

    fn rows(&self) -> Option<&std::sync::Arc<Vec<Vec<solve::LinearOp>>>> {
        self.scalar
            .get_or_init(|| {
                rumoca_eval_solve::to_scalar_program_block(&self.block)
                    .ok()
                    .map(|scalar| std::sync::Arc::new(scalar.programs().to_vec()))
            })
            .as_ref()
    }
}

impl minijinja::value::Object for LazyScalarRowsValue {
    fn repr(self: &std::sync::Arc<Self>) -> minijinja::value::ObjectRepr {
        minijinja::value::ObjectRepr::Seq
    }

    fn get_value(self: &std::sync::Arc<Self>, key: &Value) -> Option<Value> {
        let index = key.as_usize()?;
        let rows = self.rows()?;
        (index < rows.len())
            .then(|| Value::from_object(render_solve::SolveRowValue::new(rows.clone(), index)))
    }

    fn enumerate(self: &std::sync::Arc<Self>) -> minijinja::value::Enumerator {
        minijinja::value::Enumerator::Seq(self.row_count)
    }
}

#[derive(Debug)]
pub(in crate::codegen) struct LazyDerivativeNodesValue {
    block: std::sync::Arc<solve::ComputeBlock>,
    nodes: std::sync::OnceLock<Option<std::sync::Arc<Vec<solve::ComputeNode>>>>,
}

impl LazyDerivativeNodesValue {
    pub(in crate::codegen) fn new(block: solve::ComputeBlock) -> Self {
        Self {
            block: std::sync::Arc::new(block),
            nodes: std::sync::OnceLock::new(),
        }
    }

    fn nodes(&self) -> Option<&std::sync::Arc<Vec<solve::ComputeNode>>> {
        self.nodes
            .get_or_init(|| {
                solve_renderer::c_renderable_derivative_nodes(&self.block)
                    .ok()
                    .map(std::sync::Arc::new)
            })
            .as_ref()
    }
}

impl minijinja::value::Object for LazyDerivativeNodesValue {
    fn repr(self: &std::sync::Arc<Self>) -> minijinja::value::ObjectRepr {
        minijinja::value::ObjectRepr::Seq
    }

    fn get_value(self: &std::sync::Arc<Self>, key: &Value) -> Option<Value> {
        let index = key.as_usize()?;
        self.nodes()?.get(index).map(Value::from_serialize)
    }

    fn enumerate(self: &std::sync::Arc<Self>) -> minijinja::value::Enumerator {
        match self.nodes() {
            Some(nodes) => minijinja::value::Enumerator::Seq(nodes.len()),
            None => minijinja::value::Enumerator::Empty,
        }
    }
}

/// The renderer whose pure-call owners a block's scalar-only views inline;
/// `None` when the block has no such owner (its `PureCall` rows then refuse).
type PureCallSource = Option<solve_lazy::SolveRenderHandle>;

fn solve_template_compute_block_json(
    block: &solve::ComputeBlock,
    calls: PureCallSource,
) -> Result<Value, CodegenError> {
    lazy_scalar_projection::validate(block)?;
    let block = std::sync::Arc::new(block.clone());
    let uses_linear_solve = block.uses_linear_solve_component();
    // Lazy nodes (one ComputeNode -> ops materialized on demand) so blocks whose
    // nodes contain large op programs don't materialize as eager Values.
    let nodes = solve_lazy::nodes_value(block.clone())?;
    let output_count = block.len()?;
    let numbering = calls.as_ref().map_or(
        scalar_program_plan::RegisterNumbering::Issued,
        solve_lazy::SolveRenderHandle::register_numbering,
    );
    let (scalar_programs, scalar_plan) = lazy_scalar_projection::views(block.clone(), numbering);
    Ok(minijinja::context! {
        nodes => nodes,
        scalar_plan => scalar_plan,
        jax_plan => render_solve::jax_plan_value(block.clone()),
        scalar_programs => scalar_programs,
        output_count => output_count,
        tensor_node_count => block.tensor_node_count(),
        scalar_programs_use_linear_solve_component => uses_linear_solve,
        // MLIR prints scalar ops only: its rows arrive through the shared
        // scalar lowering, never as tensor ops or calls.
        mlir_partition => partition_view(
            block.clone(),
            render_solve::DenseFallback::SkipNative,
            RowForm::Scalar(calls),
        ),
        ..partition_view(block, render_solve::DenseFallback::Include, RowForm::AsIssued),
    })
}

/// How a partition's fallback rows reach the template.
#[derive(Clone)]
enum RowForm {
    /// As Solve IR issued them (tensor register ops and calls included).
    AsIssued,
    /// Lowered by `rumoca_eval_solve::lower_scalar_ops`; a row it cannot
    /// lower is refused with a named reason.
    Scalar(PureCallSource),
}

fn partition_view(
    block: std::sync::Arc<solve::ComputeBlock>,
    fallback: render_solve::DenseFallback,
    rows: RowForm,
) -> Value {
    const KEYS: &[&str] = &[
        "fallback_programs",
        "native_families",
        "native_dense_nodes",
        "scalar_fallback_rows",
        "map_family_count",
        "stencil_family_count",
    ];
    let cached = std::sync::OnceLock::new();
    solve_lazy::lazy_map(KEYS, move |key| {
        if !KEYS.contains(&key) {
            return None;
        }
        match cached.get_or_init(|| partition_json(&block, fallback, &rows)) {
            Ok(value) => value.get_attr(key).ok(),
            Err(error) => Some(Value::from(dae_diagnostics::located_render_error(error))),
        }
    })
}

fn partition_json(
    block: &solve::ComputeBlock,
    fallback: render_solve::DenseFallback,
    rows: &RowForm,
) -> Result<Value, CodegenError> {
    let partition = render_solve::template_partition(block, fallback)?;
    let fallback_programs = match rows {
        RowForm::AsIssued => partition.fallback_programs,
        RowForm::Scalar(calls) => solve_lazy::scalar_lowered_rows(
            partition.fallback_programs,
            &partition.fallback_program_spans,
            calls
                .as_ref()
                .and_then(solve_lazy::SolveRenderHandle::inlined_pure_calls),
            "mlir",
        )?,
    };
    let fallback_programs =
        Value::from_object(render_solve::SolveRowsValue::new(fallback_programs));
    let scalar_fallback_rows = Value::from_object(render_solve::SolveScalarFallbackRowsValue::new(
        partition.scalar_fallback_rows,
    ));
    let native_families = Value::from_object(render_solve::SolveNativeFamiliesValue::new(
        partition.families,
    ));
    let native_dense_nodes = Value::from_object(render_solve::SolveNativeDenseNodesValue::new(
        partition.native_dense_nodes,
    )?);
    Ok(minijinja::context! {
        fallback_programs => fallback_programs,
        native_families => native_families,
        native_dense_nodes => native_dense_nodes,
        scalar_fallback_rows => scalar_fallback_rows,
        map_family_count => partition.map_family_count,
        stencil_family_count => partition.stencil_family_count,
    })
}

fn render_flat_context(
    tmpl: &minijinja::Template<'_, '_>,
    flat_model: &flat::Model,
    dae_model: Option<&dae::Dae>,
    model_name: Option<&str>,
) -> RenderResult {
    use crate::views::each_attributes;
    let flat_value = Value::from_serialize(flat_model);
    let mut context = minijinja::context! {
        flat => flat_value.clone(),
        ir => flat_value,
        ir_kind => "flat",
        flat_type_names => Value::from_serialize(qualified_enumeration_type_names(flat_model)),
        flat_equation_rows => Value::from_serialize(flat_family_loops::context_value(flat_model)),
    };
    if let Some(name) = model_name {
        context = minijinja::context! { model_name => name, ..context };
    }
    // The DAE-derived facts are in the context only when the DAE is: a template
    // whose target does not declare it reads an undefined value, which the
    // strict environment refuses, so a declaration cannot omit a stage the
    // template uses.
    if let Some(dae_model) = dae_model {
        context = minijinja::context! {
            flat_each_attributes => Value::from_serialize(
                each_attributes::context_value(flat_model, dae_model),
            ),
            ..context
        };
    }
    tmpl.render(context)
}

/// The fully qualified enumeration type of every enumeration-typed variable
/// (MLS §4.9.5), keyed by variable name.
///
/// `variable_type_names` holds the declared short name (`Init`), which a
/// re-parsed flat model cannot resolve outside its declaring package; the
/// canonical declaration's qualified name (`Modelica.Blocks.Types.Init`) can.
fn qualified_enumeration_type_names(
    flat_model: &flat::Model,
) -> std::collections::BTreeMap<String, String> {
    flat_model
        .variables
        .iter()
        .filter_map(|(name, variable)| {
            let canonical = flat_model
                .effective_types
                .get(&variable.type_id)?
                .canonical_type();
            let declaration = flat_model.enumeration_declarations.get(&canonical)?;
            Some((name.as_str().to_string(), declaration.name.clone()))
        })
        .collect()
}

fn render_ast_context(
    tmpl: &minijinja::Template<'_, '_>,
    ast_tree: &ast::ClassTree,
    model_name: Option<&str>,
) -> RenderResult {
    let ast_value = Value::from_serialize(ast_tree);
    match model_name {
        Some(name) => tmpl.render(minijinja::context! {
            ast => ast_value.clone(),
            ir => ast_value,
            ir_kind => "ast",
            model_name => name,
        }),
        None => tmpl.render(minijinja::context! {
            ast => ast_value.clone(),
            ir => ast_value,
            ir_kind => "ast",
        }),
    }
}

/// Render any supported IR using a template string.
pub fn render_template_for_input(
    input: CodegenInput<'_>,
    template: &str,
) -> Result<String, CodegenError> {
    render_inline(template, |tmpl| {
        render_with_input_context(tmpl, input, None)
    })
}

/// Render any supported IR using a template string, with model name.
pub fn render_template_with_name_for_input(
    input: CodegenInput<'_>,
    template: &str,
    model_name: &str,
) -> Result<String, CodegenError> {
    render_inline(template, |tmpl| {
        render_with_input_context(tmpl, input, Some(model_name))
    })
}

/// Render a checked Algorithm Code package with immutable, caller-owned
/// artifact facts.
///
/// `artifact` is deliberately generic: the artifact layer may expose
/// identities, timestamps, and checksum edges, while this phase remains
/// stateless and unaware of any concrete package format.
pub fn render_algorithm_code_template_with_artifact<T: Serialize>(
    package: &rumoca_ir_galec::package::AlgorithmCodePackage,
    artifact: &T,
    template: &str,
    model_name: &str,
) -> Result<String, CodegenError> {
    // No session reaches this entry point, so there is no source map to anchor
    // traces against; the empty map keeps every trace honest (hash + byte
    // range) rather than fabricating a path. Callers that do hold a session —
    // the CLI target path — go through `AlgorithmCodeTemplateRenderer::new`
    // with the real map.
    let sources = rumoca_core::SourceMap::new();
    AlgorithmCodeTemplateRenderer::new(package, &sources)?
        .render_with_name_and_artifact(template, model_name, artifact)
}

/// Render a validated standalone Algorithm Code block.
///
/// This is the `.alg` editor boundary: it deliberately exposes no manifest
/// or artifact metadata that cannot be derived from the parsed block.
pub fn render_checked_algorithm_block_template_with_artifact<T: Serialize>(
    block: &rumoca_ir_galec::package::CheckedAlgorithmBlock,
    artifact: &T,
    template: &str,
    model_name: &str,
) -> Result<String, CodegenError> {
    // The `.alg` editor boundary parses one standalone block with no session
    // behind it, so there is no source map and traces stay hash-anchored.
    render_checked_algorithm_block_template_with_sources(
        block,
        &rumoca_core::SourceMap::new(),
        artifact,
        template,
        model_name,
    )
}

/// As [`render_checked_algorithm_block_template_with_artifact`], with the
/// source map the block's spans were created against.
///
/// Supplying it is what turns a statement trace from a source-id hash into the
/// `path:line:column` anchor a certification reviewer can act on (SPEC_0034
/// GAL-032).
pub fn render_checked_algorithm_block_template_with_sources<T: Serialize>(
    block: &rumoca_ir_galec::package::CheckedAlgorithmBlock,
    sources: &rumoca_core::SourceMap,
    artifact: &T,
    template: &str,
    model_name: &str,
) -> Result<String, CodegenError> {
    render_inline(template, |tmpl| {
        let view = crate::views::algorithm_code::CheckedAlgorithmBlockView::new(block, sources)
            .map_err(CodegenError::template)?;
        Ok(tmpl.render(minijinja::context! {
            algorithm_code => Value::from_serialize(view),
            artifact => Value::from_serialize(artifact),
            ir_kind => "algorithm_code",
            model_name,
        })?)
    })
}

/// Print an edited block directly from the compiler-issued source and Solve
/// product. Multiple templates can borrow it without lowering it again.
pub fn render_refined_algorithm_block_template<T: Serialize>(
    refinement: &rumoca_phase_solve::AlgorithmBlockRefinement<'_>,
    sources: &rumoca_core::SourceMap,
    artifact: &T,
    template: &str,
    model_name: &str,
) -> Result<String, CodegenError> {
    render_checked_algorithm_block_template_with_solve(
        refinement.package().checked_block(),
        refinement.root(),
        sources,
        artifact,
        template,
        model_name,
    )
}

/// As [`render_checked_algorithm_block_template_with_sources`] for a C target:
/// `refined` is `block`'s Solve refinement, and the method bodies print from it
/// (#483). For a standalone edited block, which carries no start values.
pub fn render_checked_algorithm_block_template_with_solve<T: Serialize>(
    block: &rumoca_ir_galec::package::CheckedAlgorithmBlock,
    refined: &rumoca_phase_solve::RefinedAlgorithmBlock,
    sources: &rumoca_core::SourceMap,
    artifact: &T,
    template: &str,
    model_name: &str,
) -> Result<String, CodegenError> {
    solve_block_renderer::require_refinement(block, refined)?;
    render_inline(template, |tmpl| {
        let view = crate::views::algorithm_code::CheckedAlgorithmBlockView::new(block, sources)
            .map_err(CodegenError::template)?;
        Ok(solve_block_renderer::drop_needless_void_uses(
            &tmpl.render(minijinja::context! {
                algorithm_code => Value::from_serialize(view),
                solve_block => solve_block_renderer::solve_block_value(refined, sources)?,
                artifact => Value::from_serialize(artifact),
                ir_kind => "algorithm_code",
                model_name,
            })?,
        ))
    })
}

/// Render a DAE using a template string.
///
/// The template receives the checked DAE semantic projection as `dae`.
///
/// # Example Template
///
/// ```jinja
/// {% for variable in dae.variables %}
/// {{ variable.role }} {{ variable.name | sanitize }}
/// {% endfor %}
/// ```
///
/// # Built-in Functions
///
/// - `render_expr(expr, config)` - Render expression with operator config
///
/// # Available Filters
///
/// - `sanitize` - Replace dots with underscores
/// - Standard minijinja filters (length, upper, lower, etc.)
pub fn render_template(dae: &dae::Dae, template: &str) -> Result<String, CodegenError> {
    render_template_for_input(CodegenInput::Dae(dae), template)
}

/// Render a DAE using a template string, with an additional model name in context.
///
/// The template receives both `dae` and `model_name` as context variables.
/// This is useful for templates that need the model name (e.g., flat Modelica output).
pub fn render_template_with_name(
    dae: &dae::Dae,
    template: &str,
    model_name: &str,
) -> Result<String, CodegenError> {
    render_template_with_name_for_input(CodegenInput::Dae(dae), template, model_name)
}

/// Render a Model using a template string, with an additional model name in context.
///
/// The template receives `flat` (the Model) and `model_name` as context variables.
/// This is used for rendering flat Modelica output for OMC comparison.
pub fn render_flat_template_with_name(
    flat: &flat::Model,
    template: &str,
    model_name: &str,
) -> Result<String, CodegenError> {
    render_template_with_name_for_input(CodegenInput::Flat(flat, None), template, model_name)
}

/// Render a Flat template with the DAE built from the model, whose checked
/// types the template may read: `flat_each_attributes`.
pub fn render_flat_template_with_dae(
    flat: &flat::Model,
    dae: &dae::Dae,
    template: &str,
    model_name: &str,
) -> Result<String, CodegenError> {
    let input = CodegenInput::Flat(flat, Some(dae));
    render_template_with_name_for_input(input, template, model_name)
}

/// Reusable solve-template renderer.
///
/// Building the template context serializes the full `SolveProblem`; doing
/// that once and rendering many templates against it is dramatically
/// cheaper than calling `render_solve_template_with_name` per template on
/// large models.
/// Render a solver IR problem using a template string and model name.
pub fn render_solve_template_with_name(
    solve: &solve::SolveProblem,
    artifacts: &solve::SolveArtifacts,
    template: &str,
    model_name: &str,
) -> Result<String, CodegenError> {
    render_template_with_name_for_input(
        CodegenInput::Solve {
            problem: solve,
            artifacts,
        },
        template,
        model_name,
    )
}

/// Render an AST class tree using a template string and model name.
///
/// The template receives both `ast` and `model_name`.
pub fn render_ast_template_with_name(
    ast: &ast::ClassTree,
    template: &str,
    model_name: &str,
) -> Result<String, CodegenError> {
    render_template_with_name_for_input(CodegenInput::Ast(ast), template, model_name)
}

fn register_template_filters(env: &mut Environment<'static>) {
    env.add_filter("sanitize", sanitize_filter);
    env.add_filter("product", product_filter);
    env.add_filter("last_segment", last_segment_filter);
    // eFMI manifest render env (contract §3b): autoescape is OFF, so every
    // text value is escaped explicitly and every raw f64 is rendered as a
    // valid xs:double lexical.
    env.add_filter("modelica_string", modelica_string_filter);
    env.add_filter("xml_escape", xml_escape_filter);
    env.add_filter("utf8_bytes", |text: &str| {
        Value::from_serialize(text.as_bytes())
    });
    env.add_filter("modelica_flat_name", modelica_flat_name);
    env.add_test("modelica_top_level", modelica_top_level);
    env.add_filter("xs_double", xs_double_filter);
    env.add_filter("canonical_real", canonical_real_filter);
    env.add_filter("c_hex_real", c_hex_real);
    env.add_filter("binary32_nibbles", binary32_nibbles);
    // Declared-range decisions in a target's own numeric domain: a template
    // picks the domain its type denotes, Rust owns whether that bound is
    // unbounded (`none`), representable (literal text), or unrepresentable
    // (fail closed). See `binary32_bound_str` / `int32_bound_str`.
    env.add_filter("binary32_bound", binary32_bound_filter);
    env.add_filter("int32_bound", int32_bound_filter);
}

/// A C floating literal with the exact finite IEEE 754 payload, including
/// subnormals and the sign of zero. Solve IR admits only finite values here.
fn c_hex_real(bits: u64, binary32: bool) -> String {
    let (fraction_bits, exponent_bits, bias, suffix): (usize, usize, i32, &str) = if binary32 {
        (23, 8, 127, "f")
    } else {
        (52, 11, 1023, "")
    };
    let sign = if bits >> (fraction_bits + exponent_bits) != 0 {
        "-"
    } else {
        ""
    };
    let fraction = bits & ((1_u64 << fraction_bits) - 1);
    let exponent = ((bits >> fraction_bits) & ((1_u64 << exponent_bits) - 1)) as i32;
    let leading = u8::from(exponent != 0);
    let precision = fraction_bits.div_ceil(4);
    let fraction = fraction << (precision * 4 - fraction_bits);
    let exponent = exponent.max(1) - bias;
    format!("{sign}0x{leading}.{fraction:0precision$x}p{exponent}{suffix}")
}

// Only manifest-declared templates and compiler-wide functions live here.
// Models, artifact facts and user template text belong to one invocation.
pub(super) static TEMPLATE_ENVIRONMENT: LazyLock<Environment<'static>> = LazyLock::new(|| {
    let mut env = Environment::new();
    configure_environment(&mut env);
    register_filters_and_symbols(&mut env);
    register_render_functions(&mut env);
    dae_diagnostics::register(&mut env);
    env
});

fn create_environment() -> Environment<'static> {
    TEMPLATE_ENVIRONMENT.clone()
}

// Register the root locally so even an include of "inline" resolves to this
// invocation. Cloning shares compiled partials without sharing the new root.
fn render_inline(
    source: &str,
    render: impl FnOnce(&minijinja::Template<'_, '_>) -> Result<String, CodegenError>,
) -> Result<String, CodegenError> {
    let mut env = create_environment();
    env.add_template("inline", source)?;
    render(&env.get_template("inline")?)
}

/// The environment's settings, its build-wide globals, and the shared
/// templates every target manifest publishes.
fn configure_environment(env: &mut Environment<'static>) {
    // Artifact bytes are target-owned. Preserve an explicit final newline so
    // strict text and compiler formats can state their EOF policy in templates.
    env.set_keep_trailing_newline(true);
    // Preserve template source on ordinary render failures in release builds.
    // MiniJinja clones this debug context only when constructing an error.
    env.set_debug(true);
    // Fail fast on missing fields/variables in templates.
    env.set_undefined_behavior(UndefinedBehavior::Strict);
    // Content identity of the emitted GALEC array-kernel library, as the C
    // sources spell it. It is a global rather than a per-invocation context
    // entry because it is a property of the compiler build alone: the same
    // value for every target, every model and every artifact, which is exactly
    // the claim the generated `#error` guards make.
    //
    // The value published here is the NUMBER. How it is spelled as a C token
    // is the templates' business, not this crate's: SPEC_0029 and SPEC_0034
    // GAL-008 put every C token in the jinja, and a `format!` here that emitted
    // `UINT32_C(...)` would be this crate authoring C.
    env.add_global(
        "galec_kernels_version",
        minijinja::Value::from(templates::galec_kernel_library_version()),
    );
    // The projection kernel's inlining bound, one number for every component.
    env.add_global(
        "rmc_inline_program_max_ops",
        minijinja::Value::from(me_projection::INLINE_PROGRAM_MAX_OPS),
    );
    // The device build's bound on one out-of-line run of whole programs.
    env.add_global(
        "rmc_device_chunk_max_ops",
        minijinja::Value::from(me_projection::DEVICE_CHUNK_MAX_OPS),
    );
    // The shared render environment: every template a target manifest
    // publishes under a shared name, and nothing else. Support partials
    // (`[[partials]]`, e.g. the GALEC-derived C symbol policy, which every C
    // artifact imports so they all read one allocation instead of copied
    // reserved lists) and shared artifact bases (`[[files]].shared_as`, e.g.
    // the target-agnostic GALEC-derived C body that galec-production extends)
    // both arrive through this one registry.
    //
    // Registering from the generated registry rather than from `include_str!`
    // paths keeps the declaration in the owning target bundle: a target
    // publishes a template by declaring it in `target.toml`, and `build.rs`
    // rejects an undeclared bundled template or a duplicated shared name
    // before this code ever runs. No target-specific name appears here.
    for shared in templates::shared_templates() {
        env.add_template(shared.name, shared.source)
            .expect("build-time checked shared template must parse");
    }
}

/// Filters, and the helpers for target-local emitted symbols.
fn register_filters_and_symbols(env: &mut Environment<'static>) {
    register_template_filters(env);
    env.add_function(
        "render_items_in_order",
        ordered_render::render_items_in_order,
    );
    env.add_function(
        "inline_conditional_layout",
        event_conditional_regions::inline_conditional_layout,
    );
    env.add_function(
        "inactive_assertion_message",
        pure_call_families::inactive_assertion_message,
    );

    // Helpers for target-local emitted symbols. Flattening supplies globally
    // unique Modelica names; templates provide target keyword/generated-alias policy.
    env.add_function("allocate_symbols", allocate_symbols_function);
    env.add_function("cuda_mass_panels", crate::cuda_map_launch::mass_panels);
    env.add_function("cuda_packed_pairs", crate::cuda_map_launch::scene_table);
    env.add_function(
        "cuda_triangle_tiles",
        crate::cuda_map_launch::triangle_tiles,
    );
    env.add_function("primal_closure", pure_call_families::primal_closure);
    env.add_function("symbol", symbol_function);
    env.add_function("symbol_index", symbol_alloc::symbol_index);
    env.add_function("source_ref", source_ref_function);

    env.add_function("wgsl_real_power_prelude", || {
        include_str!("wgsl_real_power.wgsl")
    });
}

/// Functions that render expressions, equations and statements.
fn register_render_functions(env: &mut Environment<'static>) {
    // Custom functions for expression rendering
    env.add_function(
        "real_extremum_prelude",
        real_extremum::real_extremum_prelude,
    );
    env.add_function("real_extremum_name", real_extremum::real_extremum_name);
    env.add_function("render_expr", render_expr_function);
    env.add_function("render_event_indicator", render_event_indicator_function);
    env.add_function("render_solve_row_wgsl", render_solve_row_wgsl_function);
    env.add_function(
        "render_solve_row_output_wgsl",
        render_solve_row_output_wgsl_function,
    );
    env.add_function(
        "render_solve_native_family_wgsl",
        render_solve::render_solve_native_family_wgsl_function,
    );
    env.add_function(
        "render_solve_native_family_wgsl_statements",
        render_solve::render_solve_native_family_wgsl_statements_function,
    );
    env.add_function(
        "render_solve_fallback_wgsl_statements",
        render_solve::render_solve_fallback_wgsl_statements_function,
    );
    env.add_function(
        "render_solve_wgsl_tuple_statements",
        render_solve::render_solve_wgsl_tuple_statements,
    );
    env.add_function("solve_affine_loop", render_solve::solve_affine_loop);
    env.add_function(
        "render_solve_native_family_jax",
        render_solve::render_solve_native_family_jax_function,
    );
    env.add_function(
        "render_solve_native_family_output_index_wgsl",
        render_solve::render_solve_native_family_output_index_wgsl_function,
    );
    env.add_function(
        "render_solve_native_family_output_map_start",
        render_solve::render_solve_native_family_output_map_start_function,
    );
    env.add_function(
        "wgsl_kernel_schedule_json",
        render_wgsl_kernel_schedule_json_function,
    );
    env.add_function(
        "wgsl_kernel_workgroup_total",
        render_wgsl_kernel_workgroup_total_function,
    );
    env.add_function(
        "wgsl_native_family_inventory_json",
        render_wgsl_native_family_inventory_json_function,
    );
    env.add_function("solve_matmul_plan", solve_matmul_plan);
    env.add_function(
        "assignment_refresh_runs",
        lane_execution::assignment_refresh_runs,
    );
    env.add_function("solve_linsolve_plan", solve_linsolve_plan);
    env.add_function("render_equation", render_equation_function);

    // Custom functions for statement rendering (MLS §12: function bodies)
    env.add_function("render_statement", render_statement_function);
    env.add_function("render_statements", render_statements_function);

    // Custom function for flat equation rendering (Model residual equations)
    env.add_function("render_flat_equation", render_flat_equation_function);
    env.add_function("render_when_chain", render_when_chain_function);

    // Custom function for detecting self-referential (builtin alias) functions
    env.add_function("is_self_call", is_self_call_function);
    env.add_function("fail", fail_function);
}

/// Sanitize a name for use as a simple emitted identifier.
///
/// Replaces all non-alphanumeric/underscore characters with `_`. Target
/// reserved words are handled by `allocate_symbols` with a template-supplied
/// policy, not by this lossy fallback.
pub(crate) fn sanitize_name(name: &str) -> String {
    let mut result = String::with_capacity(name.len());
    for ch in name.chars() {
        if ch.is_alphanumeric() || ch == '_' {
            result.push(ch);
        } else if ch == ']' {
            // Drop closing brackets to avoid trailing underscores.
            // After for-loop unrolling, VarRef names like "Kp[1]" get sanitized
            // here; replacing ']' with '_' would produce "Kp_1_" instead of "Kp_1".
        } else {
            result.push('_');
        }
    }
    result
}

/// Plain-name passthrough for renderers that opt out of symbol allocation.
pub(crate) fn escape_reserved_keyword(name: &str) -> String {
    name.to_string()
}

/// Filter to sanitize variable names for simple emitted identifiers.
///
/// Replaces dots and other non-identifier characters with underscores.
fn sanitize_filter(value: Value) -> String {
    let s = value.to_string();
    let mut result = String::with_capacity(s.len());
    for ch in s.chars() {
        if ch.is_alphanumeric() || ch == '_' {
            result.push(ch);
        } else if ch == ']' {
            // Drop closing brackets (see sanitize_name for rationale)
        } else {
            result.push('_');
        }
    }
    result
}

/// Filter to extract the last dot-separated segment of a name.
///
/// Used in templates: `{{ "Modelica.Math.sin" | last_segment }}` -> `"sin"`
fn last_segment_filter(value: Value) -> String {
    let s = value.to_string().replace('"', "");
    rumoca_core::top_level_last_segment(&s).to_string()
}

/// XML 1.0 §2.2. Rust strings already exclude surrogates. Check the
/// source value before splitting it into C bytes and XML text. Character
/// references cannot represent characters outside the XML repertoire.
struct XmlText<'a>(&'a str);

impl<'a> XmlText<'a> {
    fn checked(text: &'a str) -> Result<Self, minijinja::Error> {
        if let Some(ch) = text.chars().find(|&ch| {
            !matches!(ch, '\t' | '\n' | '\r' | ' '..='\u{d7ff}' | '\u{e000}'..='\u{fffd}' | '\u{10000}'..='\u{10ffff}')
        }) {
            return Err(render_err(format!("XML 1.0 cannot represent U+{:04X}", ch as u32)));
        }
        Ok(Self(text))
    }

    /// XML 1.0 §3.3.3 maps literal attribute whitespace to spaces.
    /// Character references survive that normalization unchanged.
    fn escaped(&self) -> String {
        let mut out = String::with_capacity(self.0.len());
        for ch in self.0.chars() {
            match ch {
                '&' => out.push_str("&amp;"),
                '<' => out.push_str("&lt;"),
                '>' => out.push_str("&gt;"),
                '"' => out.push_str("&quot;"),
                '\'' => out.push_str("&apos;"),
                '\t' => out.push_str("&#x9;"),
                '\n' => out.push_str("&#xA;"),
                '\r' => out.push_str("&#xD;"),
                _ => out.push(ch),
            }
        }
        out
    }

    fn bytes(&self) -> &'a [u8] {
        self.0.as_bytes()
    }
}

fn xml_escape_filter(value: String) -> RenderResult {
    Ok(XmlText::checked(&value)?.escaped())
}

/// A dot inside a quoted identifier or subscript is not a scope boundary.
/// Use the same component path parser as the source owner.
fn modelica_top_level(name: &str) -> bool {
    !name.contains('.') || !rumoca_core::VarName::intern(name).is_nested()
}

/// One flattened Modelica identifier for both a declaration and its uses.
/// Preserve a standalone quoted identifier verbatim. When flattening a
/// hierarchy, internal quotes belong to the spelling of that path.
fn modelica_flat_name(name: String) -> String {
    if !name.contains(['.', '$']) || (name.starts_with('\'') && modelica_top_level(&name)) {
        return name;
    }
    let mut flat = String::with_capacity(name.len() + 2);
    flat.push('\'');
    for ch in name.chars() {
        if matches!(ch, '\'' | '\\' | '"') {
            flat.push('\\');
        }
        flat.push(ch);
    }
    flat.push('\'');
    flat
}

/// Quote and escape a string as a Modelica string literal.
///
/// `tojson` is NOT a substitute: JSON renders BEL and VT as `\u0007` and
/// `\u000b`, which are not Modelica escapes, so an emitted `dae-mo` carrying
/// either does not re-parse. Modelica spells them `\a` and `\v`, which is
/// what `escape_modelica_string` already produces for `Literal::String`.
fn modelica_string_filter(value: String) -> String {
    format!("\"{}\"", rumoca_core::escape_modelica_string(&value))
}

/// Render a finite `f64` as a portable real literal with explicit decimal
/// places and a signed lowercase exponent when scientific notation is needed.
///
/// The result is a portable `xs:double`. Keeping
/// this as a documented template filter avoids target-language rendering in
/// semantic IR or lowering crates.
pub(crate) fn xs_double_str(value: f64) -> Result<String, minijinja::Error> {
    if !value.is_finite() {
        return Err(render_err("non-finite value has no portable real literal"));
    }
    let plain = format!("{value}");
    if !plain.contains('e') && plain.len() <= 21 {
        return Ok(ensure_real_decimal(plain));
    }
    let scientific = format!("{value:e}");
    let (mantissa, exponent) = scientific
        .split_once('e')
        .expect("LowerExp for f64 contains an exponent");
    let sign = if exponent.starts_with('-') { "" } else { "+" };
    Ok(format!(
        "{}e{sign}{exponent}",
        ensure_real_decimal(mantissa.to_owned())
    ))
}

fn ensure_real_decimal(mut text: String) -> String {
    if !text.contains('.') {
        text.push_str(".0");
    }
    text
}

/// Shortest round-tripping normalized decimal. Keep signed zero visible to
/// the template, which owns the target's spelling of that special case.
fn canonical_real_filter(value: f64) -> Result<String, minijinja::Error> {
    if !value.is_finite() {
        return Err(render_err("non-finite value has no portable real literal"));
    }
    let scientific = format!("{value:e}");
    let (mantissa, exponent) = scientific
        .split_once('e')
        .expect("LowerExp for f64 contains an exponent");
    let mut result = ensure_real_decimal(mantissa.to_owned());
    if exponent != "0" {
        result.push('e');
        if !exponent.starts_with('-') {
            result.push('+');
        }
        result.push_str(exponent);
    }
    Ok(result)
}

fn xs_double_filter(value: f64) -> Result<String, minijinja::Error> {
    xs_double_str(value)
}

/// Which side of a declared range a bound is, so the domain decision below can
/// tell "no bound in that direction" from "a bound nothing can represent".
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum BoundSide {
    Min,
    Max,
}

impl BoundSide {
    fn parse(side: &str) -> Result<Self, minijinja::Error> {
        match side {
            "min" => Ok(Self::Min),
            "max" => Ok(Self::Max),
            other => Err(render_err(format!(
                "declared range side must be `min` or `max`, not `{other}`"
            ))),
        }
    }

    const fn label(self) -> &'static str {
        match self {
            Self::Min => "min",
            Self::Max => "max",
        }
    }
}

/// Decide one declared Real saturation bound **in a binary32 execution
/// domain** and return the literal text for it, or `none` when the target must
/// emit no clamp on that side at all.
///
/// A template owns the syntax of a target's Real type; the domain that type
/// denotes is a semantic fact, and deciding it here is what keeps a template
/// from open-coding a range test against a magic constant (SPEC_0034 D2).
/// There are exactly three answers:
///
/// * **Unbounded** — the bound rounds to the infinity that lies *away* from
///   the admissible values (`-inf` for a `min`, `+inf` for a `max`). No
///   binary32 value can violate it, so the saturation is provably dead and the
///   clamp is elided. This is the case a Modelica `min = -Modelica.Constants.
///   inf` / `max = Modelica.Constants.inf` declaration reaches: MSL spells
///   "unbounded" as `1e60`, which is not a number a binary32 target can hold,
///   and emitting it as a literal is what a strict compile preflight rejects
///   (`floating constant exceeds range of 'float'`).
/// * **Unrepresentable** — the bound rounds to the infinity on the *admissible*
///   side (a `min` at `+inf`, a `max` at `-inf`). Every finite value would
///   saturate to an infinity the target cannot spell as a literal, so this
///   fails closed rather than emitting an out-of-range constant.
/// * **Representable** — rendered from the binary32 value the target will
///   actually compare against, so the emitted literal is exact in the target's
///   domain and no further rounding happens at compile time.
pub(crate) fn binary32_bound_str(
    value: f64,
    side: BoundSide,
) -> Result<Option<String>, minijinja::Error> {
    let narrowed = value as f32;
    if narrowed.is_nan() {
        return Err(render_err(format!(
            "unsupported-feature:target-real-range:{}:NaN is not a saturation bound",
            side.label()
        )));
    }
    if narrowed.is_infinite() {
        return if narrowed.is_sign_negative() == (side == BoundSide::Min) {
            Ok(omitted_binary32_bound())
        } else {
            Err(render_err(format!(
                "unsupported-feature:target-real-range:{}:{value:e} is outside the binary32 \
                 saturation domain",
                side.label()
            )))
        };
    }
    xs_double_str(f64::from(narrowed)).map(Some)
}

/// Return the explicit absence used when a binary32 saturation clamp is
/// mathematically dead. This is a semantic result, not a missing render value.
fn omitted_binary32_bound() -> Option<String> {
    None
}

/// Decide one declared Integer saturation bound in an int32 execution domain
/// (SPEC_0034 GAL-028) and return its literal digits, or `none` when the clamp
/// is provably dead.
///
/// Unlike a Real domain, an integer domain has no value that stands for
/// "beyond the finite range", so a bound outside it is not a weaker bound —
/// it declares a variable domain the target cannot execute, and fails closed.
/// A bound *at* the edge of the domain is instead unviolable and elided: the
/// comparison a clamp would emit is always false, which is both dead code and
/// a diagnostic under a strict compile preflight (`-Wtype-limits`).
pub(crate) fn int32_bound_str(
    value: i64,
    side: BoundSide,
) -> Result<Option<String>, minijinja::Error> {
    let Ok(narrowed) = i32::try_from(value) else {
        return Err(render_err(format!(
            "unsupported-feature:target-integer-range:{}:{value} is outside the target Integer \
             domain",
            side.label()
        )));
    };
    let unviolable = match side {
        BoundSide::Min => narrowed == i32::MIN,
        BoundSide::Max => narrowed == i32::MAX,
    };
    Ok((!unviolable).then(|| narrowed.to_string()))
}

/// `none` in, `none` out: an undeclared bound is simply no bound. A declared
/// one is decided in the target domain, and an undecidable one propagates its
/// typed failure to the render rather than degrading into "unbounded".
fn binary32_bound_filter(value: Option<f64>, side: &str) -> Result<Value, minijinja::Error> {
    let Some(value) = value else {
        return Ok(Value::from(()));
    };
    Ok(bound_value(binary32_bound_str(
        value,
        BoundSide::parse(side)?,
    )?))
}

fn int32_bound_filter(value: Option<i64>, side: &str) -> Result<Value, minijinja::Error> {
    let Some(value) = value else {
        return Ok(Value::from(()));
    };
    Ok(bound_value(int32_bound_str(
        value,
        BoundSide::parse(side)?,
    )?))
}

fn bound_value(literal: Option<String>) -> Value {
    literal.map_or_else(|| Value::from(()), Value::from)
}

/// Filter to compute the product of all elements in a sequence.
///
/// Used by MX template: `{{ var.dims | product }}` -> total scalar size.
fn product_filter(value: Value) -> Result<Value, minijinja::Error> {
    let Some(len) = value.len() else {
        return Ok(Value::from(1));
    };
    let mut result: i64 = 1;
    for i in 0..len {
        if let Ok(item) = value.get_item(&Value::from(i)) {
            let item = item.as_i64().unwrap_or(1);
            result = result
                .checked_mul(item)
                .ok_or_else(|| render_err("product filter overflows Modelica integer range"))?;
        }
    }
    Ok(Value::from(result))
}

fn value_to_string(value: &Value) -> String {
    value
        .as_str()
        .map(str::to_owned)
        .unwrap_or_else(|| value.to_string().trim_matches('"').to_string())
}

fn dims_from_value(value: &Value) -> Result<Vec<usize>, minijinja::Error> {
    let Some(len) = value.len() else {
        return Ok(Vec::new());
    };
    let mut dims = render_vec_with_capacity(len, "render dimension count")?;
    for i in 0..len {
        if let Ok(item) = value.get_item(&Value::from(i))
            && let Some(dim) = item.as_i64()
            && dim > 0
        {
            dims.push(
                usize::try_from(dim)
                    .map_err(|_| render_err(format!("dimension {dim} exceeds host index range")))?,
            );
        }
    }
    Ok(dims)
}

fn value_list_strings(value: &Value) -> Result<Vec<String>, minijinja::Error> {
    let Some(len) = value.len() else {
        return Ok(Vec::new());
    };
    let mut out = render_vec_with_capacity(len, "template value string count")?;
    for i in 0..len {
        if let Ok(item) = value.get_item(&Value::from(i)) {
            out.push(value_to_string(&item));
        }
    }
    Ok(out)
}

fn checked_subscripts_for_flat_index(
    dims: &[usize],
    flat_index: usize,
) -> Result<Vec<usize>, minijinja::Error> {
    if dims.is_empty() {
        return Ok(Vec::new());
    }
    let mut remaining = flat_index
        .checked_sub(1)
        .ok_or_else(|| render_err("source_ref flat index must be one-based"))?;
    let mut subscripts =
        render_vec_with_capacity(dims.len(), "checked source_ref subscript count")?;
    subscripts.extend(std::iter::repeat_n(1, dims.len()));
    for dim_idx in (0..dims.len()).rev() {
        let dim = dims[dim_idx].max(1);
        subscripts[dim_idx] = (remaining % dim) + 1;
        remaining /= dim;
    }
    if remaining != 0 {
        return Err(render_err(format!(
            "source_ref flat index {flat_index} exceeds dimensions {dims:?}"
        )));
    }
    Ok(subscripts)
}

fn checked_source_subscript_suffix(
    dims: &[usize],
    flat_index: usize,
) -> Result<String, minijinja::Error> {
    let subscripts = checked_subscripts_for_flat_index(dims, flat_index)?;
    if subscripts.is_empty() {
        Ok(flat_index.to_string())
    } else {
        join_usize_values(&subscripts, ",", "source_ref rendered subscript count")
    }
}

/// Return the source-reference key for a scalarized array element.
///
/// Examples:
/// - `source_ref("x", [4], 3)` -> `x[3]`
/// - `source_ref("leg.f", [4,3], 4)` -> `leg.f[2,1]`
fn source_ref_function(name: Value, dims: Value, flat_index: Value) -> RenderResult {
    let name = value_to_string(&name);
    let dims = dims_from_value(&dims)?;
    if dims.is_empty() {
        return Ok(name);
    }
    let index = flat_index.as_usize().ok_or_else(|| {
        render_err(format!(
            "source_ref flat index `{flat_index}` is not numeric"
        ))
    })?;
    Ok(format!(
        "{}[{}]",
        name,
        checked_source_subscript_suffix(&dims, index)?
    ))
}

/// Fail template rendering with an explicit message.
///
/// Templates use this to declare target-specific capability constraints
/// without pushing those policies into Rust-side backend branching.
fn fail_function(message: Value) -> RenderResult {
    Err(render_err(dae_diagnostics::template_message(message)))
}

/// Detect whether a function is a trivial self-call (builtin alias).
///
/// Returns true if the function body is a single assignment whose RHS is a
/// direct `FunctionCall` back to the function itself (e.g. `y := sin(x)`).
///
/// Usage in templates:
/// ```jinja
/// {% if is_self_call(func_name, func) %}...{% endif %}
/// ```
fn is_self_call_function(func_name: Value, func: Value) -> Result<bool, minijinja::Error> {
    use render_expr::get_field;
    let name_str = func_name.to_string().replace('"', "");
    let Ok(body) = get_field(&func, "body") else {
        return Ok(false);
    };
    let Some(len) = body.len() else {
        return Ok(false);
    };
    // Only match trivial bodies: exactly one assignment whose RHS is a direct
    // FunctionCall to self (e.g. `result := sin(u)`). This avoids matching
    // complex functions that happen to contain a nested self-reference.
    if len != 1 {
        return Ok(false);
    }
    let Ok(stmt) = body.get_item(&Value::from(0)) else {
        return Ok(false);
    };
    let Ok(assign) = get_field(&stmt, "Assignment") else {
        return Ok(false);
    };
    let Ok(value) = get_field(&assign, "value") else {
        return Ok(false);
    };
    // Check if value is a direct FunctionCall to self
    if let Ok(func_call) = get_field(&value, "FunctionCall")
        && let Ok(name) = get_field(&func_call, "name")
    {
        // A serialized reference is one record whose `name` is its spelling;
        // reading it any other way recovers the record's debug text instead.
        return Ok(render_expr::render_serialized_name(&name) == name_str);
    }
    Ok(false)
}

/// Built-in expression renderer function.
///
/// Usage in templates:
/// ```jinja
/// {{ render_expr(expr, config) }}
/// ```
///
/// The config object can contain:
/// - `prefix` - Prefix for function calls (e.g., "ca." for CasADi, "np." for numpy)
/// - `power` - Power operator syntax (e.g., "**" for Python, "^" for Julia)
/// - `and_op` - Logical AND (e.g., "and", "&&")
/// - `or_op` - Logical OR (e.g., "or", "||")
/// - `not_op` - Logical NOT (e.g., "not ", "!")
/// - `true_val` - True literal (e.g., "True", "true")
/// - `false_val` - False literal (e.g., "False", "false")
/// - `array_start` - Array literal start (e.g., "[", "{")
/// - `array_end` - Array literal end (e.g., "]", "}")
/// - `if_else` - If-else style: "python" (if_else(c,t,e)), "ternary" (c ? t : e), "julia" (c ? t : e)
/// - `mul_elem_fn` - Optional function for element-wise multiply (e.g., "ca.times")
fn render_expr_function(expr: Value, config: Value) -> RenderResult {
    let cfg = ExprConfig::from_value(&config);
    render_expression(&expr, &cfg)
}

/// Render a relation as a numeric root function for FMI event indicators.
///
/// DAE `relation` entries are boolean expressions such as `a < b`, but FMI
/// event indicators are real-valued zero-crossing functions. For relational
/// binary operators, emit the residual `a - b`; for non-relational expressions
/// fall back to the generic renderer.
fn render_event_indicator_function(expr: Value, config: Value) -> RenderResult {
    let cfg = ExprConfig::from_value(&config);
    render_event_indicator(&expr, &cfg)
}

fn render_event_indicator(expr: &Value, cfg: &ExprConfig) -> RenderResult {
    let binary = get_field(expr, "Binary").unwrap_or_else(|_| expr.clone());
    let Ok(op) = get_field(&binary, "op") else {
        return render_expression(expr, cfg);
    };
    if !is_relation_operator(&op) {
        return render_expression(expr, cfg);
    }

    let lhs = get_field(&binary, "lhs")
        .map_err(|_| render_err("Relation expression missing 'lhs' field"))
        .and_then(|v| render_expression(&v, cfg))?;
    let rhs = get_field(&binary, "rhs")
        .map_err(|_| render_err("Relation expression missing 'rhs' field"))
        .and_then(|v| render_expression(&v, cfg))?;
    Ok(format!("(({lhs}) - ({rhs}))"))
}

fn is_relation_operator(op: &Value) -> bool {
    is_variant(op, "Lt")
        || is_variant(op, "Le")
        || is_variant(op, "Gt")
        || is_variant(op, "Ge")
        || is_variant(op, "Eq")
        || is_variant(op, "Neq")
}

/// Render an equation in `lhs = rhs` form.
///
/// For explicit equations (lhs is set), renders `lhs = rhs`.
/// For residual equations (lhs is None), decomposes top-level subtraction
/// into `lhs_expr = rhs_expr`. Falls back to `0 = expr` if no subtraction.
///
/// Usage in templates:
/// ```jinja
/// {{ render_equation(eq, config) }}
/// ```
fn render_equation_function(eq: Value, config: Value) -> RenderResult {
    let cfg = ExprConfig::from_value(&config);
    render_equation(&eq, &cfg)
}

/// Render a Equation (residual form) to `lhs = rhs`.
///
/// Equation has a `residual` field (not `rhs`/`lhs`).
/// Decomposes top-level `Binary::Sub` into `lhs = rhs` form.
/// Falls back to `0 = expr` if no subtraction.
///
/// Usage in templates:
/// ```jinja
/// {{ render_flat_equation(eq, config) }}
/// ```
fn render_flat_equation_function(eq: Value, config: Value) -> RenderResult {
    let cfg = ExprConfig::from_value(&config);
    render_flat_equation(&eq, &cfg)
}

/// Render one flat `when` chain (MLS §8.3.5).
///
/// Usage in templates:
/// ```jinja
/// {{ render_when_chain(chain, config, "  ") }}
/// ```
fn render_when_chain_function(chain: Value, config: Value, indent: Value) -> RenderResult {
    let cfg = ExprConfig::from_value(&config);
    render_when::render_when_chain(&chain, &cfg, indent.as_str().unwrap_or("  "))
}

/// Render a single statement (MLS §12: function body statements).
///
/// Usage in templates:
/// ```jinja
/// {% for stmt in func.body %}
/// {{ render_statement(stmt, cfg, indent) }}
/// {% endfor %}
/// ```
fn render_statement_function(stmt: Value, config: Value, indent: Value) -> RenderResult {
    let mut cfg = ExprConfig::from_value(&config);
    // Function bodies use local arrays / lists, so array subscripts must
    // always use bracket notation — see render_statements_function.
    cfg.subscript_underscore = false;
    let indent_str = indent.as_str().unwrap_or("    ");
    render_statement(&stmt, &cfg, indent_str)
}

/// Render a list of statements (MLS §12: function body).
///
/// Usage in templates:
/// ```jinja
/// {{ render_statements(func.body, cfg, "    ") }}
/// ```
fn render_statements_function(stmts: Value, config: Value, indent: Value) -> RenderResult {
    let mut cfg = ExprConfig::from_value(&config);
    // Function bodies use local arrays/lists, so array subscripts must always
    // use bracket notation (y[i]) rather than top-level scalar aliases (y_i).
    cfg.subscript_underscore = false;
    let indent_str = indent.as_str().unwrap_or("    ");
    render_statements(&stmts, &cfg, indent_str)
}

pub use algorithm_code_renderer::AlgorithmCodeTemplateRenderer;
pub use solve_block_renderer::SolveBlockTemplateRenderer;
pub use solve_renderer::SolveTemplateRenderer;
use solve_renderer::solve_render_context_value;

/// The eight most-significant-first nibbles of an issued binary32 value.
/// Refuse inputs whose conversion would silently round the issued constant.
fn binary32_nibbles(real: f64) -> Result<Value, minijinja::Error> {
    let narrow = real as f32;
    if !(real.is_nan() || f64::from(narrow).to_bits() == real.to_bits()) {
        return Err(render_err(format!(
            "unsupported-feature:real-constant: {real} is not a binary32 value"
        )));
    }
    let bits = narrow.to_bits();
    let digits: [u8; 8] = std::array::from_fn(|i| ((bits >> (28 - 4 * i)) & 15) as u8);
    Ok(Value::from_serialize(digits))
}
