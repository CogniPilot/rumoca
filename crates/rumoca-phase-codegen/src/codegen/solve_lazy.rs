//! Lazy minijinja [`Object`] wrappers over the Solve IR.
//!
//! `Value::from_serialize` of the `SolveProblem` materializes every `LinearOp`
//! into ~2 `IndexMap`s each (~64x the JSON size) — gigabytes for a 150k-op
//! model. These wrappers expose the IR to templates *lazily*: structural fields
//! are produced on demand and op lists materialize one op at a time during
//! iteration, so peak memory is O(one program) instead of O(whole problem).
//! Targets that never access a field (e.g. c-ode never touches
//! `solve.continuous`) pay nothing for it. The Rust render functions can also
//! `downcast_object_ref` to [`SolveProgramsObject`] / [`SolveOpListObject`] to
//! iterate the typed ops directly with zero materialization.

use std::fmt;
use std::sync::{Arc, OnceLock};

use indexmap::IndexMap;
use minijinja::Value;
use minijinja::value::{Enumerator, Object, ObjectRepr};
use rumoca_ir_solve as solve;

use super::scalar_program_plan::{RegisterNumbering, ScalarProgramPlan};
use crate::errors::CodegenError;

mod fmi;
mod periodic;
pub(super) use fmi::native_value as native_fmi_value;
mod residual;
pub(super) use residual::continuous_blocks;

// ── Kernel handles ───────────────────────────────────────────────────────────

/// One correlated, read-only owner for everything a lazy Solve renderer reads.
///
/// Keeping the problem and artifacts in one handle makes it impossible for an
/// internal caller to pair an FMI problem with artifacts from another model.
/// Standalone renderers retain their existing pair of separately lowered
/// values, while the FMI variant retains the complete correlated codegen view
/// in its proved C event profile.
#[derive(Clone)]
pub(super) enum SolveRenderHandle {
    Standalone {
        problem: Arc<solve::SolveProblem>,
        artifacts: Arc<solve::SolveArtifacts>,
        /// The model's pure-call owners, when the caller lowered them with
        /// the problem, so scalar targets can inline `PureCall` ops.
        pure_calls: Option<Arc<solve::SolvePureCallTable>>,
    },
    Fmi(Arc<FmiRenderOwner>),
    Model(Arc<solve::SolveModel>),
}

pub(super) struct FmiRenderOwner {
    component: Arc<solve::fmi::FmiCCodegenView>,
    value: OnceLock<Result<Value, CodegenError>>,
}

impl SolveRenderHandle {
    pub(super) fn standalone(
        problem: Arc<solve::SolveProblem>,
        artifacts: Arc<solve::SolveArtifacts>,
    ) -> Self {
        Self::Standalone {
            problem,
            artifacts,
            pure_calls: None,
        }
    }

    pub(super) fn standalone_with_calls(
        problem: Arc<solve::SolveProblem>,
        artifacts: Arc<solve::SolveArtifacts>,
        pure_calls: Arc<solve::SolvePureCallTable>,
    ) -> Self {
        Self::Standalone {
            problem,
            artifacts,
            pure_calls: Some(pure_calls),
        }
    }

    /// The pure-call owners a standalone or retained-model scalar target inlines; an FMI
    /// component renders its owners as typed functions instead.
    pub(super) fn inlined_pure_calls(&self) -> Option<&solve::SolvePureCallTable> {
        match self {
            Self::Standalone { pure_calls, .. } => pure_calls.as_deref(),
            Self::Model(model) => Some(&model.pure_calls),
            Self::Fmi(_) => None,
        }
    }

    /// The complete retained model, when the renderer owns one; its start
    /// values seed targets without an initialization runtime.
    pub(super) fn model(&self) -> Option<&solve::SolveModel> {
        match self {
            Self::Model(model) => Some(model),
            Self::Standalone { .. } | Self::Fmi(_) => None,
        }
    }

    /// The solver variable scale of every solver coordinate
    /// (`SolveModel::solver_variable_scale`), when the renderer owns the
    /// retained model or its FMI component; a standalone problem carries no
    /// start values or nominals to form them from.
    pub(super) fn solver_variable_scales(&self) -> Option<Box<[f64]>> {
        match self {
            Self::Model(model) => Some(model.solver_variable_scales()),
            Self::Fmi(owner) => Some(
                (0..owner.component.problem().solve_layout.solver_scalar_count())
                    .map(|index| owner.component.solver_variable_scale(index))
                    .collect(),
            ),
            Self::Standalone { .. } => None,
        }
    }

    pub(super) fn fmi(component: solve::fmi::FmiCCodegenView) -> Self {
        Self::Fmi(Arc::new(FmiRenderOwner {
            component: Arc::new(component),
            value: OnceLock::new(),
        }))
    }

    /// The register numbering of this renderer's scalar plans: an FMI
    /// component prints every program through the C kernel.
    pub(super) fn register_numbering(&self) -> RegisterNumbering {
        match self {
            Self::Fmi(_) => RegisterNumbering::CKernel,
            Self::Standalone { .. } | Self::Model(_) => RegisterNumbering::Issued,
        }
    }

    pub(super) fn problem(&self) -> &solve::SolveProblem {
        match self {
            Self::Standalone { problem, .. } => problem,
            Self::Fmi(owner) => owner.component.problem(),
            Self::Model(model) => &model.problem,
        }
    }

    pub(super) fn artifacts(&self) -> &solve::SolveArtifacts {
        match self {
            Self::Standalone { artifacts, .. } => artifacts,
            Self::Fmi(owner) => owner.component.artifacts(),
            Self::Model(model) => &model.artifacts,
        }
    }

    pub(super) fn pure_calls(&self) -> Option<&solve::SolvePureCallTable> {
        match self {
            Self::Standalone { .. } | Self::Model(_) => None,
            Self::Fmi(owner) => Some(owner.component.pure_calls()),
        }
    }

    /// The `fmi` render entry: nothing for a standalone kernel, and for a
    /// component the C profile it was already proved to satisfy.
    ///
    /// That view is the only whole-inventory encoding, so a template cannot be
    /// handed a component outside its checked event profile. Component
    /// construction already guarantees the inventory shape; the renderer
    /// constructor checks its remaining capability domain before this handle
    /// exists. Projection errors propagate to both renderer entry points.
    pub(super) fn fmi_value(&self) -> Result<Value, CodegenError> {
        match self {
            Self::Standalone { .. } | Self::Model(_) => Ok(Value::default()),
            Self::Fmi(owner) => owner
                .value
                .get_or_init(|| fmi::value(Arc::clone(&owner.component)))
                .clone(),
        }
    }
}

/// Runtime values of a complete lowered model. Large program inventories keep
/// the same lazy program views as the canonical Solve problem.
pub(super) fn model_value(model: Arc<solve::SolveModel>) -> Result<Value, CodegenError> {
    // The retained model carries the demanded visible projection; templates
    // read its derived scalar names, metadata and checked value rows.
    let view = model.visible_projection();
    let visible_rows = Arc::new(
        view.scalar_rows()
            .map_err(|error| CodegenError::template(error.detail))?,
    );
    let visible_names = Value::from_serialize(
        (0..view.scalar_count())
            .map(|point| view.name(point))
            .collect::<Vec<_>>(),
    );
    let variable_meta = Value::from_serialize(
        (0..view.scalar_count())
            .map(|point| view.metadata(point))
            .collect::<Vec<_>>(),
    );
    let visible = scalar_program_block_value(visible_rows.clone());
    let visible_plan = Value::from_object(ScalarProgramPlan::new(
        visible_rows,
        RegisterNumbering::Issued,
    )?);
    let directional_owners =
        super::pure_call_families::directional_owners_value(&model.pure_calls)?;
    Ok(lazy_map(
        &[
            "initial_y",
            "parameters",
            "solver_nominals",
            "visible_names",
            "visible_value_rows",
            "visible_value_plan",
            "variable_meta",
            "external_tables",
            "pure_calls",
            "pure_call_directional_owners",
        ],
        move |key| match key {
            "initial_y" => Some(Value::from_serialize(&model.initial_y)),
            "parameters" => Some(Value::from_serialize(&model.parameters)),
            "solver_nominals" => Some(Value::from_serialize(&model.solver_nominals)),
            "visible_names" => Some(visible_names.clone()),
            "visible_value_rows" => Some(visible.clone()),
            "visible_value_plan" => Some(visible_plan.clone()),
            "variable_meta" => Some(variable_meta.clone()),
            "external_tables" => Some(Value::from_serialize(&model.external_tables)),
            "pure_calls" => Some(Value::from_serialize(&model.pure_calls)),
            "pure_call_directional_owners" => Some(directional_owners.clone()),
            _ => None,
        },
    ))
}

// ── Generic lazy Map / Seq ───────────────────────────────────────────────────

type MapGet = Arc<dyn Fn(&str) -> Option<Value> + Send + Sync>;

struct LazyMap {
    keys: &'static [&'static str],
    get: MapGet,
}

impl fmt::Debug for LazyMap {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.write_str("LazyMap")
    }
}

impl Object for LazyMap {
    fn repr(self: &Arc<Self>) -> ObjectRepr {
        ObjectRepr::Map
    }
    fn enumerate(self: &Arc<Self>) -> Enumerator {
        Enumerator::Iter(Box::new(self.keys.iter().copied().map(Value::from)))
    }
    fn get_value(self: &Arc<Self>, key: &Value) -> Option<Value> {
        (self.get)(key.as_str()?)
    }
}

pub(super) fn lazy_map(
    keys: &'static [&'static str],
    get: impl Fn(&str) -> Option<Value> + Send + Sync + 'static,
) -> Value {
    Value::from_object(LazyMap {
        keys,
        get: Arc::new(get),
    })
}

type SeqGet = Arc<dyn Fn(usize) -> Value + Send + Sync>;

struct LazySeq {
    len: usize,
    get: SeqGet,
}

impl fmt::Debug for LazySeq {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.write_str("LazySeq")
    }
}

impl Object for LazySeq {
    fn repr(self: &Arc<Self>) -> ObjectRepr {
        ObjectRepr::Seq
    }
    fn enumerate(self: &Arc<Self>) -> Enumerator {
        Enumerator::Seq(self.len)
    }
    fn get_value(self: &Arc<Self>, key: &Value) -> Option<Value> {
        let idx = key.as_usize()?;
        (idx < self.len).then(|| (self.get)(idx))
    }
}

pub(super) fn lazy_seq(len: usize, get: impl Fn(usize) -> Value + Send + Sync + 'static) -> Value {
    Value::from_object(LazySeq {
        len,
        get: Arc::new(get),
    })
}

// ── Op-list leaves (downcast-able by the render functions) ───────────────────

/// The `programs` list of a `ScalarProgramBlock` (a Seq of op-lists). Render
/// functions downcast this to iterate the typed programs/ops directly.
#[derive(Debug)]
pub(super) struct SolveProgramsObject {
    pub(super) block: Arc<solve::ScalarProgramBlock>,
}

impl Object for SolveProgramsObject {
    fn repr(self: &Arc<Self>) -> ObjectRepr {
        ObjectRepr::Seq
    }
    fn enumerate(self: &Arc<Self>) -> Enumerator {
        Enumerator::Seq(self.block.programs().len())
    }
    fn get_value(self: &Arc<Self>, key: &Value) -> Option<Value> {
        let idx = key.as_usize()?;
        (idx < self.block.programs().len()).then(|| {
            Value::from_object(SolveOpListObject {
                ops: OpListSource::Program(self.block.clone(), idx),
            })
        })
    }
}

/// A single op list — either a program inside a `ScalarProgramBlock` or a raw
/// `Vec<LinearOp>` (matmul/linsolve operand ops). Materializes one op at a time.
#[derive(Debug)]
pub(super) struct SolveOpListObject {
    ops: OpListSource,
}

#[derive(Debug)]
enum OpListSource {
    Program(Arc<solve::ScalarProgramBlock>, usize),
    Raw(Arc<Vec<solve::LinearOp>>),
}

impl SolveOpListObject {
    fn ops(&self) -> &[solve::LinearOp] {
        match &self.ops {
            OpListSource::Program(block, idx) => &block.programs()[*idx],
            OpListSource::Raw(ops) => ops,
        }
    }
}

impl Object for SolveOpListObject {
    fn repr(self: &Arc<Self>) -> ObjectRepr {
        ObjectRepr::Seq
    }
    fn enumerate(self: &Arc<Self>) -> Enumerator {
        Enumerator::Seq(self.ops().len())
    }
    fn get_value(self: &Arc<Self>, key: &Value) -> Option<Value> {
        let idx = key.as_usize()?;
        self.ops().get(idx).map(Value::from_serialize)
    }
}

fn raw_op_list_value(ops: Arc<Vec<solve::LinearOp>>) -> Value {
    Value::from_object(SolveOpListObject {
        ops: OpListSource::Raw(ops),
    })
}

// ── IR hierarchy ─────────────────────────────────────────────────────────────

fn scalar_program_block_value(block: Arc<solve::ScalarProgramBlock>) -> Value {
    lazy_map(
        &["programs", "program_spans", "output_indices"],
        move |k| match k {
            "programs" => Some(Value::from_object(SolveProgramsObject {
                block: block.clone(),
            })),
            "program_spans" => Some(Value::from_serialize(block.program_spans())),
            "output_indices" => Some(Value::from_serialize(block.output_indices())),
            _ => None,
        },
    )
}

pub(in crate::codegen) fn compute_node_value(
    node: Arc<solve::ComputeNode>,
) -> Result<Value, CodegenError> {
    // Serialized as a tagged enum: { "MatMul": {...} } / { "ScalarPrograms": ... }
    // / { "LinSolve": {...} }. Only the active variant key is present.
    Ok(match node.as_ref() {
        solve::ComputeNode::ScalarPrograms(block) => {
            let block = Arc::new(block.clone());
            lazy_map(&["ScalarPrograms"], move |k| {
                (k == "ScalarPrograms").then(|| scalar_program_block_value(block.clone()))
            })
        }
        solve::ComputeNode::MatMul { .. } => lazy_map(&["MatMul"], move |k| {
            (k == "MatMul").then(|| matmul_value(node.clone()))
        }),
        solve::ComputeNode::LinSolve { .. } => lazy_map(&["LinSolve"], move |k| {
            (k == "LinSolve").then(|| linsolve_value(node.clone()))
        }),
        // An affine stencil renders as its scalarized expansion — matching how
        // `c_renderable_derivative_nodes` lowers stencils for the C templates.
        solve::ComputeNode::Map { .. } | solve::ComputeNode::AffineStencil { .. } => {
            let scalar = rumoca_eval_solve::to_scalar_program_block(&solve::ComputeBlock {
                nodes: vec![node.as_ref().clone()],
            })?;
            let scalar = Arc::new(scalar);
            lazy_map(&["ScalarPrograms"], move |k| {
                (k == "ScalarPrograms").then(|| scalar_program_block_value(scalar.clone()))
            })
        }
    })
}

fn matmul_value(node: Arc<solve::ComputeNode>) -> Value {
    lazy_map(
        &[
            "lhs_ops",
            "lhs_start",
            "rhs_ops",
            "rhs_start",
            "m",
            "k",
            "n",
            "lhs_pattern",
            "rhs_pattern",
            "metadata",
            "span",
        ],
        move |k| {
            let solve::ComputeNode::MatMul {
                lhs_ops,
                lhs_start,
                rhs_ops,
                rhs_start,
                m,
                k: kk,
                n,
                lhs_pattern,
                rhs_pattern,
                metadata,
                span,
            } = node.as_ref()
            else {
                return None;
            };
            match k {
                "lhs_ops" => Some(raw_op_list_value(Arc::new(lhs_ops.clone()))),
                "rhs_ops" => Some(raw_op_list_value(Arc::new(rhs_ops.clone()))),
                "lhs_start" => Some(Value::from(*lhs_start)),
                "rhs_start" => Some(Value::from(*rhs_start)),
                "m" => Some(Value::from(*m)),
                "k" => Some(Value::from(*kk)),
                "n" => Some(Value::from(*n)),
                "lhs_pattern" => Some(Value::from_serialize(lhs_pattern)),
                "rhs_pattern" => Some(Value::from_serialize(rhs_pattern)),
                "metadata" => Some(Value::from_serialize(metadata)),
                "span" => Some(Value::from_serialize(span)),
                _ => None,
            }
        },
    )
}

fn linsolve_value(node: Arc<solve::ComputeNode>) -> Value {
    lazy_map(
        &[
            "setup_ops",
            "matrix_start",
            "rhs_start",
            "n",
            "next_reg",
            "matrix_pattern",
            "metadata",
            "span",
        ],
        move |k| {
            let solve::ComputeNode::LinSolve {
                setup_ops,
                matrix_start,
                rhs_start,
                n,
                next_reg,
                matrix_pattern,
                metadata,
                span,
            } = node.as_ref()
            else {
                return None;
            };
            match k {
                "setup_ops" => Some(raw_op_list_value(Arc::new(setup_ops.clone()))),
                "matrix_start" => Some(Value::from(*matrix_start)),
                "rhs_start" => Some(Value::from(*rhs_start)),
                "n" => Some(Value::from(*n)),
                "next_reg" => Some(Value::from(*next_reg)),
                "matrix_pattern" => Some(Value::from_serialize(matrix_pattern)),
                "metadata" => Some(Value::from_serialize(metadata)),
                "span" => Some(Value::from_serialize(span)),
                _ => None,
            }
        },
    )
}

/// Lazy view of a `ComputeBlock` exposing `nodes` (structured) plus the derived
/// `scalar_programs` fallback and counts — matching `solve_template_blocks_value`.
pub(super) fn compute_block_value(
    block: Arc<solve::ComputeBlock>,
    numbering: RegisterNumbering,
) -> Result<Value, CodegenError> {
    super::lazy_scalar_projection::validate(&block)?;
    let (scalar_programs, scalar_plan) =
        super::lazy_scalar_projection::views(block.clone(), numbering);
    let output_count = block.len()?;
    let uses_linear_solve = block.uses_linear_solve_component();
    let nodes = nodes_value(block.clone())?;
    let jax_plan = super::render_solve::jax_plan_value(block.clone());
    Ok(lazy_map(
        &[
            "nodes",
            "scalar_plan",
            "jax_plan",
            "scalar_programs",
            "output_count",
            "tensor_node_count",
            "scalar_programs_use_linear_solve_component",
        ],
        move |k| match k {
            "nodes" => Some(nodes.clone()),
            "scalar_plan" => Some(scalar_plan.clone()),
            "jax_plan" => Some(jax_plan.clone()),
            "scalar_programs" => Some(scalar_programs.clone()),
            "output_count" => Some(Value::from(output_count)),
            "tensor_node_count" => Some(Value::from(block.tensor_node_count())),
            "scalar_programs_use_linear_solve_component" => Some(Value::from(uses_linear_solve)),
            _ => None,
        },
    ))
}

fn continuous_value(handle: SolveRenderHandle) -> Result<Value, CodegenError> {
    let problem = handle.problem();
    let numbering = handle.register_numbering();
    let exact_assignments =
        super::me_projection::exact_algebraic_assignments_value(problem, numbering)?;
    let block =
        |block: &solve::ComputeBlock| compute_block_value(Arc::new(block.clone()), numbering);
    let implicit_rhs = block(&problem.continuous.implicit_rhs)?;
    let derivative_rhs = block(&problem.continuous.derivative_rhs)?;
    let residual = block(&problem.continuous.residual)?;
    let manifold = block(&problem.continuous.manifold_residual)?;
    let algebraic_tearing = algebraic_tearing_value(problem, numbering)?;
    Ok(lazy_map(
        &[
            "implicit_rhs",
            "implicit_row_targets",
            "exact_algebraic_assignments",
            "algebraic_projection_plan",
            "algebraic_tearing",
            "residual",
            "derivative_rhs",
            "manifold_residual",
            "manifold_projection_plan",
            "reduced_chart_set",
            "refresh_owners",
        ],
        move |k| {
            let c = &handle.problem().continuous;
            match k {
                "algebraic_tearing" => Some(algebraic_tearing.clone()),
                "implicit_rhs" => Some(implicit_rhs.clone()),
                "exact_algebraic_assignments" => Some(exact_assignments.clone()),
                "derivative_rhs" => Some(derivative_rhs.clone()),
                "residual" => Some(residual.clone()),
                "manifold_residual" => Some(manifold.clone()),
                "manifold_projection_plan" => {
                    Some(Value::from_serialize(&c.manifold_projection_plan))
                }
                "reduced_chart_set" => Some(Value::from_serialize(&c.reduced_chart_set)),
                "refresh_owners" => Some(Value::from_serialize(&c.refresh_owners)),
                "implicit_row_targets" => Some(Value::from_serialize(&c.implicit_row_targets)),
                "algebraic_projection_plan" => {
                    Some(Value::from_serialize(&c.algebraic_projection_plan))
                }
                _ => None,
            }
        },
    ))
}

/// Reuse the evaluator's certified isolators and causal order; no target infers assignments.
fn algebraic_tearing_value(
    problem: &solve::SolveProblem,
    numbering: RegisterNumbering,
) -> Result<Value, CodegenError> {
    let prepared = rumoca_eval_solve::PreparedScalarProgramBlock::from_compute_block(
        &problem.continuous.implicit_rhs,
    )
    .map_err(|error| CodegenError::template(error.to_string()))?;
    let blocks = problem
        .continuous
        .algebraic_projection_plan
        .blocks
        .scalar_blocks()
        .iter()
        .map(|block| torn_block_value(&prepared, block, numbering))
        .collect::<Result<Vec<_>, _>>()?;
    Ok(Value::from(blocks))
}

fn torn_block_value(
    prepared: &rumoca_eval_solve::PreparedScalarProgramBlock,
    block: &solve::AlgebraicProjectionBlock,
    numbering: RegisterNumbering,
) -> Result<Value, CodegenError> {
    let Some(tearing) = &block.tearing else {
        return Ok(Value::from(()));
    };
    let causal = tearing
        .causal_steps
        .iter()
        .map(|step| (step.row, step.y_index))
        .collect::<Vec<_>>();
    let Some(composite) = prepared
        .prepare_torn_sweep(&causal, &tearing.residual_rows)
        .and_then(|sweep| prepared.torn_sweep_composite(&sweep))
    else {
        return Ok(Value::from(()));
    };
    let Some(outputs) = composite
        .residual_outputs
        .iter()
        .copied()
        .collect::<Option<Vec<_>>>()
    else {
        return Ok(Value::from(()));
    };
    let spans = causal
        .iter()
        .map(|(row, _)| {
            let (program, _) = prepared.row_output_position(*row)?;
            prepared.block().program_span(program)
        })
        .collect::<Option<Vec<_>>>()
        .ok_or_else(|| CodegenError::template("Torn causal row has no source provenance"))?;
    let assignments =
        solve::ScalarProgramBlock::with_program_spans(composite.assignment_rows, spans)
            .map_err(|error| CodegenError::template(error.to_string()))?;
    let assignments = ScalarProgramPlan::new(Arc::new(assignments), numbering)?;
    let residuals = ScalarProgramPlan::new(Arc::new(composite.residual_block), numbering)?;
    Ok(minijinja::context! {
        tear_y_indices => tearing.tear_y_indices,
        assignment_targets => composite.assignment_targets,
        residual_outputs => outputs,
        assignment_plan => Value::from_object(assignments),
        residual_plan => Value::from_object(residuals),
    })
}

/// Target-local explicit algebraic execution profile.
///
/// The profile consumes only checked Solve inventories and issued assignment
/// programs. Assignment-shape derivation and dependency discovery already ran
/// when the Solve owner was constructed or replayed from wire.
#[must_use]
pub fn explicit_algebraic_assignment_complete(problem: &solve::SolveProblem) -> bool {
    explicit_algebraic_assignment_complete_with_calls(problem, None)
}

/// [`explicit_algebraic_assignment_complete`] for a target that inlines the
/// model's pure calls (`pure_calls`, from the same Solve lowering).
#[must_use]
pub fn explicit_algebraic_assignment_complete_with_calls(
    problem: &solve::SolveProblem,
    pure_calls: Option<&solve::SolvePureCallTable>,
) -> bool {
    algebraic_assignment_ownership_complete(problem)
        && materialized_assignment_programs(problem, pure_calls, false).is_ok()
}

fn algebraic_assignment_ownership_complete(problem: &solve::SolveProblem) -> bool {
    if problem.validate().is_err() {
        return false;
    }
    let continuous = &problem.continuous;
    // Every non-state solver slot, outputs included, needs an assignment.
    let state_count = problem.solve_layout.state_scalar_count();
    let Some(required_algebraic_end) = state_count.checked_add(non_state_scalar_count(problem))
    else {
        return false;
    };
    let expected_targets = continuous
        .algebraic_projection_plan
        .blocks
        .scalar_blocks()
        .iter()
        .flat_map(|block| block.y_indices.iter().copied())
        .collect::<std::collections::BTreeSet<_>>();
    if !(state_count..required_algebraic_end).all(|target| expected_targets.contains(&target)) {
        return false;
    }
    if expected_targets.is_empty() {
        return continuous.implicit_rhs.is_empty();
    }
    let owners = &continuous.refresh_owners;
    if owners.algebraic().simultaneous_plan != continuous.algebraic_projection_plan
        || owners.algebraic().simultaneous_block_indices
            != (0..continuous.algebraic_projection_plan.blocks.len()).collect::<Vec<_>>()
        || !exact_assignment_stages_render_scalar(owners)
    {
        return false;
    }
    let Some(assignments) = ordered_exact_algebraic_assignments(owners) else {
        return false;
    };
    let mut assigned = std::collections::BTreeSet::new();
    let mut settled = solve::SettledIntervals::default();
    let mut rows = std::collections::BTreeSet::new();
    for (program, position) in assignments {
        let Some(&target) = program.target_indices().get(position) else {
            return false;
        };
        let Some(shape) = program.assignment_shapes().get(position) else {
            return false;
        };
        if target != shape.target_y_index()
            || !expected_targets.contains(&target)
            || !supported_explicit_assignment_shape(shape)
            || program
                .assignment_y_dependencies(position)
                .is_none_or(|dependencies| {
                    dependencies.reads_unresolved(
                        target,
                        &expected_targets,
                        |dependency| assigned.contains(&dependency),
                        &mut settled,
                    )
                })
            || !assigned.insert(target)
        {
            return false;
        }
        if position == 0 {
            rows.extend(program.row_owners().iter().copied());
        }
    }
    let required_rows = owners.algebraic().rows.iter().map(|row| row.owner_id());
    assigned == expected_targets && rows == required_rows.collect()
}

/// One materialized assignment program: its scalar ops, its provenance, and
/// the `y` slots it assigns (in its store order).
type MaterializedAssignment = (Vec<solve::LinearOp>, rumoca_core::Span, Vec<usize>);

/// Every ordered exact assignment program, materialized and lowered to scalar
/// ops, with the `y` slots it assigns. The error names the first program whose
/// scalar lowering is refused, or is `None` when a program cannot be
/// materialized at all.
fn materialized_assignment_programs(
    problem: &solve::SolveProblem,
    pure_calls: Option<&solve::SolvePureCallTable>,
    device: bool,
) -> Result<Vec<MaterializedAssignment>, Option<UnloweredRow>> {
    let assignments =
        ordered_exact_algebraic_assignments(&problem.continuous.refresh_owners).ok_or(None)?;
    let mut programs = Vec::new();
    let mut previous: Option<&solve::ExactRefreshAssignmentProgram> = None;
    for (program, _) in assignments {
        // One owner contributes one consecutive entry per assigned target;
        // materialize it once.
        if previous.is_some_and(|seen| std::ptr::eq(seen, program)) {
            continue;
        }
        previous = Some(program);
        let block = program
            .final_scalar_program(&problem.continuous.implicit_rhs)
            .map_err(|_| None)?;
        let [ops] = block.programs() else {
            return Err(None);
        };
        let span = block.program_span(0).ok_or(None)?;
        let lowered = if device && super::lane_execution::retains_device_matrix(ops) {
            ops.clone()
        } else {
            rumoca_eval_solve::lower_scalar_ops(
                ops,
                pure_calls,
                rumoca_eval_solve::AssertionLowering::TypedCall,
            )
            .map_err(|refusal| Some(UnloweredRow { refusal, span }))?
        };
        programs.push((lowered, span, program.target_indices().to_vec()));
    }
    Ok(programs)
}

/// Why the issued exact refresh assignments of a model with algebraic or
/// output slots have no scalar rows: the first assignment whose scalar
/// lowering is refused, or `None` when the rows exist, the model has no such
/// slots, or the assignments do not own every slot.
pub(super) fn unlowered_algebraic_assignment(
    problem: &solve::SolveProblem,
    pure_calls: Option<&solve::SolvePureCallTable>,
) -> Option<UnloweredRow> {
    if non_state_scalar_count(problem) == 0 || !algebraic_assignment_ownership_complete(problem) {
        return None;
    }
    materialized_assignment_programs(problem, pure_calls, false)
        .err()
        .flatten()
}

/// One scalar program of a block that has no scalar expansion.
#[derive(Clone, Copy, Debug)]
pub(super) struct UnloweredRow {
    refusal: rumoca_eval_solve::ScalarLoweringRefusal,
    span: rumoca_core::Span,
}

impl UnloweredRow {
    /// The refusal of `feature` at this row's equation.
    pub(super) fn error(&self, feature: &str) -> CodegenError {
        CodegenError::SolveScalarizationFailed {
            message: unlowered_message(feature, self.refusal),
            span: Some(self.span),
        }
    }
}

fn unlowered_message(feature: &str, refusal: rumoca_eval_solve::ScalarLoweringRefusal) -> String {
    format!(
        "unsupported-feature:{feature}: this equation cannot be lowered to scalar operations: \
         {refusal}"
    )
}

/// `block` with every scalar-program node's tensor register ops lowered to
/// scalar ops; other nodes (MatMul, LinSolve, maps) are left for the
/// template's scalar view. The inner error is the first program that cannot
/// be lowered.
pub(super) fn scalar_lowered_block(
    block: &solve::ComputeBlock,
    pure_calls: Option<&solve::SolvePureCallTable>,
) -> Result<Result<solve::ComputeBlock, UnloweredRow>, CodegenError> {
    let mut nodes = Vec::with_capacity(block.nodes.len());
    for node in &block.nodes {
        match scalar_lowered_node(node, pure_calls)? {
            Ok(node) => nodes.push(node),
            Err(row) => return Ok(Err(row)),
        }
    }
    Ok(Ok(solve::ComputeBlock { nodes }))
}

/// Every row lowered to scalar ops for a template that prints scalar ops only
/// (MLIR): tensor register ops expand and each `PureCall` is inlined from
/// `pure_calls`. A row the shared lowering cannot expand is refused here, by
/// name, so the template never meets an op it has no arm for.
pub(super) fn scalar_lowered_rows(
    rows: Vec<Vec<solve::LinearOp>>,
    spans: &[rumoca_core::Span],
    pure_calls: Option<&solve::SolvePureCallTable>,
    target: &str,
) -> Result<Vec<Vec<solve::LinearOp>>, CodegenError> {
    if rows.len() != spans.len() {
        return Err(CodegenError::template(
            "scalar rows and their source spans are not aligned",
        ));
    }
    rows.into_iter()
        .zip(spans)
        .map(|(row, span)| {
            rumoca_eval_solve::lower_scalar_ops(
                &row,
                pure_calls,
                rumoca_eval_solve::AssertionLowering::TypedCall,
            )
            .map_err(|refusal| {
                let ops = row
                    .iter()
                    .map(solve::LinearOp::kind_name)
                    .collect::<std::collections::BTreeSet<_>>();
                CodegenError::SolveScalarizationFailed {
                    message: format!(
                        "{} (ops: {ops:?})",
                        unlowered_message(&format!("{target}.unlowerable-row"), refusal)
                    ),
                    span: Some(*span),
                }
            })
        })
        .collect()
}

/// One node with its scalar programs lowered; the inner error is the first
/// program that cannot be.
fn scalar_lowered_node(
    node: &solve::ComputeNode,
    pure_calls: Option<&solve::SolvePureCallTable>,
) -> Result<Result<solve::ComputeNode, UnloweredRow>, CodegenError> {
    let solve::ComputeNode::ScalarPrograms(programs) = node else {
        return Ok(Ok(node.clone()));
    };
    let mut lowered = Vec::with_capacity(programs.programs().len());
    for (index, program) in programs.programs().iter().enumerate() {
        match rumoca_eval_solve::lower_scalar_ops(
            program,
            pure_calls,
            rumoca_eval_solve::AssertionLowering::TypedCall,
        ) {
            Ok(row) => lowered.push(row),
            Err(refusal) => {
                let span = programs.program_span(index).ok_or_else(|| {
                    CodegenError::template("a scalar program has no source provenance")
                })?;
                return Ok(Err(UnloweredRow { refusal, span }));
            }
        }
    }
    solve::ScalarProgramBlock::with_output_indices(
        lowered,
        programs.program_spans().to_vec(),
        programs.output_indices().to_vec(),
    )
    .map(|block| Ok(solve::ComputeNode::ScalarPrograms(block)))
    .map_err(|error| CodegenError::template(error.to_string()))
}

/// Whether the explicit initialization's ordered parameter and state updates
/// admit the final scalar projection, including the model's pure-call owners
/// (see `explicit_initialization_updates`).
#[must_use]
pub fn explicit_initialization_renderable_with_calls(
    problem: &solve::SolveProblem,
    pure_calls: Option<&solve::SolvePureCallTable>,
) -> bool {
    solve::solve_initialization_is_explicit(problem)
        && explicit_initialization_updates(problem, pure_calls).is_some()
}

/// Whether the single periodic GPU profile can publish the checked P ranges.
#[must_use]
pub fn periodic_parameter_clock_admissible(problem: &solve::SolveProblem) -> bool {
    use rumoca_phase_solve::periodic_updates::{parameter_update_body, prepare_parameter_clock};
    prepare_parameter_clock(problem, false).is_ok_and(|clock| {
        clock
            .assignments
            .iter()
            .all(|update| parameter_update_body(update.program).is_some())
    })
}

/// Which storage one explicit initialization update assigns.
enum InitializationColumn {
    Parameters,
    States,
}

/// The explicit initialization's updates in order, each lowered to scalar
/// ops with the slot index of every output it stores. One update may assign
/// several slots (an array-valued binding evaluates its call once), all of
/// them parameters or all states. `None` when an update does not lower or
/// assigns both.
fn explicit_initialization_updates(
    problem: &solve::SolveProblem,
    pure_calls: Option<&solve::SolvePureCallTable>,
) -> Option<Vec<(InitializationColumn, MaterializedAssignment)>> {
    problem
        .initialization
        .update_assignments()?
        .into_iter()
        .map(|assignment| {
            let lowered = rumoca_eval_solve::lower_scalar_ops(
                assignment.program,
                pure_calls,
                rumoca_eval_solve::AssertionLowering::TypedCall,
            )
            .ok()?;
            let (columns, indices): (Vec<_>, Vec<_>) = assignment
                .targets
                .iter()
                .map(|target| match target {
                    solve::ScalarSlot::P { index, .. } => Some((true, *index)),
                    solve::ScalarSlot::Y { index, .. } => Some((false, *index)),
                    _ => None,
                })
                .collect::<Option<Vec<_>>>()?
                .into_iter()
                .unzip();
            let column = match columns.as_slice() {
                [true, rest @ ..] if rest.iter().all(|p| *p) => InitializationColumn::Parameters,
                [false, rest @ ..] if rest.iter().all(|p| !*p) => InitializationColumn::States,
                _ => return None,
            };
            Some((column, (lowered, assignment.span, indices)))
        })
        .collect()
}

/// The algebraic refresh as one scalar block a pure-RHS template can execute.
///
/// When every algebraic slot is owned by an issued exact assignment
/// ([`explicit_algebraic_assignment_complete`]), the assignments are
/// materialized in their checked construction order. Each block output is
/// paired with the `y` slot it assigns, so a template that renders the block
/// before `derivative_rhs` fills every algebraic slot the derivative rows read.
/// `None` when the refresh is not a complete explicit assignment schedule;
/// such a model is refused at the target capability gate.
pub(super) fn explicit_algebraic_assignment_block(
    problem: &solve::SolveProblem,
    pure_calls: Option<&solve::SolvePureCallTable>,
) -> Result<Option<solve::ComputeBlock>, CodegenError> {
    algebraic_assignment_block(problem, pure_calls, false)
}

fn algebraic_assignment_block(
    problem: &solve::SolveProblem,
    pure_calls: Option<&solve::SolvePureCallTable>,
    device: bool,
) -> Result<Option<solve::ComputeBlock>, CodegenError> {
    if non_state_scalar_count(problem) == 0 || !algebraic_assignment_ownership_complete(problem) {
        return Ok(unavailable_algebraic_assignment_block());
    }
    materialized_assignment_programs(problem, pure_calls, device)
        .ok()
        .map(materialize_output_assignments)
        .transpose()
}

/// The algebraic and output solver slots: the ones a refresh assigns.
pub(super) fn non_state_scalar_count(problem: &solve::SolveProblem) -> usize {
    let layout = &problem.solve_layout;
    layout.solver_scalar_count() - layout.state_scalar_count()
}

fn unavailable_algebraic_assignment_block() -> Option<solve::ComputeBlock> {
    None
}

pub(super) struct ScalarInitializationBlocks {
    pub parameters: Option<solve::ComputeBlock>,
    pub states: Option<solve::ComputeBlock>,
}

/// Prepare each explicit update once, then partition its checked program into
/// parameter or state outputs while retaining construction order and provenance.
/// An unsupported update leaves both scalar views absent.
pub(super) fn initialization_blocks(
    problem: &solve::SolveProblem,
    pure_calls: Option<&solve::SolvePureCallTable>,
) -> Result<ScalarInitializationBlocks, CodegenError> {
    let absent = || ScalarInitializationBlocks {
        parameters: None,
        states: None,
    };
    if !solve::solve_initialization_is_explicit(problem) {
        return Ok(absent());
    }
    let Some(updates) = explicit_initialization_updates(problem, pure_calls) else {
        return Ok(absent());
    };
    let mut parameters = Vec::new();
    let mut states = Vec::new();
    for (column, update) in updates {
        match column {
            InitializationColumn::Parameters => parameters.push(update),
            InitializationColumn::States => states.push(update),
        }
    }
    Ok(ScalarInitializationBlocks {
        parameters: (!parameters.is_empty())
            .then(|| materialize_output_assignments(parameters))
            .transpose()?,
        states: (!states.is_empty())
            .then(|| materialize_output_assignments(states))
            .transpose()?,
    })
}

/// Build one scalar block whose outputs are the assigned slot indices.
fn materialize_output_assignments(
    programs: Vec<MaterializedAssignment>,
) -> Result<solve::ComputeBlock, CodegenError> {
    let mut ops = Vec::new();
    let mut spans = Vec::new();
    let mut output_indices = Vec::new();
    for (program, span, targets) in programs {
        ops.push(program);
        spans.push(span);
        output_indices.extend(targets);
    }
    let block = solve::ScalarProgramBlock::with_output_indices(ops, spans, output_indices)
        .map_err(|error| CodegenError::template(error.to_string()))?;
    Ok(solve::ComputeBlock {
        nodes: vec![solve::ComputeNode::ScalarPrograms(block)],
    })
}

/// Whether an issued exact assignment can run as straight-line scalar code.
///
/// Shapes materialize through the checked exact-assignment builder
/// (`ExactRefreshAssignmentProgram::final_scalar_program`). Shapes that divide
/// by a runtime coefficient (`Affine` with a coefficient register,
/// `Reciprocal`) are materialized guarded: a zero or non-finite coefficient
/// poisons the value to NaN, so a degenerate point fails loudly in the host
/// integrator instead of producing a silently wrong derivative. Only a
/// construction-constant coefficient must be a usable divisor.
///
/// `TensorAffine` materializes into tensor register ops (`TensorFill`, ...);
/// those are lowered to scalar ops (`rumoca_eval_solve::lower_scalar_ops`), and a program that
/// cannot be lowered fails `materialized_assignment_programs`.
fn supported_explicit_assignment_shape(shape: &solve::TargetAssignmentShape) -> bool {
    match shape {
        solve::TargetAssignmentShape::Zero { .. }
        | solve::TargetAssignmentShape::Direct { .. }
        | solve::TargetAssignmentShape::Reciprocal { .. }
        | solve::TargetAssignmentShape::TensorAffine { .. } => true,
        solve::TargetAssignmentShape::Affine {
            coefficient_reg,
            coefficient_scale,
            ..
        } => {
            coefficient_reg.is_some()
                || (coefficient_scale.is_finite() && *coefficient_scale != 0.0)
        }
        solve::TargetAssignmentShape::Additive { coefficient, .. } => {
            coefficient.is_finite() && *coefficient != 0.0
        }
    }
}

fn ordered_exact_algebraic_assignments(
    owners: &solve::ContinuousRefreshOwners,
) -> Option<Vec<(&solve::ExactRefreshAssignmentProgram, usize)>> {
    let mut assignments = Vec::new();
    for stage in &owners.algebraic().value_stages {
        let (static_sequence, dynamic_sequence) = match stage {
            solve::RefreshStage::CausalSeedSweep { .. } => continue,
            solve::RefreshStage::ExactAssignments {
                static_sequence,
                dynamic_sequence,
                ..
            } => (*static_sequence, *dynamic_sequence),
            solve::RefreshStage::ProjectionBlock { .. } => return None,
        };
        for sequence in [static_sequence, dynamic_sequence] {
            let Some(schedule) = owners.exact_assignment_schedule(sequence) else {
                continue;
            };
            for program_id in schedule.program_ids() {
                let program = owners.exact_assignment_program(*program_id)?;
                assignments
                    .extend((0..program.target_indices().len()).map(|index| (program, index)));
            }
        }
    }
    Some(assignments)
}

const DISCRETE_KEYS: &[&str] = &[
    "runtime_assignment_rhs",
    "runtime_assignment_plan",
    "runtime_assignment_targets",
    "runtime_assignment_roles",
    "post_commit_assignment_rhs",
    "post_commit_assignment_plan",
    "guarded_assignment_plan",
    "guarded_assignment_targets",
    "event_iteration_plan",
    "event_transactions",
    "clock_partition_order",
    "clock_owners",
    "row_roles",
    "structured_row_roles",
    "guarded_assignment_clock_owners",
    "structured_update_count",
    "structured_rhs",
    "structured_assignments",
    "structured_clock_owners",
    "clock_partition_intermediate_count",
    "clock_partition_intermediate_plan",
    "clock_partition_intermediate_targets",
    "clock_partition_intermediate_clocks",
    "post_commit_assignment_targets",
    "post_commit_assignment_runtime_rows",
    "rhs",
    "rhs_plan",
    "event_conditional_regions",
    "update_targets",
    "pre_modes",
    "observation_refresh",
];

/// The discrete fields whose plans are built once, when the view is created.
struct DiscretePlans {
    rhs: Value,
    rhs_plan: Value,
    event_conditional_regions: std::sync::OnceLock<Value>,
    runtime_assignment_plan: Value,
    post_commit_assignment_plan: Value,
    guarded_assignment_plan: Value,
    structured_rhs: Value,
    structured_assignments: Value,
    clock_intermediate_plan: Value,
    targets: Vec<solve::ScalarSlot>,
    pre_modes: Vec<solve::DiscreteEventPreMode>,
    observation_refresh: Vec<bool>,
}

fn plan_value(
    block: &solve::ScalarProgramBlock,
    numbering: RegisterNumbering,
) -> Result<Value, CodegenError> {
    Ok(Value::from_object(ScalarProgramPlan::new(
        Arc::new(block.clone()),
        numbering,
    )?))
}

fn structured_assignments_value(
    discrete: &solve::DiscreteSolveSystem,
) -> Result<Value, CodegenError> {
    let assignments = (0..discrete.structured_updates.len())
        .map(|index| {
            discrete
                .structured_assignments(index)
                .map_err(|error| CodegenError::template(error.to_string()))
        })
        .collect::<Result<Vec<_>, _>>()?;
    Ok(Value::from_serialize(&assignments))
}

impl DiscretePlans {
    fn build(
        discrete: &solve::DiscreteSolveSystem,
        numbering: RegisterNumbering,
    ) -> Result<Self, CodegenError> {
        let scalar = super::discrete_render_view::DiscreteRenderView::checked(discrete)?;
        Ok(Self {
            rhs: scalar_program_block_value(Arc::new(scalar.rhs)),
            rhs_plan: plan_value(&discrete.rhs, numbering)?,
            event_conditional_regions: std::sync::OnceLock::new(),
            runtime_assignment_plan: plan_value(&discrete.runtime_assignment_rhs, numbering)?,
            post_commit_assignment_plan: plan_value(
                &discrete.post_commit_assignment_rhs,
                numbering,
            )?,
            guarded_assignment_plan: guarded_assignment_plan(discrete, numbering)?,
            structured_rhs: compute_block_value(
                Arc::new(discrete.structured_rhs.clone()),
                numbering,
            )?,
            structured_assignments: structured_assignments_value(discrete)?,
            clock_intermediate_plan: plan_value(
                &discrete.clock_partition_intermediates,
                numbering,
            )?,
            targets: scalar.targets,
            pre_modes: scalar.pre_modes,
            observation_refresh: scalar.observation_refresh,
        })
    }

    /// Fields served from the precomputed plans.
    fn planned(&self, key: &str) -> Option<Value> {
        Some(match key {
            "rhs" => self.rhs.clone(),
            "rhs_plan" => self.rhs_plan.clone(),
            "runtime_assignment_plan" => self.runtime_assignment_plan.clone(),
            "post_commit_assignment_plan" => self.post_commit_assignment_plan.clone(),
            "guarded_assignment_plan" => self.guarded_assignment_plan.clone(),
            "clock_partition_intermediate_plan" => self.clock_intermediate_plan.clone(),
            "structured_rhs" => self.structured_rhs.clone(),
            "structured_assignments" => self.structured_assignments.clone(),
            "update_targets" => Value::from_serialize(&self.targets),
            "pre_modes" => Value::from_serialize(&self.pre_modes),
            "observation_refresh" => Value::from_serialize(&self.observation_refresh),
            _ => return None,
        })
    }
}

/// Row, role, clock and event fields read straight from the system.
fn discrete_row_field(d: &solve::DiscreteSolveSystem, key: &str) -> Option<Value> {
    Some(match key {
        "guarded_assignment_targets" => Value::from_serialize(
            d.guarded_assignments
                .iter()
                .map(|program| program.target_ranges())
                .collect::<Vec<_>>(),
        ),
        "event_iteration_plan" => Value::from_serialize(&d.event_iteration_plan),
        "event_transactions" => Value::from_serialize(&d.event_transactions),
        "clock_partition_order" => Value::from_serialize(&d.clock_partition_order),
        "clock_owners" => Value::from_serialize(&d.clock_owners),
        "row_roles" => Value::from_serialize(&d.row_roles),
        "structured_row_roles" => Value::from_serialize(
            d.structured_updates
                .iter()
                .map(|update| update.role)
                .collect::<Vec<_>>(),
        ),
        "guarded_assignment_clock_owners" => Value::from_serialize(
            d.guarded_assignments
                .iter()
                .map(|program| program.clock_owners())
                .collect::<Vec<_>>(),
        ),
        "structured_clock_owners" => Value::from_serialize(
            d.structured_updates
                .iter()
                .map(|update| update.clock_owner)
                .collect::<Vec<_>>(),
        ),
        "structured_update_count" => Value::from(d.structured_updates.len()),
        "clock_partition_intermediate_count" => Value::from(d.clock_partition_intermediates.len()),
        "clock_partition_intermediate_targets" => {
            Value::from_serialize(&d.clock_partition_intermediate_targets)
        }
        "clock_partition_intermediate_clocks" => {
            Value::from_serialize(&d.clock_partition_intermediate_clocks)
        }
        _ => return None,
    })
}

/// Runtime and post-commit assignment fields read straight from the system.
fn discrete_assignment_field(d: &solve::DiscreteSolveSystem, key: &str) -> Option<Value> {
    Some(match key {
        "runtime_assignment_rhs" => {
            scalar_program_block_value(Arc::new(d.runtime_assignment_rhs.clone()))
        }
        "runtime_assignment_targets" => Value::from_serialize(&d.runtime_assignment_targets),
        "runtime_assignment_roles" => Value::from_serialize(&d.runtime_assignment_roles),
        "post_commit_assignment_rhs" => {
            scalar_program_block_value(Arc::new(d.post_commit_assignment_rhs.clone()))
        }
        "post_commit_assignment_targets" => {
            Value::from_serialize(&d.post_commit_assignment_targets)
        }
        "post_commit_assignment_runtime_rows" => {
            Value::from_serialize(&d.post_commit_assignment_runtime_rows)
        }
        _ => return None,
    })
}

fn discrete_value(handle: SolveRenderHandle) -> Result<Value, CodegenError> {
    let plans = DiscretePlans::build(&handle.problem().discrete, handle.register_numbering())?;
    Ok(lazy_map(DISCRETE_KEYS, move |key| {
        let discrete = &handle.problem().discrete;
        if key == "event_conditional_regions" {
            return Some(
                plans
                    .event_conditional_regions
                    .get_or_init(|| super::event_conditional_regions::catalog_value(discrete))
                    .clone(),
            );
        }
        plans
            .planned(key)
            .or_else(|| discrete_row_field(discrete, key))
            .or_else(|| discrete_assignment_field(discrete, key))
    }))
}

fn delay_value(
    partition: &solve::SolveDelayPartition,
    numbering: RegisterNumbering,
) -> Result<Value, CodegenError> {
    let plans = [
        &partition.source_rhs,
        &partition.delay_time_rhs,
        &partition.delay_max_rhs,
    ]
    .into_iter()
    .map(|block| ScalarProgramPlan::new(Arc::new(block.clone()), numbering).map(Value::from_object))
    .collect::<Result<Vec<_>, _>>()?;
    let partition = Arc::new(partition.clone());
    Ok(lazy_map(
        &[
            "source_rhs",
            "delay_time_rhs",
            "delay_max_rhs",
            "source_plan",
            "delay_time_plan",
            "delay_max_plan",
            "value_parameter_indices",
            "source_is_discrete",
        ],
        move |key| match key {
            "source_plan" => Some(plans[0].clone()),
            "delay_time_plan" => Some(plans[1].clone()),
            "delay_max_plan" => Some(plans[2].clone()),
            "source_rhs" => Some(scalar_program_block_value(Arc::new(
                partition.source_rhs.clone(),
            ))),
            "delay_time_rhs" => Some(scalar_program_block_value(Arc::new(
                partition.delay_time_rhs.clone(),
            ))),
            "delay_max_rhs" => Some(scalar_program_block_value(Arc::new(
                partition.delay_max_rhs.clone(),
            ))),
            "value_parameter_indices" => {
                Some(Value::from_serialize(&partition.value_parameter_indices))
            }
            "source_is_discrete" => Some(Value::from_serialize(&partition.source_is_discrete)),
            _ => None,
        },
    ))
}

fn events_value(handle: SolveRenderHandle) -> Result<Value, CodegenError> {
    let problem = handle.problem();
    let numbering = handle.register_numbering();
    let delays = delay_value(&problem.events.delays, numbering)?;
    let root_neighborhoods = Value::from_serialize(
        solve::root_neighborhoods(&problem.events.root_conditions)
            .map_err(|error| CodegenError::template(error.to_string()))?,
    );
    let root_plan = plan_value(&problem.events.root_conditions, numbering)?;
    let action_plan = plan_value(&problem.events.action_conditions, numbering)?;
    let dynamic_time_event_plan = plan_value(&problem.events.dynamic_time_event_rhs, numbering)?;
    let messages = super::fmi_c_assertions::messages(problem)?;
    let message_plan = messages.rows_value(numbering)?;
    let message_parts = Value::from_serialize(&messages.parts);
    Ok(lazy_map(
        &[
            "action_message_plan",
            "action_message_parts",
            "root_conditions",
            "condition_memory_parameter_indices",
            "has_terminal_event",
            "delays",
            "root_plan",
            "root_relation_memory_targets",
            "root_zero_domains",
            "root_relation_refresh_roles",
            "root_neighborhoods",
            "scheduled_root_conditions",
            "scheduled_time_events",
            "dynamic_time_event_names",
            "dynamic_time_event_rhs",
            "dynamic_time_event_plan",
            "action_conditions",
            "action_plan",
            "actions",
        ],
        move |k| {
            let e = &handle.problem().events;
            match k {
                "condition_memory_parameter_indices" => {
                    Some(Value::from_serialize(&e.condition_memory_parameter_indices))
                }
                "has_terminal_event" => Some(Value::from(e.has_terminal_event)),
                "delays" => Some(delays.clone()),
                "root_conditions" => Some(scalar_program_block_value(Arc::new(
                    e.root_conditions.clone(),
                ))),
                "root_plan" => Some(root_plan.clone()),
                "root_neighborhoods" => Some(root_neighborhoods.clone()),
                "dynamic_time_event_rhs" => Some(scalar_program_block_value(Arc::new(
                    e.dynamic_time_event_rhs.clone(),
                ))),
                "action_conditions" => Some(scalar_program_block_value(Arc::new(
                    e.action_conditions.clone(),
                ))),
                "dynamic_time_event_plan" => Some(dynamic_time_event_plan.clone()),
                "action_plan" => Some(action_plan.clone()),
                "action_message_plan" => Some(message_plan.clone()),
                "action_message_parts" => Some(message_parts.clone()),
                "root_relation_memory_targets" => {
                    Some(Value::from_serialize(&e.root_relation_memory_targets))
                }
                "root_zero_domains" => Some(Value::from_serialize(&e.root_zero_domains)),
                "root_relation_refresh_roles" => {
                    Some(Value::from_serialize(&e.root_relation_refresh_roles))
                }
                "scheduled_root_conditions" => {
                    Some(Value::from_serialize(&e.scheduled_root_conditions))
                }
                "scheduled_time_events" => Some(Value::from_serialize(&e.scheduled_time_events)),
                "dynamic_time_event_names" => {
                    Some(Value::from_serialize(&e.dynamic_time_event_names))
                }
                "actions" => Some(Value::from_serialize(&e.actions)),
                _ => None,
            }
        },
    ))
}

pub(super) fn artifacts_value(handle: SolveRenderHandle) -> Result<Value, CodegenError> {
    let numbering = handle.register_numbering();
    let continuous = continuous_artifacts_value(handle.clone())?;
    let initial = &handle.artifacts().initialization;
    let initialization = resolved_artifact_map([
        (
            "residual_jacobian_v",
            Some(compute_block_value(
                Arc::new(initial.residual_jacobian_v.clone()),
                numbering,
            )?),
        ),
        (
            "update_jacobian_v",
            optional_scalar_plan(initial.update_jacobian_v.as_ref(), numbering)?,
        ),
    ]);
    let discrete = &handle.artifacts().discrete;
    let discrete = resolved_artifact_map([
        (
            "rhs_jacobian_v",
            optional_scalar_plan(discrete.rhs_jacobian_v.as_ref(), numbering)?,
        ),
        (
            "runtime_assignment_jacobian_v",
            optional_scalar_plan(discrete.runtime_assignment_jacobian_v.as_ref(), numbering)?,
        ),
        (
            "guarded_jacobian_v",
            optional_scalar_plan(discrete.guarded_jacobian_v.as_ref(), numbering)?,
        ),
        (
            "structured_jacobian_v",
            optional_scalar_plan(discrete.structured_jacobian_v.as_ref(), numbering)?,
        ),
    ]);
    Ok(lazy_map(
        &["continuous", "initialization", "discrete"],
        move |k| match k {
            "continuous" => Some(continuous.clone()),
            "initialization" => Some(initialization.clone()),
            "discrete" => Some(discrete.clone()),
            _ => None,
        },
    ))
}

/// Artifact maps enumerate only the entries that are present, so a template
/// that walks the context never observes an unresolved optional plan.
fn resolved_artifact_map(
    entries: impl IntoIterator<Item = (&'static str, Option<Value>)>,
) -> Value {
    let present = entries
        .into_iter()
        .filter_map(|(key, value)| value.map(|value| (key, value)))
        .collect::<IndexMap<_, _>>();
    Value::from_serialize(present)
}

/// The lazy plan object for a scalar program block that is always present.
fn scalar_plan_value(
    block: &solve::ScalarProgramBlock,
    numbering: RegisterNumbering,
) -> Result<Value, CodegenError> {
    ScalarProgramPlan::new(Arc::new(block.clone()), numbering).map(Value::from_object)
}

/// The lazy plan object for an optional scalar program block, or `None` when
/// the artifact is absent.
fn optional_scalar_plan(
    block: Option<&solve::ScalarProgramBlock>,
    numbering: RegisterNumbering,
) -> Result<Option<Value>, CodegenError> {
    block
        .map(|block| scalar_plan_value(block, numbering))
        .transpose()
}

/// Lazy `solve.artifacts.continuous` map: the continuous Jacobian / mass-matrix
/// artifacts, each produced on demand so a target that never reads them pays
/// nothing for materializing op-heavy blocks.
fn continuous_artifacts_value(handle: SolveRenderHandle) -> Result<Value, CodegenError> {
    let numbering = handle.register_numbering();
    let implicit_jacobian_v = compute_block_value(
        Arc::new(handle.artifacts().continuous.implicit_jacobian_v.clone()),
        numbering,
    )?;
    let manifold_jacobian_v = compute_block_value(
        Arc::new(handle.artifacts().continuous.manifold_jacobian_v.clone()),
        numbering,
    )?;
    let c = &handle.artifacts().continuous;
    let full_jacobian = match &c.compact_full_jacobian_v {
        Some(block) => rumoca_eval_solve::to_scalar_program_block(block)?,
        None => c.full_jacobian_v.clone(),
    };
    let full_jacobian_plan = scalar_plan_value(&full_jacobian, numbering)?;
    let full_jacobian = Arc::new(full_jacobian);
    let implicit_full_jacobian_plan = scalar_plan_value(
        &handle.artifacts().continuous.implicit_jacobian_v_scalar,
        numbering,
    )?;
    Ok(lazy_map(
        &[
            "mass_matrix",
            "manifold_jacobian_v",
            "implicit_jacobian_v",
            "full_jacobian_v",
            "full_jacobian_plan",
            "implicit_full_jacobian_plan",
        ],
        move |k| {
            let c = &handle.artifacts().continuous;
            match k {
                "manifold_jacobian_v" => Some(manifold_jacobian_v.clone()),
                "implicit_jacobian_v" => Some(implicit_jacobian_v.clone()),
                "full_jacobian_plan" => Some(full_jacobian_plan.clone()),
                "implicit_full_jacobian_plan" => Some(implicit_full_jacobian_plan.clone()),
                "full_jacobian_v" => Some(scalar_program_block_value(full_jacobian.clone())),
                "mass_matrix" => Some(Value::from_serialize(&c.mass_matrix)),
                _ => None,
            }
        },
    ))
}

/// Lazy `solve` context object: the `SolveProblem` fields plus an embedded
/// `artifacts` field (templates access `solve.artifacts.*`). Structural fields
/// (`layout`, `solve_layout`, targets) serialize eagerly (small); op-heavy
/// sub-systems are produced lazily.
pub(super) fn solve_value(handle: SolveRenderHandle) -> Result<Value, CodegenError> {
    let numbering = handle.register_numbering();
    let initialization = minijinja::context! {
        residual => compute_block_value(Arc::new(handle.problem().initialization.residual().clone()), numbering)?,
        update_plan => plan_value(handle.problem().initialization.update_rhs(), numbering)?,
        ..Value::from_serialize(&handle.problem().initialization)
    };
    let continuous = continuous_value(handle.clone())?;
    let discrete = discrete_value(handle.clone())?;
    let events = events_value(handle.clone())?;
    let artifacts_value = artifacts_value(handle.clone())?;
    Ok(lazy_map(
        &[
            "schema_version",
            "layout",
            "solve_layout",
            "periodic_assignments",
            "periodic_pulse_memories",
            "state_names",
            "input_names",
            "continuous",
            "initialization",
            "discrete",
            "events",
            "clocks",
            "artifacts",
        ],
        move |k| match k {
            "schema_version" => Some(Value::from(handle.problem().schema_version)),
            "layout" => Some(Value::from_serialize(&handle.problem().layout)),
            "periodic_pulse_memories" => Some(periodic::pulse_memories(handle.problem())),
            "periodic_assignments" => Some(periodic::assignments(handle.problem())),
            "solve_layout" => Some(Value::from_serialize(&handle.problem().solve_layout)),
            "input_names" => Some(super::solver_names::input_names(handle.clone())),
            "state_names" => Some(Value::from_object(super::solver_names::SolverStateReport(
                handle.clone(),
            ))),
            "continuous" => Some(continuous.clone()),
            "discrete" => Some(discrete.clone()),
            "events" => Some(events.clone()),
            "initialization" => Some(initialization.clone()),
            "clocks" => Some(minijinja::context! {
                render_schedules => handle.problem().clocks.periodic_event_schedules.iter().map(clock_render_schedule).collect::<Vec<_>>(),
                pre_binding_schedules => handle.problem().solve_layout.pre_param_bindings.iter().map(|binding| binding.clock_schedule.as_ref().map(clock_render_schedule)).collect::<Vec<_>>(),
                ..Value::from_serialize(&handle.problem().clocks)
            }),
            "artifacts" => Some(artifacts_value.clone()),
            _ => None,
        },
    ))
}

pub(super) fn clock_render_schedule(schedule: &solve::PeriodicEventSchedule) -> Value {
    minijinja::context! {
        period_num => schedule.lattice().period().numerator().to_string(),
        period_den => schedule.lattice().period().denominator().to_string(),
        phase_num => schedule.lattice().phase().numerator().to_string(),
        phase_den => schedule.lattice().phase().denominator().to_string(),
        anchor => Value::from_serialize(schedule.anchor()),
    }
}

/// Lazy `nodes` Seq of a `ComputeBlock` (each `ComputeNode` materialized on
/// demand, with its op lists lazy underneath).
pub(super) fn nodes_value(block: Arc<solve::ComputeBlock>) -> Result<Value, CodegenError> {
    Ok(lazy_seq(block.nodes.len(), move |i| {
        compute_node_value(Arc::new(block.nodes[i].clone())).unwrap_or_else(|error| {
            Value::from(crate::errors::render_err(error.to_string()).with_source(error))
        })
    }))
}

/// The guarded assignments as one renderable plan, their outputs numbered in
/// program order (the order `fmi.scalar_events.guarded_targets` lists).
fn guarded_assignment_plan(
    discrete: &solve::DiscreteSolveSystem,
    numbering: RegisterNumbering,
) -> Result<Value, CodegenError> {
    let (programs, spans) = discrete
        .guarded_assignments
        .iter()
        .map(|program| (program.program().to_vec(), program.span()))
        .unzip();
    let block = solve::ScalarProgramBlock::with_program_spans(programs, spans)
        .map_err(|error| CodegenError::template(error.to_string()))?;
    Ok(Value::from_object(ScalarProgramPlan::new(
        Arc::new(block),
        numbering,
    )?))
}

/// Whether the algebraic refresh is made only of exact assignments that a
/// scalar target can render. A compact singleton declaration run has no
/// scalar block receipt (so the canonical cover query refuses it), but its
/// ordered exact assignment programs are the same scalar assignments; the
/// ownership walk that follows checks every target and row against them.
fn exact_assignment_stages_render_scalar(owners: &solve::ContinuousRefreshOwners) -> bool {
    !owners.has_compact_source_recipe()
        && !owners.algebraic().rows.is_empty()
        && owners
            .algebraic()
            .value_stages
            .iter()
            .all(|stage| !matches!(stage, solve::RefreshStage::ProjectionBlock { .. }))
}
