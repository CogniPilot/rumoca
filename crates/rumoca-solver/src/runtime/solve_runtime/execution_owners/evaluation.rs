//! Evaluation-only owners retain no assignment certificates or queries.
use super::*;
use rumoca_eval_solve::reverse::{ReverseCotangents, ReverseInputs, ReverseScratch};

#[derive(Clone, Copy)]
pub(in crate::runtime::solve_runtime) struct EvaluationAnalysis<'source> {
    source: &'source PreparedEvaluationBlock,
}

impl EvaluationAnalysis<'_> {
    /// Seed inputs of every program in an exact assignment segment.
    pub(in crate::runtime::solve_runtime) fn reusable_seed_reads(&self) -> Option<Vec<usize>> {
        let block = self.source.block();
        let mut reads = Vec::new();
        for program in 0..block.programs().len() {
            reads.extend(block.reusable_seed_reads(program)?);
        }
        reads.sort_unstable();
        reads.dedup();
        Some(reads)
    }

    pub(in crate::runtime::solve_runtime) fn requirements(
        &self,
    ) -> solve_eval::RowInputRequirements {
        self.source.requirements()
    }
}

/// Evaluates its whole object and never a single program, so it prepares
/// whole-only expressions (`selected_programs::whole_expression`): nothing but
/// the whole object is lowered, for a fresh block and for the replaced rows of
/// a chart alternate alike.
#[derive(Clone)]
pub(in crate::runtime::solve_runtime) struct EvaluationPrimal {
    source: PreparedEvaluationBlock,
    execution: PrimalExecution,
}

impl EvaluationPrimal {
    pub(in crate::runtime::solve_runtime) fn prepare(
        label: &'static str,
        canonical: solve::ScalarProgramBlock,
        compute: Option<&solve::ComputeBlock>,
        backend: Option<&Rc<dyn SolveExecutionBackend>>,
        primary: Option<&Self>,
    ) -> Result<Self, EvalSolveError> {
        let primary = primary.filter(|owner| same_primal_backend(&owner.execution, backend));
        let base = primary.map(|owner| &owner.source);
        let reuse = BlockReuse::of_programs(base.map(PreparedEvaluationBlock::block), &canonical);
        let execution = match backend {
            None => PrimalExecution::Reference {
                compute: compute
                    .map(|compute| {
                        PreparedComputeBlock::new_with_label(compute, label).map(Box::new)
                    })
                    .transpose()?,
            },
            Some(backend) => {
                let code = primary.and_then(|owner| match &owner.execution {
                    PrimalExecution::Reference { .. } => None,
                    PrimalExecution::Compiled { code, .. } => Some(code),
                });
                let prepared = reuse.expression_with_fresh(
                    code,
                    &canonical,
                    &mut || match compute {
                        Some(compute) => selected_programs::compute_whole_expression(
                            backend.as_ref(),
                            label,
                            compute,
                            &canonical,
                        ),
                        None => {
                            selected_programs::whole_expression(backend.as_ref(), label, &canonical)
                        }
                    },
                    &mut |source| {
                        selected_programs::whole_expression(backend.as_ref(), label, source)
                    },
                )?;
                PrimalExecution::Compiled {
                    backend: Rc::clone(backend),
                    code: prepared,
                }
            }
        };
        Ok(Self {
            source: reuse.prepared_evaluation(base, canonical)?,
            execution,
        })
    }

    pub(in crate::runtime::solve_runtime) fn eval(
        &self,
        point: RowEvalPoint<'_>,
        context: RowEvalContext<'_>,
        out: &mut [f64],
    ) -> Result<(), RuntimeSolveError> {
        match &self.execution {
            PrimalExecution::Reference {
                compute: Some(compute),
            } => compute
                .eval_with_context(point.y, point.p, point.t, context, out)
                .map_err(Into::into),
            PrimalExecution::Reference { compute: None } => self
                .source
                .eval_with_context(point.y, point.p, point.t, context, out)
                .map_err(Into::into),
            PrimalExecution::Compiled { code, .. } => code.call(
                point.y,
                point.p,
                point.t,
                context.external_tables.unwrap_or(&[]),
                out,
            ),
        }
    }

    pub(in crate::runtime::solve_runtime) fn reference(&self) -> Option<ReferenceEvaluation<'_>> {
        match &self.execution {
            PrimalExecution::Reference { .. } => Some(ReferenceEvaluation {
                source: &self.source,
            }),
            PrimalExecution::Compiled { .. } => None,
        }
    }
}

fn same_primal_backend(
    execution: &PrimalExecution,
    requested: Option<&Rc<dyn SolveExecutionBackend>>,
) -> bool {
    match (execution, requested) {
        (PrimalExecution::Reference { .. }, None) => true,
        (PrimalExecution::Compiled { backend, .. }, Some(requested)) => {
            Rc::ptr_eq(backend, requested)
        }
        _ => false,
    }
}

/// The state derivative only has a whole-output execution entry.
#[derive(Clone)]
pub(in crate::runtime::solve_runtime) enum DerivativePrimal {
    Compact(Rc<CompactDerivativePrimal>),
    Scalar(Box<EvaluationPrimal>),
}

pub(in crate::runtime::solve_runtime) struct CompactDerivativePrimal {
    code: Rc<dyn CompiledSolveExpression>,
    output_count: usize,
    spans: Box<[rumoca_core::Span]>,
    scratch: RefCell<Vec<f64>>,
}

impl DerivativePrimal {
    pub(in crate::runtime::solve_runtime) fn prepare(
        continuous: &solve::ContinuousSolveSystem,
        backend: Option<&Rc<dyn SolveExecutionBackend>>,
        primary: Option<&Self>,
    ) -> Result<Self, EvalSolveError> {
        const LABEL: &str = "derivative_rhs";
        let compute = &continuous.derivative_rhs;
        let native = primary.is_none()
            && continuous.reduced_chart_set.is_empty()
            && affine_derivative_source(compute);
        if let (true, Some(backend)) = (native, backend) {
            let mut spans = Vec::new();
            for node in &compute.nodes {
                match node {
                    solve::ComputeNode::ScalarPrograms(rows) => spans.extend(rows.program_spans()),
                    _ => spans.extend(compute_node_span(node)),
                }
            }
            let compiled = backend.compile_compute_expression(compute);
            if let Some(code) = required_compiled(LABEL, &spans, compiled)? {
                return Ok(Self::Compact(Rc::new(CompactDerivativePrimal {
                    code,
                    output_count: compute.len()?,
                    spans: spans.into_boxed_slice(),
                    scratch: RefCell::default(),
                })));
            }
        }
        let primary = match primary {
            Some(Self::Scalar(owner)) => Some(owner.as_ref()),
            _ => None,
        };
        let scalar = to_scalar_program_block(compute)?;
        let attempt_compact = !native || backend.is_none();
        EvaluationPrimal::prepare(
            LABEL,
            scalar,
            attempt_compact.then_some(compute),
            backend,
            primary,
        )
        .map(Box::new)
        .map(Self::Scalar)
    }

    pub(in crate::runtime::solve_runtime) fn scalar_source(
        &self,
    ) -> Option<&solve::ScalarProgramBlock> {
        match self {
            Self::Compact(_) => None,
            Self::Scalar(owner) => Some(owner.source.block()),
        }
    }

    pub(in crate::runtime::solve_runtime) fn eval(
        &self,
        point: RowEvalPoint<'_>,
        context: RowEvalContext<'_>,
        out: &mut [f64],
    ) -> Result<(), RuntimeSolveError> {
        use crate::runtime::derivative_timing::{Block, timed};
        timed(Block::Rhs, || match self {
            Self::Compact(owner) => selected_programs::call_whole_staged(
                owner.output_count,
                &owner.scratch,
                out,
                |staged| {
                    owner
                        .code
                        .call(
                            point.y,
                            point.p,
                            point.t,
                            context.external_tables.unwrap_or(&[]),
                            staged,
                        )
                        .map_err(|error| {
                            admitted_compiled_error(
                                "whole compiled expression",
                                &owner.spans,
                                error,
                            )
                        })
                },
            ),
            Self::Scalar(owner) => owner.eval(point, context, out),
        })
    }

    pub(in crate::runtime::solve_runtime) fn reference(&self) -> Option<ReferenceEvaluation<'_>> {
        match self {
            Self::Compact(_) => None,
            Self::Scalar(owner) => owner.reference(),
        }
    }
}

// Scalar boundaries have their existing bodies. Dense nodes still use their
// established gradient certificate and alternate charts still share row edits.
fn affine_derivative_source(block: &solve::ComputeBlock) -> bool {
    let mut any_affine = false;
    for node in &block.nodes {
        match node {
            solve::ComputeNode::Map { .. } | solve::ComputeNode::AffineStencil { .. } => {
                any_affine = true
            }
            solve::ComputeNode::ScalarPrograms(_) => {}
            solve::ComputeNode::MatMul { .. } | solve::ComputeNode::LinSolve { .. } => {
                return false;
            }
        }
    }
    any_affine
}

fn compute_node_span(node: &solve::ComputeNode) -> Option<rumoca_core::Span> {
    match node {
        solve::ComputeNode::ScalarPrograms(rows) => rows.first_source_span(),
        solve::ComputeNode::Map { span, .. }
        | solve::ComputeNode::AffineStencil { span, .. }
        | solve::ComputeNode::MatMul { span, .. }
        | solve::ComputeNode::LinSolve { span, .. } => Some(*span),
    }
}

pub(in crate::runtime::solve_runtime) struct ReferenceEvaluation<'source> {
    source: &'source PreparedEvaluationBlock,
}

impl ReferenceEvaluation<'_> {
    pub(in crate::runtime::solve_runtime) fn reverse_vjp(
        &self,
        inputs: &ReverseInputs<'_>,
        output_cotangents: &[f64],
        cotangents: &mut ReverseCotangents<'_>,
        scratch: &mut ReverseScratch,
    ) -> Result<(), RuntimeSolveError> {
        self.source
            .reverse_vjp(inputs, output_cotangents, cotangents, scratch)
            .map_err(Into::into)
    }
}

/// The derivative evaluator consumes the entire state-derivative JVP.
#[derive(Clone)]
pub(in crate::runtime::solve_runtime) enum DerivativeDirectional {
    Compact {
        requirements: solve_eval::RowInputRequirements,
        code: Rc<dyn CompiledSolveJacobianExpression>,
    },
    Interpreted(Box<PreparedComputeBlock>),
    Scalar(Box<EvaluationDirectional>),
}

impl DerivativeDirectional {
    pub(in crate::runtime::solve_runtime) fn prepare(
        artifacts: &solve::ContinuousSolveArtifacts,
        backend: Option<&Rc<dyn SolveExecutionBackend>>,
        primary: Option<&Self>,
    ) -> Result<Self, EvalSolveError> {
        const LABEL: &str = "derivative_jacobian_v";
        if let (Some(block), None) = (&artifacts.compact_full_jacobian_v, backend) {
            return PreparedComputeBlock::new_with_label(block, LABEL)
                .map(Box::new)
                .map(Self::Interpreted);
        }
        if let (Some(block), Some(backend)) = (&artifacts.compact_full_jacobian_v, backend) {
            let compiled = backend.compile_compute_jacobian_expression(block);
            let spans = block
                .nodes
                .iter()
                .filter_map(compute_node_span)
                .collect::<Vec<_>>();
            if let Some(code) = support::required_compiled(LABEL, &spans, compiled)? {
                let source = PreparedComputeBlock::new_with_label(block, LABEL)?;
                return Ok(Self::Compact {
                    requirements: source.requirements(),
                    code,
                });
            }
        }
        let scalar = match &artifacts.compact_full_jacobian_v {
            Some(block) => to_scalar_program_block(block)?,
            None => artifacts.full_jacobian_v.clone(),
        };
        let primary = match primary {
            Some(Self::Scalar(owner)) => Some(owner.as_ref()),
            _ => None,
        };
        EvaluationDirectional::prepare(LABEL, scalar, None, backend, primary)
            .map(Box::new)
            .map(Self::Scalar)
    }

    pub(in crate::runtime::solve_runtime) fn requirements(
        &self,
    ) -> solve_eval::RowInputRequirements {
        match self {
            Self::Compact { requirements, .. } => *requirements,
            Self::Interpreted(source) => source.requirements(),
            Self::Scalar(owner) => owner.source().requirements(),
        }
    }

    pub(in crate::runtime::solve_runtime) fn eval(
        &self,
        inputs: solve_eval::JacobianEvalInputs<'_>,
        context: RowEvalContext<'_>,
        out: &mut [f64],
    ) -> Result<(), RuntimeSolveError> {
        match self {
            Self::Compact { code, .. } => code.call(
                inputs.y,
                inputs.p,
                inputs.t,
                inputs.seed,
                context.external_tables.unwrap_or(&[]),
                out,
            ),
            Self::Interpreted(source) => source
                .eval_with_context(
                    inputs.y,
                    inputs.p,
                    inputs.t,
                    RowEvalContext {
                        seed: Some(inputs.seed),
                        ..context
                    },
                    out,
                )
                .map_err(Into::into),
            Self::Scalar(owner) => owner.eval(inputs, context, out),
        }
    }
}

#[derive(Clone)]
pub(in crate::runtime::solve_runtime) struct EvaluationDirectional {
    source: PreparedEvaluationBlock,
    execution: DirectionalExecution,
}

impl EvaluationDirectional {
    pub(in crate::runtime::solve_runtime) fn prepare(
        label: &str,
        canonical: solve::ScalarProgramBlock,
        compute: Option<&solve::ComputeBlock>,
        backend: Option<&Rc<dyn SolveExecutionBackend>>,
        primary: Option<&Self>,
    ) -> Result<Self, EvalSolveError> {
        let primary = primary.filter(|owner| same_directional_backend(&owner.execution, backend));
        let base = primary.map(|owner| &owner.source);
        let reuse = BlockReuse::of_programs(base.map(PreparedEvaluationBlock::block), &canonical);
        let execution = match backend {
            None => DirectionalExecution::Reference,
            Some(backend) => {
                let code = primary.and_then(|owner| match &owner.execution {
                    DirectionalExecution::Reference => None,
                    DirectionalExecution::Compiled { code, .. } => Some(code),
                });
                let prepared = reuse.jacobian_with_fresh(
                    code,
                    &canonical,
                    &mut || match compute {
                        Some(compute) => selected_programs::compute_jacobian(
                            backend.as_ref(),
                            label,
                            compute,
                            &canonical,
                        ),
                        None => selected_programs::jacobian(backend.as_ref(), label, &canonical),
                    },
                    &mut |source| selected_programs::jacobian(backend.as_ref(), label, source),
                )?;
                DirectionalExecution::Compiled {
                    backend: Rc::clone(backend),
                    code: prepared,
                }
            }
        };
        Ok(Self {
            source: reuse.prepared_evaluation(base, canonical)?,
            execution,
        })
    }

    pub(in crate::runtime::solve_runtime) fn source(&self) -> EvaluationAnalysis<'_> {
        EvaluationAnalysis {
            source: &self.source,
        }
    }

    pub(in crate::runtime::solve_runtime) fn eval(
        &self,
        inputs: solve_eval::JacobianEvalInputs<'_>,
        context: RowEvalContext<'_>,
        out: &mut [f64],
    ) -> Result<(), RuntimeSolveError> {
        match &self.execution {
            DirectionalExecution::Reference => self
                .source
                .eval_with_context(
                    inputs.y,
                    inputs.p,
                    inputs.t,
                    RowEvalContext {
                        seed: Some(inputs.seed),
                        ..context
                    },
                    out,
                )
                .map_err(Into::into),
            DirectionalExecution::Compiled { code, .. } => code.call(
                inputs.y,
                inputs.p,
                inputs.t,
                inputs.seed,
                context.external_tables.unwrap_or(&[]),
                out,
            ),
        }
    }

    pub(in crate::runtime::solve_runtime) fn eval_program_outputs(
        &self,
        program: usize,
        inputs: solve_eval::JacobianEvalInputs<'_>,
        context: RowEvalContext<'_>,
        out: &mut Vec<f64>,
    ) -> Result<(), RuntimeSolveError> {
        self.execution
            .eval_program_outputs(program, inputs, context, out, |context, out| {
                self.source.eval_row_outputs_unchecked_with_context(
                    program, inputs.y, inputs.p, inputs.t, context, out,
                )
            })
    }

    /// Run `programs` in order, committing each before the next. `false`
    /// declines before any program executes, leaving the per-program path.
    pub(in crate::runtime::solve_runtime) fn eval_programs_committing(
        &self,
        programs: std::ops::Range<usize>,
        inputs: (&[f64], &[f64], f64),
        seed: &mut [f64],
        context: RowEvalContext<'_>,
        commit: &mut ProgramOutputCommit<'_>,
    ) -> Result<bool, RuntimeSolveError> {
        match &self.execution {
            DirectionalExecution::Reference => Ok(false),
            DirectionalExecution::Compiled { code, .. } => code.call_programs_committing(
                programs,
                inputs,
                seed,
                context.external_tables.unwrap_or(&[]),
                commit,
            ),
        }
    }

    pub(in crate::runtime::solve_runtime) fn eval_selected_programs_committing(
        &self,
        programs: &[usize],
        inputs: (&[f64], &[f64], f64),
        seed: &mut [f64],
        context: RowEvalContext<'_>,
        commit: &mut ProgramOutputCommit<'_>,
    ) -> Result<bool, RuntimeSolveError> {
        self.execution
            .eval_selected_programs_committing(programs, inputs, seed, context, commit)
    }
}

fn same_directional_backend(
    execution: &DirectionalExecution,
    requested: Option<&Rc<dyn SolveExecutionBackend>>,
) -> bool {
    match (execution, requested) {
        (DirectionalExecution::Reference, None) => true,
        (DirectionalExecution::Compiled { backend, .. }, Some(requested)) => {
            Rc::ptr_eq(backend, requested)
        }
        _ => false,
    }
}
