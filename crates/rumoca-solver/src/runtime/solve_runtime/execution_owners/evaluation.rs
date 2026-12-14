//! Evaluation-only owners retain no assignment certificates or queries.
use super::*;
use rumoca_eval_solve::reverse::{ReverseCotangents, ReverseInputs, ReverseScratch};

#[derive(Clone, Copy)]
pub(in crate::runtime::solve_runtime) struct EvaluationAnalysis<'source> {
    source: &'source PreparedEvaluationBlock,
}

impl EvaluationAnalysis<'_> {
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
                .filter_map(|node| match node {
                    solve::ComputeNode::ScalarPrograms(rows) => rows.first_source_span(),
                    solve::ComputeNode::Map { span, .. }
                    | solve::ComputeNode::AffineStencil { span, .. }
                    | solve::ComputeNode::MatMul { span, .. }
                    | solve::ComputeNode::LinSolve { span, .. } => Some(*span),
                })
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
