//! Private target tuples executed through an already compiled source program.

use super::*;

#[derive(Clone)]
struct TargetBinding {
    code: Rc<dyn CompiledSolveTargetValues>,
    family: Rc<solve_eval::PreparedTargetValuePlan>,
    selected: usize,
}

#[derive(Clone, Default)]
pub(super) struct TargetQueries {
    bindings: FxHashMap<(usize, usize, usize), TargetBinding>,
    source: Option<solve::ScalarProgramBlock>,
    calls: Option<solve::SolvePureCallTable>,
    table_free: bool,
}

enum TargetSource<'a> {
    #[cfg(test)]
    Prepared(&'a PreparedScalarProgramBlock),
    Implicit {
        canonical: &'a solve::ScalarProgramBlock,
        analysis: ProgramAnalysis<'a>,
    },
}

impl TargetSource<'_> {
    fn canonical(&self) -> &solve::ScalarProgramBlock {
        match self {
            #[cfg(test)]
            Self::Prepared(source) => source.block(),
            Self::Implicit { canonical, .. } => canonical,
        }
    }

    fn row_output_position(&self, row: usize) -> Option<(usize, usize)> {
        match self {
            #[cfg(test)]
            Self::Prepared(source) => source.row_output_position(row),
            Self::Implicit { analysis, .. } => analysis.row_output_position(row),
        }
    }

    fn portable_target_value_plan(
        &self,
        program: usize,
        offset: usize,
        target: usize,
    ) -> Result<Option<solve_eval::PreparedTargetValuePlan>, EvalSolveError> {
        match self {
            #[cfg(test)]
            Self::Prepared(source) => source.portable_target_value_plan(program, offset, target),
            Self::Implicit { analysis, .. } => {
                analysis.portable_target_value_plan(program, offset, target)
            }
        }
    }
}

impl TargetQueries {
    #[cfg(test)]
    pub(super) fn prepare(
        source: &PreparedScalarProgramBlock,
        candidates: impl IntoIterator<Item = (usize, usize)>,
        backend: &dyn SolveExecutionBackend,
        context: RowEvalContext<'_>,
    ) -> Result<Self, EvalSolveError> {
        Self::prepare_with_primary(source, candidates, backend, context, None)
    }

    #[cfg(test)]
    pub(super) fn prepare_with_primary(
        source: &PreparedScalarProgramBlock,
        candidates: impl IntoIterator<Item = (usize, usize)>,
        backend: &dyn SolveExecutionBackend,
        context: RowEvalContext<'_>,
        primary: Option<&Self>,
    ) -> Result<Self, EvalSolveError> {
        Self::prepare_source(
            TargetSource::Prepared(source),
            candidates,
            backend,
            context,
            primary,
        )
    }

    pub(super) fn prepare_owned_with_primary(
        canonical: &solve::ScalarProgramBlock,
        analysis: ProgramAnalysis<'_>,
        candidates: impl IntoIterator<Item = (usize, usize)>,
        backend: &dyn SolveExecutionBackend,
        context: RowEvalContext<'_>,
        primary: Option<&Self>,
    ) -> Result<Self, EvalSolveError> {
        if !analysis.shares_program_owner(canonical) {
            return Err(EvalSolveError::InvalidRow {
                message: "target-query facts belong to a different canonical source".into(),
                span: canonical.first_source_span(),
            });
        }
        Self::prepare_source(
            TargetSource::Implicit {
                canonical,
                analysis,
            },
            candidates,
            backend,
            context,
            primary,
        )
    }

    fn prepare_source(
        source: TargetSource<'_>,
        candidates: impl IntoIterator<Item = (usize, usize)>,
        backend: &dyn SolveExecutionBackend,
        context: RowEvalContext<'_>,
        primary: Option<&Self>,
    ) -> Result<Self, EvalSolveError> {
        let unchanged = primary
            .filter(|primary| primary.matches_context(context))
            .and_then(|primary| {
                let base = primary.source.as_ref()?;
                let replaced = solve_eval::replaced_programs(base, source.canonical())?;
                Some((primary, base, replaced))
            });
        let mut result = Self {
            source: Some(source.canonical().clone()),
            calls: context.pure_calls.cloned(),
            table_free: context.external_tables.is_none_or(<[_]>::is_empty),
            ..Self::default()
        };
        // Collect the plans that need new code, one per family, then compile
        // them together: a backend that selects programs builds one block.
        let mut families = FxHashMap::default();
        let mut plans = Vec::new();
        let mut family_programs = Vec::new();
        let mut pending = Vec::new();
        // Keys that already have a binding or are waiting for their code.
        let mut issued = rustc_hash::FxHashSet::default();
        for (row, target) in candidates {
            let (program, output) =
                source
                    .row_output_position(row)
                    .ok_or_else(|| EvalSolveError::InvalidRow {
                        message: format!("issued target-query row {row} has no source program"),
                        span: None,
                    })?;
            let key = (program, output, target);
            if issued.contains(&key) {
                continue;
            }
            let Some(plan) = source.portable_target_value_plan(program, output, target)? else {
                continue;
            };
            if let Some((primary, base, replaced)) = &unchanged
                && replaced.binary_search(&program).is_err()
                && base.program_span(program) == source.canonical().program_span(program)
                && let Some(binding) = primary.bindings.get(&key)
                && binding.matches(&plan)
            {
                result.bindings.insert(key, binding.clone());
                issued.insert(key);
                continue;
            }
            let selected = plan.private_result_offset();
            let family = *families
                .entry((program, plan.canonical_prefix_len()))
                .or_insert_with(|| {
                    plans.push(plan);
                    family_programs.push(program);
                    plans.len() - 1
                });
            pending.push((key, family, selected));
            issued.insert(key);
        }
        let codes = compile_all(backend, &plans, context).map_err(|(plan, message)| {
            EvalSolveError::CompiledExecution {
                message: format!("required private target tuple could not be lowered: {message}"),
                span: source.canonical().program_span(family_programs[plan]),
            }
        })?;
        let plans = plans.into_iter().map(Rc::new).collect::<Vec<_>>();
        for (key, family, selected) in pending {
            result.bindings.insert(
                key,
                TargetBinding {
                    code: Rc::clone(&codes[family]),
                    family: Rc::clone(&plans[family]),
                    selected,
                },
            );
        }
        Ok(result)
    }

    fn matches_context(&self, context: RowEvalContext<'_>) -> bool {
        let empty_calls = |calls: Option<&solve::SolvePureCallTable>| {
            calls.is_none_or(|calls| calls.owners().is_empty())
        };
        self.table_free
            && context.external_tables.is_none_or(<[_]>::is_empty)
            && (self
                .calls
                .as_ref()
                .zip(context.pure_calls)
                .is_some_and(|(base, target)| base.shares_table_owner(target))
                || empty_calls(self.calls.as_ref()) && empty_calls(context.pure_calls))
    }

    pub(super) fn call(
        &self,
        coordinate: (usize, usize, usize),
        inputs: (&[f64], &[f64], f64),
        context: RowEvalContext<'_>,
    ) -> Result<Option<f64>, RuntimeSolveError> {
        self.bindings
            .get(&coordinate)
            .map(|binding| {
                binding
                    .code
                    .call(binding.selected, inputs.0, inputs.1, inputs.2, context)
            })
            .transpose()
    }
}

impl TargetBinding {
    fn matches(&self, plan: &solve_eval::PreparedTargetValuePlan) -> bool {
        self.selected == plan.private_result_offset()
            && self.family.row() == plan.row()
            && solve_eval::replaced_programs(self.family.program(), plan.program())
                .is_some_and(|replaced| replaced.is_empty())
            && self.family.program().program_spans() == plan.program().program_spans()
            && self.family.program().output_indices() == plan.program().output_indices()
            && self.family.coefficient_outputs() == plan.coefficient_outputs()
    }
}

struct TargetValues {
    code: Rc<dyn CompiledSolveExpression>,
    /// This plan's program in a block shared with other plans; `None` when
    /// `code` holds this plan's program alone.
    program: Option<usize>,
    output_count: usize,
    spans: Box<[rumoca_core::Span]>,
    scratch: RefCell<Vec<f64>>,
    row: usize,
    coefficient_outputs: Box<[(usize, usize, usize)]>,
}

pub(super) fn compile(
    backend: &(impl SolveExecutionBackend + ?Sized),
    plan: &solve_eval::PreparedTargetValuePlan,
    context: RowEvalContext<'_>,
) -> Result<Rc<dyn CompiledSolveTargetValues>, String> {
    admit(plan, context)?;
    let code = backend
        .compile_expression(plan.program())
        .map_err(|refusal| refusal.to_string())?;
    Ok(TargetValues::issue(code, None, plan))
}

fn admit(
    plan: &solve_eval::PreparedTargetValuePlan,
    context: RowEvalContext<'_>,
) -> Result<(), String> {
    if context.seed.is_some() {
        return Err("a primal target tuple cannot capture a directional seed".into());
    }
    if plan.private_result_offset() >= plan.program().output_count() {
        return Err("private target tuple projection exceeds its source outputs".into());
    }
    Ok(())
}

/// The target values of `plans`, in order. A backend that selects programs
/// compiles the plans that can share a block as one block, each plan running
/// its own program of it; every other plan is compiled alone. An error names
/// the plan it belongs to.
fn compile_all(
    backend: &dyn SolveExecutionBackend,
    plans: &[solve_eval::PreparedTargetValuePlan],
    context: RowEvalContext<'_>,
) -> Result<Vec<Rc<dyn CompiledSolveTargetValues>>, (usize, String)> {
    let alone = |index: usize| {
        backend
            .compile_target_values(&plans[index], context)
            .map_err(|message| (index, message))
    };
    let shared = if backend.selects_programs() {
        solve_eval::SharedTargetValueBlock::issue(plans).map_err(|error| (0, error.to_string()))?
    } else {
        None
    };
    let Some(shared) = shared else {
        return (0..plans.len()).map(alone).collect();
    };
    let mut code = None;
    let mut values = Vec::with_capacity(plans.len());
    for (index, plan) in plans.iter().enumerate() {
        let Some(program) = shared.program(index) else {
            values.push(alone(index)?);
            continue;
        };
        admit(plan, context).map_err(|message| (index, message))?;
        let code = match &code {
            Some(code) => Rc::clone(code),
            None => Rc::clone(
                code.insert(
                    backend
                        .compile_selectable_expression(shared.block())
                        .map_err(|refusal| (index, refusal.to_string()))?,
                ),
            ),
        };
        values.push(TargetValues::issue(code, Some(program), plan));
    }
    Ok(values)
}

impl TargetValues {
    fn issue(
        code: Rc<dyn CompiledSolveExpression>,
        program: Option<usize>,
        plan: &solve_eval::PreparedTargetValuePlan,
    ) -> Rc<dyn CompiledSolveTargetValues> {
        let source = plan.program();
        Rc::new(Self {
            code,
            program,
            output_count: source.output_count(),
            spans: source.program_spans().into(),
            scratch: RefCell::default(),
            row: plan.row(),
            coefficient_outputs: plan.coefficient_outputs().into(),
        })
    }
}

impl CompiledSolveTargetValues for TargetValues {
    fn call(
        &self,
        selected: usize,
        y: &[f64],
        p: &[f64],
        t: f64,
        context: RowEvalContext<'_>,
    ) -> Result<f64, RuntimeSolveError> {
        if selected >= self.output_count || context.seed.is_some() {
            return Err(RuntimeSolveError::solve_ir(
                "target tuple query is outside its prepared primal outputs",
            ));
        }
        let mut values = self.scratch.borrow_mut();
        resize_runtime_values(
            &mut values,
            self.output_count,
            0.0,
            "private target tuple outputs",
        )?;
        let tables = context.external_tables.unwrap_or(&[]);
        let admitted = match self.program {
            None => self.code.call(y, p, t, tables, &mut values).map(|()| true),
            Some(program) => self
                .code
                .call_program_outputs(program, y, p, t, tables, &mut values),
        }
        .map_err(|error| admitted_compiled_error("private target tuple", &self.spans, error))?;
        if !admitted || values.len() != self.output_count {
            return Err(RuntimeSolveError::solve_ir(
                "shared target tuple block did not run its selected program",
            ));
        }
        if let Ok(index) = self
            .coefficient_outputs
            .binary_search_by_key(&selected, |&(value_offset, _, _)| value_offset)
        {
            let (_, target_y_index, coefficient_offset) = self.coefficient_outputs[index];
            let coefficient = values[coefficient_offset];
            if coefficient == 0.0 || !coefficient.is_finite() {
                return Err(RuntimeSolveError::RefreshTargetSingular {
                    row: self.row,
                    target_y_index,
                    coefficient,
                    span: self.spans.first().copied(),
                });
            }
        }
        Ok(values[selected])
    }
}
