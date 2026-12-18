mod input_defaults;

use std::collections::HashMap;

use rumoca_core::Span;
use rumoca_eval_dae::{NumericEvaluationError, NumericEvaluationErrorKind, NumericEvaluator};
use rumoca_ir_dae as dae;
use rumoca_ir_solve as solve;

use crate::{LowerError, lower_selection};
pub(crate) use input_defaults::InputInitializationFact;

/// Failure while constructing the complete executable Solve root from one DAE.
#[derive(Debug)]
pub enum SolveModelLoweringError {
    Lower(LowerError),
    RuntimeValues { message: String, span: Option<Span> },
    InvalidOverride { message: String },
}

impl SolveModelLoweringError {
    #[must_use]
    pub fn source_span(&self) -> Option<Span> {
        match self {
            Self::Lower(error) => error.source_span(),
            Self::RuntimeValues { span, .. } => *span,
            Self::InvalidOverride { .. } => None,
        }
    }
}

impl std::fmt::Display for SolveModelLoweringError {
    fn fmt(&self, formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            Self::Lower(error) => write!(formatter, "{error}"),
            Self::RuntimeValues { message, .. } | Self::InvalidOverride { message } => {
                write!(formatter, "{message}")
            }
        }
    }
}

impl std::error::Error for SolveModelLoweringError {}

impl From<LowerError> for SolveModelLoweringError {
    fn from(error: LowerError) -> Self {
        Self::Lower(error)
    }
}

/// Complete checked Solve construction plus its phase-owned timing split.
pub struct LoweredSolveModel<'source> {
    model: solve::ValidatedSolveModel,
    prepared: rumoca_phase_structural::PreparedDae<'source>,
    formal_aliases: rumoca_phase_structural::AliasQuotientReport,
    withheld_preferences: Vec<rumoca_phase_structural::WithheldPreference>,
    warnings: Vec<crate::SolveLoweringWarning>,
    program_seconds: f64,
    runtime_value_seconds: f64,
    pub(crate) input_initializations: Vec<InputInitializationFact>,
    refresh_profile: crate::RefreshProfile,
    call_arithmetic: solve::SolveArithmeticProfile,
}

/// Phase-owned milestones in complete Solve-model construction.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum SolveModelLoweringStage {
    Programs,
    RuntimeValues,
}

impl LoweredSolveModel<'_> {
    /// The fmi-ls-dae DAE mode of this model, lowered now from the prepared
    /// DAE it retains; or why it has none.
    pub(crate) fn fmi_dae_mode(&self) -> solve::fmi::FmiDaeModeOutcome {
        let refused = |why: &str| Err(solve::fmi::FmiDaeModeError::new(why));
        if self.refresh_profile != crate::RefreshProfile::Scalar {
            return refused("the model was not lowered with the FMI export's scalar profile");
        }
        if self
            .model()
            .problem
            .continuous
            .reduced_chart_set
            .charts
            .len()
            > 1
        {
            return refused("the model switches between reduced state-selection charts");
        }
        self.prepared.inspect(|system| {
            crate::lower::lower_fmi_dae_mode(system, &self.model().problem, self.call_arithmetic)
        })
    }

    /// The exact structurally prepared DAE this executable root was lowered
    /// from. FMI metadata must inspect this value, never the pre-transform
    /// source root beside it.
    #[must_use]
    pub fn prepared_dae(&self) -> &dae::Dae {
        self.prepared.as_dae()
    }

    /// The formal-derivative application of the STRUCT-T02 alias quotient on
    /// the reduced candidate, with every class it left unchanged; empty when
    /// the source basis is retained.
    #[must_use]
    pub fn formal_alias_report(&self) -> &rumoca_phase_structural::AliasQuotientReport {
        &self.formal_aliases
    }

    /// The `StateSelect.prefer` requests (MLS 3.7 §4.9.7.1) this model does
    /// not honor (ES017); empty when every request was honored.
    #[must_use]
    pub fn withheld_state_preferences(&self) -> &[rumoca_phase_structural::WithheldPreference] {
        &self.withheld_preferences
    }

    /// Constructions lowered with a known deviation from the specification.
    #[must_use]
    pub fn warnings(&self) -> &[crate::SolveLoweringWarning] {
        &self.warnings
    }

    #[must_use]
    pub fn program_seconds(&self) -> f64 {
        self.program_seconds
    }

    #[must_use]
    pub fn runtime_value_seconds(&self) -> f64 {
        self.runtime_value_seconds
    }

    /// Borrow the executable root while it remains correlated with the exact
    /// prepared DAE that produced it.
    ///
    /// This supports observers and execution-backend preparation before the
    /// pair is consumed into an FMI component; it provides no mutable or owned
    /// escape.
    #[must_use]
    pub fn model(&self) -> &solve::SolveModel {
        self.model.model()
    }

    /// Apply one checked experiment-level initial-state override without
    /// exposing mutable Solve IR.
    pub fn set_initial_state(
        &mut self,
        name: &str,
        value: f64,
    ) -> Result<(), SolveModelLoweringError> {
        if !value.is_finite() {
            return Err(SolveModelLoweringError::InvalidOverride {
                message: format!("start override for `{name}` must be finite"),
            });
        }
        let state_count = self.model().state_scalar_count();
        let index = self
            .model()
            .problem
            .solver_index(name)
            .filter(|index| *index < state_count)
            .ok_or_else(|| SolveModelLoweringError::InvalidOverride {
                message: format!("`{name}` is not a state of this model"),
            })?;
        self.model.set_initial_value(index, value).map_err(|_| {
            SolveModelLoweringError::InvalidOverride {
                message: format!(
                    "state `{name}` has no initial-value slot in the checked Solve model"
                ),
            }
        })?;
        Ok(())
    }

    #[must_use]
    pub fn into_model(self) -> solve::SolveModel {
        self.model.into_model()
    }

    #[must_use]
    pub(crate) fn into_validated_model(self) -> solve::ValidatedSolveModel {
        self.model
    }
}

/// Construct one complete executable Solve root from one checked DAE.
pub fn lower_solve_model<'source>(
    model: &'source dae::Dae,
    overrides: &HashMap<String, f64>,
    begin_stage: impl FnMut(SolveModelLoweringStage),
) -> Result<LoweredSolveModel<'source>, SolveModelLoweringError> {
    lower_solve_model_with_input_policy(
        model,
        overrides,
        dae::InputInitializationPolicy::default(),
        begin_stage,
    )
}

/// Construct a Solve root under an explicit pre-write input contract.
pub fn lower_solve_model_with_input_policy<'source>(
    model: &'source dae::Dae,
    overrides: &HashMap<String, f64>,
    input_policy: dae::InputInitializationPolicy,
    begin_stage: impl FnMut(SolveModelLoweringStage),
) -> Result<LoweredSolveModel<'source>, SolveModelLoweringError> {
    lower_solve_model_for_profile(
        model,
        overrides,
        input_policy,
        crate::RefreshProfile::default(),
        begin_stage,
    )
}

/// Construct a Solve root whose refresh owners are issued for `profile`.
pub fn lower_solve_model_for_profile<'source>(
    model: &'source dae::Dae,
    overrides: &HashMap<String, f64>,
    input_policy: dae::InputInitializationPolicy,
    profile: crate::RefreshProfile,
    begin_stage: impl FnMut(SolveModelLoweringStage),
) -> Result<LoweredSolveModel<'source>, SolveModelLoweringError> {
    lower_solve_model_with_call_arithmetic(
        model,
        overrides,
        input_policy,
        profile,
        crate::lower::typed_functions::arithmetic_profile(),
        begin_stage,
    )
}

/// The arithmetic of scalar rows and typed call owners, before lowering either.
#[derive(Clone, Copy)]
pub struct SolveModelArithmetic {
    pub rows: solve::SolveArithmeticProfile,
    pub calls: solve::SolveArithmeticProfile,
}

impl From<solve::SolveArithmeticProfile> for SolveModelArithmetic {
    fn from(profile: solve::SolveArithmeticProfile) -> Self {
        Self {
            rows: profile,
            calls: profile,
        }
    }
}

/// Construct a product with explicit refresh and typed call arithmetic profiles.
pub fn lower_solve_model_with_call_arithmetic<'source>(
    model: &'source dae::Dae,
    overrides: &HashMap<String, f64>,
    input_policy: dae::InputInitializationPolicy,
    profile: crate::RefreshProfile,
    arithmetic: impl Into<SolveModelArithmetic>,
    mut begin_stage: impl FnMut(SolveModelLoweringStage),
) -> Result<LoweredSolveModel<'source>, SolveModelLoweringError> {
    begin_stage(SolveModelLoweringStage::Programs);
    let program_start = rumoca_core::maybe_start_timer();
    let selection = prepare_selection(model, overrides, input_policy)?;
    let arithmetic = arithmetic.into();
    let package = lower_selection(&selection, overrides, profile, arithmetic)?;
    let artifacts = package.executable_artifacts()?;
    let prepared = selection.primary;
    let formal_aliases = selection.formal_aliases;
    let withheld_preferences = selection.withheld_preferences;
    let warnings = package.warnings;
    let problem = package.problem;
    let program_seconds = rumoca_core::maybe_elapsed_seconds(program_start);

    begin_stage(SolveModelLoweringStage::RuntimeValues);
    let runtime_value_start = rumoca_core::maybe_start_timer();
    let vectors = runtime_vectors(&prepared, &problem, overrides, input_policy)?;
    let solve_model = solve::SolveModel {
        problem,
        pure_calls: package.pure_calls,
        artifacts,
        initial_y: vectors.initial_y,
        solver_nominals: vectors.solver_nominals,
        parameters: vectors.parameters,
        external_tables: solve::ExternalTables::new(model.external_tables().to_vec()),
        visible_projection: vectors.visible_projection,
    };
    let model = solve::ValidatedSolveModel::new(solve_model).map_err(LowerError::from)?;
    let runtime_value_seconds = rumoca_core::maybe_elapsed_seconds(runtime_value_start);
    Ok(LoweredSolveModel {
        model,
        prepared,
        formal_aliases,
        withheld_preferences,
        warnings,
        program_seconds,
        runtime_value_seconds,
        input_initializations: vectors.input_initializations,
        refresh_profile: profile,
        call_arithmetic: arithmetic.calls,
    })
}

/// Prepare the executable state selection of `model` (the admission of
/// [`crate::state_selection::prepare_with_input_policy`]).
fn prepare_selection<'source>(
    model: &'source dae::Dae,
    overrides: &HashMap<String, f64>,
    input_policy: dae::InputInitializationPolicy,
) -> Result<crate::state_selection::PreparedSelection<'source>, LowerError> {
    crate::state_selection::prepare_with_input_policy(model, overrides, input_policy)
}

struct RuntimeVectors {
    initial_y: solve::SolveInitialValues,
    solver_nominals: Vec<f64>,
    parameters: solve::SolveInitialValues,
    visible_projection: solve::VisibleProjection,
    input_initializations: Vec<InputInitializationFact>,
}

fn runtime_vectors(
    prepared: &rumoca_phase_structural::PreparedDae<'_>,
    problem: &solve::SolveProblem,
    overrides: &HashMap<String, f64>,
    input_policy: dae::InputInitializationPolicy,
) -> Result<RuntimeVectors, SolveModelLoweringError> {
    let model = prepared.as_dae();
    prepared.inspect(|system| {
        let view = system.view;
        let evaluator = NumericEvaluator::with_input_policy(
            view,
            |variable, scalar| {
                if overrides.is_empty() {
                    return None;
                }
                variable
                    .scalar_name(scalar)
                    .and_then(|name| overrides.get(&name).copied())
            },
            input_policy,
        );
        RuntimeVectorBuilder {
            model,
            view,
            problem,
            evaluator,
            input_policy,
            overrides,
            state_coordinates: StateCoordinateSources::of(&system)?,
            phasors: crate::phasor_sources::PhasorSources::of(view),
        }
        .build()
    })
}

struct RuntimeVectorBuilder<'model, 'dae, 'supplied, F> {
    model: &'model dae::Dae,
    view: dae::DaeView<'dae>,
    problem: &'model solve::SolveProblem,
    evaluator: NumericEvaluator<'dae, F>,
    input_policy: dae::InputInitializationPolicy,
    overrides: &'supplied HashMap<String, f64>,
    state_coordinates: StateCoordinateSources<'dae>,
    phasors: crate::phasor_sources::PhasorSources<'dae>,
}

impl<'dae, F> RuntimeVectorBuilder<'_, 'dae, '_, F>
where
    F: FnMut(dae::VariableView<'dae>, usize) -> Option<f64>,
{
    fn reserve_unwritten_input(
        &self,
        id: dae::VariableId<'dae>,
        variable: dae::VariableView<'dae>,
    ) -> Result<bool, SolveModelLoweringError> {
        if self.input_policy != dae::InputInitializationPolicy::HostDrivenStart
            || variable.role() != dae::VariableRole::Input
            || rumoca_eval_dae::declaration_initial_expression(variable, self.input_policy)
                .is_some()
        {
            return Ok(false);
        }
        let fail = || {
            runtime_error(
                "unwritten input has no matching checked parameter storage reservation",
                variable.declaration().span(),
            )
        };
        let run = self
            .problem
            .solve_layout
            .variable_storage_runs
            .get(id.index() as usize)
            .ok_or_else(fail)?;
        let solve::ScalarSlot::P { index, .. } = run.base else {
            return Err(fail());
        };
        let end = index.checked_add(run.scalar_count).ok_or_else(fail)?;
        if run.role != solve::SolveVariableStorageRole::ExternalInput
            || run.scalar_count != variable.scalar_count()
            || end > self.problem.layout.p_scalars()
        {
            return Err(fail());
        }
        let supplied = self.overrides.keys().any(|name| {
            matches!(self.problem.layout.binding(name), Some(solve::ScalarSlot::P { index: slot, .. }) if (index..end).contains(&slot))
        });
        Ok(!supplied)
    }

    fn build(mut self) -> Result<RuntimeVectors, SolveModelLoweringError> {
        let mut columns = RuntimeColumns {
            initial_y: solve::SolveInitialValues::repeat(0.0, self.problem.layout.y_scalars())
                .map_err(|error| runtime_error(error.to_string(), first_span(self.view)))?,
            solver_nominals: vec![1.0; self.problem.layout.y_scalars()],
            parameters: solve::SolveInitialValues::repeat(0.0, self.problem.layout.p_scalars())
                .map_err(|error| runtime_error(error.to_string(), first_span(self.view)))?,
        };
        self.seed_homotopy_continuation(&mut columns)?;
        let mut input_initializations = Vec::new();

        for (id, variable) in self.view.variables() {
            if is_non_numeric(variable) {
                continue;
            }
            if self.reserve_unwritten_input(id, variable)? {
                continue;
            }
            let values = if variable.role() == dae::VariableRole::Input
                && self.input_policy == dae::InputInitializationPolicy::FmiExportDefaults
            {
                let issued = self
                    .evaluator
                    .input_initialization(id)
                    .map_err(evaluation_error)?;
                input_initializations.push(input_defaults::convert(
                    id,
                    variable,
                    &issued,
                    self.problem.solve_layout.variable_storage_runs[id.index() as usize].value_kind,
                )?);
                issued.numerical_values()
            } else {
                self.evaluator
                    .initial_values(id)
                    .map_err(evaluation_error)?
            };
            let nominals = self.variable_nominals(variable)?;
            self.write_variable(id, variable, &values, &nominals, &mut columns)?;
        }
        self.seed_alias_class_starts(&mut columns)?;
        let visible_projection = self.visible_projections()?;
        Ok(RuntimeVectors {
            initial_y: columns.initial_y,
            solver_nominals: columns.solver_nominals,
            parameters: columns.parameters,
            visible_projection,
            input_initializations,
        })
    }

    /// Seed the hidden homotopy continuation slot (λ) to `1.0`.
    ///
    /// MLS 3.6 §3.7.4.3 defines `homotopy(actual, simplified)` through the blend
    /// `lambda*actual + (1 - lambda)*simplified` and explicitly permits the
    /// trivial implementation `homotopy(actual, simplified) = actual`. λ = 1
    /// *is* that trivial implementation for the blend the Solve lowering emits,
    /// so seeding `1.0` makes `actual` the default reading of every homotopy
    /// expression: simulation-time rows, rows in systems the initialization
    /// continuation does not steer, and every backend that has no continuation
    /// at all agree on it. Seeding `0.0` would instead make `simplified` the
    /// default — a system the model author supplied only as a starting guess —
    /// for anything the continuation failed to reach.
    ///
    /// `SolveRuntime::project_initial_variables` is the only writer that moves
    /// λ: it drives `0 -> 1` around the solves its coverage certificate names
    /// and leaves `1.0` behind.
    fn seed_homotopy_continuation(
        &self,
        columns: &mut RuntimeColumns,
    ) -> Result<(), SolveModelLoweringError> {
        let Some(index) = self.problem.solve_layout.initial_homotopy_parameter_index else {
            return Ok(());
        };
        let len = columns.parameters.len();
        columns.parameters.set(index, 1.0).map_err(|_| {
            runtime_error(
                format!("initial homotopy parameter index {index} is outside the {len} runtime parameters"),
                first_span(self.view),
            )
        })?;
        Ok(())
    }

    fn visible_projections(&self) -> Result<solve::VisibleProjection, SolveModelLoweringError> {
        let mut declarations = Vec::new();
        for (id, variable) in self
            .view
            .variables()
            .filter(|(_, variable)| is_visible_role(variable.role()) && !is_non_numeric(*variable))
        {
            let attributes = self.visible_attributes(variable);
            let state_coordinates = self
                .state_coordinates
                .state
                .as_ref()
                .filter(|(state, _)| *state == id)
                .map_or_else(Vec::new, |(_, sources)| {
                    sources.iter().cloned().enumerate().collect()
                });
            declarations.push(solve::VisibleProjectionInput::Declaration(Box::new(
                solve::VisibleDeclarationInput {
                    declaration: id.index() as usize,
                    binding: rumoca_core::VarName::intern(variable.name().as_str()),
                    attributes,
                    state_coordinates,
                    phasors: self.phasors.declaration_sources(id),
                },
            )));
        }
        solve::VisibleProjection::construct(self.problem, declarations).map_err(|error| {
            runtime_error(
                error.to_string(),
                error.span.unwrap_or_else(|| first_span(self.view)),
            )
        })
    }

    fn write_variable(
        &self,
        id: dae::VariableId<'dae>,
        variable: dae::VariableView<'dae>,
        values: &rumoca_eval_dae::NumericInitialValues,
        nominals: &[f64],
        columns: &mut RuntimeColumns,
    ) -> Result<(), SolveModelLoweringError> {
        let span = variable.declaration().span();
        let fail = |message: &str| runtime_error(message.to_owned(), span);
        let run = self
            .problem
            .solve_layout
            .variable_storage_runs
            .get(id.index() as usize)
            .filter(|run| {
                run.scalar_count == variable.scalar_count() && values.len() == run.scalar_count
            })
            .ok_or_else(|| fail("initial value has no matching checked declaration storage run"))?;
        let source =
            crate::numeric_values::from_source(values).map_err(|error| fail(&error.to_string()))?;
        match run.base {
            solve::ScalarSlot::Y { index, .. } => {
                columns
                    .initial_y
                    .replace(index, &source)
                    .map_err(|error| fail(&error.to_string()))?;
                let end = index
                    .checked_add(run.scalar_count)
                    .ok_or_else(|| fail("nominal storage extent overflow"))?;
                let target = columns
                    .solver_nominals
                    .get_mut(index..end)
                    .ok_or_else(|| fail("nominal storage is outside its checked column"))?;
                if target.len() != nominals.len() {
                    return Err(fail("nominal source disagrees with declaration storage"));
                }
                target.copy_from_slice(nominals);
            }
            solve::ScalarSlot::P { index, .. } => columns
                .parameters
                .replace(index, &source)
                .map_err(|error| fail(&error.to_string()))?,
            solve::ScalarSlot::Time | solve::ScalarSlot::Constant(_) => {
                return Err(fail("checked variable was assigned a non-storage slot"));
            }
        }
        Ok(())
    }

    fn variable_nominals(
        &mut self,
        variable: dae::VariableView<'dae>,
    ) -> Result<Vec<f64>, SolveModelLoweringError> {
        let Some(expression) = variable.nominal() else {
            return Ok(vec![1.0; variable.scalar_count()]);
        };
        let mut values = self
            .evaluator
            .expression(expression)
            .map_err(evaluation_error)?;
        variable.broadcast_values(&mut values);
        if values.len() != variable.scalar_count()
            || values
                .iter()
                .any(|value| !value.is_finite() || *value <= 0.0)
        {
            return Err(runtime_error(
                format!(
                    "nominal for `{}` must contain {} finite positive values",
                    variable.name(),
                    variable.scalar_count()
                ),
                expression_span(self.view, expression),
            ));
        }
        Ok(values)
    }

    /// Seed the initialization guess of every aliased coordinate from the class
    /// member that carries the `fixed = true` start.
    ///
    /// MLS 3.6 §8.6 turns a `fixed = true` start into the initialization
    /// equation `vc = vc.start`, and a chain of exact equalities `vc = a`,
    /// `a = b` states that value about `a` and `b` as well. Index reduction
    /// keeps the pinned member as the defined alias and selects one of the
    /// unpinned members as the coordinate it integrates, and that integrated
    /// coordinate has no start of its own, so its guess defaults to zero. An
    /// algebraic law singular at the origin, such as point gravity
    /// `-(mu/(r*r)) * r/|r|`, then evaluates a non-finite residual at that guess
    /// and no initialization solve can leave it. Carrying the pinned start
    /// across the whole equivalence class makes the first residual evaluation
    /// finite; the value seeded is a guess the initialization system still
    /// recomputes, never a substitute for the stated equation. When two members
    /// of one class carry different `fixed = true` starts, the class is left
    /// untouched: structural preparation reports that contradiction, and this
    /// seeding never resolves it by silently choosing one.
    fn seed_alias_class_starts(
        &self,
        columns: &mut RuntimeColumns,
    ) -> Result<(), SolveModelLoweringError> {
        let classes = self.collect_alias_classes(columns.initial_y.len());
        let anchors = self.alias_class_anchors(&classes, &columns.initial_y);
        for index in 0..columns.initial_y.len() {
            let (root, sign) = classes.find(index);
            if classes.size[root] == 1 {
                continue;
            }
            if let Some(anchor) = anchors[root].filter(|anchor| !anchor.conflicting) {
                columns
                    .initial_y
                    .set(index, sign * anchor.value)
                    .map_err(|error| runtime_error(error.to_string(), first_span(self.view)))?;
            }
        }
        Ok(())
    }

    /// Union solver Y slots proven equal by an exact continuous alias equality.
    fn collect_alias_classes(&self, slot_count: usize) -> SignedUnionFind {
        let mut classes = SignedUnionFind::new(slot_count);
        for owner in self.view.continuous_owners() {
            let residuals = match owner {
                dae::ContinuousOwnerView::Residual { equation, .. } => {
                    vec![equation.residual()]
                }
                dae::ContinuousOwnerView::Structured { family, .. } => {
                    family.bodies().iter().collect()
                }
            };
            for residual in residuals {
                union_alias_equation(self.view, self.problem, residual, &mut classes);
            }
        }
        classes
    }

    /// The pinned value of each alias class root, flagged when two members carry
    /// contradicting `fixed = true` starts.
    fn alias_class_anchors(
        &self,
        classes: &SignedUnionFind,
        initial_y: &solve::SolveInitialValues,
    ) -> Vec<Option<AliasAnchor>> {
        let mut anchors = vec![None; initial_y.len()];
        for (_, variable) in self.view.variables() {
            for scalar in 0..variable.scalar_count() {
                self.record_scalar_anchor(classes, variable, scalar, initial_y, &mut anchors);
            }
        }
        anchors
    }

    fn record_scalar_anchor(
        &self,
        classes: &SignedUnionFind,
        variable: dae::VariableView<'dae>,
        scalar: usize,
        initial_y: &solve::SolveInitialValues,
        anchors: &mut [Option<AliasAnchor>],
    ) {
        if variable.fixed_scalar(scalar) != Some(true) {
            return;
        }
        let Some(index) = y_slot_index(self.problem, variable, scalar) else {
            return;
        };
        let Some(value) = initial_y.value(index) else {
            return;
        };
        if !value.is_finite() {
            return;
        }
        let (root, sign) = classes.find(index);
        merge_alias_anchor(&mut anchors[root], value * sign);
    }

    fn visible_attributes(
        &self,
        variable: dae::VariableView<'dae>,
    ) -> solve::VisibleSourceAttributes {
        solve::VisibleSourceAttributes {
            source_span: variable.declaration().span(),
            variability: Some(format!("{:?}", variable.variability())),
            unit: variable.unit().map(str::to_string),
            start: variable
                .start()
                .and_then(|expression| self.expression_source(expression)),
            min: variable
                .minimum()
                .and_then(|expression| self.expression_source(expression)),
            max: variable
                .maximum()
                .and_then(|expression| self.expression_source(expression)),
            nominal: variable
                .nominal()
                .and_then(|expression| self.expression_source(expression)),
            fixed: variable.fixed_uniform(),
            description: variable.description().map(str::to_string),
        }
    }

    fn expression_source(&self, expression: dae::ExprId<'dae>) -> Option<String> {
        let provenance = self.view.expression(expression)?.provenance();
        self.model.source_text(provenance).map(str::to_string)
    }
}

struct RuntimeColumns {
    initial_y: solve::SolveInitialValues,
    solver_nominals: Vec<f64>,
    parameters: solve::SolveInitialValues,
}

/// The generated state a reduced state selection integrates and, per state
/// scalar, the source scalar its value projection equation equates it to, read
/// from the map the formal state candidate issued with that equation.
struct StateCoordinateSources<'dae> {
    state: Option<(dae::VariableId<'dae>, Vec<solve::SolveStateCoordinate>)>,
}

impl<'dae> StateCoordinateSources<'dae> {
    fn of(
        system: &rumoca_phase_structural::PreparedSystem<'_, 'dae>,
    ) -> Result<Self, SolveModelLoweringError> {
        let state = crate::state_selection::state_coordinate_sources(system).map_err(|error| {
            LowerError::Structural {
                reason: error.to_string(),
                span: error.source_span(),
            }
        })?;
        Ok(Self { state })
    }
}

/// True when a checked declaration carries no numeric value at all.
///
/// The runtime vectors are `f64` columns; MLS §3.8.4 gives `String` no numeric value, so
/// a `String` declaration (for example `Modelica.Clocked.Types.SolverMethod solverMethod`
/// on every clocked partition) has nothing to initialize and nothing to trace. Skipping
/// it substitutes no stand-in value: the checked DAE rejects a `String` operand in any
/// numeric expression or residual at construction, so no lowered program can read the
/// storage column the layout reserves for it.
fn is_non_numeric(variable: dae::VariableView<'_>) -> bool {
    variable.value_type().scalar_type() == dae::ScalarType::String
}

fn is_visible_role(role: dae::VariableRole) -> bool {
    matches!(
        role,
        dae::VariableRole::State
            | dae::VariableRole::Algebraic
            | dae::VariableRole::Output
            | dae::VariableRole::Input
            | dae::VariableRole::DiscreteReal
            | dae::VariableRole::DiscreteValue
    )
}

/// Resolve a causal definition that is a whole-coordinate alias, returning the
/// sign the equality carries and the referenced algebraic coordinate.
///
/// Only an exact `+other` or `-other` over a whole algebraic coordinate counts:
/// the class members are then element-aligned, so the start of one seeds the
/// other scalar for scalar without resolving subscripts. A definition that adds
/// a displacement or reads more than one coordinate is not a plain alias and is
/// left for the initialization solve.
/// Tolerance on agreement between two `fixed = true` starts in one alias class.
const ALIAS_START_EPS: f64 = 1.0e-9;

/// The value one alias equivalence class is pinned to, plus whether two of its
/// `fixed = true` members disagree on it.
#[derive(Clone, Copy)]
struct AliasAnchor {
    value: f64,
    conflicting: bool,
}

/// Disjoint-set forest over solver Y slots that records the sign relating each
/// member to its root: `y[i] = sign(i) * y[root(i)]`.
///
/// Union by size bounds tree height to `log2(n)`, so `find` stays cheap without
/// path compression and needs no interior mutability.
struct SignedUnionFind {
    parent: Vec<usize>,
    sign: Vec<f64>,
    size: Vec<usize>,
}

impl SignedUnionFind {
    fn new(count: usize) -> Self {
        Self {
            parent: (0..count).collect(),
            sign: vec![1.0; count],
            size: vec![1; count],
        }
    }

    fn find(&self, mut node: usize) -> (usize, f64) {
        let mut sign = 1.0;
        while self.parent[node] != node {
            sign *= self.sign[node];
            node = self.parent[node];
        }
        (node, sign)
    }

    /// Record `y[a] = relation * y[b]` with `relation` either `+1` or `-1`.
    fn union(&mut self, a: usize, b: usize, relation: f64) {
        let (root_a, sign_a) = self.find(a);
        let (root_b, sign_b) = self.find(b);
        if root_a == root_b {
            return;
        }
        // y[a] = relation * y[b], y[a] = sign_a * y[root_a], y[b] = sign_b * y[root_b]
        // give y[root_a] = relation * sign_a * sign_b * y[root_b] (signs are +-1).
        let root_relation = relation * sign_a * sign_b;
        if self.size[root_a] < self.size[root_b] {
            self.parent[root_a] = root_b;
            self.sign[root_a] = root_relation;
            self.size[root_b] += self.size[root_a];
        } else {
            self.parent[root_b] = root_a;
            self.sign[root_b] = root_relation;
            self.size[root_a] += self.size[root_b];
        }
    }
}

/// Fold one `fixed = true` member's value into its class anchor, marking the
/// anchor conflicting when a second member states a different value.
fn merge_alias_anchor(anchor: &mut Option<AliasAnchor>, root_value: f64) {
    match anchor {
        None => {
            *anchor = Some(AliasAnchor {
                value: root_value,
                conflicting: false,
            });
        }
        Some(existing) => {
            if (existing.value - root_value).abs() > ALIAS_START_EPS {
                existing.conflicting = true;
            }
        }
    }
}

/// The solver Y slot of one scalar of a variable, when it has one.
///
/// A Y variable occupies one contiguous run in row-major scalar order, so
/// element `scalar` lives at the variable's base slot plus `scalar`; no
/// element name is rendered or parsed.
pub(crate) fn y_slot_index(
    problem: &solve::SolveProblem,
    variable: dae::VariableView<'_>,
    scalar: usize,
) -> Option<usize> {
    if variable.value_type().is_record() || scalar >= variable.scalar_count() {
        return None;
    }
    match problem.layout.bindings().get(variable.name())? {
        solve::ScalarSlot::Y { index, .. } => index.checked_add(scalar),
        _ => None,
    }
}

/// Union the aligned scalar members of an exact equality residual `a - b = 0`.
///
/// Only exact `+-` coordinate equalities count: both sides must expand to the
/// same number of scalar coordinate reads. A residual that reads a coordinate
/// through arithmetic, a displacement, or a call is not a plain alias and joins
/// no class here.
fn union_alias_equation<'dae>(
    view: dae::DaeView<'dae>,
    problem: &solve::SolveProblem,
    residual: dae::ExprId<'dae>,
    classes: &mut SignedUnionFind,
) {
    let Some((lhs, rhs)) = equation_sides(view, residual) else {
        return;
    };
    let (Some(lhs_terms), Some(rhs_terms)) = (
        alias_scalar_terms(view, problem, lhs, 1.0),
        alias_scalar_terms(view, problem, rhs, 1.0),
    ) else {
        return;
    };
    if lhs_terms.len() != rhs_terms.len() {
        return;
    }
    for ((lhs_sign, lhs_index), (rhs_sign, rhs_index)) in lhs_terms.into_iter().zip(rhs_terms) {
        if let (Some(lhs_index), Some(rhs_index)) = (lhs_index, rhs_index) {
            classes.union(lhs_index, rhs_index, lhs_sign * rhs_sign);
        }
    }
}

/// View a residual root as the two sides of the equality it states, folding the
/// sign wrappers and literal-zero terms an exact `a = b` can carry.
pub(crate) fn equation_sides<'dae>(
    view: dae::DaeView<'dae>,
    mut expression: dae::ExprId<'dae>,
) -> Option<(dae::ExprId<'dae>, dae::ExprId<'dae>)> {
    loop {
        match view.expression(expression)?.operation() {
            dae::ExpressionOperation::Unary {
                operator: dae::UnaryOperator::Plus | dae::UnaryOperator::Negate,
                operand,
            } => expression = operand,
            dae::ExpressionOperation::Binary {
                operator: operator @ (dae::BinaryOperator::Add | dae::BinaryOperator::Subtract),
                lhs,
                rhs,
            } => {
                if is_literal_zero(view, lhs) {
                    expression = rhs;
                } else if is_literal_zero(view, rhs) {
                    expression = lhs;
                } else if operator == dae::BinaryOperator::Subtract {
                    return Some((lhs, rhs));
                } else {
                    return None;
                }
            }
            _ => return None,
        }
    }
}

fn is_literal_zero<'dae>(view: dae::DaeView<'dae>, expression: dae::ExprId<'dae>) -> bool {
    matches!(
        view.expression(expression).map(|node| node.operation()),
        Some(dae::ExpressionOperation::Literal(
            dae::DaeLiteral::Integer(0) | dae::DaeLiteral::Real(0.0)
        ))
    )
}

/// Expand one side of an alias equality into its aligned scalar coordinate
/// reads, each as `(sign, solver Y slot)`. A scalar with no Y slot keeps its
/// position with `None` so the two sides stay aligned. Any operand that is not
/// a signed coordinate, a single constant-index element, or an array of those
/// disqualifies the whole side.
fn alias_scalar_terms<'dae>(
    view: dae::DaeView<'dae>,
    problem: &solve::SolveProblem,
    expression: dae::ExprId<'dae>,
    sign: f64,
) -> Option<Vec<(f64, Option<usize>)>> {
    match view.expression(expression)?.operation() {
        dae::ExpressionOperation::Unary {
            operator: dae::UnaryOperator::Plus,
            operand,
        } => alias_scalar_terms(view, problem, operand, sign),
        dae::ExpressionOperation::Unary {
            operator: dae::UnaryOperator::Negate,
            operand,
        } => alias_scalar_terms(view, problem, operand, -sign),
        dae::ExpressionOperation::Coordinate(coordinate) => {
            let variable_id = value_coordinate_variable(view, expression, coordinate)?;
            let variable = view.variable(variable_id)?;
            Some(
                (0..variable.scalar_count())
                    .map(|scalar| (sign, y_slot_index(problem, variable, scalar)))
                    .collect(),
            )
        }
        dae::ExpressionOperation::Index { base, subscripts } => {
            let dae::ExpressionOperation::Coordinate(coordinate) =
                view.expression(base)?.operation()
            else {
                return None;
            };
            let variable_id = value_coordinate_variable(view, base, coordinate)?;
            let variable = view.variable(variable_id)?;
            let scalar = single_index_scalar(view, subscripts, variable.scalar_count())?;
            Some(vec![(sign, y_slot_index(problem, variable, scalar))])
        }
        dae::ExpressionOperation::Array(operands) => {
            let mut terms = Vec::new();
            for operand in operands.iter() {
                terms.extend(alias_scalar_terms(view, problem, operand, sign)?);
            }
            Some(terms)
        }
        _ => None,
    }
}

/// The variable behind a coordinate read that stores its own value, or `None`
/// for reads that do not: a `der(x)` coordinate shares the raw index of `x` yet
/// holds the derivative, not the value, so treating it as an alias of `x` would
/// merge a coordinate with its own rate. Only state and algebraic value reads
/// name the slot that carries the value an alias equality equates.
fn value_coordinate_variable<'dae>(
    view: dae::DaeView<'dae>,
    expression: dae::ExprId<'dae>,
    coordinate: dae::CoordinateView<'dae>,
) -> Option<dae::VariableId<'dae>> {
    match coordinate {
        dae::CoordinateView::State(_) | dae::CoordinateView::Algebraic(_) => {
            view.expression(expression)?.variable_coordinate()
        }
        _ => None,
    }
}

/// Resolve a single one-based constant subscript into a zero-based scalar of a
/// one-dimensional array coordinate.
pub(crate) fn single_index_scalar<'dae>(
    view: dae::DaeView<'dae>,
    subscripts: dae::SubscriptsView<'dae>,
    scalar_count: usize,
) -> Option<usize> {
    if subscripts.len() != 1 {
        return None;
    }
    let dae::SubscriptView::Index { expression, .. } = subscripts.get(0)? else {
        return None;
    };
    let dae::ExpressionOperation::Literal(dae::DaeLiteral::Integer(index)) =
        view.expression(expression)?.operation()
    else {
        return None;
    };
    let scalar = usize::try_from(index.checked_sub(1)?).ok()?;
    (scalar < scalar_count).then_some(scalar)
}

fn evaluation_error(error: NumericEvaluationError) -> SolveModelLoweringError {
    if error.kind() == NumericEvaluationErrorKind::InvalidOverride {
        SolveModelLoweringError::InvalidOverride {
            message: error.to_string(),
        }
    } else {
        runtime_error(error.to_string(), error.span())
    }
}

fn expression_span<'dae>(view: dae::DaeView<'dae>, expression: dae::ExprId<'dae>) -> Span {
    view.expression(expression)
        .expect("finalized expression identity resolves")
        .provenance()
        .span()
}

fn first_span(view: dae::DaeView<'_>) -> Span {
    view.responsible_span()
        .expect("runtime layout with visible variables has responsible provenance")
}

fn runtime_error(message: impl Into<String>, span: Span) -> SolveModelLoweringError {
    SolveModelLoweringError::RuntimeValues {
        message: message.into(),
        span: (!span.is_dummy()).then_some(span),
    }
}
