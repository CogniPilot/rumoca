use super::reachability::select_model_closure;
use super::*;

pub(super) fn missing_inner_label(idx: usize, span: Span) -> Label {
    let label = match idx {
        0 => Label::primary(span),
        _ => Label::secondary(span),
    };
    label.with_message("missing matching `inner`")
}

pub(super) fn diagnostics_to_anyhow(diags: &CommonDiagnostics) -> anyhow::Error {
    let message = diags
        .iter()
        .map(|d| d.message.clone())
        .collect::<Vec<_>>()
        .join("; ");
    if message.is_empty() {
        anyhow::anyhow!("Resolve errors")
    } else {
        anyhow::anyhow!("Resolve errors: {message}")
    }
}

pub(super) fn diagnostics_from_vec(diags: Vec<CommonDiagnostic>) -> CommonDiagnostics {
    let mut out = CommonDiagnostics::new();
    for diag in diags {
        out.emit(diag);
    }
    out
}

pub(super) fn split_cached_target_results(
    cache: &IndexMap<String, PhaseResult>,
    targets: &[String],
) -> (IndexMap<String, PhaseResult>, Vec<String>) {
    let mut results = IndexMap::new();
    let mut missing = Vec::new();
    for target in targets {
        match cache.get(target).cloned() {
            Some(result) => {
                results.insert(target.clone(), result);
            }
            None => missing.push(target.clone()),
        }
    }
    (results, missing)
}

pub(super) fn is_simulatable_class_type(class_type: &rumoca_core::ClassType) -> bool {
    root_kind(class_type) == RootKind::Listed
}

fn summarize_typecheck_error_code(diags: &CommonDiagnostics) -> Option<String> {
    let mut codes = diags.iter().filter_map(|d| d.code.as_deref());
    let Some(first) = codes.next() else {
        return Some("ET000".to_string());
    };
    if codes.all(|code| code == first) {
        Some(first.to_string())
    } else {
        Some("ET000".to_string())
    }
}

pub(super) fn flatten_options_for_tree() -> FlattenOptions {
    // Connection compatibility is model-local at flatten time (overlay-scoped),
    // so strict validation should always be enabled for compiled models even
    // when the source tree contains many external source-root classes.
    FlattenOptions {
        strict_connection_validation: true,
        simplify_variable_names: false,
        // Family-native lowering: regular state-derivative for-families materialize
        // only their corner cells; the interior cells are reconstructed downstream
        // from the corners (byte-identical output, far less compile-time memory).
        // Full materialization is retained only as a debug toggle.
        materialize_structured_families: false,
    }
}

/// The compatibility policies one compile applies, strict by default.
#[derive(Debug, Clone, Copy, Default, PartialEq, Eq)]
pub(super) struct CompilePolicies {
    pub(super) unit_metadata: UnitMetadataPolicy,
    pub(super) connector_quantity: ConnectorQuantityPolicy,
}

impl CompilePolicies {
    /// Whether a policy is relaxed, so a compile can record policy warnings.
    pub(super) fn records_warnings(self) -> bool {
        self != Self::default()
    }
}

/// The warnings relaxed [`CompilePolicies`] recorded in one model's compile.
#[derive(Debug, Clone, Default)]
pub(super) struct PolicyWarnings {
    /// ET010 warnings of [`UnitMetadataPolicy::Warn`].
    pub(super) unit_metadata: Vec<CommonDiagnostic>,
    /// EF037 warnings of [`ConnectorQuantityPolicy::Warn`].
    pub(super) connector_quantity: Vec<CommonDiagnostic>,
}

fn dae_model_outcome_internal_with_options(
    tree: &ast::ClassTree,
    model_name: &str,
    instantiation_options: InstantiateOptions,
    dae_options: rumoca_phase_dae::ToDaeOptions,
) -> DaeModelOutcome {
    dae_model_outcome_and_warnings_with_options(
        tree,
        model_name,
        instantiation_options,
        dae_options,
        CompilePolicies::default(),
    )
    .0
}

/// [`dae_model_outcome_internal_with_options`] under explicit compatibility
/// policies, plus the warnings a successful outcome carries (taken from the
/// typed overlay before flatten consumes it) and the warnings the policies
/// recorded.
fn dae_model_outcome_and_warnings_with_options(
    tree: &ast::ClassTree,
    model_name: &str,
    instantiation_options: InstantiateOptions,
    dae_options: rumoca_phase_dae::ToDaeOptions,
    policies: CompilePolicies,
) -> (
    DaeModelOutcome,
    Option<StrictCompileWarnings>,
    PolicyWarnings,
) {
    let instruments = PhaseInstruments::UNCACHED_PIPELINE;
    let instantiate_outcome =
        instantiate_phase(tree, model_name, instantiation_options, instruments);
    let (typed_outcome, unit_metadata) = typecheck_phase(
        tree,
        model_name,
        instantiate_outcome,
        policies.unit_metadata,
        instruments,
    );
    let synthesized = match &typed_outcome {
        TypedModelOutcome::Success(overlay) => Some((
            overlay.synthesized_inners.clone(),
            overlay.synthesized_inner_messages.clone(),
        )),
        _ => None,
    };

    let (flat_outcome, connector_quantity) = flatten_phase(
        tree,
        model_name,
        || select_model_closure(tree, model_name),
        typed_outcome,
        policies.connector_quantity,
        instruments,
    );
    let dae_outcome = todae_phase(tree, model_name, flat_outcome, dae_options, instruments);

    let warnings = match (&dae_outcome, synthesized) {
        (
            DaeModelOutcome::Success(artifact),
            Some((synthesized_inners, synthesized_inner_messages)),
        ) => Some(StrictCompileWarnings {
            synthesized_inners,
            synthesized_inner_messages,
            structural_selections: artifact.structural_selections.clone(),
            unevaluated_calls: artifact.unevaluated_calls.clone(),
            package_constant_ambiguities: artifact.flat.package_constant_ambiguities.clone(),
            ignored_call_equations: artifact.flat.ignored_call_equations.clone(),
        }),
        _ => None,
    };
    (
        dae_outcome,
        warnings,
        PolicyWarnings {
            unit_metadata,
            connector_quantity,
        },
    )
}

fn dae_model_outcome_internal(tree: &ast::ClassTree, model_name: &str) -> DaeModelOutcome {
    dae_model_outcome_internal_with_options(
        tree,
        model_name,
        InstantiateOptions::default(),
        rumoca_phase_dae::ToDaeOptions::default(),
    )
}

/// Internal function for parallel compilation.
///
/// Uses the phase order: Instantiate -> Typecheck -> Flatten -> ToDae
/// Type checking runs after instantiation so it has full access to the
/// modification context for dimension evaluation (MLS §10.1).
pub(super) fn compile_model_internal(tree: &ast::ClassTree, model_name: &str) -> PhaseResult {
    let dae_outcome = dae_model_outcome_internal(tree, model_name);
    compile_phase_result_from_dae(tree, model_name, dae_outcome)
}

pub(super) fn compile_model_internal_with_options(
    tree: &ast::ClassTree,
    model_name: &str,
    instantiation_options: InstantiateOptions,
    dae_options: rumoca_phase_dae::ToDaeOptions,
) -> PhaseResult {
    let dae_outcome = dae_model_outcome_internal_with_options(
        tree,
        model_name,
        instantiation_options,
        dae_options,
    );
    compile_phase_result_from_dae(tree, model_name, dae_outcome)
}

fn compile_model_internal_with_options_and_policies(
    tree: &ast::ClassTree,
    model_name: &str,
    instantiation_options: InstantiateOptions,
    dae_options: rumoca_phase_dae::ToDaeOptions,
    policies: CompilePolicies,
) -> (PhaseResult, PolicyWarnings) {
    let (result, _, warnings) = compile_model_internal_with_warnings(
        tree,
        model_name,
        instantiation_options,
        dae_options,
        policies,
    );
    (result, warnings)
}

pub(super) fn compile_model_internal_with_warnings(
    tree: &ast::ClassTree,
    model_name: &str,
    instantiation_options: InstantiateOptions,
    dae_options: rumoca_phase_dae::ToDaeOptions,
    policies: CompilePolicies,
) -> (PhaseResult, Option<StrictCompileWarnings>, PolicyWarnings) {
    let (dae_outcome, warnings, policy_warnings) = dae_model_outcome_and_warnings_with_options(
        tree,
        model_name,
        instantiation_options,
        dae_options,
        policies,
    );
    (
        compile_phase_result_from_dae(tree, model_name, dae_outcome),
        warnings,
        policy_warnings,
    )
}

pub(super) fn compile_model_dae_internal(
    tree: &ast::ClassTree,
    model_name: &str,
) -> DaePhaseResult {
    let dae_outcome = dae_model_outcome_internal(tree, model_name);
    dae_phase_result_from_dae(tree, model_name, dae_outcome)
}

/// Compile one model to a DAE with the given instantiation options and
/// compatibility policies, plus a successful compile's warnings for the
/// model's Save diagnostics and the warnings the policies recorded.
pub(super) fn compile_model_dae_internal_with_warnings(
    tree: &ast::ClassTree,
    model_name: &str,
    instantiation_options: InstantiateOptions,
    dae_options: rumoca_phase_dae::ToDaeOptions,
    policies: CompilePolicies,
) -> (
    DaePhaseResult,
    Option<StrictCompileWarnings>,
    PolicyWarnings,
) {
    let (dae_outcome, warnings, policy_warnings) = dae_model_outcome_and_warnings_with_options(
        tree,
        model_name,
        instantiation_options,
        dae_options,
        policies,
    );
    (
        dae_phase_result_from_dae(tree, model_name, dae_outcome),
        warnings,
        policy_warnings,
    )
}

/// Instantiate `model_name`: the one way a compile instantiates a model.
pub(super) fn instantiate_phase(
    tree: &ast::ClassTree,
    model_name: &str,
    options: InstantiateOptions,
    instruments: PhaseInstruments,
) -> InstantiatedModelOutcome {
    run_model_phase(FailedPhase::Instantiate, model_name, instruments, || {
        let outcome = InstantiatedModelOutcome::from_instantiation_outcome(
            instantiate_model_with_outcome_options(tree, model_name, options),
        );
        (outcome, true)
    })
    .0
}

/// Typecheck an instantiated model: the one way a compile typechecks. Also
/// returns the unit-metadata warnings the typecheck produced.
pub(super) fn typecheck_phase(
    tree: &ast::ClassTree,
    model_name: &str,
    instantiated: InstantiatedModelOutcome,
    unit_metadata_policy: UnitMetadataPolicy,
    instruments: PhaseInstruments,
) -> (TypedModelOutcome, Vec<CommonDiagnostic>) {
    run_model_phase(FailedPhase::Typecheck, model_name, instruments, || {
        let (typed, built, warnings) = typed_model_outcome_from_instantiated(
            tree,
            model_name,
            instantiated,
            unit_metadata_policy,
        );
        ((typed, warnings), built)
    })
    .0
}

/// Flatten a typed model: the one way a compile flattens. `closure` computes
/// the model's reachable closure inside the phase. Also returns the
/// connector-quantity warnings the flatten produced.
pub(super) fn flatten_phase(
    tree: &ast::ClassTree,
    model_name: &str,
    closure: impl FnOnce() -> ReachableModelClosure,
    typed: TypedModelOutcome,
    connector_quantity_policy: ConnectorQuantityPolicy,
    instruments: PhaseInstruments,
) -> (FlatModelOutcome, Vec<CommonDiagnostic>) {
    run_model_phase(FailedPhase::Flatten, model_name, instruments, || {
        let closure = closure();
        let (flat, built, warnings) = flat_model_outcome_from_typed(
            tree,
            model_name,
            closure,
            typed,
            connector_quantity_policy,
        );
        ((flat, warnings), built)
    })
    .0
}

/// Lower a flat model to a DAE: the one way a compile builds a DAE.
pub(super) fn todae_phase(
    tree: &ast::ClassTree,
    model_name: &str,
    flat: FlatModelOutcome,
    dae_options: rumoca_phase_dae::ToDaeOptions,
    instruments: PhaseInstruments,
) -> DaeModelOutcome {
    run_model_phase(FailedPhase::ToDae, model_name, instruments, || {
        dae_model_outcome_from_flat(tree, flat, dae_options)
    })
    .0
}

fn typed_model_outcome_from_instantiated(
    tree: &ast::ClassTree,
    model_name: &str,
    instantiate_outcome: InstantiatedModelOutcome,
    unit_metadata_policy: UnitMetadataPolicy,
) -> (TypedModelOutcome, bool, Vec<CommonDiagnostic>) {
    let mut overlay = match instantiate_outcome {
        InstantiatedModelOutcome::Success(overlay) => *overlay,
        InstantiatedModelOutcome::NeedsInner {
            missing_inners,
            missing_spans,
        } => {
            return (
                TypedModelOutcome::NeedsInner {
                    missing_inners,
                    missing_spans,
                },
                false,
                Vec::new(),
            );
        }
        InstantiatedModelOutcome::Error(error) => {
            return (
                TypedModelOutcome::InstantiateError(error),
                false,
                Vec::new(),
            );
        }
    };

    let unit_metadata_warnings = |diags: &rumoca_core::Diagnostics| {
        diags
            .iter()
            .filter(|diagnostic| {
                diagnostic.code.as_deref() == Some("ET010")
                    && diagnostic.severity == rumoca_core::DiagnosticSeverity::Warning
            })
            .cloned()
            .collect()
    };
    match typecheck_instanced_with_unit_metadata_policy(
        tree,
        &mut overlay,
        model_name,
        unit_metadata_policy,
    ) {
        Err(diags) => (
            TypedModelOutcome::TypecheckError(diags.iter().cloned().collect()),
            true,
            unit_metadata_warnings(&diags),
        ),
        Ok(diags) => (
            TypedModelOutcome::Success(Box::new(overlay)),
            true,
            unit_metadata_warnings(&diags),
        ),
    }
}

fn flat_model_outcome_from_typed(
    tree: &ast::ClassTree,
    model_name: &str,
    closure: ReachableModelClosure,
    typed_outcome: TypedModelOutcome,
    connector_quantity_policy: ConnectorQuantityPolicy,
) -> (FlatModelOutcome, bool, Vec<CommonDiagnostic>) {
    let overlay = match typed_outcome {
        TypedModelOutcome::Success(overlay) => *overlay,
        TypedModelOutcome::NeedsInner {
            missing_inners,
            missing_spans,
        } => {
            return (
                FlatModelOutcome::NeedsInner {
                    missing_inners,
                    missing_spans,
                },
                false,
                Vec::new(),
            );
        }
        TypedModelOutcome::InstantiateError(error) => {
            return (FlatModelOutcome::InstantiateError(error), false, Vec::new());
        }
        TypedModelOutcome::TypecheckError(diags) => {
            return (FlatModelOutcome::TypecheckError(diags), false, Vec::new());
        }
    };

    let synthesized = SynthesizedInners::of(&overlay);
    let target_closure = TargetClosure::new(tree, &closure.reachable_classes);
    let (flatten_result, connector_quantity_warnings) =
        flatten_ref_in_closure_with_connector_quantity_policy(
            tree,
            &overlay,
            model_name,
            flatten_options_for_tree(),
            &target_closure,
            connector_quantity_policy,
        );
    let connector_quantity_warnings = connector_quantity_warnings
        .iter()
        .map(|warning| warning.diagnostic())
        .collect();
    match flatten_result {
        Ok(flat) => (
            FlatModelOutcome::Success(Box::new(FlatModelArtifactData {
                flat,
                synthesized,
                reachable_classes: closure.reachable_classes.into(),
            })),
            true,
            connector_quantity_warnings,
        ),
        Err(error) => (
            FlatModelOutcome::FlattenError {
                error: Box::new(error),
                synthesized,
            },
            true,
            connector_quantity_warnings,
        ),
    }
}

/// The flat artifact of a successful flatten, or the model outcome a failure
/// before ToDae is: the one mapping of flat failures to model outcomes.
pub(super) fn flat_artifact_or_failure(
    flat_outcome: FlatModelOutcome,
) -> Result<FlatModelArtifactData, DaeModelOutcome> {
    match flat_outcome {
        FlatModelOutcome::Success(artifact) => Ok(*artifact),
        FlatModelOutcome::NeedsInner {
            missing_inners,
            missing_spans,
        } => Err(DaeModelOutcome::NeedsInner {
            missing_inners,
            missing_spans,
        }),
        FlatModelOutcome::InstantiateError(error) => Err(DaeModelOutcome::InstantiateError(error)),
        FlatModelOutcome::TypecheckError(diags) => Err(DaeModelOutcome::TypecheckError(diags)),
        FlatModelOutcome::FlattenError { error, synthesized } => {
            Err(DaeModelOutcome::FlattenError { error, synthesized })
        }
    }
}

fn dae_model_outcome_from_flat(
    tree: &ast::ClassTree,
    flat_outcome: FlatModelOutcome,
    dae_options: rumoca_phase_dae::ToDaeOptions,
) -> (DaeModelOutcome, bool) {
    let artifact = match flat_artifact_or_failure(flat_outcome) {
        Ok(artifact) => artifact,
        Err(failure) => return (failure, false),
    };

    // MLS §5.6 / SPEC_0007: ToDae stays downstream of flatten and should
    // consume the cached flat artifact rather than rebuilding earlier phases.
    // The compiled model carries the sources it was compiled from: the files of
    // the classes it reaches and of their enclosing packages (the set a strict
    // compile resolves), and the virtual sources of its structural overrides,
    // not every document the session holds. Construction checks every span
    // against this map, so a span outside it is refused.
    let model_files = super::strict_compile_diagnostics::collect_target_source_files(
        tree,
        &artifact.reachable_classes,
    );
    let model_sources = tree.source_map.retaining(|name| {
        model_files.contains(name)
            || super::structural_overrides::is_structural_override_source(name)
    });
    match rumoca_phase_dae::to_dae_with_options(&artifact.flat, model_sources, dae_options) {
        Ok(result) => {
            let parts = result.into_parts();
            (
                DaeModelOutcome::Success(Box::new(DaeModelArtifactData {
                    flat: Arc::new(artifact.flat),
                    dae: Arc::new(parts.dae),
                    balance_detail: parts.balance_detail,
                    structural_selections: parts.structural_selections,
                    unevaluated_calls: parts.unevaluated_calls,
                })),
                true,
            )
        }
        Err(error) => (
            DaeModelOutcome::ToDaeError {
                error: Box::new(error),
                synthesized: artifact.synthesized,
            },
            true,
        ),
    }
}

fn take_or_clone_flat(value: Arc<flat::Model>) -> flat::Model {
    Arc::unwrap_or_clone(value)
}

fn dae_compilation_result_from_artifact(
    artifact: DaeModelArtifactData,
    experiment_settings: ExperimentSettings,
    source_map: SourceMap,
) -> Result<DaeCompilationResult, ToDaeError> {
    let has_unbound_fixed_parameters = artifact.flat.has_unbound_fixed_parameters();
    Ok(DaeCompilationResult {
        flat: artifact.flat,
        dae: artifact.dae,
        source_map: Some(source_map),
        has_unbound_fixed_parameters,
        balance_detail: artifact.balance_detail,
        experiment_start_time: experiment_settings.start_time,
        experiment_stop_time: experiment_settings.stop_time,
        experiment_tolerance: experiment_settings.tolerance,
        experiment_interval: experiment_settings.interval,
        rumoca_solver_fixed_step: experiment_settings.solver_fixed_step,
        experiment_solver: experiment_settings.solver,
    })
}

fn phase_error_payload(
    error: &(impl PhaseError + std::fmt::Display),
) -> (String, Option<String>, Vec<CommonDiagnostic>) {
    let diagnostic = error.to_diagnostic();
    let code = diagnostic.code.clone();
    (error.to_string(), code, vec![diagnostic])
}

/// [`phase_error_payload`] of a phase after instantiation. The WI013 warning
/// of the inners the compile synthesized is a note on the error: an authored
/// missingInnerMessage explains the failure an absent inner usually causes,
/// so it is shown next to it.
fn phase_failure_payload(
    error: &(impl PhaseError + std::fmt::Display),
    tree: &ast::ClassTree,
    model_name: &str,
    synthesized: &SynthesizedInners,
) -> (String, Option<String>, Vec<CommonDiagnostic>) {
    let (error, code, mut diagnostics) = phase_error_payload(error);
    if let Some(failure) = diagnostics.first_mut() {
        failure
            .notes
            .extend(
                synthesized
                    .diagnostics(tree, model_name)
                    .into_iter()
                    .map(|warning| match warning.code {
                        Some(code) => format!("{code}: {}", warning.message),
                        None => warning.message,
                    }),
            );
    }
    (error, code, diagnostics)
}

pub(super) fn dae_phase_result_from_dae(
    tree: &ast::ClassTree,
    model_name: &str,
    dae_outcome: DaeModelOutcome,
) -> DaePhaseResult {
    let experiment_settings = experiment_settings_for_model(tree, model_name);

    match dae_outcome {
        DaeModelOutcome::Success(artifact) => match dae_compilation_result_from_artifact(
            *artifact,
            experiment_settings,
            tree.source_map.clone(),
        ) {
            Ok(result) => DaePhaseResult::Success(Box::new(result)),
            Err(error) => {
                let (error, error_code, diagnostics) = phase_error_payload(&error);
                DaePhaseResult::Failed {
                    phase: FailedPhase::ToDae,
                    error,
                    error_code,
                    diagnostics,
                    balance_detail: None,
                }
            }
        },
        DaeModelOutcome::NeedsInner {
            missing_inners,
            missing_spans,
            ..
        } => DaePhaseResult::NeedsInner {
            missing_inners,
            missing_spans,
        },
        DaeModelOutcome::InstantiateError(error) => {
            let (error, error_code, diagnostics) = phase_error_payload(&*error);
            DaePhaseResult::Failed {
                phase: FailedPhase::Instantiate,
                error,
                error_code,
                diagnostics,
                balance_detail: None,
            }
        }
        DaeModelOutcome::TypecheckError(diags) => {
            let diagnostics = diagnostics_from_vec(diags.clone());
            DaePhaseResult::Failed {
                phase: FailedPhase::Typecheck,
                error: diagnostics
                    .iter()
                    .map(|diag| diagnostic_message_with_primary_location(diag, &tree.source_map))
                    .collect::<Vec<_>>()
                    .join("; "),
                error_code: summarize_typecheck_error_code(&diagnostics),
                diagnostics: diags,
                balance_detail: None,
            }
        }
        DaeModelOutcome::FlattenError { error, synthesized } => {
            let (error, error_code, diagnostics) =
                phase_failure_payload(&*error, tree, model_name, &synthesized);
            DaePhaseResult::Failed {
                phase: FailedPhase::Flatten,
                error,
                error_code,
                diagnostics,
                balance_detail: None,
            }
        }
        DaeModelOutcome::ToDaeError { error, synthesized } => {
            // ED001 carries the full component breakdown; keep it structured so
            // downstream triage never has to re-parse the message text.
            let balance_detail = error
                .balance_detail()
                .map(|detail| Box::new(detail.clone()));
            let (error, error_code, diagnostics) =
                phase_failure_payload(&*error, tree, model_name, &synthesized);
            DaePhaseResult::Failed {
                phase: FailedPhase::ToDae,
                error,
                error_code,
                diagnostics,
                balance_detail,
            }
        }
    }
}

pub(super) fn compile_phase_result_from_dae(
    tree: &ast::ClassTree,
    model_name: &str,
    dae_outcome: DaeModelOutcome,
) -> PhaseResult {
    let experiment_settings = experiment_settings_for_model(tree, model_name);

    let artifact = match dae_outcome {
        DaeModelOutcome::Success(artifact) => *artifact,
        DaeModelOutcome::NeedsInner {
            missing_inners,
            missing_spans,
            ..
        } => {
            return PhaseResult::NeedsInner {
                missing_inners,
                missing_spans,
            };
        }
        DaeModelOutcome::InstantiateError(error) => {
            let (error, error_code, diagnostics) = phase_error_payload(&*error);
            return PhaseResult::Failed {
                phase: FailedPhase::Instantiate,
                error,
                error_code,
                diagnostics,
            };
        }
        DaeModelOutcome::TypecheckError(diags) => {
            let diagnostics = diagnostics_from_vec(diags.clone());
            return PhaseResult::Failed {
                phase: FailedPhase::Typecheck,
                error: diagnostics
                    .iter()
                    .map(|diagnostic| {
                        diagnostic_message_with_primary_location(diagnostic, &tree.source_map)
                    })
                    .collect::<Vec<_>>()
                    .join("; "),
                error_code: summarize_typecheck_error_code(&diagnostics),
                diagnostics: diags,
            };
        }
        DaeModelOutcome::FlattenError { error, synthesized } => {
            let (error, error_code, diagnostics) =
                phase_failure_payload(&*error, tree, model_name, &synthesized);
            return PhaseResult::Failed {
                phase: FailedPhase::Flatten,
                error,
                error_code,
                diagnostics,
            };
        }
        DaeModelOutcome::ToDaeError { error, synthesized } => {
            let (error, error_code, diagnostics) =
                phase_failure_payload(&*error, tree, model_name, &synthesized);
            return PhaseResult::Failed {
                phase: FailedPhase::ToDae,
                error,
                error_code,
                diagnostics,
            };
        }
    };

    PhaseResult::Success(Box::new(CompilationResult {
        flat: take_or_clone_flat(artifact.flat),
        dae: artifact.dae,
        balance_detail: artifact.balance_detail,
        experiment_start_time: experiment_settings.start_time,
        experiment_stop_time: experiment_settings.stop_time,
        experiment_tolerance: experiment_settings.tolerance,
        experiment_interval: experiment_settings.interval,
        rumoca_solver_fixed_step: experiment_settings.solver_fixed_step,
        experiment_solver: experiment_settings.solver,
    }))
}

pub(super) fn finalize_strict_compile_report(
    tree: &ast::ClassTree,
    requested_model: &str,
    mut failures: Vec<ModelFailureDiagnostic>,
    results: Vec<(String, PhaseResult)>,
) -> StrictCompileReport {
    finalize_strict_compile_report_from_results(tree, requested_model, &mut failures, results)
}

pub(super) fn finalize_strict_compile_report_from_results<I>(
    tree: &ast::ClassTree,
    requested_model: &str,
    failures: &mut Vec<ModelFailureDiagnostic>,
    results: I,
) -> StrictCompileReport
where
    I: IntoIterator<Item = (String, PhaseResult)>,
{
    let mut summary = CompilationSummary::default();
    let mut requested_result = None;

    for (name, result) in results {
        summary.add_result(&result);
        failures.extend(phase_result_to_failures(tree, &name, &result));
        if name == requested_model {
            requested_result = Some(result);
        }
    }

    StrictCompileReport {
        requested_model: requested_model.to_string(),
        requested_result,
        summary,
        failures: std::mem::take(failures),
        source_map: Some(tree.source_map.clone()),
    }
}

pub(super) fn finalize_strict_compile_report_from_uncached_targets(
    tree: &ast::ClassTree,
    requested_model: &str,
    failures: Vec<ModelFailureDiagnostic>,
    targets: &[String],
    instantiation_options: InstantiateOptions,
    dae_options: rumoca_phase_dae::ToDaeOptions,
    policies: CompilePolicies,
) -> (StrictCompileReport, Vec<(String, PolicyWarnings)>) {
    finalize_strict_compile_report_from_uncached_targets_impl(
        tree,
        requested_model,
        failures,
        targets,
        instantiation_options,
        dae_options,
        policies,
    )
}

/// Finalize the report from the targets' streamed results, keeping each
/// target's policy warnings beside it.
fn finalize_strict_compile_report_from_policy_results<I>(
    tree: &ast::ClassTree,
    requested_model: &str,
    mut failures: Vec<ModelFailureDiagnostic>,
    results: I,
) -> (StrictCompileReport, Vec<(String, PolicyWarnings)>)
where
    I: IntoIterator<Item = (String, PhaseResult, PolicyWarnings)>,
{
    let mut policy_warnings = Vec::new();
    let results = results.into_iter().map(|(name, result, warnings)| {
        policy_warnings.push((name.clone(), warnings));
        (name, result)
    });
    let report =
        finalize_strict_compile_report_from_results(tree, requested_model, &mut failures, results);
    (report, policy_warnings)
}

#[cfg(target_arch = "wasm32")]
fn finalize_strict_compile_report_from_uncached_targets_impl(
    tree: &ast::ClassTree,
    requested_model: &str,
    failures: Vec<ModelFailureDiagnostic>,
    targets: &[String],
    instantiation_options: InstantiateOptions,
    dae_options: rumoca_phase_dae::ToDaeOptions,
    policies: CompilePolicies,
) -> (StrictCompileReport, Vec<(String, PolicyWarnings)>) {
    let results = targets.iter().map(|name| {
        let (result, warnings) = compile_model_internal_with_options_and_policies(
            tree,
            name,
            instantiation_options.clone(),
            dae_options,
            policies,
        );
        (name.clone(), result, warnings)
    });
    finalize_strict_compile_report_from_policy_results(tree, requested_model, failures, results)
}

#[cfg(not(target_arch = "wasm32"))]
fn finalize_strict_compile_report_from_uncached_targets_impl(
    tree: &ast::ClassTree,
    requested_model: &str,
    failures: Vec<ModelFailureDiagnostic>,
    targets: &[String],
    instantiation_options: InstantiateOptions,
    dae_options: rumoca_phase_dae::ToDaeOptions,
    policies: CompilePolicies,
) -> (StrictCompileReport, Vec<(String, PolicyWarnings)>) {
    let (result_tx, result_rx) =
        std::sync::mpsc::sync_channel::<(String, PhaseResult, PolicyWarnings)>(1);

    std::thread::scope(|scope| {
        let consumer = scope.spawn(move || {
            finalize_strict_compile_report_from_policy_results(
                tree,
                requested_model,
                failures,
                result_rx,
            )
        });

        targets.par_iter().for_each_with(
            result_tx,
            recompute_log::in_current_capture_with(
                |tx: &mut std::sync::mpsc::SyncSender<(String, PhaseResult, PolicyWarnings)>,
                 name: &String| {
                    let (result, warnings) = compile_model_internal_with_options_and_policies(
                        tree,
                        name,
                        instantiation_options.clone(),
                        dae_options,
                        policies,
                    );
                    let _ = tx.send((name.clone(), result, warnings));
                },
            ),
        );

        consumer
            .join()
            .expect("strict compile result consumer panicked")
    })
}
