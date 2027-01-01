use super::*;

// =============================================================================
// Summary aggregation and timing helpers
// =============================================================================

pub(super) fn summarize_msl_results(results: &[MslModelResult]) -> ResultCounters {
    let mut counters = ResultCounters::default();
    for result in results {
        if result.is_partial == Some(true) {
            counters
                .partial_model_names
                .insert(result.model_name.clone());
        }
        process_result_error_taxonomy(result, &mut counters);
        match (
            result.tensor_family_bodies,
            result.tensor_preserved_family_bodies,
            result.tensor_scalarized_family_rows,
        ) {
            (Some(family_bodies), Some(preserved_bodies), Some(scalarized_rows)) => {
                counters.tensor_models_reported += 1;
                counters.tensor_family_bodies += family_bodies;
                counters.tensor_preserved_family_bodies += preserved_bodies;
                counters.tensor_scalarized_family_rows += scalarized_rows;
            }
            (None, None, None) => {}
            _ => counters.tensor_report_errors += 1,
        }
        if result.tensor_preservation_error.is_some() {
            counters.tensor_report_errors += 1;
        }
        match result.phase_reached.as_str() {
            "Resolve" => process_phase_failure(result, "Resolve", &mut counters),
            "Success" => process_success_result(result, &mut counters),
            "NeedsInner" => process_phase_failure(result, "NeedsInner", &mut counters),
            "Instantiate" => process_phase_failure(result, "Instantiate", &mut counters),
            "NonSim" => process_non_sim_result(result, &mut counters),
            "Typecheck" => process_phase_failure(result, "Typecheck", &mut counters),
            "Flatten" => process_flatten_error(result, &mut counters),
            "ToDae" => process_phase_failure(result, "ToDae", &mut counters),
            _ => {}
        }
        // Count simulation results
        if let Some(ref status) = result.sim_status {
            counters.sim_attempted += 1;
            counters.total_sim_seconds += result.sim_seconds.unwrap_or(0.0);
            counters.total_sim_build_seconds += result.sim_build_seconds.unwrap_or(0.0);
            counters.total_sim_run_seconds += result.sim_run_seconds.unwrap_or(0.0);
            counters.total_sim_wall_seconds += result.sim_wall_seconds.unwrap_or(0.0);
            match status.as_str() {
                "sim_ok" => counters.sim_ok += 1,
                "sim_nan" => counters.sim_nan += 1,
                "sim_solver_fail" => counters.sim_solver_fail += 1,
                "sim_timeout" => counters.sim_timeout += 1,
                "sim_balance_fail" => counters.sim_balance_fail += 1,
                _ => {}
            }
        }
        if let Some(ref status) = result.ic_status {
            counters.ic_attempted += 1;
            match status.as_str() {
                "ic_ok" => counters.ic_ok += 1,
                "ic_solver_fail" => counters.ic_solver_fail += 1,
                _ => {}
            }
        }
    }
    counters
}

pub(super) fn finalize_msl_summary_from_results(
    model_results: Vec<MslModelResult>,
    sim_target_models: Vec<String>,
    inputs: MslSummaryInputs,
    mut timings: MslPhaseTimings,
    core_start: Instant,
) -> MslSummary {
    let summarize_start = Instant::now();
    let counters = summarize_msl_results(&model_results);
    timings.summarize_seconds = summarize_start.elapsed().as_secs_f64();
    timings.core_pipeline_seconds = core_start.elapsed().as_secs_f64();
    timings.window = TimingWindow::ending_now(timings.core_pipeline_seconds);
    capture_process_peak_rss(&mut timings);
    println!(
        "Aggregated summary stats in {:.2}s",
        timings.summarize_seconds
    );
    println!(
        "Core MSL pipeline (excluding JSON write) finished in {:.2}s",
        timings.core_pipeline_seconds
    );

    build_summary_from_counters(inputs, timings, counters, model_results, sim_target_models)
}

fn parse_status_kb_field(status: &str, field: &str) -> Option<usize> {
    status.lines().find_map(|line| {
        let rest = line.strip_prefix(field)?;
        let kb = rest.split_whitespace().next()?.parse::<usize>().ok()?;
        Some(kb)
    })
}

fn current_process_peak_rss_mb() -> Option<usize> {
    let status = fs::read_to_string("/proc/self/status").ok()?;
    parse_status_kb_field(&status, "VmHWM:").map(|kb| kb.div_ceil(1024))
}

pub(super) fn capture_process_peak_rss(timings: &mut MslPhaseTimings) {
    timings.process_peak_rss_mb = current_process_peak_rss_mb();
    if let Some(peak_mb) = timings.process_peak_rss_mb {
        println!("Process peak RSS: {peak_mb} MB");
    }
    capture_host_profile(timings);
}

/// The runner's CPU model and its subnormal multiply cost, for the speed gauge,
/// measured once per process: both capture points pass through here.
fn capture_host_profile(timings: &mut MslPhaseTimings) {
    if timings.subnormal_multiply_ratio.is_some() {
        return;
    }
    timings.runner_cpu = rumoca_test_msl::host_profile::runner_cpu_model();
    timings.subnormal_multiply_ratio = rumoca_test_msl::host_profile::subnormal_multiply_ratio();
    println!(
        "Runner: {} | subnormal multiply cost x{}",
        timings.runner_cpu.as_deref().unwrap_or("unknown"),
        timings
            .subnormal_multiply_ratio
            .map_or_else(|| "?".to_string(), |ratio| format!("{ratio:.1}"))
    );
}

fn build_summary_from_counters(
    inputs: MslSummaryInputs,
    timings: MslPhaseTimings,
    counters: ResultCounters,
    model_results: Vec<MslModelResult>,
    sim_target_models: Vec<String>,
) -> MslSummary {
    MslSummary {
        git_commit: current_git_commit(),
        msl_version: if parity_config().library_root.is_some() {
            "external"
        } else {
            MSL_VERSION
        }
        .to_string(),
        total_mo_files: inputs.total_mo_files,
        parse_errors: inputs.parse_errors,
        resolve_errors: 0,
        resolve_failed: counters.resolve_failed,
        typecheck_errors: 0,
        total_models: inputs.total_models,
        needs_inner: counters.needs_inner,
        instantiate_failed: counters.instantiate_failed,
        typecheck_failed: counters.typecheck_failed,
        flatten_failed: counters.flatten_failed,
        todae_failed: counters.todae_failed,
        non_sim_models: counters.non_sim_models,
        compiled_models: counters.compiled_models,
        balanced_models: counters.balanced_models,
        unbalanced_models: counters.unbalanced_models,
        initial_balanced_models: counters.initial_balanced_models,
        initial_unbalanced_models: counters.initial_unbalanced_models,
        partial_models: counters.partial_model_names.len(),
        partial_model_names: counters.partial_model_names,
        class_type_counts: inputs.class_type_counts,
        failures_by_phase: counters.failures_by_phase.into_iter().collect(),
        unbalanced_list: counters.unbalanced_list,
        initial_unbalanced_list: counters.initial_unbalanced_list,
        non_sim_list: counters.non_sim_list,
        error_categories: counters.error_categories.into_iter().collect(),
        error_code_counts: counters.error_code_counts.into_iter().collect(),
        unsupported_feature_counts: counters.unsupported_feature_counts.into_iter().collect(),
        unsupported_feature_counts_by_backend: counters
            .unsupported_feature_counts_by_backend
            .into_iter()
            .map(|(backend, counts)| (backend, counts.into_iter().collect()))
            .collect(),
        undefined_vars: counters.undefined_vars.into_iter().collect(),
        balance_distribution: counters.balance_distribution.into_iter().collect(),
        compile_dae_balance_failures: balance_pipeline_balance_cohort::build_balance_failure_cohort(
            &model_results,
        ),
        model_results,
        timings,
        sim_ok: counters.sim_ok,
        sim_nan: counters.sim_nan,
        sim_solver_fail: counters.sim_solver_fail,
        sim_timeout: counters.sim_timeout,
        sim_balance_fail: counters.sim_balance_fail,
        sim_attempted: counters.sim_attempted,
        ic_attempted: counters.ic_attempted,
        ic_ok: counters.ic_ok,
        ic_solver_fail: counters.ic_solver_fail,
        total_sim_seconds: counters.total_sim_seconds,
        total_sim_build_seconds: counters.total_sim_build_seconds,
        total_sim_run_seconds: counters.total_sim_run_seconds,
        total_sim_wall_seconds: counters.total_sim_wall_seconds,
        sim_target_models,
        tensor_models_reported: counters.tensor_models_reported,
        tensor_family_bodies: counters.tensor_family_bodies,
        tensor_preserved_family_bodies: counters.tensor_preserved_family_bodies,
        tensor_scalarized_family_rows: counters.tensor_scalarized_family_rows,
        tensor_report_errors: counters.tensor_report_errors,
    }
}

fn aggregate_worker_phase_durations(
    durations: impl Iterator<Item = Option<f64>>,
) -> Option<(f64, u64)> {
    let mut seconds = 0.0;
    let mut calls = 0;
    for duration in durations.flatten().filter(|value| value.is_finite()) {
        seconds += duration;
        calls += 1;
    }
    (calls != 0).then_some((seconds, calls))
}

fn worker_or_in_process_phase_timing(
    durations: impl Iterator<Item = Option<f64>>,
    in_process: rumoca_compile::compile::CompilePhaseTimingStat,
) -> (f64, u64) {
    aggregate_worker_phase_durations(durations)
        .unwrap_or_else(|| (in_process.total_seconds(), in_process.calls))
}

pub(super) fn update_phase_timing_totals(
    timings: &mut MslPhaseTimings,
    results: &[MslModelResult],
) {
    let compile_phase_timings = compile_phase_timing_stats();
    let flatten_phase_timings = flatten_phase_timing_stats();

    (
        timings.compile_instantiate_seconds,
        timings.compile_instantiate_calls,
    ) = worker_or_in_process_phase_timing(
        results.iter().map(|result| result.instantiate_seconds),
        compile_phase_timings.instantiate,
    );
    (
        timings.compile_typecheck_seconds,
        timings.compile_typecheck_calls,
    ) = worker_or_in_process_phase_timing(
        results.iter().map(|result| result.typecheck_seconds),
        compile_phase_timings.typecheck,
    );
    (
        timings.compile_flatten_seconds,
        timings.compile_flatten_calls,
    ) = worker_or_in_process_phase_timing(
        results.iter().map(|result| result.flatten_seconds),
        compile_phase_timings.flatten,
    );
    (timings.compile_todae_seconds, timings.compile_todae_calls) =
        worker_or_in_process_phase_timing(
            results.iter().map(|result| result.dae_seconds),
            compile_phase_timings.todae,
        );
    timings.flatten_connections_seconds = flatten_phase_timings.connections.total_seconds();
    timings.flatten_connections_calls = flatten_phase_timings.connections.calls;
    timings.flatten_eval_fallback_seconds = flatten_phase_timings.eval_fallback.total_seconds();
    timings.flatten_eval_fallback_calls = flatten_phase_timings.eval_fallback.calls;
}

pub(super) fn print_compile_timing_summary(compiled_count: usize, timings: &MslPhaseTimings) {
    println!(
        "Compiled {} models in {:.2}s ({:.0} models/sec, parse+session+compile)",
        compiled_count,
        timings.frontend_compile_seconds,
        compiled_count as f64 / timings.frontend_compile_seconds
    );
    println!(
        "  Breakdown: parse {:.2}s, session {:.2}s, compile {:.2}s",
        timings.parse_seconds, timings.session_build_seconds, timings.compile_seconds
    );
    println!(
        "  Compile phase totals: instantiate {:.2}s ({} calls), typecheck {:.2}s ({} calls), flatten {:.2}s ({} calls), todae {:.2}s ({} calls)",
        timings.compile_instantiate_seconds,
        timings.compile_instantiate_calls,
        timings.compile_typecheck_seconds,
        timings.compile_typecheck_calls,
        timings.compile_flatten_seconds,
        timings.compile_flatten_calls,
        timings.compile_todae_seconds,
        timings.compile_todae_calls
    );
    println!(
        "  Flatten subpasses: connections {:.2}s ({} calls), eval fallback {:.2}s ({} calls)",
        timings.flatten_connections_seconds,
        timings.flatten_connections_calls,
        timings.flatten_eval_fallback_seconds,
        timings.flatten_eval_fallback_calls
    );
}

pub(super) fn prepare_sim_trace_dirs(run_simulation: bool) {
    if !run_simulation {
        return;
    }
    for dir in [
        msl_results_dir().join("sim_traces").join("rumoca"),
        msl_results_dir().join("ir_dae"),
        msl_results_dir().join("ir_solve"),
    ] {
        if dir.exists() {
            let _ = fs::remove_dir_all(&dir);
        }
        let _ = fs::create_dir_all(&dir);
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn parse_status_kb_field_reads_vmhwm() {
        let status = "\
Name:\trumoca-test-msl
VmRSS:\t  204800 kB
VmHWM:\t  524288 kB
";
        assert_eq!(parse_status_kb_field(status, "VmHWM:"), Some(524_288));
    }

    #[test]
    fn summarize_msl_results_counts_error_codes_and_unsupported_features() {
        let results = vec![
            phase_error_result(
                "Modelica.Test.External".to_string(),
                "ToDae",
                Some(
                    "unsupported-feature:external_tables: Target 'custom' does not support feature 'external_tables'"
                        .to_string(),
                ),
                Some("unsupported-feature:external_tables".to_string()),
            ),
            phase_error_result(
                "Modelica.Test.Random".to_string(),
                "Flatten",
                Some("Target 'custom' does not support feature 'random': random runtime calls present".to_string()),
                None,
            ),
            phase_error_result(
                "Modelica.Fluid.Examples.IncompressibleFluidNetwork".to_string(),
                "Resolve",
                Some("unresolved function call: 'Medium'".to_string()),
                None,
            ),
            phase_error_result(
                "Modelica.Mechanics.MultiBody.Examples.Elementary.Pendulum".to_string(),
                "ToDae",
                Some(
                    "unresolved function call: Modelica.Mechanics.MultiBody.Parts.Body.world"
                        .to_string(),
                ),
                None,
            ),
        ];

        let counters = summarize_msl_results(&results);

        assert_eq!(
            counters
                .error_code_counts
                .get("unsupported-feature:external_tables"),
            Some(&1)
        );
        assert_eq!(
            counters.unsupported_feature_counts.get("external_tables"),
            Some(&1)
        );
        assert_eq!(counters.unsupported_feature_counts.get("random"), Some(&1));
        assert_eq!(
            counters
                .unsupported_feature_counts
                .get("replaceable_media_package_lookup"),
            Some(&1)
        );
        assert_eq!(
            counters
                .unsupported_feature_counts
                .get("inner_outer_qualified_lookup"),
            Some(&1)
        );
        assert_eq!(
            counters
                .unsupported_feature_counts_by_backend
                .get("custom")
                .and_then(|counts| counts.get("external_tables")),
            Some(&1)
        );
        assert_eq!(
            counters
                .unsupported_feature_counts_by_backend
                .get("custom")
                .and_then(|counts| counts.get("random")),
            Some(&1)
        );
    }
}
