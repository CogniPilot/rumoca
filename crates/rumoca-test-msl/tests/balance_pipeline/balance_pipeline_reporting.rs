mod report_tables;

use super::*;
use rumoca_msl_quality::standalone::{self, Exclusion};
use rumoca_sim::sim_trace_compare::{
    AgreementBand, MODEL_HIGH_MAX_DEVIATION_CHANNEL_SHARE, MODEL_HIGH_MIN_HIGH_CHANNEL_SHARE,
    MODEL_MINOR_MAX_DEVIATION_CHANNEL_SHARE, MODEL_MINOR_MIN_HIGH_PLUS_MINOR_CHANNEL_SHARE,
    ModelDeviationMetric, classify_trace_metric_channel_distribution,
};
use std::collections::{BTreeMap, HashSet};

use report_tables::{
    format_mls_contract_coverage_markdown, format_msl_package_pass_rate_compact_table,
    format_msl_package_pass_rate_markdown, format_msl_package_pass_rate_terminal_table,
    format_msl_package_trace_accuracy_markdown,
};

// =============================================================================
// Result JSON write + balance summary printing
// =============================================================================

#[derive(Serialize)]
struct MslTargetModelList<'a> {
    git_commit: &'a str,
    msl_version: &'a str,
    selection_kind: &'a str,
    model_count: usize,
    model_names: &'a [String],
    #[serde(skip_serializing_if = "Vec::is_empty")]
    records: Vec<MslTargetModelRecord<'a>>,
    #[serde(skip_serializing_if = "BTreeMap::is_empty")]
    standalone_exclusions: BTreeMap<String, Exclusion>,
}

#[derive(Serialize)]
struct MslTargetModelRecord<'a> {
    model_name: &'a str,
    scheduled_index: usize,
    schedule_lane: usize,
    #[serde(skip_serializing_if = "Option::is_none")]
    num_states: Option<usize>,
    #[serde(skip_serializing_if = "Option::is_none")]
    num_algebraics: Option<usize>,
    #[serde(skip_serializing_if = "Option::is_none")]
    num_f_x: Option<usize>,
    #[serde(skip_serializing_if = "Option::is_none")]
    scalar_equations: Option<usize>,
    #[serde(skip_serializing_if = "Option::is_none")]
    scalar_unknowns: Option<usize>,
}

#[derive(Debug, Clone, Serialize)]
struct MslPackagePassRateRow {
    package: String,
    n: usize,
    parse_passed: usize,
    flatten_passed: usize,
    dae_passed: usize,
    solve_passed: usize,
    ic_passed: usize,
    /// Strict-high trace parity with OMC when `parity_measured`; completed
    /// simulations otherwise.
    sim_passed: usize,
    /// Simulations that ran to completion, whatever their parity.
    simulated_passed: usize,
    parse_percent: f64,
    flatten_percent: f64,
    dae_percent: f64,
    solve_percent: f64,
    ic_percent: f64,
    sim_percent: f64,
    simulated_percent: f64,
    parse_avg_seconds: Option<f64>,
    flatten_avg_seconds: Option<f64>,
    dae_avg_seconds: Option<f64>,
    solve_avg_seconds: Option<f64>,
    ic_avg_seconds: Option<f64>,
    /// Mean simulation seconds over completed simulations and timeouts.
    sim_avg_seconds: Option<f64>,
    /// Models whose single attempt exceeded a phase budget.
    too_slow: usize,
}

#[derive(Serialize)]
struct MslPackagePassRateReport {
    git_commit: String,
    msl_version: String,
    selection_kind: String,
    selection_pattern: String,
    model_count: usize,
    /// Whether an OMC trace comparison decided `sim_passed` (strict-high).
    parity_measured: bool,
    rows: Vec<MslPackagePassRateRow>,
    overall: MslPackagePassRateRow,
}

#[derive(Default)]
struct MslPackagePassRateCounts {
    n: usize,
    parse_passed: usize,
    flatten_passed: usize,
    dae_passed: usize,
    solve_passed: usize,
    ic_passed: usize,
    sim_passed: usize,
    simulated_passed: usize,
    flatten_seconds: f64,
    flatten_timed: usize,
    dae_seconds: f64,
    dae_timed: usize,
    solve_seconds: f64,
    solve_timed: usize,
    ic_seconds: f64,
    ic_timed: usize,
    sim_seconds: f64,
    sim_timed: usize,
    too_slow: usize,
}

#[derive(Default)]
struct MslPackagePassRateParity {
    models: BTreeMap<String, MslPackagePassRateParityModel>,
}

#[derive(Clone, Copy)]
struct MslPackagePassRateParityModel {
    ic_matches: Option<bool>,
    sim_matches: Option<bool>,
}

#[derive(Debug, Clone, Serialize)]
struct MslPackageTraceAccuracyRow {
    package: String,
    n: usize,
    compared: usize,
    high_agreement: usize,
    near_agreement: usize,
    acceptable_agreement: usize,
    deviation: usize,
    no_severe_models: usize,
    bad_channels: usize,
    severe_channels: usize,
    compared_percent: f64,
    high_percent: f64,
    near_percent: f64,
    trace_percent: f64,
    deviation_percent: f64,
    channel_ok_percent: f64,
    no_severe_percent: f64,
}

#[derive(Serialize)]
struct MslPackageTraceAccuracyReport {
    selection_pattern: String,
    model_count: usize,
    rows: Vec<MslPackageTraceAccuracyRow>,
    overall: MslPackageTraceAccuracyRow,
}

#[derive(Default)]
struct MslPackageTraceAccuracyCounts {
    n: usize,
    compared: usize,
    high_agreement: usize,
    near_agreement: usize,
    deviation: usize,
    no_severe_models: usize,
    compared_channels: usize,
    bad_channels: usize,
    severe_channels: usize,
}

#[derive(Debug, Default, Clone, Serialize, PartialEq, Eq)]
pub(super) struct MlsContractCategoryCoverage {
    models: usize,
    compiled: usize,
    solve_ir: usize,
    balanced: usize,
    sim_ok: usize,
    phase_counts: BTreeMap<String, usize>,
    error_code_counts: BTreeMap<String, usize>,
}

#[derive(Debug, Clone, Serialize)]
struct MlsContractCoverageRow {
    category: String,
    models: usize,
    compiled: usize,
    solve_ir: usize,
    balanced: usize,
    sim_ok: usize,
    phase_counts: BTreeMap<String, usize>,
    error_code_counts: BTreeMap<String, usize>,
}

#[derive(Debug, Clone, Serialize)]
struct MlsContractCoverageReport {
    git_commit: String,
    msl_version: String,
    selection_kind: String,
    model_count: usize,
    rows: Vec<MlsContractCoverageRow>,
}

fn compile_target_lookup(summary: &MslSummary) -> HashMap<&str, &MslModelResult> {
    summary
        .model_results
        .iter()
        .map(|result| (result.model_name.as_str(), result))
        .collect()
}

fn collect_compile_target_models(summary: &MslSummary) -> Vec<String> {
    let mut compile_target_models = Vec::new();
    let mut seen_compile_targets = HashSet::new();
    for result in summary
        .model_results
        .iter()
        .filter(|result| result.phase_reached != "NonSim")
    {
        if seen_compile_targets.insert(result.model_name.clone()) {
            compile_target_models.push(result.model_name.clone());
        }
    }
    compile_target_models
}

fn build_target_records<'a>(
    model_names: &'a [String],
    target_lane_count: usize,
    target_lookup: &HashMap<&'a str, &'a MslModelResult>,
) -> Vec<MslTargetModelRecord<'a>> {
    model_names
        .iter()
        .enumerate()
        .map(|(scheduled_index, model_name)| {
            let metrics = target_lookup.get(model_name.as_str()).copied();
            MslTargetModelRecord {
                model_name,
                scheduled_index,
                schedule_lane: scheduled_index % target_lane_count,
                num_states: metrics.and_then(|result| result.num_states),
                num_algebraics: metrics.and_then(|result| result.num_algebraics),
                num_f_x: metrics.and_then(|result| result.num_f_x),
                scalar_equations: metrics.and_then(|result| result.scalar_equations),
                scalar_unknowns: metrics.and_then(|result| result.scalar_unknowns),
            }
        })
        .collect()
}

fn write_target_model_list(
    results_dir: &Path,
    file_name: &str,
    list: &MslTargetModelList<'_>,
) -> io::Result<()> {
    let json = serde_json::to_string_pretty(list)?;
    let mut file = File::create(results_dir.join(file_name))?;
    file.write_all(json.as_bytes())
}

fn root_msl_package_name(model_name: &str) -> Option<String> {
    if !is_root_msl_example_model_name(model_name) {
        return None;
    }
    let rest = model_name.strip_prefix("Modelica.")?;
    let (package_name, _) = rest.split_once(".Examples.")?;
    (!package_name.is_empty()).then(|| package_name.to_string())
}

fn result_reached_flatten_output(result: &MslModelResult) -> bool {
    matches!(result.phase_reached.as_str(), "ToDae" | "Success")
}

fn result_reached_dae_output(result: &MslModelResult) -> bool {
    result.phase_reached == "Success"
}

fn result_reached_solve_output(result: &MslModelResult) -> bool {
    result.ir_solve_file.is_some()
        || result.ir_solve_seconds.is_some()
        || matches!(
            result.timeout_phase,
            Some(
                rumoca_worker::WorkerProgressPhase::SimBuild
                    | rumoca_worker::WorkerProgressPhase::IC
                    | rumoca_worker::WorkerProgressPhase::Sim,
            )
        )
}

fn result_simulated_successfully(result: &MslModelResult) -> bool {
    result_solved_initial_conditions(result) && result.sim_status.as_deref() == Some("sim_ok")
}

fn result_solved_initial_conditions(result: &MslModelResult) -> bool {
    result_reached_solve_output(result)
        && (result.ic_status.as_deref() == Some("ic_ok")
            || matches!(
                result.timeout_phase,
                Some(rumoca_worker::WorkerProgressPhase::Sim)
            ))
}

fn rounded_percent(passed: usize, total: usize) -> f64 {
    if total == 0 {
        0.0
    } else {
        ((passed as f64 / total as f64) * 100.0).round()
    }
}

fn percent_cell(passed: usize, total: usize) -> String {
    format!("{:.0}%", rounded_percent(passed, total))
}

fn count_map_cell(counts: &BTreeMap<String, usize>) -> String {
    if counts.is_empty() {
        return "-".to_string();
    }
    counts
        .iter()
        .map(|(key, count)| format!("{key}:{count}"))
        .collect::<Vec<_>>()
        .join(", ")
}

fn mls_contract_category(result: &MslModelResult) -> &'static str {
    let name = result.model_name.to_ascii_lowercase();
    let error_code = result
        .error_code
        .as_deref()
        .unwrap_or_default()
        .to_ascii_lowercase();
    let text = result
        .error
        .as_deref()
        .unwrap_or_default()
        .to_ascii_lowercase();
    if name.contains("array")
        || name.contains("matrix")
        || name.contains("vector")
        || error_code.contains("array")
        || text.contains("array")
    {
        return "ARR";
    }
    if name.contains("connect")
        || name.contains("bus")
        || name.contains("fluid")
        || name.contains("electrical")
        || name.contains("mechanics")
        || error_code.contains("connector")
        || text.contains("connect")
    {
        return "CONN_STRM";
    }
    if name.contains("function")
        || name.contains("external")
        || name.contains("table")
        || text.contains("function")
    {
        return "FUNC";
    }
    if name.contains("initial")
        || name.contains("event")
        || name.contains("when")
        || name.contains("reinit")
        || text.contains("initial")
        || text.contains("event")
    {
        return "EQN_ALG_SIM";
    }
    if name.contains("clock") || name.contains("stategraph") || name.contains("statemachine") {
        return "CLK_SM";
    }
    if name.contains("type")
        || name.contains("record")
        || name.contains("enum")
        || text.contains("record")
    {
        return "DECL_TYPE";
    }
    if name.contains("package") || name.contains("import") || text.contains("import") {
        return "PKG";
    }
    "OTHER"
}

pub(super) fn build_mls_contract_coverage(
    summary: &MslSummary,
) -> BTreeMap<String, MlsContractCategoryCoverage> {
    let mut categories = BTreeMap::new();
    for result in &summary.model_results {
        let entry = categories
            .entry(mls_contract_category(result).to_string())
            .or_insert_with(MlsContractCategoryCoverage::default);
        entry.models += 1;
        *entry
            .phase_counts
            .entry(result.phase_reached.clone())
            .or_default() += 1;
        if matches!(result.phase_reached.as_str(), "ToDae" | "Success") {
            entry.compiled += 1;
        }
        if result.ir_solve_file.is_some() || result.ir_solve_seconds.is_some() {
            entry.solve_ir += 1;
        }
        if result.is_balanced == Some(true) {
            entry.balanced += 1;
        }
        if result.sim_status.as_deref() == Some("sim_ok") {
            entry.sim_ok += 1;
        }
        // Compile, solve and sim stages all contribute their stable SPEC_0008
        // code: a model that compiles but fails to lower or to integrate is
        // still a coded defect and must be visible in the coverage table.
        for error_code in [
            result.error_code.as_deref(),
            result.ir_solve_error_code.as_deref(),
            result.sim_error_code.as_deref(),
        ]
        .into_iter()
        .flatten()
        {
            *entry
                .error_code_counts
                .entry(error_code.to_string())
                .or_default() += 1;
        }
    }
    categories
}

fn build_mls_contract_coverage_report(summary: &MslSummary) -> MlsContractCoverageReport {
    let coverage = build_mls_contract_coverage(summary);
    let rows = coverage
        .into_iter()
        .map(|(category, coverage)| MlsContractCoverageRow {
            category,
            models: coverage.models,
            compiled: coverage.compiled,
            solve_ir: coverage.solve_ir,
            balanced: coverage.balanced,
            sim_ok: coverage.sim_ok,
            phase_counts: coverage.phase_counts,
            error_code_counts: coverage.error_code_counts,
        })
        .collect::<Vec<_>>();
    MlsContractCoverageReport {
        git_commit: summary.git_commit.clone(),
        msl_version: summary.msl_version.clone(),
        selection_kind: msl_target_scope().as_str().to_string(),
        model_count: summary.model_results.len(),
        rows,
    }
}

fn format_mls_contract_coverage_terminal_table(report: &MlsContractCoverageReport) -> String {
    let mut table = String::new();
    table.push_str(&format!(
        "{:<14} {:>4} {:>7} {:>8} {:>7} {:>9}  {:<24} {}\n",
        "MLS Category", "n", "Flat", "Solve IR", "Balance", "Simulated", "Phases", "Errors"
    ));
    table.push_str(&format!(
        "{:-<14} {:-<4} {:-<7} {:-<8} {:-<7} {:-<9}  {:-<24} {:-<1}\n",
        "", "", "", "", "", "", "", ""
    ));
    for row in &report.rows {
        table.push_str(&format!(
            "{:<14} {:>4} {:>7} {:>8} {:>7} {:>9}  {:<24} {}\n",
            row.category,
            row.models,
            percent_cell(row.compiled, row.models),
            percent_cell(row.solve_ir, row.models),
            percent_cell(row.balanced, row.models),
            percent_cell(row.sim_ok, row.models),
            count_map_cell(&row.phase_counts),
            count_map_cell(&row.error_code_counts)
        ));
    }
    table
}

fn write_mls_contract_coverage_report(
    results_dir: &Path,
    report: &MlsContractCoverageReport,
) -> io::Result<()> {
    let json = serde_json::to_string_pretty(report)?;
    let mut json_file = File::create(results_dir.join("mls_contract_coverage.json"))?;
    json_file.write_all(json.as_bytes())?;

    let markdown = format_mls_contract_coverage_markdown(report);
    let mut markdown_file = File::create(results_dir.join("mls_contract_coverage.md"))?;
    markdown_file.write_all(markdown.as_bytes())?;

    let terminal_table = format_mls_contract_coverage_terminal_table(report);
    let mut text_file = File::create(results_dir.join("mls_contract_coverage.txt"))?;
    text_file.write_all(terminal_table.as_bytes())?;

    println!("\n=== MLS Contract Coverage ===");
    print!("{terminal_table}");
    Ok(())
}

fn finite_nonnegative_seconds(seconds: Option<f64>) -> Option<f64> {
    seconds.filter(|value| value.is_finite() && *value >= 0.0)
}

fn avg_seconds(total_seconds: f64, count: usize) -> Option<f64> {
    (count > 0).then_some(total_seconds / count as f64)
}

fn pass_rate_row(
    package: String,
    counts: MslPackagePassRateCounts,
    parse_avg_seconds: Option<f64>,
) -> MslPackagePassRateRow {
    MslPackagePassRateRow {
        too_slow: counts.too_slow,
        package,
        n: counts.n,
        parse_passed: counts.parse_passed,
        flatten_passed: counts.flatten_passed,
        dae_passed: counts.dae_passed,
        solve_passed: counts.solve_passed,
        ic_passed: counts.ic_passed,
        sim_passed: counts.sim_passed,
        simulated_passed: counts.simulated_passed,
        parse_percent: rounded_percent(counts.parse_passed, counts.n),
        flatten_percent: rounded_percent(counts.flatten_passed, counts.n),
        dae_percent: rounded_percent(counts.dae_passed, counts.n),
        solve_percent: rounded_percent(counts.solve_passed, counts.n),
        ic_percent: rounded_percent(counts.ic_passed, counts.n),
        sim_percent: rounded_percent(counts.sim_passed, counts.n),
        simulated_percent: rounded_percent(counts.simulated_passed, counts.n),
        parse_avg_seconds,
        flatten_avg_seconds: avg_seconds(counts.flatten_seconds, counts.flatten_timed),
        dae_avg_seconds: avg_seconds(counts.dae_seconds, counts.dae_timed),
        solve_avg_seconds: avg_seconds(counts.solve_seconds, counts.solve_timed),
        ic_avg_seconds: avg_seconds(counts.ic_seconds, counts.ic_timed),
        sim_avg_seconds: avg_seconds(counts.sim_seconds, counts.sim_timed),
    }
}

fn build_msl_package_pass_rate_report(summary: &MslSummary) -> MslPackagePassRateReport {
    build_msl_package_pass_rate_report_with_parity(summary, None)
}

fn build_msl_package_pass_rate_report_with_trace_payload(
    summary: &MslSummary,
    payload: &serde_json::Value,
) -> io::Result<MslPackagePassRateReport> {
    let parity = pass_rate_parity_from_trace_payload(payload)?;
    Ok(build_msl_package_pass_rate_report_with_parity(
        summary,
        Some(&parity),
    ))
}

/// Package percentages all describe the same selected examples. A compile-only
/// report has no simulation selection and describes the compiler census.
fn package_results(summary: &MslSummary) -> impl Iterator<Item = &MslModelResult> {
    let targets = summary.sim_target_models.iter().collect::<HashSet<_>>();
    summary
        .model_results
        .iter()
        .filter(move |result| targets.is_empty() || targets.contains(&result.model_name))
}

fn build_msl_package_pass_rate_report_with_parity(
    summary: &MslSummary,
    parity: Option<&MslPackagePassRateParity>,
) -> MslPackagePassRateReport {
    let mut by_package = BTreeMap::<String, MslPackagePassRateCounts>::new();
    let mut overall_counts = MslPackagePassRateCounts::default();
    for result in package_results(summary) {
        let Some(package_name) = root_msl_package_name(&result.model_name) else {
            continue;
        };
        let counts = by_package.entry(package_name).or_default();
        add_result_to_pass_rate_counts(counts, result, parity);
        add_result_to_pass_rate_counts(&mut overall_counts, result, parity);
    }

    let parse_avg_seconds = avg_seconds(summary.timings.parse_seconds, overall_counts.n);
    let rows = by_package
        .into_iter()
        .map(|(package, counts)| pass_rate_row(package, counts, parse_avg_seconds))
        .collect::<Vec<_>>();
    let overall = pass_rate_row("Overall".to_string(), overall_counts, parse_avg_seconds);

    MslPackagePassRateReport {
        git_commit: summary.git_commit.clone(),
        msl_version: summary.msl_version.clone(),
        selection_kind: msl_target_scope().as_str().to_string(),
        selection_pattern: ROOT_MSL_EXAMPLE_SELECTION_PATTERN.to_string(),
        model_count: overall.n,
        parity_measured: parity.is_some(),
        rows,
        overall,
    }
}

/// Every model metric in a trace comparison's `models` that reads back.
///
/// A metric that does not (a value its writer could not represent, written as
/// `null`) leaves that one model unmeasured, with a warning naming it, instead
/// of stopping every report built from the comparison.
fn readable_trace_metrics(
    models: &serde_json::Map<String, serde_json::Value>,
) -> Vec<ModelDeviationMetric> {
    models
        .iter()
        .filter_map(|(model_name, model_payload)| {
            match serde_json::from_value::<ModelDeviationMetric>(model_payload.clone()) {
                Ok(mut metric) => {
                    if metric.model_name.is_empty() {
                        metric.model_name.clone_from(model_name);
                    }
                    Some(metric)
                }
                Err(error) => {
                    eprintln!(
                        "warning: trace metric for {model_name} does not read back ({error}); \
                         the model is reported as unmeasured"
                    );
                    None
                }
            }
        })
        .collect()
}

fn pass_rate_parity_from_trace_payload(
    payload: &serde_json::Value,
) -> io::Result<MslPackagePassRateParity> {
    let models = payload
        .get("models")
        .and_then(serde_json::Value::as_object)
        .ok_or_else(|| {
            io::Error::other("trace comparison JSON is missing object field 'models'")
        })?;
    let mut parity = MslPackagePassRateParity::default();
    for metric in readable_trace_metrics(models) {
        parity.models.insert(
            metric.model_name.clone(),
            MslPackagePassRateParityModel {
                ic_matches: (metric.initial_condition.channels_compared > 0)
                    .then_some(metric.initial_condition.deviation_count == 0),
                sim_matches: trace_metric_has_data(&metric)
                    .then(|| trace_metric_matches_omc(&metric)),
            },
        );
    }
    Ok(parity)
}

fn trace_metric_matches_omc(metric: &ModelDeviationMetric) -> bool {
    matches!(
        classify_trace_metric_channel_distribution(
            metric,
            MODEL_HIGH_MIN_HIGH_CHANNEL_SHARE,
            MODEL_HIGH_MAX_DEVIATION_CHANNEL_SHARE,
            MODEL_MINOR_MIN_HIGH_PLUS_MINOR_CHANNEL_SHARE,
            MODEL_MINOR_MAX_DEVIATION_CHANNEL_SHARE,
        ),
        AgreementBand::HighAgreement
    )
}

fn trace_metric_has_data(metric: &ModelDeviationMetric) -> bool {
    metric.compared_variables > 0 && metric.samples_compared > 0
}

fn add_result_to_pass_rate_counts(
    counts: &mut MslPackagePassRateCounts,
    result: &MslModelResult,
    parity: Option<&MslPackagePassRateParity>,
) {
    counts.n += 1;
    counts.parse_passed += 1;
    if result.sim_status.as_deref() == Some("sim_timeout") {
        counts.too_slow += 1;
    }
    let parity_model = parity.and_then(|parity| parity.models.get(&result.model_name));
    let ic_passed = parity_model
        .and_then(|model| model.ic_matches)
        .unwrap_or_else(|| result_solved_initial_conditions(result));
    let sim_passed = sim_passed_with_trace_parity(result, parity_model, parity);
    let simulated = result_simulated_successfully(result);
    if result_reached_flatten_output(result) {
        counts.flatten_passed += 1;
    }
    if result_reached_dae_output(result) {
        counts.dae_passed += 1;
    }
    if result_reached_solve_output(result) {
        counts.solve_passed += 1;
    }
    if ic_passed {
        counts.ic_passed += 1;
    }
    if sim_passed {
        counts.sim_passed += 1;
    }
    if simulated {
        counts.simulated_passed += 1;
    }
    if let Some(seconds) = stage_time_or_timeout(
        result_reached_flatten_output(result),
        result.flatten_seconds,
        result,
        rumoca_worker::WorkerProgressPhase::Flatten,
    ) {
        counts.flatten_seconds += seconds;
        counts.flatten_timed += 1;
    }
    if let Some(seconds) = stage_time_or_timeout(
        result_reached_dae_output(result),
        result.dae_seconds,
        result,
        rumoca_worker::WorkerProgressPhase::ToDae,
    ) {
        counts.dae_seconds += seconds;
        counts.dae_timed += 1;
    }
    if let Some(seconds) = stage_time_or_timeout(
        result_reached_solve_output(result),
        result.ir_solve_seconds,
        result,
        rumoca_worker::WorkerProgressPhase::Solve,
    ) {
        counts.solve_seconds += seconds;
        counts.solve_timed += 1;
    }
    if let Some(seconds) = stage_time_or_timeout(
        ic_passed,
        result.ic_seconds,
        result,
        rumoca_worker::WorkerProgressPhase::IC,
    ) {
        counts.ic_seconds += seconds;
        counts.ic_timed += 1;
    }
    if let Some(seconds) = stage_time_or_timeout(
        simulated,
        result.sim_wall_seconds,
        result,
        rumoca_worker::WorkerProgressPhase::Sim,
    ) {
        counts.sim_seconds += seconds;
        counts.sim_timed += 1;
    }
}

fn sim_passed_with_trace_parity(
    result: &MslModelResult,
    parity_model: Option<&MslPackagePassRateParityModel>,
    parity: Option<&MslPackagePassRateParity>,
) -> bool {
    if let Some(sim_matches) = parity_model.and_then(|model| model.sim_matches) {
        return sim_matches;
    }
    let Some(_parity) = parity else {
        return result_simulated_successfully(result);
    };
    false
}

fn stage_time_or_timeout(
    completed: bool,
    seconds: Option<f64>,
    result: &MslModelResult,
    phase: rumoca_worker::WorkerProgressPhase,
) -> Option<f64> {
    if completed && let Some(seconds) = finite_nonnegative_seconds(seconds) {
        return Some(seconds);
    }
    if result.timeout_phase == Some(phase) {
        return finite_nonnegative_seconds(result.timeout_seconds);
    }
    None
}

fn write_msl_package_pass_rate_report(
    results_dir: &Path,
    report: &MslPackagePassRateReport,
    print_table: bool,
) -> io::Result<()> {
    let json = serde_json::to_string_pretty(report)?;
    let mut json_file = File::create(results_dir.join("msl_package_pass_rates.json"))?;
    json_file.write_all(json.as_bytes())?;

    let markdown = format_msl_package_pass_rate_markdown(report);
    let mut markdown_file = File::create(results_dir.join("msl_package_pass_rates.md"))?;
    markdown_file.write_all(markdown.as_bytes())?;

    let terminal_table = format_msl_package_pass_rate_terminal_table(report);
    let mut text_file = File::create(results_dir.join("msl_package_pass_rates.txt"))?;
    text_file.write_all(terminal_table.as_bytes())?;

    let compact_table = format_msl_package_pass_rate_compact_table(report);
    let mut compact_file = File::create(results_dir.join("msl_package_pass_rates_compact.txt"))?;
    compact_file.write_all(compact_table.as_bytes())?;

    if print_table {
        println!("\n=== MSL Package Pass Rates ===");
        print!("{terminal_table}");
    }
    Ok(())
}

fn build_msl_package_trace_accuracy_report(
    summary: &MslSummary,
    payload: &serde_json::Value,
) -> io::Result<MslPackageTraceAccuracyReport> {
    let mut by_package = BTreeMap::<String, MslPackageTraceAccuracyCounts>::new();
    let mut overall_counts = MslPackageTraceAccuracyCounts::default();
    seed_trace_accuracy_denominators(summary, &mut by_package, &mut overall_counts);
    let models = payload
        .get("models")
        .and_then(serde_json::Value::as_object)
        .ok_or_else(|| {
            io::Error::other("trace comparison JSON is missing object field 'models'")
        })?;

    for metric in readable_trace_metrics(models) {
        let Some(package_name) = root_msl_package_name(&metric.model_name) else {
            continue;
        };
        let counts = by_package.entry(package_name).or_default();
        add_trace_metric_to_counts(counts, &metric);
        add_trace_metric_to_counts(&mut overall_counts, &metric);
    }

    let rows = by_package
        .into_iter()
        .map(|(package, counts)| trace_accuracy_row(package, counts))
        .collect::<Vec<_>>();
    let overall = trace_accuracy_row("Overall".to_string(), overall_counts);

    Ok(MslPackageTraceAccuracyReport {
        selection_pattern: ROOT_MSL_EXAMPLE_SELECTION_PATTERN.to_string(),
        model_count: overall.n,
        rows,
        overall,
    })
}

fn seed_trace_accuracy_denominators(
    summary: &MslSummary,
    by_package: &mut BTreeMap<String, MslPackageTraceAccuracyCounts>,
    overall_counts: &mut MslPackageTraceAccuracyCounts,
) {
    for result in package_results(summary) {
        let Some(package_name) = root_msl_package_name(&result.model_name) else {
            continue;
        };
        by_package.entry(package_name).or_default().n += 1;
        overall_counts.n += 1;
    }
}

fn add_trace_metric_to_counts(
    counts: &mut MslPackageTraceAccuracyCounts,
    metric: &ModelDeviationMetric,
) {
    counts.compared += 1;
    counts.compared_channels += metric.compared_variables;
    counts.bad_channels += metric.channel_deviation_count;
    counts.severe_channels += metric.channel_severe_count;
    if metric.channel_severe_count == 0 {
        counts.no_severe_models += 1;
    }
    match classify_trace_metric_channel_distribution(
        metric,
        MODEL_HIGH_MIN_HIGH_CHANNEL_SHARE,
        MODEL_HIGH_MAX_DEVIATION_CHANNEL_SHARE,
        MODEL_MINOR_MIN_HIGH_PLUS_MINOR_CHANNEL_SHARE,
        MODEL_MINOR_MAX_DEVIATION_CHANNEL_SHARE,
    ) {
        AgreementBand::HighAgreement => counts.high_agreement += 1,
        AgreementBand::MinorAgreement => counts.near_agreement += 1,
        AgreementBand::Deviation => counts.deviation += 1,
    }
}

fn trace_accuracy_row(
    package: String,
    counts: MslPackageTraceAccuracyCounts,
) -> MslPackageTraceAccuracyRow {
    let acceptable_agreement = counts.high_agreement + counts.near_agreement;
    let channel_ok = counts.compared_channels.saturating_sub(counts.bad_channels);
    MslPackageTraceAccuracyRow {
        package,
        n: counts.n,
        compared: counts.compared,
        high_agreement: counts.high_agreement,
        near_agreement: counts.near_agreement,
        acceptable_agreement,
        deviation: counts.deviation,
        no_severe_models: counts.no_severe_models,
        bad_channels: counts.bad_channels,
        severe_channels: counts.severe_channels,
        compared_percent: rounded_percent(counts.compared, counts.n),
        high_percent: rounded_percent(counts.high_agreement, counts.n),
        near_percent: rounded_percent(counts.near_agreement, counts.n),
        trace_percent: rounded_percent(acceptable_agreement, counts.n),
        deviation_percent: rounded_percent(counts.deviation, counts.n),
        channel_ok_percent: rounded_percent(channel_ok, counts.compared_channels),
        no_severe_percent: rounded_percent(counts.no_severe_models, counts.n),
    }
}

pub(super) fn write_msl_package_trace_accuracy_report(summary: &MslSummary) -> io::Result<bool> {
    let results_dir = msl_results_dir();
    let trace_file = results_dir.join("sim_trace_comparison.json");
    if !trace_file.is_file() {
        println!(
            "MSL package trace accuracy: skipped; {} does not exist.",
            trace_file.display()
        );
        return Ok(false);
    }
    let payload = serde_json::from_slice::<serde_json::Value>(&fs::read(&trace_file)?)
        .map_err(|error| io::Error::other(format!("failed to parse trace comparison: {error}")))?;
    let report = build_msl_package_trace_accuracy_report(summary, &payload)?;
    let json = serde_json::to_string_pretty(&report)?;
    let mut json_file = File::create(results_dir.join("msl_package_trace_accuracy.json"))?;
    json_file.write_all(json.as_bytes())?;
    let markdown = format_msl_package_trace_accuracy_markdown(&report);
    let mut markdown_file = File::create(results_dir.join("msl_package_trace_accuracy.md"))?;
    markdown_file.write_all(markdown.as_bytes())?;

    println!("\n=== MSL Package Trace Accuracy vs OMC ===");
    print!("{markdown}");

    let pass_rate_report =
        build_msl_package_pass_rate_report_with_trace_payload(summary, &payload)?;
    write_msl_package_pass_rate_report(&results_dir, &pass_rate_report, true)?;
    Ok(true)
}

fn write_target_lists(results_dir: &Path, summary: &MslSummary) -> io::Result<()> {
    let lookup = compile_target_lookup(summary);
    let standalone = standalone::select(
        &summary.msl_version,
        summary
            .model_results
            .iter()
            .map(|result| result.model_name.as_str()),
        &summary.partial_model_names,
    )?;
    standalone.validate_targets(
        &summary.sim_target_models,
        !should_skip_msl_quality_gate() && !summary.sim_target_models.is_empty(),
    )?;
    let write = |file, selection, names: &[String], lanes, exclusions| {
        let list = MslTargetModelList {
            git_commit: &summary.git_commit,
            msl_version: &summary.msl_version,
            selection_kind: selection,
            model_count: names.len(),
            model_names: names,
            records: build_target_records(names, lanes, &lookup),
            standalone_exclusions: exclusions,
        };
        write_target_model_list(results_dir, file, &list)
    };
    write(
        "msl_compile_targets.json",
        "all_models_except_nonsim",
        &collect_compile_target_models(summary),
        msl_stage_parallelism().max(1),
        BTreeMap::new(),
    )?;
    write(
        GENERATED_SIM_TARGETS_FILE_REL,
        "standalone_examples",
        &summary.sim_target_models,
        simulation_parallelism().max(1),
        standalone.exclusions,
    )
}

/// Write MSL test results to a JSON file.
pub(super) fn write_msl_results(summary: &MslSummary) -> io::Result<()> {
    let results_dir = msl_results_dir();
    fs::create_dir_all(&results_dir)?;

    let json = serde_json::to_string_pretty(summary)?;
    let mut file = File::create(results_dir.join("msl_results.json"))?;
    file.write_all(json.as_bytes())?;
    write_target_lists(&results_dir, summary)?;
    let package_report = build_msl_package_pass_rate_report(summary);
    write_msl_package_pass_rate_report(&results_dir, &package_report, summary.sim_attempted == 0)?;
    let contract_report = build_mls_contract_coverage_report(summary);
    write_mls_contract_coverage_report(&results_dir, &contract_report)?;

    println!("\nResults written to {:?}", results_dir);
    Ok(())
}

pub(super) fn print_msl_balance_summary(summary: &MslSummary) {
    println!("\n=== MSL Test Summary ===");
    println!("MSL Version: {}", summary.msl_version);
    println!("Total .mo files: {}", summary.total_mo_files);
    println!();

    // Print class type breakdown
    if !summary.class_type_counts.is_empty() {
        let total_classes: usize = summary.class_type_counts.values().sum();
        println!("Class Types in MSL ({} total):", total_classes);
        let mut sorted: Vec<_> = summary.class_type_counts.iter().collect();
        sorted.sort_by_key(|(_, count)| std::cmp::Reverse(**count));
        for (class_type, count) in &sorted {
            println!("  - {}: {}", class_type, count);
        }
    }
    println!("Simulatable (model+block+class): {}", summary.total_models);
    println!();

    println!("Compilation:");
    println!("  - Resolve failed: {}", summary.resolve_failed);
    println!("  - Needs inner: {} (not failures)", summary.needs_inner);
    println!("  - Instantiate failed: {}", summary.instantiate_failed);
    println!("  - Typecheck failed: {}", summary.typecheck_failed);
    println!("  - Flatten failed: {}", summary.flatten_failed);
    println!("  - ToDae failed: {}", summary.todae_failed);
    println!("  - Non-simulatable: {}", summary.non_sim_models);
    println!("  - Successfully compiled: {}", summary.compiled_models);
    println!();
    println!("Balance Results:");
    println!("  - Balanced: {}", summary.balanced_models);
    println!("  - Unbalanced: {}", summary.unbalanced_models);
    println!(
        "  - Partial (intentionally incomplete): {}",
        summary.partial_models
    );
    println!("Initialization Balance:");
    println!(
        "  - Initial balance OK: {}",
        summary.initial_balanced_models
    );
    println!(
        "  - Initial balance deficit: {}",
        summary.initial_unbalanced_models
    );

    // Only successfully compiled non-partial models enter either balance bucket.
    // Source-declared partials that fail before DAE remain visible in the
    // separate cohort roster and therefore must not be subtracted here.
    let simulatable_models = summary.balanced_models + summary.unbalanced_models;
    if simulatable_models > 0 {
        let balance_rate = (summary.balanced_models as f64 / simulatable_models as f64) * 100.0;
        println!(
            "  - Balance rate: {:.1}% (of {} simulatable models)",
            balance_rate, simulatable_models
        );
        let initial_balance_rate =
            (summary.initial_balanced_models as f64 / simulatable_models as f64) * 100.0;
        println!(
            "  - Initial balance rate: {:.1}% (of {} simulatable models)",
            initial_balance_rate, simulatable_models
        );
    }
    println!();
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn standalone_list_and_records_cover_exactly_the_parity_targets() {
        let dir = tempfile::tempdir().unwrap();
        let mut summary = empty_summary(0, 0);
        summary.msl_version = "v4.1.0".into();
        let component = "Modelica.Media.Examples.TwoPhaseWater.BaseProperties";
        let example = "Modelica.Media.Examples.TwoPhaseWater.TestTwoPhaseStates";
        summary.partial_model_names.insert("Partial".into());
        summary.model_results = ["Partial", example, component, "Failed"]
            .map(|name| model_result(name, "Success", None))
            .to_vec();
        summary.sim_target_models = vec![example.into(), "Failed".into()];
        write_target_lists(dir.path(), &summary).unwrap();
        let path = dir.path().join(GENERATED_SIM_TARGETS_FILE_REL);
        assert_eq!(load_target_model_names(&path).unwrap(), [example, "Failed"]);
        let standalone: serde_json::Value =
            serde_json::from_slice(&fs::read(path).unwrap()).unwrap();
        assert_eq!(
            standalone["standalone_exclusions"][component]["example"],
            example
        );
        assert_eq!(
            standalone["standalone_exclusions"]["Partial"]["reason"],
            "partial"
        );
        assert_eq!(standalone["model_count"], 2);
        let records = standalone["records"].as_array().unwrap();
        assert_eq!(records.len(), 2);
        assert_eq!(records[0]["model_name"], example);
        assert_eq!(records[1]["model_name"], "Failed");
        assert_eq!(records[1]["scheduled_index"], 1);
    }

    #[test]
    fn standalone_package_rates_keep_failures_and_exclude_compiler_only_rows() {
        let mut summary = empty_summary(0, 0);
        let example = "Modelica.Media.Examples.TwoPhaseWater.TestTwoPhaseStates";
        let component = "Modelica.Media.Examples.TwoPhaseWater.BaseProperties";
        let failed = "Modelica.Media.Examples.Failed";
        summary.model_results = vec![
            model_result(component, "Success", None),
            model_result(example, "Success", Some("sim_ok")),
            model_result(failed, "Flatten", None),
        ];
        summary.sim_target_models = vec![example.into(), failed.into()];
        let pass = build_msl_package_pass_rate_report(&summary);
        let traces =
            build_msl_package_trace_accuracy_report(&summary, &serde_json::json!({"models": {}}))
                .unwrap();
        assert_eq!(pass.overall.n, 2);
        assert_eq!(pass.overall.simulated_passed, 1);
        assert_eq!(traces.overall.n, pass.overall.n);
        assert_eq!(build_mls_contract_coverage_report(&summary).model_count, 3);
    }

    fn summary_with_artifact_maps(reverse: bool) -> MslSummary {
        let mut summary = empty_summary(0, 0);
        summary.git_commit = "deterministic-test".to_string();
        let entries = if reverse {
            [("zeta".to_string(), 2), ("alpha".to_string(), 1)]
        } else {
            [("alpha".to_string(), 1), ("zeta".to_string(), 2)]
        };
        summary.class_type_counts = entries.clone().into_iter().collect();
        summary.failures_by_phase = entries
            .clone()
            .into_iter()
            .map(|(key, value)| (key, vec![value.to_string()]))
            .collect();
        summary.error_categories = entries
            .clone()
            .into_iter()
            .map(|(key, value)| (key.clone(), vec![(key, value.to_string())]))
            .collect();
        summary.error_code_counts = entries.clone().into_iter().collect();
        summary.unsupported_feature_counts = entries.clone().into_iter().collect();
        summary.undefined_vars = entries.clone().into_iter().collect();
        summary.balance_distribution = [(-1, 1), (2, 2)].into_iter().collect();

        let backend_entries = if reverse {
            [("z-backend", 2), ("a-backend", 1)]
        } else {
            [("a-backend", 1), ("z-backend", 2)]
        };
        summary.unsupported_feature_counts_by_backend = backend_entries
            .into_iter()
            .map(|(backend, value)| {
                let feature_entries = if reverse {
                    [
                        ("z-feature".to_string(), value),
                        ("a-feature".to_string(), 1),
                    ]
                } else {
                    [
                        ("a-feature".to_string(), 1),
                        ("z-feature".to_string(), value),
                    ]
                };
                (
                    backend.to_string(),
                    feature_entries.into_iter().collect::<BTreeMap<_, _>>(),
                )
            })
            .collect();
        summary
    }

    #[test]
    fn msl_summary_artifact_maps_serialize_deterministically() {
        let summary = summary_with_artifact_maps(false);
        let first = serde_json::to_vec_pretty(&summary).expect("serialize summary");
        let repeated = serde_json::to_vec_pretty(&summary).expect("repeat serialization");
        assert_eq!(
            first, repeated,
            "repeated serialization must be byte-identical"
        );

        let reverse = summary_with_artifact_maps(true);
        let reverse_bytes =
            serde_json::to_vec_pretty(&reverse).expect("serialize reverse insertion");
        assert_eq!(
            first, reverse_bytes,
            "map insertion order must not affect artifact bytes"
        );

        let compact = serde_json::to_string(&summary).expect("serialize compact summary");
        for expected in [
            r#""class_type_counts":{"alpha":1,"zeta":2}"#,
            r#""failures_by_phase":{"alpha":["1"],"zeta":["2"]}"#,
            r#""error_categories":{"alpha":[["alpha","1"]],"zeta":[["zeta","2"]]}"#,
            r#""error_code_counts":{"alpha":1,"zeta":2}"#,
            r#""unsupported_feature_counts":{"alpha":1,"zeta":2}"#,
            r#""undefined_vars":{"alpha":1,"zeta":2}"#,
            r#""balance_distribution":{"-1":1,"2":2}"#,
            r#""unsupported_feature_counts_by_backend":{"a-backend":{"a-feature":1,"z-feature":1},"z-backend":{"a-feature":1,"z-feature":2}}"#,
        ] {
            assert!(
                compact.contains(expected),
                "serialized artifact keys are not sorted: expected {expected} in {compact}"
            );
        }
    }

    fn model_result(name: &str, phase_reached: &str, sim_status: Option<&str>) -> MslModelResult {
        let mut result = phase_error_result(name.to_string(), phase_reached, None, None);
        result.sim_status = sim_status.map(str::to_string);
        if phase_reached == "Success" && result.sim_status.is_some() {
            result.ir_solve_file = Some("ir_solve/test.json".to_string());
            result.ic_status = Some("ic_ok".to_string());
        }
        result
    }

    #[test]
    fn package_name_groups_nested_msl_libraries() {
        assert_eq!(
            root_msl_package_name("Modelica.Electrical.Analog.Examples.HeatingRectifier"),
            Some("Electrical.Analog".to_string())
        );
        assert_eq!(
            root_msl_package_name(
                "Modelica.Mechanics.MultiBody.Examples.Elementary.DoublePendulum"
            ),
            Some("Mechanics.MultiBody".to_string())
        );
        assert_eq!(
            root_msl_package_name("Modelica.Blocks.Examples.Utilities.InternalHelper"),
            None
        );
    }

    #[test]
    fn package_pass_rate_report_counts_pipeline_stage_reachability() {
        let mut summary = empty_summary(0, 0);
        summary.model_results = vec![
            model_result(
                "Modelica.Blocks.Examples.BooleanNetwork1",
                "Success",
                Some("sim_ok"),
            ),
            model_result(
                "Modelica.Electrical.Analog.Examples.HeatingRectifier",
                "ToDae",
                None,
            ),
            model_result(
                "Modelica.Electrical.Analog.Examples.Rectifier",
                "Flatten",
                None,
            ),
            model_result(
                "Modelica.Mechanics.MultiBody.Examples.Elementary.DoublePendulum",
                "Success",
                Some("sim_solver_fail"),
            ),
            model_result(
                "Modelica.Blocks.Examples.Utilities.SupportModel",
                "Success",
                Some("sim_ok"),
            ),
            model_result(
                "ModelicaTest.Blocks.Routing.ShowRealPassThrough",
                "Success",
                None,
            ),
            MslModelResult {
                ic_status: Some("ic_ok".to_string()),
                sim_status: Some("sim_ok".to_string()),
                ..phase_error_result(
                    "Modelica.Blocks.Examples.InvalidDownstreamStatus".to_string(),
                    "Success",
                    None,
                    None,
                )
            },
        ];

        let report = build_msl_package_pass_rate_report(&summary);

        assert_eq!(report.model_count, 5);
        let electrical = report
            .rows
            .iter()
            .find(|row| row.package == "Electrical.Analog")
            .expect("Electrical.Analog row");
        assert_eq!(electrical.n, 2);
        assert_eq!(electrical.parse_passed, 2);
        assert_eq!(electrical.flatten_passed, 1);
        assert_eq!(electrical.dae_passed, 0);
        assert_eq!(electrical.solve_passed, 0);
        assert_eq!(electrical.sim_passed, 0);
        assert_eq!(electrical.flatten_percent, 50.0);

        assert_eq!(report.overall.n, 5);
        assert_eq!(report.overall.parse_percent, 100.0);
        assert_eq!(report.overall.flatten_percent, 80.0);
        assert_eq!(report.overall.dae_percent, 60.0);
        assert_eq!(report.overall.solve_percent, 40.0);
        assert_eq!(report.overall.ic_percent, 40.0);
        assert_eq!(report.overall.sim_percent, 20.0);

        let markdown = format_msl_package_pass_rate_markdown(&report);
        assert!(markdown.starts_with(
            "| MSL Package | n | Ast | Time | Flat | Time | Dae | Time | Solve | Time | IC | Time | Simulated | Time | High |\n"
        ));
        // Without an OMC comparison the High column is not measured.
        assert!(
            markdown.contains(
                "| Overall | 5 | 100% | 0.00s | 80% | - | 60% | - | 40% | - | 40% | - | 20% | - | - |"
            ),
            "{markdown}"
        );
        assert!(markdown.contains(
            "- `Simulated`: % of n whose simulation ran to completion: a completion count, never a parity rate"
        ));
        assert!(markdown.contains("`-` because no OMC comparison ran"));

        let terminal_table = format_msl_package_pass_rate_terminal_table(&report);
        assert!(terminal_table.contains("MSL Package"));
        assert!(terminal_table.contains("Time"));
        assert!(terminal_table.contains("Electrical.Analog"));
        assert!(terminal_table.contains("Overall"));
        assert!(terminal_table.contains(" |  Ast"));
        assert!(terminal_table.contains(" | Flat"));
        assert!(terminal_table.contains("Solve    Time"));
        assert!(!terminal_table.contains("| MSL Package |"));

        let compact_table = format_msl_package_pass_rate_compact_table(&report);
        assert!(compact_table.contains("MSL Package"));
        assert!(compact_table.contains("Ast"));
        assert!(compact_table.contains("Solve"));
        assert!(compact_table.contains("Electrical.Analog"));
        assert!(compact_table.contains("Overall"));
        assert!(!compact_table.contains("| MSL Package |"));
    }

    #[test]
    fn package_pass_rate_report_charges_timeout_to_active_stage() {
        let mut summary = empty_summary(0, 0);
        let mut result = phase_error_result(
            "Modelica.Math.Nonlinear.Examples.SolveTimeout".to_string(),
            "Success",
            None,
            None,
        );
        result.timeout_phase = Some(rumoca_worker::WorkerProgressPhase::Solve);
        result.timeout_seconds = Some(10.0);
        result.sim_status = Some("sim_timeout".to_string());
        summary.model_results = vec![result];

        let report = build_msl_package_pass_rate_report(&summary);

        assert_eq!(report.overall.dae_percent, 100.0);
        assert_eq!(report.overall.solve_percent, 0.0);
        assert_eq!(report.overall.solve_avg_seconds, Some(10.0));
        assert!(format_msl_package_pass_rate_terminal_table(&report).contains("0%  10.00s"));
    }

    #[test]
    fn mls_contract_coverage_report_renders_markdown_and_terminal_tables() {
        let mut summary = empty_summary(0, 0);
        let mut array_result = phase_error_result(
            "Modelica.Blocks.Examples.MatrixGain".to_string(),
            "Success",
            None,
            None,
        );
        array_result.is_balanced = Some(true);
        array_result.ir_solve_file = Some("MatrixGain.solve.json".to_string());
        array_result.sim_status = Some("sim_ok".to_string());
        let connector_result = phase_error_result(
            "Modelica.Electrical.Analog.Examples.ConnectorFailure".to_string(),
            "Flatten",
            Some("connect equation failed".to_string()),
            Some("ECONN001".to_string()),
        );
        summary.model_results = vec![array_result, connector_result];

        let report = build_mls_contract_coverage_report(&summary);

        assert_eq!(report.model_count, 2);
        let arr = report
            .rows
            .iter()
            .find(|row| row.category == "ARR")
            .expect("ARR row");
        assert_eq!(arr.models, 1);
        assert_eq!(arr.compiled, 1);
        assert_eq!(arr.solve_ir, 1);
        assert_eq!(arr.balanced, 1);
        assert_eq!(arr.sim_ok, 1);
        let conn = report
            .rows
            .iter()
            .find(|row| row.category == "CONN_STRM")
            .expect("CONN_STRM row");
        assert_eq!(conn.error_code_counts.get("ECONN001"), Some(&1));

        let markdown = format_mls_contract_coverage_markdown(&report);
        assert!(markdown.contains("| MLS Category | n | Flat | Solve IR | Balance | Simulated |"));
        assert!(markdown.contains("- `Flat`: % of n flattened without error"));
        assert!(markdown.contains("| ARR | 1 | 100% | 100% | 100% | 100% | Success:1 | - |"));
        assert!(
            markdown.contains("| CONN_STRM | 1 | 0% | 0% | 0% | 0% | Flatten:1 | ECONN001:1 |")
        );

        let terminal_table = format_mls_contract_coverage_terminal_table(&report);
        assert!(terminal_table.contains("MLS Category"));
        assert!(terminal_table.contains("CONN_STRM"));
        assert!(!terminal_table.contains("| MLS Category |"));
    }

    fn trace_metric_json(
        model_name: &str,
        high: usize,
        near: usize,
        deviation: usize,
        severe: usize,
    ) -> serde_json::Value {
        trace_metric_json_with_ic(model_name, high, near, deviation, severe, 0, 0)
    }

    fn trace_metric_json_with_ic(
        model_name: &str,
        high: usize,
        near: usize,
        deviation: usize,
        severe: usize,
        ic_channels: usize,
        ic_deviation: usize,
    ) -> serde_json::Value {
        serde_json::json!({
            "model_name": model_name,
            "compared_variables": high + near + deviation,
            "samples_compared": 10,
            "bounded_normalized_l1_score": 0.0,
            "mean_channel_bounded_normalized_l1": 0.0,
            "max_channel_bounded_normalized_l1": 0.0,
            "channel_high_count": high,
            "channel_minor_count": near,
            "channel_deviation_count": deviation,
            "channel_severe_count": severe,
            "initial_condition": {
                "channels_compared": ic_channels,
                "high_count": ic_channels.saturating_sub(ic_deviation),
                "minor_count": 0,
                "deviation_count": ic_deviation,
                "severe_count": 0,
                "high_percent": 0.0,
                "minor_percent": 0.0,
                "deviation_percent": 0.0,
                "severe_percent": 0.0,
                "violation_mass_total": 0.0,
                "violation_mass_mean_per_channel": 0.0,
                "mean_channel_bounded_normalized_error": 0.0,
                "max_channel_bounded_normalized_error": 0.0
            },
            "worst_variables": []
        })
    }

    #[test]
    fn package_pass_rate_report_uses_omc_parity_for_ic_and_sim() {
        let mut summary = empty_summary(0, 0);
        summary.model_results = vec![
            model_result(
                "Modelica.Blocks.Examples.TraceMatch",
                "Success",
                Some("sim_ok"),
            ),
            model_result(
                "Modelica.Blocks.Examples.TraceDeviation",
                "Success",
                Some("sim_ok"),
            ),
            model_result(
                "Modelica.Blocks.Examples.InitialDeviation",
                "Success",
                Some("sim_ok"),
            ),
            model_result(
                "Modelica.Blocks.Examples.NoInitialParity",
                "Success",
                Some("sim_ok"),
            ),
            model_result(
                "Modelica.Blocks.Examples.NoTraceParity",
                "Success",
                Some("sim_ok"),
            ),
        ];
        let payload = serde_json::json!({
            "models": {
                "Modelica.Blocks.Examples.TraceMatch":
                    trace_metric_json_with_ic("Modelica.Blocks.Examples.TraceMatch", 10, 0, 0, 0, 2, 0),
                "Modelica.Blocks.Examples.TraceDeviation":
                    trace_metric_json_with_ic("Modelica.Blocks.Examples.TraceDeviation", 0, 0, 10, 0, 2, 0),
                "Modelica.Blocks.Examples.InitialDeviation":
                    trace_metric_json_with_ic("Modelica.Blocks.Examples.InitialDeviation", 10, 0, 0, 0, 2, 1),
                "Modelica.Blocks.Examples.NoInitialParity":
                    trace_metric_json("Modelica.Blocks.Examples.NoInitialParity", 10, 0, 0, 0)
            }
        });

        let report = build_msl_package_pass_rate_report_with_trace_payload(&summary, &payload)
            .expect("pass report with trace parity");

        assert_eq!(report.overall.n, 5);
        assert_eq!(report.overall.ic_passed, 4);
        assert_eq!(report.overall.sim_passed, 3);
        assert_eq!(report.overall.ic_percent, 80.0);
        assert_eq!(report.overall.sim_percent, 60.0);
        // Completed simulations are counted apart from strict-high parity, and
        // the table shows both under names that cannot be confused.
        assert_eq!(report.overall.simulated_passed, 5);
        assert!(report.parity_measured);
        let markdown = format_msl_package_pass_rate_markdown(&report);
        assert!(
            markdown.contains("| Overall | 5 | 100% | 0.00s | 100% | - | 100% | - | 100% | - | 80% | - | 100% | - | 60% |"),
            "{markdown}"
        );
        assert!(!markdown.contains("`-` because no OMC comparison ran"));
        assert!(!markdown.contains("| Sim |"));
    }

    #[test]
    fn package_pass_rate_report_rejects_sim_ok_without_a_comparable_trace() {
        let mut summary = empty_summary(0, 0);
        summary.model_results = vec![model_result(
            "Modelica.Media.Examples.SolveOneNonlinearEquation.Inverse_sine",
            "Success",
            Some("sim_ok"),
        )];
        // A solver return without comparable evidence is raw execution only. It
        // must fail closed instead of being counted as supported simulation.
        let payload = serde_json::json!({
            "models": {},
            "skipped": {
                "Modelica.Media.Examples.SolveOneNonlinearEquation.Inverse_sine": {
                    "kind": "no_comparable_samples",
                    "detail": "trace compare failed: trace has no comparable variable samples"
                }
            }
        });

        let report = build_msl_package_pass_rate_report_with_trace_payload(&summary, &payload)
            .expect("pass report with trace skip");

        assert_eq!(report.overall.n, 1);
        assert_eq!(report.overall.sim_passed, 0);
        assert_eq!(report.overall.sim_percent, 0.0);
    }

    #[test]
    fn package_pass_rate_report_requires_strict_high_not_near() {
        let mut summary = empty_summary(0, 0);
        summary.model_results = vec![model_result(
            "Modelica.Blocks.Examples.NearTrace",
            "Success",
            Some("sim_ok"),
        )];
        let payload = serde_json::json!({
            "models": {
                "Modelica.Blocks.Examples.NearTrace":
                    trace_metric_json("Modelica.Blocks.Examples.NearTrace", 0, 3, 0, 0)
            }
        });

        let report = build_msl_package_pass_rate_report_with_trace_payload(&summary, &payload)
            .expect("pass report with near trace");

        assert_eq!(report.overall.sim_passed, 0);
        assert_eq!(report.overall.sim_percent, 0.0);
    }

    /// Every other recorded skip is a comparator defect or a policy decision, and
    /// neither excuses a `sim_ok` model from having no band behind it. Matching
    /// on the typed kind is what keeps this from widening the day a comparator
    /// error message is rephrased.
    #[test]
    fn package_pass_rate_report_does_not_accept_sim_ok_for_a_comparator_defect() {
        let mut summary = empty_summary(0, 0);
        summary.model_results = vec![model_result(
            "Modelica.Media.Examples.SolveOneNonlinearEquation.Inverse_sine",
            "Success",
            Some("sim_ok"),
        )];
        let payload = serde_json::json!({
            "models": {},
            "skipped": {
                "Modelica.Media.Examples.SolveOneNonlinearEquation.Inverse_sine": {
                    "kind": "comparator_failed",
                    "detail": "trace compare failed: trace has no valid time samples"
                }
            }
        });

        let report = build_msl_package_pass_rate_report_with_trace_payload(&summary, &payload)
            .expect("pass report with a comparator defect");

        assert_eq!(report.overall.n, 1);
        assert_eq!(
            report.overall.sim_passed, 0,
            "a comparator defect must not be read as a passing simulation"
        );
    }

    #[test]
    fn package_trace_accuracy_report_groups_by_same_msl_subpackages() {
        let mut summary = empty_summary(0, 0);
        summary.model_results = vec![
            model_result(
                "Modelica.Electrical.Analog.Examples.AD_DA_conversion",
                "Success",
                Some("sim_ok"),
            ),
            model_result(
                "Modelica.Electrical.Analog.Examples.ChuaCircuit",
                "Success",
                Some("sim_ok"),
            ),
            model_result(
                "Modelica.Electrical.Analog.Examples.HeatingRectifier",
                "Success",
                Some("sim_solver_fail"),
            ),
            model_result(
                "Modelica.Electrical.Digital.Examples.Counter",
                "Success",
                Some("sim_ok"),
            ),
            model_result(
                "Modelica.Blocks.Examples.Utilities.SupportModel",
                "Success",
                Some("sim_ok"),
            ),
        ];
        let payload = serde_json::json!({
            "models": {
                "Modelica.Electrical.Analog.Examples.AD_DA_conversion":
                    trace_metric_json("Modelica.Electrical.Analog.Examples.AD_DA_conversion", 10, 0, 0, 0),
                "Modelica.Electrical.Analog.Examples.ChuaCircuit":
                    trace_metric_json("Modelica.Electrical.Analog.Examples.ChuaCircuit", 7, 3, 0, 0),
                "Modelica.Electrical.Digital.Examples.Counter":
                    trace_metric_json("Modelica.Electrical.Digital.Examples.Counter", 8, 0, 2, 1),
                "Modelica.Blocks.Examples.Utilities.SupportModel":
                    trace_metric_json("Modelica.Blocks.Examples.Utilities.SupportModel", 10, 0, 0, 0)
            }
        });

        let report = build_msl_package_trace_accuracy_report(&summary, &payload)
            .expect("trace accuracy report");

        assert_eq!(report.model_count, 4);
        let analog = report
            .rows
            .iter()
            .find(|row| row.package == "Electrical.Analog")
            .expect("Electrical.Analog row");
        assert_eq!(analog.n, 3);
        assert_eq!(analog.compared, 2);
        assert_eq!(analog.high_agreement, 1);
        assert_eq!(analog.near_agreement, 1);
        assert_eq!(analog.trace_percent, 67.0);

        let digital = report
            .rows
            .iter()
            .find(|row| row.package == "Electrical.Digital")
            .expect("Electrical.Digital row");
        assert_eq!(digital.n, 1);
        assert_eq!(digital.deviation, 1);
        assert_eq!(digital.trace_percent, 0.0);
        assert_eq!(digital.channel_ok_percent, 80.0);
        assert_eq!(digital.no_severe_models, 0);
        assert_eq!(digital.no_severe_percent, 0.0);

        let markdown = format_msl_package_trace_accuracy_markdown(&report);
        assert!(
            markdown
                .starts_with("| MSL Package | n | Compared | High | Near | Deviation | Severe |\n")
        );
        assert!(
            markdown.contains("| Electrical.Analog | 3 | 67% | 33% | 33% | 0% | 0% |"),
            "{markdown}"
        );
        assert!(markdown.contains("| Electrical.Digital | 1 | 100% | 0% | 0% | 100% | 100% |"));
        assert!(markdown.contains("| Overall | 4 | 75% | 25% | 25% | 25% | 25% |"));
        // The dropped columns stay derivable: Trace = High + Near, No Severe =
        // Compared - Severe, and the channel share stays in the JSON row.
        assert_eq!(
            report.overall.acceptable_agreement,
            report.overall.high_agreement + report.overall.near_agreement
        );
        assert_eq!(report.overall.compared - report.overall.no_severe_models, 1);
        assert!(!markdown.contains("Channel OK"));
        assert!(markdown.contains("- `Severe`: % of n with at least one channel at bounded normalized L1 error 0.8 or more, in any band"), "{markdown}");
    }

    #[test]
    fn a_model_metric_that_does_not_read_back_leaves_that_model_unmeasured() {
        // #755 MSL shard 3: RoomCO2's metric carried `null` for a mean its
        // writer could not represent, and every report stopped on it.
        let readable = "Modelica.Electrical.Analog.Examples.ChuaCircuit";
        let unreadable = "Modelica.Fluid.Examples.TraceSubstances.RoomCO2";
        let mut summary = empty_summary(0, 0);
        summary.model_results = vec![
            model_result(readable, "Success", Some("sim_ok")),
            model_result(unreadable, "Success", Some("sim_ok")),
        ];
        let mut broken = trace_metric_json(unreadable, 10, 0, 0, 0);
        broken["mean_channel_bounded_normalized_l1"] = serde_json::Value::Null;
        let payload = serde_json::json!({
            "models": {
                readable: trace_metric_json(readable, 10, 0, 0, 0),
                unreadable: broken,
            }
        });

        let report = build_msl_package_trace_accuracy_report(&summary, &payload)
            .expect("a null metric does not stop the trace accuracy report");
        assert_eq!(report.overall.compared, 1);
        let parity = pass_rate_parity_from_trace_payload(&payload)
            .expect("a null metric does not stop the pass-rate report");
        assert!(parity.models.contains_key(readable));
        assert!(!parity.models.contains_key(unreadable));
    }
}
