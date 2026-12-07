//! Reusable CLI argument parsing and dispatch for the `rumoca` binary.
//!
//! This module owns the clap argument types and the command dispatch logic so
//! that both the `rumoca` binary and the Python bindings can run the exact same
//! "verbatim CLI" operations. The binary uses [`run`] (which prints/writes files
//! like the user-facing CLI); the bindings use the value-returning entrypoints
//! ([`compile_to_value`], [`simulate_to_value`]) to get structured data back.
//!
//! The `#[global_allocator]`, `fn main`, and the miette error-*printing* helpers
//! live in `main.rs` (binary-only); the error-*report builders* live here so they
//! can be unit-tested alongside the dispatch logic and reused by `main.rs`.

#[cfg(test)]
mod cli_report_tests;
#[cfg(test)]
mod cli_tests;
mod compile_selectors;
mod compile_summary;
mod debug_tracing;
mod exclusions;
mod model_resolution;
mod point_inspection;
mod projection_report;
pub(crate) mod sim_defaults;
mod simulation_failure;
mod value;
#[cfg(test)]
use debug_tracing::expand_trace_filter;
pub(crate) use debug_tracing::init_debug_tracing;
use debug_tracing::trace_requests_viewer;
use point_inspection::{PointInspection, run_point_inspection, run_sim_inspection};
use sim_defaults::{direct_sim_options, direct_sim_window, sim_window};

use compile_summary::print_summary;

pub use compile_selectors::{CompilePhase, EmissionPolicyArg, InlinePolicyArg, ScalarizePolicyArg};
use exclusions::{
    COMPILE_INSPECT_EXCLUDES, COMPILE_TARGET_EXCLUDES, SERVE_STDIO_EXCLUDES, SIM_INSPECT_EXCLUDES,
};

use std::path::Path;
use std::path::PathBuf;

use crate::cache_cmd;
use crate::fmt_cli;
use crate::main_helpers::{completion_script, discover_workspace_root_for_model_file};
use crate::sim_bench;
use crate::target_manifest;
use crate::targets_cmd;
#[cfg(feature = "scheduled-sim")]
use anyhow::Context;
use anyhow::{Result, bail};
use clap::{ArgAction, Args, Parser, Subcommand, ValueEnum};
use miette::{LabeledSpan, MietteDiagnostic, NamedSource, Report, Severity};

// Re-export the leaf-command argument types declared in sibling modules so the
// public `Commands`/`SimSubcommand` variants that embed them are nameable as
// `rumoca::cli::FmtArgs` / `rumoca::cli::SimBenchArgs`.
pub use crate::fmt_cli::FmtArgs;
pub use crate::sim_bench::SimBenchArgs;
use crate::{CompilationResult, Compiler, CompilerError, DaeCompilationResult, TemplateIr};
use rumoca_compile::parsing::StoredDefinition;
use rumoca_compile::{
    codegen::{CodegenError, render_flat_template_with_name},
    compile::{Dae, FailureAnchor, FlatModel},
};
use rumoca_core::{Diagnostic as CommonDiagnostic, DiagnosticSeverity, SourceMap};
use rumoca_sim::{SimOptions, SimSolverMode};
use rumoca_sim::{SimulationRequestSummary, SimulationRunMetrics};
use rumoca_tool_lint::{LintLevel, LintMessage, LintOptions, PartialLintOptions};

pub(crate) use model_resolution::{
    collect_modelica_files, compiler_for_source, ensure_model_file_readable, infer_model_name,
    merged_source_root_paths, normalize_target_paths, parent_dir_or_current,
    validate_explicit_target_paths,
};
#[cfg(test)]
pub(crate) use model_resolution::{merge_source_root_path_sources, split_path_list};

#[cfg(test)]
pub(crate) use crate::sim_inspect::parse_eval_at_spec;

/// Git version string
const VERSION: &str = env!("CARGO_PKG_VERSION");
const DEFAULT_DEBUG_TRACE_FILTER: &str = concat!(
    "rumoca_phase_dae=debug,",
    "rumoca_phase_flatten=debug,",
    "rumoca_phase_instantiate=debug,",
    "rumoca_phase_resolve=debug,",
    "rumoca_phase_structural=debug"
);
const PROFILE_TRACE_FILTER: &str = concat!(
    "rumoca_phase_dae::profile=debug,",
    "rumoca_phase_dae::runtime_precompute=debug,",
    "rumoca_phase_resolve::timing=debug"
);

/// Long help for `--trace`, enumerating the phase targets a user can name in a
/// `--trace=<FILTER>` EnvFilter (keep in sync with DEFAULT_DEBUG_TRACE_FILTER /
/// PROFILE_TRACE_FILTER).
const TRACE_LONG_HELP: &str = "\
Trace internal compiler phases (requires --features tracing).

`--trace` alone enables debug tracing for the default set of phases.
`--trace=<FILTER>` takes a comma-separated filter. Phases can be named with a
short alias and an optional level (default `debug`):

  parse         resolve       instantiate   typecheck
  flatten       dae           structural    solve         codegen

e.g.
  --trace=dae                       (dae at debug)
  --trace=dae:trace,structural      (dae at trace, structural at debug)
  --trace=resolve:debug,solve:info

Each alias expands to its `rumoca_phase_<name>` target; any token that is not an
alias is passed through as a raw tracing EnvFilter directive, so
`--trace=rumoca_phase_dae::profile=debug` still works.

Subsystem targets (not compiler phases):
  viewer   debug overlay/logging for the browser viewer; only applies to
           `sim --config` scenario runs (ignored by compile/check/batch sim)

Runtime diagnostic targets (simulation/solver internals; enable a whole crate
or a `::`-sub-target, e.g. --trace=rumoca_solver_diffsol::bdf):
  rumoca_solver_diffsol       ::bdf (event/root tracing) ::bdf_eval (eval counts)
  rumoca_solver_rk45          ::eval (RK eval counts/events)
  rumoca_solver               ::hotpath (solver step/root counters)
                              ::driver (backend-neutral event/root driver)
  rumoca_eval_solve           ::refresh (algebraic refresh) ::row (row-eval stats)
  rumoca_eval_dae             ::sim ::introspect ::function_inputs ::function_match
  rumoca_sim                  ::external_interface ::autopilot (child stdio passthrough)
  rumoca_transport_websocket  ::ws ::viewer_input
  rumoca_tool_lsp             ::completion
Short aliases: bdf, rk45, hotpath, driver (e.g. --trace=bdf).

Add --trace-profile for phase timing/profiling targets
(rumoca_phase_dae::profile, rumoca_phase_dae::runtime_precompute,
rumoca_phase_resolve::timing).";

/// `--verbose` help. The "use --trace instead" pointer is only included when the
/// `tracing` feature is on — otherwise `--trace` is `hide`d and pointing at it
/// would dangle.
#[cfg(feature = "tracing")]
const VERBOSE_HELP: &str = "Verbose progress output (always available): friendly `[rumoca] Phase ...` lines. For structured, filterable internals use --trace instead.";
#[cfg(not(feature = "tracing"))]
const VERBOSE_HELP: &str = "Verbose progress output: friendly `[rumoca] Phase ...` lines.";

#[derive(Parser, Debug)]
#[command(name = "rumoca")]
#[command(version = VERSION)]
#[command(about = "Rumoca Modelica Compiler", long_about = None)]
pub struct Cli {
    #[command(subcommand)]
    pub command: Commands,

    /// Override the on-disk cache root (default: the platform cache directory).
    /// Applies to every subcommand. `cache status`/`prune` also accept `--root`.
    // Declared after the subcommand so it sorts last in each subcommand's --help
    // (a low-importance global that shouldn't crowd the primary options).
    #[arg(long, global = true, value_name = "DIR")]
    pub cache_dir: Option<PathBuf>,
}

impl Cli {
    /// True for `rumoca sim --serve-stdio`, whose output pipe is a protocol channel.
    #[must_use]
    pub fn serves_stdio_session(&self) -> bool {
        matches!(&self.command, Commands::Sim(args) if args.serve_stdio)
    }
}

#[derive(Subcommand, Debug)]
pub enum Commands {
    /// Compile a Modelica file
    Compile(CompileArgs),
    /// Compile and simulate a model/scenario (see subcommands: check, init, bench)
    Sim(Box<SimCommandArgs>),
    /// Format Modelica files
    Fmt(FmtArgs),
    /// Lint Modelica files
    Lint(LintArgs),
    /// Print shell completion scripts
    Completions {
        /// Target shell
        #[arg(value_enum)]
        shell: CompletionShell,
    },
    /// List built-in code generation targets and their declared capabilities
    Targets(TargetsArgs),
    /// Inspect or prune the shared Rumoca cache
    Cache(CacheArgs),
    /// Print the build identity shared with the Python binding
    ///
    /// Exits non-zero when the identity is unavailable, so a caller comparing
    /// two artifacts skips the check rather than comparing placeholders.
    BuildInfo,
}

#[derive(Args, Debug)]
pub struct TargetsArgs {
    /// Emit the compatibility matrix as JSON
    #[arg(long)]
    pub json: bool,
}

#[derive(Subcommand, Debug)]
pub enum CacheCommand {
    /// Print shared cache size and entry counts
    Status(CacheStatusArgs),
    /// Remove oldest cache files until the cache is under a size limit
    Prune(CachePruneArgs),
}

#[derive(Args, Debug)]
pub struct CacheArgs {
    #[command(subcommand)]
    pub command: CacheCommand,
}

#[derive(Args, Debug)]
pub struct CacheStatusArgs {
    /// Cache root to inspect (defaults to --cache-dir or the platform cache)
    #[arg(long)]
    pub root: Option<PathBuf>,
}

#[derive(Args, Debug)]
pub struct CachePruneArgs {
    /// Cache root to prune (defaults to --cache-dir or the platform cache)
    #[arg(long)]
    pub root: Option<PathBuf>,
    /// Maximum cache size, e.g. 10G, 2048M, or raw bytes
    #[arg(long)]
    pub max_size: Option<String>,
    /// Remove cache files older than this many days
    #[arg(long)]
    pub max_age_days: Option<u64>,
    /// Per-family cache budget as FAMILY=SIZE (SIZE like --max-size: 10G, 2048M,
    /// or raw bytes), repeatable. Example: --family-max msl=4G --family-max omc=2G
    #[arg(long = "family-max", action = ArgAction::Append)]
    pub family_max: Vec<String>,
    /// Preview removals without deleting files
    #[arg(long, default_value_t = false)]
    pub dry_run: bool,
}

/// Diagnostics flags shared by every compiler-driven command (`compile`,
/// `check`, `sim`). `--verbose` controls human-readable output; the `--trace*`
/// flags control structured tracing of internal compiler phases. There is no
/// `--debug`: `--trace` alone is the "default debug tracing" toggle.
// Diagnostics are low user-exposure: flatten this LAST in each leaf command so
// clap's declaration-order rendering places it below the primary options.
#[derive(Args, Debug, Clone, Default)]
pub struct DiagnosticsArgs {
    /// Verbose progress output. Help text comes from the `VERBOSE_HELP`
    /// constant; the `--trace` pointer is only included when that flag is
    /// actually visible.
    #[arg(short, long, help = VERBOSE_HELP)]
    pub verbose: bool,

    /// Structured tracing of internal compiler phases (requires --features
    /// tracing; off by default). The deep-dive counterpart to --verbose. Use
    /// `--trace` alone for the default phase filter, or `--trace=<FILTER>` for a
    /// custom tracing EnvFilter. See --help for the traceable phase targets.
    // Hidden from help in builds without the `tracing` feature: the flag is
    // still accepted (so it warns rather than erroring) but the help no longer
    // advertises a capability the binary doesn't have.
    #[arg(
        long,
        value_name = "FILTER",
        num_args = 0..=1,
        require_equals = true,
        default_missing_value = "",
        long_help = TRACE_LONG_HELP,
        hide = !cfg!(feature = "tracing"),
    )]
    pub trace: Option<String>,

    /// Also include phase timing/profiling targets in the trace output.
    #[arg(long = "trace-profile", hide = !cfg!(feature = "tracing"))]
    pub trace_profile: bool,
}

/// Model-selection options shared by every command that compiles a model
/// (`compile`, `check`, `sim`, `sim bench`) via `#[command(flatten)]`, so the
/// flags are described identically everywhere and can't drift. The model-file
/// positional is NOT here: it is required for `compile`/`check` but optional for
/// `sim`/`bench` (which can take it from `--config`), so each command declares
/// its own. Diagnostics are likewise flattened separately and last.
#[derive(Args, Debug, Clone, Default)]
pub struct ModelOptions {
    /// Main model/class to compile (auto-inferred when omitted)
    #[arg(short, long)]
    pub model: Option<String>,

    /// Source root path (file or directory). Can be specified multiple times.
    /// Example: --source-root ./packages/MSL --source-root helper.mo
    ///
    /// Environment: entries from the `MODELICAPATH` env var (`:`-separated) are
    /// appended after these, so libraries on `MODELICAPATH` resolve without an
    /// explicit flag.
    #[arg(long = "source-root", value_name = "PATH", action = ArgAction::Append)]
    pub source_roots: Vec<String>,

    /// Keep an equation `if` whose condition reads a parameter as a run-time
    /// branch also when its branches read different variables, as long as
    /// they differentiate the same ones. By default such a branch is selected
    /// at translation and its parameters are fixed (warning WD001). For a
    /// host that sets parameters at run time and evaluates the equations
    /// (Base Modelica, an FMU in DAE mode). The index of the system may still
    /// depend on the branch; that is not checked.
    #[arg(long)]
    pub retain_parameter_guards: bool,

    /// Put rumoca's embedded numerics packages (`Rumoca.*`) on the model's path.
    #[arg(long)]
    pub numerics: bool,
}

/// `compile`/`check` model input: the required model-file positional plus the
/// shared [`ModelOptions`].
#[derive(Args, Debug, Clone)]
pub struct ModelInputArgs {
    /// Modelica file to compile
    #[arg(name = "MODELICA_FILE")]
    pub model_file: String,

    #[command(flatten)]
    pub options: ModelOptions,
}

#[derive(Args, Debug)]
#[command(arg_required_else_help = true)]
pub struct CompileArgs {
    #[command(flatten)]
    pub input: ModelInputArgs,

    /// Dump an intermediate representation: `<stage>-mo` for Modelica or
    /// `<stage>-json` for JSON (stage = ast/flat/dae/solve). See possible values.
    /// `ast-json` is the parser's tree of MODELICA_FILE alone and ignores
    /// --model and --source-root; every later stage selects the model and
    /// resolves its class closure.
    #[arg(long, value_enum, conflicts_with = "target")]
    pub emit: Option<EmitTarget>,

    /// Code-generation target: a built-in target, a raw .jinja template, or a
    /// directory containing target.toml. Run `rumoca targets` to list them. For
    /// an IR/Modelica dump use --emit instead.
    #[arg(long, value_name = "TARGET", conflicts_with_all = COMPILE_TARGET_EXCLUDES)]
    pub target: Option<String>,

    /// Write the portable standard Modelica this source expands to: every
    /// `jacobian(f(a, b), a)` replaced by the generated function it mints. The
    /// result carries no extension construct, so any Modelica tool elaborates
    /// exactly what this compiler compiled.
    #[arg(long, conflicts_with_all = ["emit", "target", "inspect"])]
    pub emit_standard_modelica: bool,

    /// Pick which IR a raw template `--target` receives (default dae). Only
    /// meaningful when --target is a `.jinja` file, e.g. `--target my.jinja
    /// --phase flat`.
    #[arg(long, value_enum, requires = "target", conflicts_with_all = COMPILE_TARGET_EXCLUDES)]
    pub phase: Option<CompilePhase>,

    /// How much call structure a GALEC-derived target keeps (default `none`, so
    /// no flag emits what a compiler with no dial emits). Information-preserving
    /// and bit-identical at every setting, so all stay certification-eligible.
    #[arg(
        long,
        value_enum,
        requires = "target",
        conflicts_with = "emission_policy",
        conflicts_with_all = COMPILE_TARGET_EXCLUDES
    )]
    pub inline_policy: Option<InlinePolicyArg>,

    /// Whether tensor operations may be expanded into per-element statements
    /// (default `never`). Expansion destroys index sets, symmetry and
    /// bandedness, so any other setting taints the artifact and says so.
    #[arg(
        long,
        value_enum,
        requires = "target",
        conflicts_with = "emission_policy",
        conflicts_with_all = COMPILE_TARGET_EXCLUDES
    )]
    pub scalarize_policy: Option<ScalarizePolicyArg>,

    /// Shorthand for one point in the (`--inline-policy`, `--scalarize-policy`)
    /// space: `reviewable` = (none, never), `balanced` = (cost-model, never),
    /// `flat` = (all, all). A preset is never the only way to name a point: the
    /// useful combinations it does not name need the two axes.
    #[arg(long, value_enum, requires = "target", conflicts_with_all = COMPILE_TARGET_EXCLUDES)]
    pub emission_policy: Option<EmissionPolicyArg>,

    /// Output path. For an `--emit` IR dump this is a file (defaults to stdout);
    /// for a `--target` codegen run it may be a file or a directory.
    #[arg(short, long)]
    pub output: Option<PathBuf>,

    /// Inspect the lowered model instead of emitting/compiling. `structure`
    /// needs no point; `eval`/`jacobian` take one via `--at` (same as `sim
    /// --inspect`).
    #[arg(long, value_enum, conflicts_with_all = COMPILE_INSPECT_EXCLUDES)]
    pub inspect: Option<InspectKind>,

    /// Evaluation point for `--inspect eval|jacobian`: `<name=value,...@t>`
    /// (states by name; unset states keep their initial value; default t = 0).
    #[arg(long, value_name = "POINT", requires = "inspect", conflicts_with_all = COMPILE_INSPECT_EXCLUDES)]
    pub at: Option<String>,

    /// Output format for `--inspect jacobian|objective-gradient` (`human`/`json`).
    #[arg(long, value_enum, default_value_t = InspectFormat::Human, requires = "inspect", conflicts_with_all = COMPILE_INSPECT_EXCLUDES)]
    pub format: InspectFormat,

    /// Objective variable for `--inspect objective-gradient`: the state or solver
    /// algebraic whose steady gradient `d(objective)/dp` is computed.
    #[arg(long, value_name = "NAME", requires = "inspect", conflicts_with_all = COMPILE_INSPECT_EXCLUDES)]
    pub objective: Option<String>,

    /// Gradient method for `--inspect objective-gradient` (`forward` or `adjoint`).
    #[arg(long, value_enum, default_value_t = GradMode::Forward, requires = "inspect", conflicts_with_all = COMPILE_INSPECT_EXCLUDES)]
    pub grad_mode: GradMode,

    #[command(flatten)]
    pub diagnostics: DiagnosticsArgs,
}

/// An IR dump selected by `compile --emit`: a compiler stage plus output format.
/// The solver IR has no Modelica form, so `solve-mo` is intentionally absent.
#[derive(Debug, Clone, Copy, PartialEq, Eq, ValueEnum)]
pub enum EmitTarget {
    #[value(name = "ast-json")]
    AstJson,
    #[value(name = "flat-mo")]
    FlatMo,
    #[value(name = "flat-json")]
    FlatJson,
    #[value(name = "dae-mo")]
    DaeMo,
    #[value(name = "dae-json")]
    DaeJson,
    #[value(name = "solve-json")]
    SolveJson,
    /// Class provenance of every class-typed component instance, as JSON
    /// (computed on request after the compile).
    #[value(name = "provenance-json")]
    ProvenanceJson,
}

impl EmitTarget {
    fn phase(self) -> CompilePhase {
        match self {
            Self::AstJson => CompilePhase::Ast,
            Self::FlatMo | Self::FlatJson | Self::ProvenanceJson => CompilePhase::Flat,
            Self::DaeMo | Self::DaeJson => CompilePhase::Dae,
            Self::SolveJson => CompilePhase::Solve,
        }
    }

    fn is_json(self) -> bool {
        matches!(
            self,
            Self::AstJson | Self::FlatJson | Self::DaeJson | Self::SolveJson | Self::ProvenanceJson
        )
    }
}

// clap enforces "MODELICA_FILE or --config" natively (so the error carries the
// `try --help` hint), bare `rumoca sim` prints help, and the check/init/bench
// subcommands are exempt from the requirement.
#[derive(Args, Debug)]
#[command(
    arg_required_else_help = true,
    subcommand_negates_reqs = true,
    group(clap::ArgGroup::new("sim_source").required(true).multiple(true).args(["MODELICA_FILE", "config"])),
)]
pub struct SimCommandArgs {
    #[command(subcommand)]
    pub command: Option<SimSubcommand>,

    /// Modelica file to simulate directly, or override the config's `model.file`
    /// with --config.
    #[arg(name = "MODELICA_FILE")]
    pub model_file: Option<String>,

    /// Run a rumoca-scenario.toml scenario (`rumoca-scenario.toml` /
    /// `rumoca-scenario.<profile>.toml`) instead of a direct sim. Create one with
    /// `rumoca sim init`; validate with `sim check`.
    #[arg(short, long)]
    pub config: Option<String>,

    /// Shared model-selection options (--model / --source-root). For scenario
    /// runs (--config) these override the config's `model` / `source_roots`.
    #[command(flatten)]
    pub model_options: ModelOptions,

    /// Solver: auto (recommended), bdf (stiff/implicit, diffsol), or rk-like
    /// (explicit Runge-Kutta-style, non-stiff)
    #[arg(long, value_enum)]
    pub solver: Option<SimulateSolverMode>,

    /// Simulation end time. Direct runs start at `experiment(StartTime)` and
    /// default to `experiment(StopTime)`; scenario runs use `sim.t_end`.
    #[arg(long)]
    pub t_end: Option<f64>,

    /// Optional fixed output interval (dt). If omitted, runtime chooses automatically.
    #[arg(long)]
    pub dt: Option<f64>,

    /// Absolute solver tolerance (overrides the model's `experiment(Tolerance=…)`
    /// and the backend default). Pair with --rtol to match a host's tolerance
    /// policy exactly (e.g. lunica's 1e-4 atol/rtol).
    #[arg(long)]
    pub atol: Option<f64>,

    /// Relative solver tolerance (overrides the model's `experiment(Tolerance=…)`
    /// and the backend default).
    #[arg(long)]
    pub rtol: Option<f64>,

    /// Output file path for simulation report (default: `<MODEL>_results.html`)
    #[arg(short, long)]
    pub output: Option<String>,

    /// Serve one simulation session over stdio instead of running a batch
    /// simulation: read a JSON command per line on stdin (`set_input`,
    /// `set_inputs`, `step`, `advance_to`, `get`, `state`, `reset`,
    /// `input_names`, `variable_names`, `close`) and write a JSON event per
    /// line on stdout. Diagnostics go to stderr; `--t-end` is the initial
    /// horizon and the session extends it on demand.
    #[arg(long, conflicts_with_all = SERVE_STDIO_EXCLUDES)]
    pub serve_stdio: bool,

    /// Initial value of a model input for `--serve-stdio` (repeatable). Needed for
    /// each input that has no binding equation default, because initialization
    /// reads inputs before the controller has written any. A batch run has no
    /// input channel, so `--input` refuses the batch-only flags itself: clap
    /// drops a `requires` whose target conflicts with a present argument.
    #[arg(
        long = "input",
        value_name = "NAME=VALUE",
        requires = "serve_stdio",
        conflicts_with_all = SERVE_STDIO_EXCLUDES,
        value_parser = parse_initial_input
    )]
    pub initial_inputs: Vec<(String, f64)>,

    /// Inspect the lowered model instead of simulating (see possible values
    /// below). `eval`/`jacobian` take a point via --at. Analyzes only.
    #[arg(long = "inspect", value_enum, conflicts_with_all = SIM_INSPECT_EXCLUDES)]
    pub inspect: Option<InspectKind>,

    /// Evaluation point for `--inspect eval|jacobian`: `<name=value,...@t>`
    /// (states by name; unset states keep their initial value; time after `@`,
    /// default 0). With no --at, evaluates at the model's initial state (which
    /// also discovers the state names).
    #[arg(long = "at", value_name = "NAME=VALUE,...@T", requires = "inspect", conflicts_with_all = SIM_INSPECT_EXCLUDES)]
    pub at: Option<String>,

    /// Output format for `--inspect jacobian|objective-gradient` (`human`/`json`).
    #[arg(long, value_enum, default_value_t = InspectFormat::Human, requires = "inspect", conflicts_with_all = SIM_INSPECT_EXCLUDES)]
    pub format: InspectFormat,

    /// Objective variable for `--inspect objective-gradient`: the state or solver
    /// algebraic whose steady gradient `d(objective)/dp` is computed.
    #[arg(long, value_name = "NAME", requires = "inspect", conflicts_with_all = SIM_INSPECT_EXCLUDES)]
    pub objective: Option<String>,

    /// Gradient method for `--inspect objective-gradient` (`forward` or `adjoint`).
    #[arg(long, value_enum, default_value_t = GradMode::Forward, requires = "inspect", conflicts_with_all = SIM_INSPECT_EXCLUDES)]
    pub grad_mode: GradMode,

    /// Parameters `--inspect trajectory-sensitivity|objective-gradient`
    /// differentiates with respect to, comma separated. Defaults to every
    /// independent tunable parameter some Solve program reads; the parameters left
    /// out, and why, are printed. A `noEvent` relation of a state, an algebraic, or
    /// a requested parameter is refused: one-sided sensitivities across a switching
    /// surface are not constructed. Models are advanced with the `rk-like` solver
    /// only; `--solver bdf` is refused.
    #[arg(long, value_name = "NAME", value_delimiter = ',', requires = "inspect", conflicts_with_all = SIM_INSPECT_EXCLUDES)]
    pub wrt: Vec<String>,

    /// Running objective term `integral NAME dt` over the run (a state or solver
    /// algebraic); repeatable. Selects the trajectory mode of
    /// `--inspect objective-gradient`.
    #[arg(
        long,
        value_name = "NAME",
        requires = "inspect",
        conflicts_with_all = SIM_INSPECT_EXCLUDES,
        conflicts_with = "objective"
    )]
    pub integral: Vec<String>,

    /// Terminal objective term `NAME(T)` at the end of the run; repeatable.
    /// Selects the trajectory mode of `--inspect objective-gradient`.
    #[arg(
        long,
        value_name = "NAME",
        requires = "inspect",
        conflicts_with_all = SIM_INSPECT_EXCLUDES,
        conflicts_with = "objective"
    )]
    pub terminal: Vec<String>,

    /// Least-squares fit to measured data: a CSV whose first column is time and
    /// whose other columns, named after model variables, hold the measurements.
    /// The objective is `integral sum_k (variable_k - data_k)^2 dt`, with the
    /// data interpolated linearly, every data time a step end of the integration
    /// (so a narrow feature is integrated, not skipped). The objective is an
    /// integral of the declared interpolant, not a sum of samples. Selects the
    /// trajectory mode of `--inspect objective-gradient`.
    #[arg(
        long,
        value_name = "CSV",
        requires = "inspect",
        conflicts_with_all = SIM_INSPECT_EXCLUDES,
        conflicts_with = "objective"
    )]
    pub fit_data: Option<PathBuf>,

    /// Memory the adjoint (`--grad-mode adjoint`, trajectory mode) may spend
    /// storing the forward path, in bytes (default 1073741824, one GiB). A run that
    /// needs more is refused with a typed error; loosen the tolerance, shorten the
    /// window, or raise this budget.
    #[arg(long, value_name = "BYTES", requires = "inspect", conflicts_with_all = SIM_INSPECT_EXCLUDES)]
    pub checkpoint_budget: Option<u64>,

    #[command(flatten)]
    pub diagnostics: DiagnosticsArgs,
}

/// Which model inspection `rumoca sim --inspect` performs (all at the solver IR).
#[derive(Debug, Clone, Copy, PartialEq, Eq, ValueEnum)]
pub enum InspectKind {
    /// Structural analysis: matching, BLT blocks, coupled SCCs, tearing.
    Structure,
    /// Evaluate solver values + state derivatives at a point; name non-finite.
    Eval,
    /// Dense state Jacobian at a point; flag singular columns / zero pivots.
    Jacobian,
    /// Steady-state gradient `d(objective)/dp` of a chosen variable (needs
    /// `--objective`); forward sensitivity by default, `--grad-mode adjoint` for
    /// reverse mode. Honors `--at` for the steady point and `--format json`.
    /// With `--integral`, `--terminal`, or `--fit-data` it is instead the
    /// gradient of a trajectory objective over the whole run (`sim` only).
    ObjectiveGradient,
    /// Sensitivity `d(variable)/d(parameter)` over the whole run, written beside
    /// the trajectory as result columns (`sim` only). `--wrt` selects the
    /// parameters; `-o file.csv` writes the full trace.
    TrajectorySensitivity,
    /// State-space linearization `A`, `B`, `C`, `D` at `--at`: the state
    /// Jacobian, the input Jacobian, and the output Jacobians.
    Linearize,
}

/// How `--inspect objective-gradient` computes `d(objective)/dp`.
#[derive(Copy, Clone, Debug, PartialEq, Eq, ValueEnum)]
pub enum GradMode {
    /// Forward sensitivity (implicit-function theorem, dense per parameter).
    Forward,
    /// Reverse-mode adjoint (matrix-free; one solve for all parameters).
    Adjoint,
}

/// Output format for `--inspect jacobian` (other inspections are human-only).
#[derive(Debug, Clone, Copy, PartialEq, Eq, Default, ValueEnum)]
pub enum InspectFormat {
    /// Human-readable text report (default).
    #[default]
    Human,
    /// Machine-readable JSON: state and parameter Jacobians with named
    /// rows/columns and dense matrices.
    Json,
}

#[derive(Subcommand, Debug)]
pub enum SimSubcommand {
    /// Validate a rumoca-scenario.toml scenario file without running it
    Check(SimCheckArgs),
    /// Print a commented rumoca-scenario.toml scenario template (e.g. `sim init > rumoca-scenario.toml`)
    Init,
    /// Benchmark compile, preparation, and hot simulation throughput
    Bench(sim_bench::SimBenchArgs),
}

// Accept the scenario as a positional (matching `sim` / `sim bench`, which take
// a positional file) or via -c/--config; clap requires exactly one.
#[derive(Args, Debug)]
#[command(group(
    clap::ArgGroup::new("sim_check_config").required(true).args(["config_positional", "config"])
))]
pub struct SimCheckArgs {
    /// rumoca-scenario.toml scenario to validate (positional form)
    #[arg(value_name = "CONFIG")]
    pub config_positional: Option<String>,

    /// rumoca-scenario.toml scenario to validate (flag form, same as the positional)
    #[arg(short, long, value_name = "CONFIG")]
    pub config: Option<String>,
}

impl SimCheckArgs {
    /// The scenario path from whichever form was supplied (clap's ArgGroup
    /// guarantees exactly one is set).
    pub fn config_path(&self) -> Result<&str> {
        self.config_positional
            .as_deref()
            .or(self.config.as_deref())
            .ok_or_else(|| anyhow::anyhow!("rumoca sim check requires CONFIG or --config"))
    }
}

impl SimCommandArgs {
    fn direct_input(&self) -> Result<ModelInputArgs> {
        let model_file = self
            .model_file
            .clone()
            .ok_or_else(|| anyhow::anyhow!("rumoca sim requires MODELICA_FILE or --config"))?;
        Ok(ModelInputArgs {
            model_file,
            options: self.model_options.clone(),
        })
    }
}

/// Solvers `--solver` accepts.
///
/// This list mirrors [`rumoca_core::SOLVER_NAMES`], the whole set of solvers the
/// tree runs, so clap rejects anything else against exactly the names the rest of
/// the pipeline accepts. Labels that arrive as free text instead — a scenario
/// config's `sim.solver`, a model's `experiment(Solver=...)` — go through
/// [`rumoca_core::canonical_solver_name`], which reports an unrunnable name
/// against the same set.
#[derive(Debug, Clone, Copy, PartialEq, Eq, ValueEnum)]
pub enum SimulateSolverMode {
    Auto,
    Bdf,
    #[value(name = "rk-like")]
    RkLike,
    /// Opt-in MuJoCo-style fixed-step implicit solver.
    #[value(name = "velimplicit")]
    VelImplicit,
    /// Opt-in fixed-step explicit Runge-Kutta solver.
    #[value(name = "fixed-step")]
    FixedStep,
}

impl From<SimulateSolverMode> for SimSolverMode {
    fn from(value: SimulateSolverMode) -> Self {
        match value {
            SimulateSolverMode::Auto => SimSolverMode::Auto,
            SimulateSolverMode::Bdf => SimSolverMode::Bdf,
            SimulateSolverMode::RkLike => SimSolverMode::RkLike,
            SimulateSolverMode::VelImplicit => SimSolverMode::VelImplicit,
            SimulateSolverMode::FixedStep => SimSolverMode::FixedStep,
        }
    }
}

impl SimulateSolverMode {
    pub(crate) fn as_label(self) -> &'static str {
        match self {
            SimulateSolverMode::Auto => "auto",
            SimulateSolverMode::Bdf => "bdf",
            SimulateSolverMode::RkLike => "rk-like",
            SimulateSolverMode::VelImplicit => "velimplicit",
            SimulateSolverMode::FixedStep => "fixed-step",
        }
    }
}

#[derive(Args, Debug)]
pub struct LintArgs {
    /// Files or directories to lint. If empty, lints current directory.
    #[arg()]
    pub paths: Vec<PathBuf>,
    /// Minimum severity level to report.
    #[arg(long, value_enum)]
    pub min_level: Option<LintLevelArg>,
    /// Disable a lint rule (repeatable).
    #[arg(long = "disable-rule", action = ArgAction::Append)]
    pub disable_rules: Vec<String>,
    /// Treat warnings as errors.
    #[arg(long, default_value_t = false)]
    pub warnings_as_errors: bool,
    /// Maximum number of lint messages to print.
    #[arg(long)]
    pub max_messages: Option<usize>,
}

#[derive(Debug, Clone, Copy, ValueEnum)]
pub enum LintLevelArg {
    Help,
    Note,
    Warning,
    Error,
}

impl From<LintLevelArg> for LintLevel {
    fn from(value: LintLevelArg) -> Self {
        match value {
            LintLevelArg::Help => LintLevel::Help,
            LintLevelArg::Note => LintLevel::Note,
            LintLevelArg::Warning => LintLevel::Warning,
            LintLevelArg::Error => LintLevel::Error,
        }
    }
}

#[derive(Debug, Clone, Copy, ValueEnum)]
pub enum CompletionShell {
    Bash,
    Zsh,
    Fish,
    #[value(name = "powershell")]
    PowerShell,
}

/// Parse CLI `args` (without the leading program name) into a [`Cli`] using the
/// exact same clap command tree the binary uses, so callers (e.g. the Python
/// `cli` binding) parse arguments verbatim — there is no second arg spec to
/// drift. On a parse/`--help`/`--version` error, the clap-rendered message is
/// returned as the `Err` string.
pub fn parse_args(args: impl IntoIterator<Item = String>) -> std::result::Result<Cli, String> {
    Cli::try_parse_from(std::iter::once("rumoca".to_string()).chain(args))
        .map_err(|error| error.to_string())
}

/// Dispatch a parsed [`Cli`] exactly like the user-facing binary: print
/// summaries, write IR/codegen files, and run simulations to HTML/CSV reports.
///
/// This is the binary's `try_main`. Parsing has already happened
/// ([`Cli::parse`] in `main`); on error `main` renders the result through the
/// miette CLI hook.
pub fn run(cli: Cli) -> Result<()> {
    if let Some(dir) = cli.cache_dir {
        rumoca_compile::source_roots::set_cache_root_override(dir);
    }
    match cli.command {
        Commands::Compile(args) => run_compile(args),
        Commands::Sim(args) => run_sim(*args),
        Commands::Fmt(args) => fmt_cli::run_fmt(args),
        Commands::Lint(args) => run_lint(args),
        Commands::Completions { shell } => {
            print!("{}", completion_script(shell)?);
            Ok(())
        }
        Commands::Targets(args) => targets_cmd::run(args.json),
        Commands::Cache(args) => cache_cmd::run_cache(args),
        Commands::BuildInfo => run_build_info(),
    }
}

/// Build a miette [`Report`] for any CLI error, preferring the compiler's own
/// diagnostic codes when the error is a [`CompilerError`] or a [`CodegenError`].
///
/// The `--emit <stage>-mo` dumps render through the codegen crate directly, so
/// their refusals arrive unwrapped. Reporting both keeps one refusal carrying
/// one stable code whichever emission surface raised it, rather than a code a
/// caller can match on from `--target` but not from `--emit`.
pub fn build_cli_error_report(error: &anyhow::Error) -> Report {
    if let Some(compiler_error) = error.downcast_ref::<CompilerError>() {
        return Report::new(compiler_error.clone());
    }
    if let Some(codegen_error) = error.downcast_ref::<CodegenError>() {
        return Report::new(codegen_error.clone());
    }
    let mut message = error.to_string();
    for cause in error.chain().skip(1) {
        message.push_str("\n\nCaused by:\n  ");
        message.push_str(&cause.to_string());
    }
    Report::msg(message)
}

pub fn build_source_diagnostic_report(
    diagnostic: &CommonDiagnostic,
    source_map: &SourceMap,
) -> Report {
    if !diagnostic.labels.is_empty() {
        return Report::new(diagnostic.to_miette_with_source_map(source_map));
    }

    let severity = match diagnostic.severity {
        DiagnosticSeverity::Error => Severity::Error,
        DiagnosticSeverity::Warning => Severity::Warning,
        DiagnosticSeverity::Note => Severity::Advice,
    };
    let message = diagnostic
        .code
        .as_ref()
        .map(|code| format!("[{code}] {}", diagnostic.message))
        .unwrap_or_else(|| diagnostic.message.clone());
    Report::new(MietteDiagnostic::new(message).with_severity(severity))
}

/// Render a compile failure as the whole diagnostic it came from.
///
/// A phase diagnostic is more than one span: `EF026` names both the subscripted
/// `connect` endpoint and the declaration that has no such dimension, and every
/// phase error's `help(...)` text arrives as a note. Anchoring the report on the
/// primary label and dropping the rest would leave the CLI showing strictly less
/// than the LSP and the API already show for the same error.
///
/// Miette renders one source per report, so labels that live in the anchor's
/// file become miette labels (it draws the snippet and the `file:line:col`
/// headers, all one-based) and labels in any *other* file become notes carrying
/// an explicit one-based `file:line:col` — the alternative, silently dropping
/// them, is what this function exists to stop.
pub fn build_compile_failure_report(
    failure: &rumoca_compile::compile::ModelFailureDiagnostic,
    source_map: &rumoca_core::SourceMap,
) -> Report {
    let label = match &failure.anchor {
        FailureAnchor::At(label) => label,
        // Stated where the failure was raised: nothing in the source stands for it.
        FailureAnchor::NotInSource => {
            return build_compile_failure_unanchored_report(failure, None);
        }
        FailureAnchor::Unlabelled => {
            return build_compile_failure_unanchored_report(
                failure,
                Some("internal compiler diagnostic is missing a primary source label"),
            );
        }
    };
    let Some((file_name, source)) = source_map.get_source(label.span.source) else {
        return build_compile_failure_unanchored_report(
            failure,
            Some("internal compiler diagnostic references a missing source file"),
        );
    };
    let display_name = display_source_name(file_name);
    let message = if let Some(code) = &failure.error_code {
        format!("\x1b[31m[{code}]\x1b[0m {}", failure.error)
    } else {
        failure.error.clone()
    };

    let (start, len) = clamped_label_offsets(label.span, source);
    let mut labels = vec![LabeledSpan::new_primary_with_span(
        Some(label.message.clone().unwrap_or_else(|| "error".to_string())),
        (start, len),
    )];
    let mut notes = Vec::new();
    for secondary in &failure.secondary_labels {
        if secondary.span.source == label.span.source {
            let (start, len) = clamped_label_offsets(secondary.span, source);
            labels.push(LabeledSpan::new_with_span(
                secondary.message.clone(),
                (start, len),
            ));
        } else {
            notes.push(cross_source_label_note(secondary, source_map));
        }
    }
    notes.extend(failure.notes.iter().cloned());

    let mut diagnostic = MietteDiagnostic::new(message)
        .with_severity(Severity::Error)
        .with_labels(labels);
    if !notes.is_empty() {
        diagnostic = diagnostic.with_help(notes.join("\n"));
    }
    Report::new(diagnostic).with_source_code(NamedSource::new(display_name, source.to_string()))
}

/// Byte offset and length of `span` inside `source`, clamped to the file.
///
/// A stale or synthesized span must not panic the renderer, and a zero-length
/// span must still draw a caret, so the length floors at one byte.
fn clamped_label_offsets(span: rumoca_core::Span, source: &str) -> (usize, usize) {
    let start = span.start.0.min(source.len());
    let end = span.end.0.max(start + 1).min(source.len());
    (start, end.saturating_sub(start).max(1))
}

/// A note naming a label that lives in a different file than the report anchor.
///
/// [`rumoca_compile::compile::source_span_location`] yields the editor-protocol
/// [`TextPosition`](rumoca_core::text_position::TextPosition), whose line and
/// column are zero-based; a terminal `file:line:col` is one-based everywhere
/// else this compiler prints one, so both fields are shifted here.
fn cross_source_label_note(
    label: &rumoca_core::Label,
    source_map: &rumoca_core::SourceMap,
) -> String {
    let text = label.message.as_deref().unwrap_or("related location");
    match rumoca_compile::compile::source_span_location(source_map, label.span) {
        Some(location) => format!(
            "{text}: {}:{}:{}",
            display_source_name(&location.file_name),
            location.start.line + 1,
            location.start.character + 1
        ),
        None => match source_map.name(label.span.source) {
            Some(name) => format!("{text}: {}", display_source_name(name)),
            None => text.to_string(),
        },
    }
}

/// A failure with no source to draw: its code and message, and, when that is a
/// compiler bug rather than a stated fact, the note that says so.
fn build_compile_failure_unanchored_report(
    failure: &rumoca_compile::compile::ModelFailureDiagnostic,
    internal_note: Option<&str>,
) -> Report {
    let headline = match &failure.error_code {
        Some(code) => format!("[{code}] {}", failure.error),
        None => failure.error.clone(),
    };
    let message = match internal_note {
        Some(note) => format!("{headline}\n\n{note}"),
        None => headline,
    };
    Report::new(MietteDiagnostic::new(message).with_severity(Severity::Error))
}

fn display_source_name(file_name: &str) -> String {
    let path = Path::new(file_name);
    if path.is_absolute() {
        return file_name.to_string();
    }
    std::env::current_dir()
        .ok()
        .map(|cwd| cwd.join(path).display().to_string())
        .unwrap_or_else(|| file_name.to_string())
}

#[cfg(feature = "scheduled-sim")]
pub(crate) fn resolve_path(base: &Path, rel: &str) -> std::path::PathBuf {
    let p = Path::new(rel);
    if p.is_absolute() {
        p.to_path_buf()
    } else {
        base.join(p)
    }
}

#[cfg(feature = "scheduled-sim")]
pub(crate) fn configured_model_name(
    cli_model: Option<&str>,
    config_model: Option<&rumoca_sim::scenario_config::ModelConfig>,
    model_path: &Path,
) -> String {
    cli_model
        .map(str::to_string)
        .or_else(|| config_model.map(|m| m.name.clone()))
        .or_else(|| {
            model_path
                .file_stem()
                .and_then(|s| s.to_str())
                .map(String::from)
        })
        .unwrap_or_else(|| "Model".to_string())
}

#[cfg(feature = "scheduled-sim")]
/// Resolve the viewer scene script (read from `[transport.http].scene`) and the
/// directory served at `/assets/...`. The asset dir defaults to the scene
/// script's parent, overridden by an explicit `[transport.http].asset_dir`
/// (both resolved relative to the config file), letting several examples share
/// one `/assets/` root (e.g. `examples/assets`).
fn resolve_scene_and_asset_dir(
    config: &rumoca_sim::scenario_config::SimulationConfig,
    config_dir: &Path,
) -> Result<(Option<String>, Option<std::path::PathBuf>)> {
    let http = config.transport.as_ref().and_then(|t| t.http.as_ref());

    let mut scene_asset_dir = None;
    let scene_script = match http.and_then(|h| h.scene.clone()) {
        Some(rel) => {
            let scene_full = resolve_path(config_dir, &rel);
            scene_asset_dir = scene_full.parent().map(Path::to_path_buf);
            Some(
                std::fs::read_to_string(&scene_full)
                    .with_context(|| format!("Read scene script: {}", scene_full.display()))?,
            )
        }
        None => None,
    };

    if let Some(asset_dir) = http.and_then(|h| h.asset_dir.as_deref()) {
        scene_asset_dir = Some(resolve_path(config_dir, asset_dir));
    }

    Ok((scene_script, scene_asset_dir))
}

fn run_configured_simulation(args: SimCommandArgs) -> Result<()> {
    let config_path = args.config.as_deref().ok_or_else(|| {
        anyhow::anyhow!("rumoca sim requires MODELICA_FILE or --config <rumoca-scenario.toml>")
    })?;
    let config = rumoca_sim::scenario_config::SimulationConfig::load(Path::new(config_path))
        .with_context(|| format!("Load simulation config: {config_path}"))?;

    let config_dir = parent_dir_or_current(Path::new(config_path));

    // Resolve model file: positional override > config [model].file.
    let model_path_str = args
        .model_file
        .clone()
        .or_else(|| config.model.as_ref().map(|m| m.file.clone()))
        .ok_or_else(|| {
            anyhow::anyhow!(
                "no model file specified: provide MODELICA_FILE or a [model].file in the config"
            )
        })?;
    let model_path = resolve_path(config_dir, &model_path_str);
    let model_source = std::fs::read_to_string(&model_path)
        .with_context(|| format!("Read model file: {}", model_path.display()))?;
    let model_name = configured_model_name(
        args.model_options.model.as_deref(),
        config.model.as_ref(),
        &model_path,
    );

    let source_roots = config
        .source_roots
        .iter()
        .map(|source_root| resolve_path(config_dir, source_root))
        .collect::<Vec<_>>();
    let solver_label = configured_solver_label(args.solver, config.sim.solver.as_ref());
    let solver_mode = SimSolverMode::from_external_name(&solver_label);

    if !config.requires_scheduled_loop() {
        let input = ModelInputArgs {
            model_file: model_path.to_string_lossy().to_string(),
            options: ModelOptions {
                model: Some(model_name.clone()),
                source_roots: source_roots
                    .iter()
                    .map(|path| path.to_string_lossy().to_string())
                    .collect(),
                retain_parameter_guards: false,
                numerics: args.model_options.numerics,
            },
        };
        init_debug_tracing(&args.diagnostics)?;
        let (result, compiled_model) =
            compile_dae_with_inferred_model(&input, args.diagnostics.verbose)?;
        let workspace_root = discover_workspace_root_for_model_file(&input.model_file);
        return run_simulation(SimulationRun {
            dae: result.dae.as_ref(),
            model: &compiled_model,
            window: (0.0, configured_sim_t_end(args.t_end, config.sim.t_end)),
            dt: Some(configured_sim_dt(args.dt, config.sim.dt)),
            atol: configured_sim_option(args.atol, config.sim.atol),
            rtol: configured_sim_option(args.rtol, config.sim.rtol),
            solver_mode,
            solver_label: &solver_label,
            output: args.output.as_deref().or(config.sim.output.as_deref()),
            workspace_root: workspace_root.as_deref(),
        });
    }

    let (scene_script, scene_asset_dir) = resolve_scene_and_asset_dir(&config, config_dir)?;

    Ok(rumoca_sim::scheduled_sim::run(
        rumoca_sim::scheduled_sim::ScheduledSimArgs {
            model_source,
            model_path: Some(model_path),
            model_name,
            solver_mode,
            solver_label,
            atol: configured_sim_option(args.atol, config.sim.atol),
            rtol: configured_sim_option(args.rtol, config.sim.rtol),
            http_port: config.http_port(),
            ws_port: config.websocket_port(),
            config,
            scene_script,
            scene_asset_dir,
            source_roots,
            debug: trace_requests_viewer(&args.diagnostics),
            numerics: args.model_options.numerics,
        },
    )?)
}

fn configured_solver_label(
    cli_solver: Option<SimulateSolverMode>,
    config_solver: Option<&String>,
) -> String {
    match cli_solver {
        Some(solver) => solver.as_label().to_string(),
        None => match config_solver {
            Some(solver) => solver.clone(),
            None => "auto".to_string(),
        },
    }
}

fn configured_sim_t_end(cli_t_end: Option<f64>, config_t_end: f64) -> f64 {
    match cli_t_end {
        Some(t_end) => t_end,
        None => config_t_end,
    }
}

fn configured_sim_dt(cli_dt: Option<f64>, config_dt: f64) -> f64 {
    match cli_dt {
        Some(dt) => dt,
        None => config_dt,
    }
}

fn configured_sim_option(cli_value: Option<f64>, config_value: Option<f64>) -> Option<f64> {
    cli_value.or(config_value)
}

#[cfg(feature = "scheduled-sim")]
fn run_config_check(args: SimCheckArgs) -> Result<()> {
    let config_path = args.config_path()?;
    let _config = rumoca_sim::scenario_config::SimulationConfig::load(Path::new(config_path))
        .with_context(|| format!("Load simulation config: {config_path}"))?;
    println!("{config_path}: config OK");
    Ok(())
}

#[cfg(feature = "scheduled-sim")]
fn run_config_init() -> Result<()> {
    print!("{}", rumoca_sim::scenario_config::CONFIG_TEMPLATE);
    Ok(())
}

fn run_compile(args: CompileArgs) -> Result<()> {
    init_debug_tracing(&args.diagnostics)?;
    if args.emit_standard_modelica {
        return crate::standard_modelica::run(&args.input.model_file, args.output.as_deref());
    }
    invalidate_previous_compile_output(&args)?;
    if args.emit == Some(EmitTarget::ProvenanceJson) {
        let (result, model) = compile_with_inferred_model(&args.input, args.diagnostics.verbose)?;
        let records =
            rumoca_compile::compile::component_provenance(result.resolved.inner(), &model)
                .map_err(anyhow::Error::msg)?;
        let rendered = serde_json::to_string_pretty(&records)?;
        return write_ir_dump(&rendered, CompilePhase::Flat, true, args.output);
    }
    if let Some(emit) = args.emit
        && matches!(emit.phase(), CompilePhase::Ast | CompilePhase::Flat)
    {
        let artifact = compile_early_ir_with_inferred_model(
            &args.input,
            emit.phase(),
            args.diagnostics.verbose,
        )?;
        return run_early_ir_dump(&artifact, emit.is_json(), args.output);
    }

    let (result, model) = compile_with_inferred_model(&args.input, args.diagnostics.verbose)?;

    // Structural / point inspection of the lowered model (shares the `sim
    // --inspect` machinery). Structure is a compile-time artifact, so it belongs
    // on `compile` too; eval/jacobian take a point via `--at`.
    if let Some(kind) = args.inspect {
        return run_point_inspection(PointInspection {
            kind,
            dae: &result.dae,
            model: &model,
            at: inspect_at_spec(args.at.as_deref()),
            solver: SimulateSolverMode::Auto,
            objective: args.objective.as_deref(),
            adjoint: matches!(args.grad_mode, GradMode::Adjoint),
            json: matches!(args.format, InspectFormat::Json),
        });
    }

    let emission_policy = compile_selectors::resolve_emission_policy(
        args.emission_policy,
        args.inline_policy,
        args.scalarize_policy,
    );
    match (args.emit, args.target) {
        // IR dump of one compiler stage (--emit conflicts with --target).
        (Some(emit), _) => run_ir_dump(&result, &model, emit.phase(), emit.is_json(), args.output),
        // Code-gen target; --phase (clap-required to accompany --target) only
        // picks the IR a raw .jinja template receives.
        (None, Some(target)) => target_manifest::compile_target(
            &result,
            &model,
            &target,
            args.output,
            args.phase.map(TemplateIr::from),
            emission_policy,
        ),
        // Neither: just report the compilation summary. There is no artifact to
        // write here, so `--output` would be a silent no-op — reject it instead
        // of lying by omission.
        (None, None) => {
            if let Some(path) = &args.output {
                bail!(
                    "--output `{}` has nothing to write without --emit or --target; \
                     add --emit <STAGE> to dump an IR or --target <TARGET> for codegen",
                    path.display()
                );
            }
            print_summary(&model, &result);
            Ok(())
        }
    }
}

fn invalidate_previous_compile_output(args: &CompileArgs) -> Result<()> {
    let Some(output) = args.output.as_deref() else {
        if args.target.is_none() {
            return Ok(());
        }
        let model = selected_model_name(&args.input)?;
        return target_manifest::invalidate_target_output(
            &model,
            args.target.as_deref().expect("target checked above"),
            None,
            args.phase.map(TemplateIr::from),
        );
    };

    if args.emit.is_some() {
        if output_names_input_file(output, Path::new(&args.input.model_file))? {
            bail!(
                "output path `{}` is the Modelica input file; refusing to invalidate the source",
                output.display()
            );
        }
        if output.is_dir() {
            bail!(
                "output path `{}` is a directory; --emit must write to a file \
                 (e.g. model.dae.mo)",
                output.display()
            );
        }
        if output.exists() {
            std::fs::remove_file(output)
                .with_context(|| format!("Invalidate previous output '{}'", output.display()))?;
        }
        return Ok(());
    }

    if let Some(target) = args.target.as_deref() {
        let model = selected_model_name(&args.input)?;
        target_manifest::invalidate_target_output(
            &model,
            target,
            Some(output),
            args.phase.map(TemplateIr::from),
        )?;
    }
    Ok(())
}

pub(crate) fn output_names_input_file(output: &Path, input: &Path) -> Result<bool> {
    let output = if output.exists() {
        std::fs::canonicalize(output)
            .with_context(|| format!("Resolve output path '{}'", output.display()))?
    } else {
        std::path::absolute(output)
            .with_context(|| format!("Resolve output path '{}'", output.display()))?
    };
    let input = std::fs::canonicalize(input)
        .with_context(|| format!("Resolve Modelica input '{}'", input.display()))?;
    Ok(output == input)
}

fn selected_model_name(args: &ModelInputArgs) -> Result<String> {
    match &args.options.model {
        Some(model) => Ok(model.clone()),
        None => infer_model_name(&args.model_file),
    }
}

/// An IR dump that stops before the DAE.
pub(crate) enum EarlyIrArtifact {
    /// The parser's syntax tree of the input file: no model selection and no
    /// name resolution, so it needs no source roots (SPEC_0007 Stage 1).
    Ast(Box<StoredDefinition>),
    /// The flattened model, with the selected model name its Modelica render
    /// is written under.
    Flat { flat: Box<FlatModel>, model: String },
}

fn run_early_ir_dump(
    artifact: &EarlyIrArtifact,
    json: bool,
    output: Option<PathBuf>,
) -> Result<()> {
    let rendered = match (artifact, json) {
        (EarlyIrArtifact::Ast(parsed), true) => serde_json::to_string_pretty(parsed)?,
        (EarlyIrArtifact::Ast(_), false) => {
            bail!("the AST has no lossless Modelica export; use `--emit ast-json`")
        }
        (EarlyIrArtifact::Flat { flat, .. }, true) => serde_json::to_string_pretty(flat)?,
        (EarlyIrArtifact::Flat { flat, model }, false) => {
            render_early_ir_as_modelica_flat(flat, model)?
        }
    };
    write_ir_dump(
        &rendered,
        match artifact {
            EarlyIrArtifact::Ast(_) => CompilePhase::Ast,
            EarlyIrArtifact::Flat { .. } => CompilePhase::Flat,
        },
        json,
        output,
    )
}

/// Dump the IR at `phase` as JSON (`--json`) or Modelica (default) to `output`
/// or stdout.
fn run_ir_dump(
    result: &CompilationResult,
    model: &str,
    phase: CompilePhase,
    json: bool,
    output: Option<PathBuf>,
) -> Result<()> {
    let rendered = if json {
        result.to_ir_json(phase.into())?
    } else {
        render_ir_as_modelica(result, model, phase)?
    };

    write_ir_dump(&rendered, phase, json, output)
}

fn write_ir_dump(
    rendered: &str,
    phase: CompilePhase,
    json: bool,
    output: Option<PathBuf>,
) -> Result<()> {
    match output {
        Some(path) => {
            // An --emit dump is a single file; catch `-o <dir>` with a friendly
            // message instead of a bare OS error 21, matching `sim --output`'s
            // guard.
            if path.is_dir() {
                bail!(
                    "output path `{}` is a directory; --emit must write to a file \
                     (e.g. model.dae.mo)",
                    path.display()
                );
            }
            std::fs::write(&path, rendered).with_context(|| format!("write {}", path.display()))?;
            eprintln!(
                "wrote {:?} IR ({}) to {}",
                phase,
                if json { "json" } else { "modelica" },
                path.display()
            );
        }
        None => {
            print!("{rendered}");
            if !rendered.ends_with('\n') {
                println!();
            }
        }
    }
    Ok(())
}

fn render_early_ir_as_modelica_flat(flat: &FlatModel, model: &str) -> Result<String> {
    let template = rumoca_compile::codegen::templates::builtin_template_source(
        "flat-modelica",
        "flat_modelica.mo.jinja",
    )
    .ok_or_else(|| anyhow::anyhow!("missing built-in flat-modelica template"))?;
    target_manifest::validate_builtin_flat_dump(flat, "flat-modelica")?;
    let model_identifier = model.replace('.', "_");
    render_flat_template_with_name(flat, template, &model_identifier).map_err(Into::into)
}

/// Render the IR at `phase` back to equivalent Modelica via the built-in
/// `*-modelica` templates.
fn render_ir_as_modelica(
    result: &CompilationResult,
    model: &str,
    phase: CompilePhase,
) -> Result<String> {
    let (target, template_file) = match phase {
        CompilePhase::Ast => {
            bail!("the AST has no lossless Modelica export; use `--emit ast-json`")
        }
        CompilePhase::Flat => ("flat-modelica", "flat_modelica.mo.jinja"),
        CompilePhase::Dae => ("dae-modelica", "dae_modelica.mo.jinja"),
        CompilePhase::Solve => {
            bail!("the solve IR has no Modelica form; use `--phase solve --json`")
        }
    };
    let template =
        rumoca_compile::codegen::templates::builtin_template_source(target, template_file)
            .ok_or_else(|| anyhow::anyhow!("missing built-in {target} template"))?;
    target_manifest::validate_builtin_dump(result, target)?;
    let model_identifier = model.replace('.', "_");
    result
        .render_template_str_with_name_and_ir(template, &model_identifier, phase.into())
        .map_err(Into::into)
}

fn run_sim(args: SimCommandArgs) -> Result<()> {
    match args.command {
        #[cfg(feature = "scheduled-sim")]
        Some(SimSubcommand::Check(check_args)) => run_config_check(check_args),
        #[cfg(feature = "scheduled-sim")]
        Some(SimSubcommand::Init) => run_config_init(),
        Some(SimSubcommand::Bench(bench_args)) => sim_bench::run_sim_bench(bench_args),
        #[cfg(not(feature = "scheduled-sim"))]
        Some(_) => bail!(
            "this rumoca binary was built without scheduled scheduled simulation support; \
             rebuild with --features=scheduled-sim"
        ),
        None if args.config.is_some() => {
            #[cfg(feature = "scheduled-sim")]
            {
                run_configured_simulation(args)
            }
            #[cfg(not(feature = "scheduled-sim"))]
            {
                let _ = args;
                bail!(
                    "this rumoca binary was built without scheduled scheduled simulation support; \
                     rebuild with --features=scheduled-sim"
                )
            }
        }
        None => run_direct_simulation(args),
    }
}

fn run_direct_simulation(args: SimCommandArgs) -> Result<()> {
    let input = args.direct_input()?;
    init_debug_tracing(&args.diagnostics)?;
    let (result, model) = compile_dae_with_inferred_model(&input, args.diagnostics.verbose)?;
    if let Some(kind) = args.inspect {
        let workspace_root = discover_workspace_root_for_model_file(&input.model_file);
        return run_sim_inspection(&args, kind, &result, &model, workspace_root.as_deref());
    }
    let result = simulation_input(result);
    let workspace_root = discover_workspace_root_for_model_file(&input.model_file);
    let solver = simulate_solver_or_auto(args.solver, result.experiment_solver.as_deref())?;
    if args.serve_stdio {
        let mut opts = direct_sim_options(
            sim_window(&args, &result),
            args.dt,
            solver.into(),
            args.atol,
            args.rtol,
        );
        opts.initial_inputs = args.initial_inputs.clone();
        return serve_stdio_session(result.dae.as_ref(), opts);
    }
    run_simulation(SimulationRun {
        dae: result.dae.as_ref(),
        model: &model,
        window: sim_window(&args, &result),
        dt: args.dt,
        atol: args.atol,
        rtol: args.rtol,
        solver_mode: solver.into(),
        solver_label: solver.as_label(),
        output: args.output.as_deref(),
        workspace_root: workspace_root.as_deref(),
    })
}

fn inspect_at_spec(at: Option<&str>) -> &str {
    at.unwrap_or_default()
}

/// Resolve the solver for a direct run: `--solver` if given, else the model's
/// `experiment(Solver = "...")` annotation, else `auto`.
///
/// The annotation is free text, so it is resolved through the same authority
/// every other surface uses and an unrunnable name is reported here. Honoring
/// only the names this tree runs is what makes the annotation meaningful: the
/// PDE method-of-lines examples annotate `Solver = "rk-like"` because they are
/// explicit / artificial-compressibility schemes the implicit auto path cannot
/// step, and silently ignoring a misspelling of that would run them on the
/// solver they specifically asked not to use.
pub(crate) fn simulate_solver_or_auto(
    solver: Option<SimulateSolverMode>,
    experiment_solver: Option<&str>,
) -> Result<SimulateSolverMode> {
    // An explicit `--solver` always wins, and clap has already validated it.
    if let Some(solver) = solver {
        return Ok(solver);
    }
    let Some(name) = experiment_solver else {
        return Ok(SimulateSolverMode::Auto);
    };
    Ok(match rumoca_core::canonical_solver_name(name)? {
        "rk-like" => SimulateSolverMode::RkLike,
        "velimplicit" => SimulateSolverMode::VelImplicit,
        "fixed-step" => SimulateSolverMode::FixedStep,
        "bdf" => SimulateSolverMode::Bdf,
        _ => SimulateSolverMode::Auto,
    })
}

fn run_lint(args: LintArgs) -> Result<()> {
    validate_explicit_target_paths(&args.paths)?;
    let paths = normalize_target_paths(&args.paths);
    let cli_overrides = PartialLintOptions {
        min_level: args.min_level.map(Into::into),
        disabled_rules: (!args.disable_rules.is_empty()).then_some(args.disable_rules.clone()),
        warnings_as_errors: args.warnings_as_errors.then_some(true),
        max_messages: args.max_messages,
    };

    let files = collect_modelica_files(&paths);
    if files.is_empty() {
        eprintln!("No .mo files found");
        return Ok(());
    }

    let mut shown_messages = Vec::<(LintMessage, bool)>::new();
    let mut total_message_count = 0usize;
    let mut io_errors = 0usize;
    for file in &files {
        let source = match std::fs::read_to_string(file) {
            Ok(v) => v,
            Err(e) => {
                eprintln!("Error reading {}: {e}", file.display());
                io_errors += 1;
                continue;
            }
        };
        let file_label = file.to_string_lossy().to_string();
        let options = lint_options_for_file(file, &cli_overrides)?;
        let mut messages = rumoca_tool_lint::lint(&source, &file_label, &options);
        total_message_count += messages.len();
        messages.truncate(options.max_messages);
        shown_messages.extend(
            messages
                .into_iter()
                .map(|message| (message, options.warnings_as_errors)),
        );
    }

    for (message, _) in &shown_messages {
        let suggestion = lint_suggestion_suffix(message.suggestion.as_deref());
        println!(
            "{}:{}:{} [{}] {} ({}){}",
            message.file,
            message.line,
            message.column,
            message.level,
            message.message,
            message.rule,
            suggestion
        );
    }

    let error_count = shown_messages
        .iter()
        .filter(|(message, warnings_as_errors)| {
            message.level >= LintLevel::Error
                || (*warnings_as_errors && message.level == LintLevel::Warning)
        })
        .count()
        + io_errors;
    let warning_count = shown_messages
        .iter()
        .filter(|(message, _)| message.level == LintLevel::Warning)
        .count();

    eprintln!(
        "{} files linted | {} messages (shown: {}) | errors={} warnings={} io_errors={}",
        files.len(),
        total_message_count,
        shown_messages.len(),
        error_count,
        warning_count,
        io_errors
    );

    if error_count > 0 {
        std::process::exit(1);
    }
    Ok(())
}

/// Print the build identity this binary and the Python binding share.
///
/// The identity is deliberately absent rather than a placeholder when the build
/// could not determine it, so a consumer comparing the two artifacts skips the
/// check instead of comparing two equal placeholders and concluding they match.
fn run_build_info() -> Result<()> {
    let Some(identity) = rumoca_tool_build_info::build_identity() else {
        anyhow::bail!(
            "build identity unavailable: this binary was built without commit \
             information, so it cannot be compared against another artifact"
        );
    };
    println!("{identity}");
    Ok(())
}

fn lint_options_for_file(file: &Path, cli_overrides: &PartialLintOptions) -> Result<LintOptions> {
    let config_dir = file.parent().unwrap_or(Path::new("."));
    match rumoca_tool_lint::load_config_from_dir(config_dir)
        .map_err(|e| anyhow::anyhow!("Failed to load lint config: {e}"))?
    {
        Some(options) => Ok(options.merge(cli_overrides.clone())),
        None => Ok(LintOptions::default().merge(cli_overrides.clone())),
    }
}

fn lint_suggestion_suffix(suggestion: Option<&str>) -> String {
    match suggestion {
        Some(suggestion) => format!(" | suggestion: {suggestion}"),
        None => String::new(),
    }
}

fn compile_with_inferred_model(
    args: &ModelInputArgs,
    verbose: bool,
) -> Result<(CompilationResult, String)> {
    ensure_model_file_readable(&args.model_file)?;
    let model = selected_model_name(args)?;
    let source_roots = merged_source_root_paths(&args.options.source_roots);

    let compiler = Compiler::new()
        .model(&model)
        .verbose(verbose)
        .retain_parameter_guards(args.options.retain_parameter_guards)
        .numerics(args.options.numerics)
        .source_roots(&source_roots);
    let result = compiler.compile_file(&args.model_file)?;
    Ok((result, model))
}

/// Build the AST or Flat dump for `--emit`. The AST stage is the parser's
/// output for the named file alone, so it skips model inference and source
/// roots; the Flat stage selects the model and resolves its closure.
fn compile_early_ir_with_inferred_model(
    args: &ModelInputArgs,
    phase: CompilePhase,
    verbose: bool,
) -> Result<EarlyIrArtifact> {
    ensure_model_file_readable(&args.model_file)?;
    match phase {
        CompilePhase::Ast => {
            let parsed = Compiler::new()
                .verbose(verbose)
                .parse_file(&args.model_file)?;
            Ok(EarlyIrArtifact::Ast(Box::new(parsed)))
        }
        CompilePhase::Flat => {
            let model = selected_model_name(args)?;
            let source_roots = merged_source_root_paths(&args.options.source_roots);
            let compiler = Compiler::new()
                .model(&model)
                .verbose(verbose)
                .retain_parameter_guards(args.options.retain_parameter_guards)
                .numerics(args.options.numerics)
                .source_roots(&source_roots);
            let flat = compiler.compile_file_flat(&args.model_file)?;
            Ok(EarlyIrArtifact::Flat {
                flat: Box::new(flat),
                model,
            })
        }
        CompilePhase::Dae | CompilePhase::Solve => {
            bail!("internal error: early IR compile requested for {phase:?}")
        }
    }
}

pub(crate) fn compile_dae_with_inferred_model(
    args: &ModelInputArgs,
    verbose: bool,
) -> Result<(DaeCompilationResult, String)> {
    ensure_model_file_readable(&args.model_file)?;
    let model = selected_model_name(args)?;
    let source_roots = merged_source_root_paths(&args.options.source_roots);

    let compiler = Compiler::new()
        .model(&model)
        .verbose(verbose)
        .retain_parameter_guards(args.options.retain_parameter_guards)
        .numerics(args.options.numerics)
        .source_roots(&source_roots);
    let result = compiler.compile_file_dae(&args.model_file)?;
    Ok((result, model))
}

/// `result` for a caller that only simulates it: the flat model is released.
///
/// Simulation reads the DAE and the experiment annotations of a compile
/// result, never its flat model, which holds every scalarized equation and so
/// grows with the model. Released before preparation, it no longer stays
/// alive beside the solve IR and the compiled code through the whole run.
pub(crate) fn simulation_input(mut result: DaeCompilationResult) -> DaeCompilationResult {
    result.flat = std::sync::Arc::default();
    result
}

/// In-memory counterpart to [`compile_with_inferred_model`]: compile `source`
/// (keyed under `options`/`file_name`) without touching disk, inferring the
/// model when `options.model` is absent. Used by the value-returning entrypoints.
pub(crate) fn compile_str_with_inferred_model(
    source: &str,
    file_name: &str,
    options: &ModelOptions,
    verbose: bool,
) -> Result<(CompilationResult, String)> {
    let (compiler, model) = compiler_for_source(source, file_name, options, verbose)?;
    let result = compiler.compile_str(source, file_name)?;
    Ok((result, model))
}

/// In-memory counterpart to [`compile_early_ir_with_inferred_model`].
pub(crate) fn compile_str_early_ir_with_inferred_model(
    source: &str,
    file_name: &str,
    options: &ModelOptions,
    phase: CompilePhase,
    verbose: bool,
) -> Result<EarlyIrArtifact> {
    match phase {
        CompilePhase::Ast => {
            let parsed = Compiler::new()
                .verbose(verbose)
                .parse_str(source, file_name)?;
            Ok(EarlyIrArtifact::Ast(Box::new(parsed)))
        }
        CompilePhase::Flat => {
            let (compiler, model) = compiler_for_source(source, file_name, options, verbose)?;
            let flat = compiler.compile_str_flat(source, file_name)?;
            Ok(EarlyIrArtifact::Flat {
                flat: Box::new(flat),
                model,
            })
        }
        CompilePhase::Dae | CompilePhase::Solve => {
            bail!("internal error: early IR compile requested for {phase:?}")
        }
    }
}

/// In-memory counterpart to [`compile_dae_with_inferred_model`].
pub(crate) fn compile_str_dae_with_inferred_model(
    source: &str,
    file_name: &str,
    options: &ModelOptions,
    verbose: bool,
) -> Result<(DaeCompilationResult, String)> {
    let (compiler, model) = compiler_for_source(source, file_name, options, verbose)?;
    let result = compiler.compile_str_dae(source, file_name)?;
    Ok((result, model))
}

/// Parse one `--input NAME=VALUE` initial input.
fn parse_initial_input(text: &str) -> std::result::Result<(String, f64), String> {
    let (name, value) = text
        .split_once('=')
        .ok_or_else(|| format!("expected NAME=VALUE, got `{text}`"))?;
    let value = value
        .trim()
        .parse::<f64>()
        .map_err(|error| format!("input `{name}` value `{value}` is not a number: {error}"))?;
    Ok((name.trim().to_owned(), value))
}

/// `sim --serve-stdio`: drive one session from JSON-lines commands on stdin.
///
/// Stdout carries only protocol events; the process exits with the status of
/// how the controller ended the session (`0` after `close`).
fn serve_stdio_session(dae: &Dae, opts: SimOptions) -> Result<()> {
    let mut session = rumoca_sim::SimulationSession::new(dae, opts)
        .map_err(|error| simulation_failure_error(error, Some(dae.source_map())))?;
    let exit = rumoca_sim::serve_session(
        &mut session,
        std::io::stdin().lock(),
        &mut std::io::stdout().lock(),
    )?;
    match exit {
        rumoca_sim::SessionServeExit::Closed => Ok(()),
        ended => {
            eprintln!("rumoca sim --serve-stdio: session ended without close ({ended:?})");
            std::process::exit(ended.exit_code())
        }
    }
}

struct SimulationRun<'a> {
    dae: &'a Dae,
    model: &'a str,
    window: (f64, f64),
    dt: Option<f64>,
    atol: Option<f64>,
    rtol: Option<f64>,
    solver_mode: SimSolverMode,
    solver_label: &'a str,
    output: Option<&'a str>,
    workspace_root: Option<&'a Path>,
}

fn run_simulation(run: SimulationRun<'_>) -> Result<()> {
    // Validate the report path before spending a full solve on it: `sim`'s
    // --output is the HTML report *file*, not a directory.
    if let Some(output) = run.output
        && Path::new(output).is_dir()
    {
        bail!(
            "output path `{output}` is a directory; sim --output must be a file (e.g. report.html)"
        );
    }

    // Scenario configs carry the solver as free text, so this is where a name
    // this tree cannot run is reported rather than quietly replaced.
    validate_solver_label(run.solver_label)?;
    let opts = direct_sim_options(run.window, run.dt, run.solver_mode, run.atol, run.rtol);

    eprintln!("Simulating {} to t={}...", run.model, run.window.1);
    // On a non-finite-suggestive failure (e.g. a model divide-by-zero showing up
    // as "step size too small"), this re-runs once with NaN tracing so the
    // offending variable(s) are named for the user.
    let sim = projection_report::simulate(run.dae, &opts)
        .map_err(|error| simulation_failure_error(error, Some(run.dae.source_map())))?;
    eprintln!(
        "Simulation complete: {} time points, {} variables",
        sim.times.len(),
        sim.names.len()
    );
    for diagnostic in &sim.diagnostics {
        eprintln!(
            "warning[{}]: t={}: {}",
            diagnostic.code, diagnostic.time, diagnostic.message
        );
    }
    let projection_fallbacks = projection_report::report_projection_fallbacks();

    let out_path = match run.output {
        Some(p) => PathBuf::from(p),
        None => PathBuf::from(format!("{}_results.html", run.model)),
    };
    // `-o` must honor the requested format: writing HTML into a `.csv` file
    // silently hands the user a broken artifact.
    let extension = out_path
        .extension()
        .map(|ext| ext.to_string_lossy().to_ascii_lowercase());
    match extension.as_deref() {
        Some("html") | None => {}
        Some("csv") => {
            rumoca_sim::report::write_csv_results(&sim, &out_path)?;
            println!("{}", out_path.display());
            return Ok(());
        }
        Some(other) => {
            anyhow::bail!(
                "unsupported simulation output extension `.{other}` for `{}`: \
                 use `.html` for the report or `.csv` for raw results",
                out_path.display()
            );
        }
    }
    let request_summary = SimulationRequestSummary {
        solver: run.solver_label.to_string(),
        t_start: opts.t_start,
        t_end: opts.t_end,
        dt: opts.dt,
        rtol: opts.rtol,
        atol: opts.atol,
    };
    let metrics = projection_report::run_metrics(projection_fallbacks);
    rumoca_sim::report::write_html_report(
        &sim,
        run.model,
        &out_path,
        &request_summary,
        &metrics,
        run.workspace_root,
    )?;
    // Human progress lines above went to stderr; the report path is the sole
    // stdout line so `report=$(rumoca sim model.mo)` captures just the artifact
    // path. Keep it bare/unlabeled for that reason.
    println!("{}", out_path.display());

    Ok(())
}

/// Check that a solver label names a solver this tree runs.
///
/// `--solver` is validated by clap against its value enum, but a label can also
/// arrive as free text from a scenario config's `sim.solver`, and neither route
/// is checked anywhere else. An unrecognized name is reported with the valid set
/// rather than dropped — dropping it would leave whichever solver was already in
/// effect running under a name the user did not ask for.
pub(crate) fn validate_solver_label(solver_label: &str) -> Result<()> {
    rumoca_core::canonical_solver_name(solver_label)
        .map(|_| ())
        .map_err(anyhow::Error::from)
}

// Structured, value-returning entrypoints (`compile_to_value`,
// `simulate_to_value`) for the Python `cli` binding live in a child module so
// `cli.rs` stays focused on argument parsing + the binary's print/write
// dispatch. The child reuses this module's private compute helpers via `super::`.
pub use simulation_failure::SimulationFailure;
pub(crate) use simulation_failure::simulation_failure_error;
pub use value::{compile_to_value, simulate_to_value};
