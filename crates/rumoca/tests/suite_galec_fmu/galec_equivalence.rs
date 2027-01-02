//! GALEC three-leg differential-execution harness (SPEC_0034 GAL-027/GAL-038).
//!
//! Compare the generated C and GALEC evaluator tick by tick. Include a
//! Modelica reference wherever the source simulator supports the fixture.
//! Individual cases document missing legs and independent expected values.
//!
//! 1. **Generated C.** The `embedded-c-galec` artifacts are rendered
//!    in-process from the fixture's projected package; the generated C is
//!    compiled (`cc -Wall -Werror`), linked (`-lm`), and run through a
//!    per-fixture driver that prints every compared block output plus the
//!    eFMI `ErrorSignalStatus` as one CSV line after `startup`, after
//!    `recalibrate`, and per `dostep` tick.
//! 2. **The `rumoca-eval-galec` oracle.** The checked `AlgorithmCodePackage`
//!    used to lower the C target’s Solve block is interpreted over the same
//!    `Startup`/`Recalibrate`/`DoStep` schedule. This is the independent
//!    proof oracle GAL-027 requires; without a consumer it never ran, and a
//!    C-vs-reference comparison alone is self-confirming for any defect the
//!    projection and the template share.
//! 3. **The Modelica reference.** The fixture is simulated in-process by
//!    Rumoca's own solver (`rumoca_sim::simulate_dae`) — checked source
//!    semantics — and read at the aligned sample time.
//!
//! **One projection, one shared object (be precise about what leg 2 proves).**
//! [`project_embedded_c`] projects each fixture once and retains the
//! [`AlgorithmCodePackage`]. [`render_target_artifacts`] passes the package
//! and its Solve refinement to `AlgorithmCodeTemplateRenderer` for the
//! `ir = "algorithm-block"` target. The oracle interprets the same package. A
//! C-vs-oracle divergence is therefore a divergence between the template's C
//! and explicit GALEC semantics over one shared object, and can never be an
//! artifact of two independent lowerings.
//!
//! **The CLI is a separate plumbing smoke.** Because the executing legs no
//! longer run the CLI, the differential tests also run `rumoca compile
//! --target embedded-c-galec` in a child process and byte-compare each
//! emitted file against the in-process render
//! ([`assert_cli_emits_the_rendered_bytes`]); a mismatch fails with a diff
//! excerpt. That equality is what carries the differential result over to the
//! shipped path: it proves the CLI's projection → renderer plumbing produced
//! exactly the artifact the two executing legs were compared on. It is a
//! byte comparison and nothing more — CLI behaviour *after* the write
//! (packaging, completion messages, exit-code policy, diagnostics) is
//! `cli_target_embedded_c_galec`'s job, not this harness's.
//!
//! **Alignment (empirically grounded against `simulate_dae`).** The block
//! life-cycle is `startup` (seeds state) then one `dostep` per fixed sample
//! tick. Both executing legs are compared after `startup` and after
//! `recalibrate` as well, so a seeding or re-tuning divergence cannot hide in
//! the un-observed prologue. For `when sample(t0, period)` the first tick
//! fires *at* `t0`
//! (verified: `sample(0.0, 0.1)` makes `count = 1` at `t = 0`), so the
//! j-th `dostep` (j = 1..N) corresponds to the sample at `t_j = t0 +
//! (j-1)*period`. The reference is read at the strictly-interior hold-
//! interval midpoint `t0 + (j-1)*period + period/2` via a right-continuous
//! hold, so both sides carry the post-tick value regardless of where the
//! solver plants event rows. The startup seed is never compared against the
//! reference (for a `t0 = 0` model no reference row equals it).
//!
//! `cc` is a hard dependency: a missing compiler FAILS, never skips
//! (SPEC_0034 GAL-012). The generated condition vector `c[1]` is
//! projection-internal and absent from the emitted C, so it is never
//! compared — only manifest outputs/states that exist as C struct fields.
//!
//! **Signal/error channel.** Every driver row ends with
//! `self->rumoca_galec_error_signal_status`, and the oracle's
//! `active_signals()` set is folded into that same bit encoding, so the
//! §3.2.5 signal machinery is compared on every fixture and every lifecycle
//! observation — not only on the fixture that raises one
//! (`embedded_c_nan_comparison_signals_match_the_galec_oracle`). This channel
//! exists on the two executing legs only: `simulate_dae` has no
//! `ErrorSignalStatus`, so the reference leg is compared on values alone and
//! is never evidence about signals.
//!
//! Fixtures here are original works authored for the Rumoca test suite; no
//! third-party Modelica sources (e.g. the Modelica Standard Library) are
//! copied. The IIR difference equation `y[k] = a*y[k-1] + b*u[k]` is a
//! standard textbook form, not copyrightable content.

mod array_stores;
mod call_placement;
mod declared_ranges;
mod discrete_ticks;
mod row_dependencies;
mod shared_calls;
mod staging;

use std::borrow::Cow;
use std::fs;
use std::path::{Path, PathBuf};
use std::process::Command;

use rumoca_compile::codegen::targets::{TargetBundle, TargetTemplateSource};
use rumoca_eval_galec::{Evaluator, IntegerDomain, Value};
use rumoca_ir_galec::package::AlgorithmCodePackage;
use rumoca_phase_codegen::AlgorithmCodeTemplateRenderer;
use rumoca_phase_galec::{GalecInput, GalecOptions, lower_to_algorithm_code};
use rumoca_sim::{SimOptions, SimResult, simulate_dae};

// The shared helpers are declared once by the umbrella binary
// that owns this file (see `suite_galec_fmu/main.rs`), so the sibling suites share one
// copy instead of compiling the same file several times per binary.
use super::{cc_support, cli_support};

// The Solve refinement suite consumes the same Modelica inputs.
pub(super) use array_stores::GUARDED_SCATTER;
pub(super) use call_placement::{BRANCH_ALIAS_SHARED_CALL, PASS_THROUGH_WRAPPER};
pub(super) use declared_ranges::{
    ENTRY_CLAMP, LIMIT_SMOKE, RANGE_MATRIX, STARTUP_INPUT_SCOPE, UNBOUNDED_LIMIT,
};
pub(super) use discrete_ticks::{
    ARRAY_FUNCTION, DISCRETE_IIR, EQUIV_COUNTER, MULTIRATE_COUNTER, NAN_SIGNAL,
};
pub(super) use row_dependencies::{
    ELIMINATION_ORDER, EXCHANGE_ROWS, SHIFT_ROWS, SUBSTITUTED_SCRATCH_ELIMINATION,
};
pub(super) use shared_calls::{
    CONDITIONAL_SHARED_CALL, GUARDED_SHARED_CALL, SHARED_CALL_ORDER, SHARED_TUPLE_CALL,
};
pub(super) use staging::{DESTINATION_ALIAS, STAGED_GUARD};

/// How a compared block field is checked against the reference.
#[derive(Clone, Copy)]
enum FieldKind {
    /// Discrete Integer state: exact on both sides (`i64` round-trip).
    Integer,
    /// Discrete Real state: `|c - ref| <= ATOL + RTOL*|ref|`.
    Real,
}

/// A block output compared per tick: its reference name in `SimResult.names`
/// (equal to the C struct field name for these fixtures) and its check kind.
///
/// The same string addresses the GALEC declaration in the oracle: a Modelica
/// element name `y[1]` is the checked GALEC array `y` at one-based element 1
/// (see [`split_subscript`]).
struct Field {
    name: &'static str,
    kind: FieldKind,
}

impl Field {
    const fn real(name: &'static str) -> Self {
        Self {
            name,
            kind: FieldKind::Real,
        }
    }
}

const ATOL: f64 = 2.0e-6;
const RTOL: f64 = 2.0e-6;

/// The target both executing legs are built from. The C leg passes it to
/// `rumoca compile --target`; the oracle reads its manifest for the Integer
/// domain (see [`target_integer_domain`]), so one string names one target.
const EMBEDDED_C_TARGET: &str = "embedded-c-galec";

/// Tolerance for the `rumoca-eval-galec` <-> generated-C leg.
///
/// **This is not float32 profile parity, and this harness must not be read as
/// evidence of it.** SPEC_0034 GAL-024 requires one float32-profile evaluator
/// that rounds *every* Real operation; `rumoca-eval-galec` does not implement
/// that rounding — `Value::Real` is an `f64` and
/// `interpreter.rs::scalar_binary` applies bare `f64` `+ - * / powf`. The
/// generated C, by contrast, is binary32 throughout: `float` struct fields and
/// locals, `f`-suffixed Real literals, and the `f` math variants
/// (`powf`/`sqrtf`/`sinf`/…) selected by `embedded-c-galec/model.c.jinja`.
///
/// So the two legs differ by *accumulated* binary32 representation error over
/// a tick schedule, not by a single rounding, and the honest bound is
/// proportional to `f32::EPSILON`. Measured worst case over these fixtures'
/// tick counts is ~5e-8 relative (the IIR at tick 4); 8 ulp of binary32 keeps
/// a ~20x margin without hiding a real semantic divergence — a wrong
/// recurrence, a dropped statement, or a mis-ordered clock lattice all move
/// the value by far more than this. Tighten it to exact equality the moment
/// GAL-024's rounding evaluator lands; do NOT loosen it to make a fixture
/// pass.
const F32_PROFILE_ATOL: f64 = 8.0 * f32::EPSILON as f64;
const F32_PROFILE_RTOL: f64 = 8.0 * f32::EPSILON as f64;

/// The predefined `NAN` bit, as `embedded-c-galec/model.c.jinja` encodes it.
const NAN_SIGNAL_BIT: u32 = 4;

/// The eFMI predefined `ErrorSignalStatus` bits, in the exact encoding
/// `embedded-c-galec/model.c.jinja` emits into
/// `self->rumoca_galec_error_signal_status`. The oracle reports signals by
/// name, so this table is what makes the two legs comparable.
const SIGNAL_BITS: [(&str, u32); 6] = [
    ("INVALID_ARGUMENT", 1),
    ("OVERFLOW", 2),
    ("NAN", NAN_SIGNAL_BIT),
    ("SOLVE_LINEAR_EQUATIONS_FAILED", 8),
    ("NO_SOLUTION_FOUND", 16),
    ("UNSPECIFIED_ERROR", 32),
];

/// One block-method return as observed at an executing leg: the compared field
/// values in `Field` order plus the `ErrorSignalStatus` bitmask that method
/// raised. Both the generated C and the oracle report in this shape, after
/// `Startup`, after `Recalibrate`, and after every `DoStep`.
struct Tick {
    values: Vec<f64>,
    status: u32,
}

/// One executing leg's whole block life-cycle. `Startup` and `Recalibrate`
/// are observations in their own right — a block that seeds the wrong state or
/// re-tunes it differently in C than in GALEC is a real divergence even when
/// the `DoStep` recurrence later washes it out — so they are compared C vs
/// oracle just like the ticks. They are not compared against the Modelica
/// reference: `simulate_dae` has no block life-cycle to align them to (see the
/// module docs).
struct Run {
    startup: Tick,
    recalibrate: Tick,
    steps: Vec<Tick>,
}

/// Reference value of `name` at the last recorded sample at or before `t`
/// (right-continuous hold). Panics if `name` is absent — a missing signal is
/// a hard failure, never a silent skip (SPEC_0008).
fn value_at(sim: &SimResult, name: &str, t: f64) -> f64 {
    let idx = sim
        .names
        .iter()
        .position(|candidate| candidate == name)
        .unwrap_or_else(|| panic!("reference must record `{name}`; names = {:?}", sim.names));
    let values = &sim.data[idx];
    let mut held = values[0];
    for (i, &time) in sim.times.iter().enumerate() {
        if time <= t + 1.0e-9 {
            held = values[i];
        } else {
            break;
        }
    }
    held
}

// ===========================================================================
// The single projection both executing legs consume.
// ===========================================================================

/// One rendered `[[files]]` entry: the rendered output `path` (relative to the
/// output directory) and the exact text the template produced.
pub(super) struct RenderedFile {
    pub(super) path: String,
    pub(super) content: String,
}

/// A fixture lowered **once** into a checked GALEC package, together with the
/// `embedded-c-galec` artifacts rendered from that same package handle.
///
/// Both executing legs read out of this one value: [`write_rendered`] puts
/// `files` on disk for the C leg to compile, and [`oracle_ticks`] builds its
/// `Evaluator` on `package`'s checked block. Nothing here re-lowers.
struct Projection {
    /// The on-disk fixture this package was lowered from. The CLI smoke
    /// compiles *this* path, so both sides see one source identity
    /// (`SourceId::from_source_name` hashes the file name, and the generated
    /// C prints it in its `Modelica trace:` comments).
    fixture: PathBuf,
    package: AlgorithmCodePackage,
    files: Vec<RenderedFile>,
}

impl Projection {
    /// The rendered text of one artifact, by its rendered path. A missing
    /// path is a hard failure — an in-source assertion that silently matched
    /// nothing would be worse than no assertion.
    fn rendered(&self, path: &str) -> &str {
        self.files
            .iter()
            .find(|file| file.path == path)
            .map(|file| file.content.as_str())
            .unwrap_or_else(|| {
                panic!(
                    "no rendered artifact `{path}`; rendered = {:?}",
                    self.files.iter().map(|f| &f.path).collect::<Vec<_>>()
                )
            })
    }
}

/// The `embedded-c-galec` bundle, shared by the renderer and the Integer
/// domain reader so one target string names one target.
fn target_bundle() -> TargetBundle {
    TargetBundle::builtin(EMBEDDED_C_TARGET)
        .unwrap_or_else(|| panic!("`{EMBEDDED_C_TARGET}` must be a builtin target"))
}

/// Write the fixture into `work_dir`, lower it to a checked GALEC package, and
/// render the target's artifacts from that exact package instance.
///
/// The fixture goes to disk first and is compiled *by path* rather than from
/// the in-memory string, because the CLI smoke must be able to hand the same
/// path to `rumoca compile`: the source name is what fixes `SourceId`, and the
/// generated C embeds it in every `Modelica trace:` comment, so a different
/// spelling would make the byte comparison fail on identity rather than on
/// plumbing.
///
/// Every failure is a hard panic: a fixture that will not compile, will not
/// project, or will not render is not a skip.
fn project_embedded_c(work_dir: &Path, model: &str, source: &str) -> Projection {
    let fixture = cli_support::write_fixture(work_dir, model, source);
    let compiled = rumoca::Compiler::new()
        .model(model)
        .compile_path(&fixture)
        .expect("fixture model should compile");
    let package = lower_to_algorithm_code(
        &GalecInput::new(&compiled.dae, model),
        &GalecOptions::default(),
    )
    .unwrap_or_else(|errors| panic!("GALEC projection must accept {model}: {errors:?}"));
    let files = render_target_artifacts(&package, compiled.dae.source_map(), model);
    Projection {
        fixture,
        package,
        files,
    }
}

/// Render every `[[files]]` entry the `embedded-c-galec` manifest declares
/// from one renderer over `package` — the in-process twin of the
/// `AlgorithmCode` arm of `rumoca`'s `render_target_files`, which builds the
/// same `AlgorithmCodeTemplateRenderer` and renders each entry's `path`
/// template and body template through it.
///
/// The artifact facts (`ArtifactRenderContext`: session identities, checksum
/// edges) are `()` here because they live behind `rumoca`'s private packaging
/// module. That substitution is fail-closed rather than assumed: the render
/// environment is strict-undefined, so a template that reads any artifact
/// field errors instead of rendering a blank, and
/// [`assert_cli_emits_the_rendered_bytes`] byte-compares this render against
/// the CLI's — which does pass the real facts — on every fixture.
pub(super) fn render_target_artifacts(
    package: &AlgorithmCodePackage,
    sources: &rumoca_core::SourceMap,
    model: &str,
) -> Vec<RenderedFile> {
    let bundle = target_bundle();
    let manifest = bundle
        .parse_manifest()
        .unwrap_or_else(|error| panic!("parse `{EMBEDDED_C_TARGET}` target.toml: {error}"));
    assert!(
        !manifest.files.is_empty(),
        "`{EMBEDDED_C_TARGET}` must declare rendered [[files]]"
    );
    // The target prints its C from the package's Solve refinement (#483).
    let profile = manifest
        .algorithm_block_profile()
        .unwrap_or_else(|error| panic!("{model}: target profile: {error}"));
    let block = rumoca_phase_solve::lower_algorithm_block(package, profile)
        .unwrap_or_else(|error| panic!("{model}: Solve refinement: {error}"));
    let renderer = AlgorithmCodeTemplateRenderer::with_solve_block(package, &block, sources)
        .unwrap_or_else(|error| {
            panic!("{model}: checked package must build a template renderer: {error}")
        });
    manifest
        .files
        .iter()
        .map(|file| RenderedFile {
            path: render_one(&renderer, &bundle, &file.path, model)
                .trim()
                .to_owned(),
            content: render_one(&renderer, &bundle, &file.template, model),
        })
        .collect()
}

/// Render one manifest string: a `[[files]] template` names a bundle
/// template, while a `[[files]] path` is itself the template text (the same
/// resolve-or-inline rule the shipped `algorithm_code_web_render` uses).
fn render_one(
    renderer: &AlgorithmCodeTemplateRenderer,
    bundle: &TargetBundle,
    template_or_path: &str,
    model: &str,
) -> String {
    let source = bundle
        .template_source(template_or_path)
        .unwrap_or(Cow::Borrowed(template_or_path));
    renderer
        .render_with_name_and_artifact(source.as_ref(), model, &())
        .unwrap_or_else(|error| panic!("{model}: render `{template_or_path}`: {error}"))
}

/// Put the in-process render on disk for the C leg, asserting the
/// `<Model>.h` / `<Model>.c` pair the drivers `#include` is present.
fn write_rendered(out_dir: &Path, model: &str, files: &[RenderedFile]) {
    fs::create_dir_all(out_dir).expect("create render output directory");
    for file in files {
        fs::write(out_dir.join(&file.path), &file.content)
            .unwrap_or_else(|error| panic!("write rendered `{}`: {error}", file.path));
    }
    for ext in ["h", "c"] {
        let path = out_dir.join(format!("{model}.{ext}"));
        assert!(path.is_file(), "missing generated {}", path.display());
    }
}

/// **CLI plumbing smoke (not one of the three legs).** Run the real
/// `rumoca compile --target embedded-c-galec` once, on the very fixture path
/// the projection was taken from, and require its emitted bytes to equal the
/// in-process render the executing legs were compared on.
///
/// Equality is the whole claim: it proves the CLI's own projection →
/// renderer path produced the same artifact, so the differential result above
/// transfers to the shipped path. Anything the CLI does after writing those
/// bytes is out of scope here.
fn assert_cli_emits_the_rendered_bytes(projection: &Projection, model: &str) {
    let work_dir = projection
        .fixture
        .parent()
        .expect("fixture path has a directory");
    let cli_out = work_dir.join("cli-out");
    let output = cli_support::run_compile_target(&projection.fixture, EMBEDDED_C_TARGET, &cli_out);
    assert!(
        output.status.success(),
        "`compile --target {EMBEDDED_C_TARGET}` failed for {model} (status {:?}).\nstderr:\n{}",
        output.status.code(),
        cli_support::strip_ansi(&String::from_utf8_lossy(&output.stderr))
    );
    for file in &projection.files {
        let path = cli_out.join(&file.path);
        let emitted = fs::read_to_string(&path)
            .unwrap_or_else(|error| panic!("CLI must emit {}: {error}", path.display()));
        assert!(
            emitted == file.content,
            "CLI-emitted `{}` differs from the in-process render the legs were \
             compared on (CLI projection/renderer plumbing regression):\n{}",
            file.path,
            first_difference(&file.content, &emitted)
        );
    }
}

/// A short, readable excerpt of where two renders first disagree.
fn first_difference(rendered: &str, emitted: &str) -> String {
    for (index, (want, got)) in rendered.lines().zip(emitted.lines()).enumerate() {
        if want != got {
            return format!(
                "  first differing line {}:\n    in-process: {}\n    CLI       : {}",
                index + 1,
                excerpt(want),
                excerpt(got)
            );
        }
    }
    format!(
        "  line counts differ: in-process {} vs CLI {} (common prefix identical)",
        rendered.lines().count(),
        emitted.lines().count()
    )
}

/// Clip one diff line so a long generated statement cannot bury the message.
fn excerpt(line: &str) -> String {
    const LIMIT: usize = 160;
    match line.char_indices().nth(LIMIT) {
        Some((cut, _)) => format!("{}…", &line[..cut]),
        None => line.to_owned(),
    }
}

/// Build+link the driver against the generated source and run it, returning
/// the whole observed life-cycle. Every driver prints
/// `<label>,<field0>,<field1>,…,<ErrorSignalStatus>`: first `startup`, then
/// `recalibrate`, then one row per `dostep` labelled with the 0-based tick
/// index. Labels are asserted against the expected sequence so a dropped,
/// duplicated, or reordered method call fails loudly.
///
/// **Both emitted translation units are linked.** The generated model source
/// is not self-contained: every whole-array move, fill and inner product in it
/// is a call into `rumoca_galec_kernels.c`, the model-independent kernel
/// library the target emits beside it (`target.toml` declares both, and its
/// completion message tells an integrator to compile both). Linking only the
/// model unit is what an integrator would get wrong, and leaving that out of
/// this harness let an unresolved kernel call read as a fixture failure.
fn run_c_ticks(out_dir: &Path, model: &str, driver: &str, n_fields: usize) -> Run {
    let driver_path = out_dir.join("main.c");
    fs::write(&driver_path, driver).expect("write driver");
    let program = out_dir.join("equiv_block");
    let source = out_dir.join(format!("{model}.c"));
    let kernels = out_dir.join(cc_support::GALEC_KERNEL_LIBRARY);
    assert!(
        kernels.is_file(),
        "the kernel library {} must be emitted beside the model unit",
        kernels.display()
    );

    let compile = cc_support::cc()
        .arg("-std=c99")
        .arg("-pedantic")
        .arg("-Wall")
        .arg("-Wextra")
        .arg("-Wconversion")
        .arg("-Wsign-conversion")
        .arg("-Werror")
        .arg("-o")
        .arg(&program)
        .arg(&driver_path)
        .arg(&source)
        .arg(&kernels)
        .arg("-lm")
        .output()
        .expect("run cc");
    assert!(
        compile.status.success(),
        "strict cc -std=c99 compile failed for {model}.\nstderr:\n{}\nsource:\n{}",
        String::from_utf8_lossy(&compile.stderr),
        fs::read_to_string(&source).unwrap_or_default()
    );

    let run = Command::new(&program)
        .output()
        .expect("run generated block");
    assert!(
        run.status.success(),
        "generated block driver for {model} exited with {:?}",
        run.status.code()
    );
    let stdout = String::from_utf8(run.stdout).expect("driver stdout is UTF-8");
    let mut rows = stdout.lines();
    let startup = parse_c_row(rows.next(), "startup", n_fields);
    let recalibrate = parse_c_row(rows.next(), "recalibrate", n_fields);
    let steps = rows
        .enumerate()
        .map(|(k, line)| parse_c_row(Some(line), &k.to_string(), n_fields))
        .collect();
    Run {
        startup,
        recalibrate,
        steps,
    }
}

/// Parse one driver row into a [`Tick`], checking its label is exactly the
/// `expected` one (`startup`, `recalibrate`, or the decimal `dostep` index).
/// Every column is mandatory: a missing row, a missing value, a short row, or
/// a stray extra column is a hard failure, never a silently dropped channel.
fn parse_c_row(line: Option<&str>, expected: &str, n_fields: usize) -> Tick {
    let line = line.unwrap_or_else(|| panic!("driver printed no `{expected}` row (short output)"));
    let mut columns = line.split(',');
    let label = columns
        .next()
        .unwrap_or_else(|| panic!("driver row `{expected}` is empty"));
    assert_eq!(
        label, expected,
        "driver row out of order (dropped/duplicated method call): {line:?}"
    );
    let values: Vec<f64> = (0..n_fields)
        .map(|i| {
            columns
                .next()
                .and_then(|s| s.parse().ok())
                .unwrap_or_else(|| {
                    panic!("driver row `{expected}` field {i} is missing/unparseable: {line:?}")
                })
        })
        .collect();
    let status: u32 = columns
        .next()
        .and_then(|s| s.parse().ok())
        .unwrap_or_else(|| {
            panic!("driver row `{expected}` has no ErrorSignalStatus column: {line:?}")
        });
    assert!(
        columns.next().is_none(),
        "driver row `{expected}` has more than {n_fields} fields + status: {line:?}"
    );
    Tick { values, status }
}

/// The in-process Rumoca reference: compile the fixture and simulate it, then
/// read each field at the aligned midpoint of every tick's hold interval.
fn reference_ticks(
    model: &str,
    source: &str,
    fields: &[Field],
    t0: f64,
    period: f64,
    n_ticks: usize,
) -> Vec<Vec<f64>> {
    let compiled = rumoca::Compiler::new()
        .model(model)
        .compile_str(source, &format!("{model}.mo"))
        .expect("reference model should compile");
    let sim = simulate_dae(
        &compiled.dae,
        &SimOptions {
            // Strictly past tick N so its hold interval is fully recorded;
            // tick N+1 lands on the boundary and is never queried.
            t_end: t0 + (n_ticks as f64) * period,
            dt: Some(period / 5.0),
            ..SimOptions::default()
        },
    )
    .expect("reference model should simulate");

    (1..=n_ticks)
        .map(|j| {
            let t = t0 + (j as f64 - 1.0) * period + period / 2.0;
            fields.iter().map(|f| value_at(&sim, f.name, t)).collect()
        })
        .collect()
}

/// Assert the C block reproduces the reference tick-for-tick, and that the
/// sequence is non-vacuous (strictly advancing on the first field, so a
/// seed-only or constant block cannot pass).
///
/// Each test calls [`assert_oracle_agrees`] *before* this: the oracle-vs-C leg
/// is the one GAL-027 adds, and running it first keeps it reported even while
/// a reference-leg alignment defect is outstanding, instead of being masked by
/// the earlier panic.
fn assert_equivalent(c_run: &Run, ref_ticks: &[Vec<f64>], fields: &[Field]) {
    let c_ticks = &c_run.steps;
    assert_eq!(c_ticks.len(), ref_ticks.len(), "tick count mismatch");
    assert!(c_ticks.len() >= 5, "need >= 5 ticks to be non-vacuous");

    for (j, (c_tick, ref_row)) in c_ticks.iter().zip(ref_ticks).enumerate() {
        let c_row = &c_tick.values;
        for (field, (&c, &r)) in fields.iter().zip(c_row.iter().zip(ref_row)) {
            match field.kind {
                FieldKind::Integer => {
                    assert!(
                        (r - r.round()).abs() < 1.0e-9,
                        "reference `{}` not integral at tick {}: {r}",
                        field.name,
                        j + 1
                    );
                    assert_eq!(
                        c as i64,
                        r.round() as i64,
                        "tick {} field `{}`: C {c} != reference {r}",
                        j + 1,
                        field.name
                    );
                }
                FieldKind::Real => {
                    let delta = (c - r).abs();
                    assert!(
                        delta <= ATOL + RTOL * r.abs(),
                        "tick {} field `{}`: C {c} vs reference {r}, delta {delta} exceeds tolerance",
                        j + 1,
                        field.name
                    );
                }
            }
        }
    }

    // Non-vacuous: the first compared field strictly advances across ticks,
    // so a constant/seed-only block (which would trivially "match" an initial
    // value) cannot pass this harness.
    for pair in c_ticks.windows(2) {
        assert!(
            pair[1].values[0] > pair[0].values[0],
            "first field must strictly advance (non-vacuous check): {:?} -> {:?}",
            pair[0].values[0],
            pair[1].values[0]
        );
    }
}

// ===========================================================================
// Leg 2 — the independent `rumoca-eval-galec` oracle (SPEC_0034 GAL-027).
// ===========================================================================

/// The Integer domain the oracle must compute in, read from the *same*
/// `embedded-c-galec/target.toml` the C leg was rendered from (GAL-028).
///
/// Hardcoding `IntegerDomain::signed_32()` here would silently keep the oracle
/// on int32 semantics after a manifest edit moved the target's declared range,
/// so the harness would stop testing what the target actually promises. Both
/// failure modes below are hard panics: a target with no `[integer]` table
/// makes no domain promise at all, and a table the evaluator's checked
/// constructor rejects (it requires `min <= 0 <= max`, `min < max`) is a
/// manifest defect, not something to paper over with a default.
fn target_integer_domain() -> IntegerDomain {
    let bundle = target_bundle();
    let manifest = bundle
        .parse_manifest()
        .unwrap_or_else(|error| panic!("parse `{EMBEDDED_C_TARGET}` target.toml: {error}"));
    let declared = manifest.integer.unwrap_or_else(|| {
        panic!("`{EMBEDDED_C_TARGET}` must declare an [integer] domain (GAL-028)")
    });
    IntegerDomain::new(declared.minimum, declared.maximum).unwrap_or_else(|| {
        panic!(
            "`{EMBEDDED_C_TARGET}` declares an Integer domain the evaluator rejects: [{}, {}]",
            declared.minimum, declared.maximum
        )
    })
}

/// Interpret the checked `AlgorithmCodePackage` the `embedded-c-galec`
/// template renders, over the same lifecycle and tick schedule as the C
/// driver: one [`Tick`] after `Startup`, one after `Recalibrate`, and one per
/// `DoStep`.
///
/// `package` is the *same* [`AlgorithmCodePackage`] instance the C leg's
/// sources were rendered from ([`Projection`]), so nothing here re-lowers and
/// no cross-lowering determinism argument is needed. Every failure is a hard
/// panic — a lifecycle error or a typed `EvaluationError` both mean the oracle
/// could not run, which is exactly the state GAL-027 exists to detect.
fn oracle_ticks(
    package: &AlgorithmCodePackage,
    model: &str,
    fields: &[Field],
    n_ticks: usize,
) -> Run {
    oracle_ticks_driven(package, model, fields, n_ticks, None)
}

/// One externally driven Real declaration, written at exactly the points a C
/// driver can write the matching struct field.
///
/// Block-owned state is not writable from outside on either leg — the
/// oracle's `set_state` rejects it, and a C driver that poked one would be
/// testing something the eFMI contract does not allow. An externally written
/// declaration (a control input or a tunable parameter) is therefore the only
/// channel through which a test can present a method with state it must
/// saturate on ENTRY rather than on return.
struct InputSchedule {
    /// The GALEC declaration name; the C driver writes the same field.
    name: &'static str,
    /// Written before the k-th `DoStep`, one value per tick.
    before_step: Vec<f64>,
}

fn oracle_ticks_driven(
    package: &AlgorithmCodePackage,
    model: &str,
    fields: &[Field],
    n_ticks: usize,
    inputs: Option<&InputSchedule>,
) -> Run {
    let mut evaluator = Evaluator::new(package.checked_block(), target_integer_domain())
        .unwrap_or_else(|error| panic!("{model}: checked block must build an oracle: {error}"));
    if let Some(schedule) = inputs {
        assert_eq!(
            schedule.before_step.len(),
            n_ticks,
            "{model}: the input schedule must cover every tick"
        );
    }
    evaluator
        .startup()
        .unwrap_or_else(|error| panic!("{model}: oracle Startup failed: {error}"));
    let startup = oracle_tick(&evaluator, model, fields);
    evaluator
        .recalibrate()
        .unwrap_or_else(|error| panic!("{model}: oracle Recalibrate failed: {error}"));
    let recalibrate = oracle_tick(&evaluator, model, fields);

    let steps = (0..n_ticks)
        .map(|k| {
            if let Some(schedule) = inputs {
                evaluator
                    .set_state(schedule.name, Value::Real(schedule.before_step[k]))
                    .unwrap_or_else(|error| {
                        panic!("{model}: oracle drives `{}`: {error}", schedule.name)
                    });
                // The driven channel is a tunable parameter. Beta 2 requires
                // dependent parameters to be refreshed after an update.
                evaluator
                    .recalibrate()
                    .expect("recompute dependent parameters");
            }
            evaluator
                .do_step()
                .unwrap_or_else(|error| panic!("{model}: oracle DoStep {k} failed: {error}"));
            oracle_tick(&evaluator, model, fields)
        })
        .collect();
    Run {
        startup,
        recalibrate,
        steps,
    }
}

/// Snapshot every compared channel plus the signal bitmask the method just
/// returned from raised.
fn oracle_tick(evaluator: &Evaluator<'_>, model: &str, fields: &[Field]) -> Tick {
    Tick {
        values: fields
            .iter()
            .map(|field| oracle_field(evaluator, model, field))
            .collect(),
        status: oracle_status(evaluator, model),
    }
}

/// Read one compared channel out of the oracle's block state.
fn oracle_field(evaluator: &Evaluator<'_>, model: &str, field: &Field) -> f64 {
    let (name, index) = split_subscript(field.name);
    let state = evaluator
        .state(name)
        .unwrap_or_else(|error| panic!("{model}: oracle state `{name}`: {error}"));
    let value = match index {
        Some(index) => oracle_element(state, index, model, field.name),
        None => state,
    };
    match value {
        Value::Integer(value) => *value as f64,
        Value::Real(value) => *value,
        other => panic!(
            "{model}: compared channel `{}` is not numeric: {other:?}",
            field.name
        ),
    }
}

/// Split a Modelica element name (`y[1]`) into the GALEC array declaration it
/// belongs to and its one-based element. Anything that is not a plain rank-1
/// subscript is a hard failure rather than a silently unchecked channel.
fn split_subscript(name: &str) -> (&str, Option<usize>) {
    let Some((base, rest)) = name.split_once('[') else {
        return (name, None);
    };
    let index = rest
        .strip_suffix(']')
        .and_then(|text| text.parse::<usize>().ok())
        .filter(|index| *index >= 1)
        .unwrap_or_else(|| panic!("compared channel `{name}` has no one-based rank-1 subscript"));
    (base, Some(index))
}

fn oracle_element<'a>(value: &'a Value, index: usize, model: &str, name: &str) -> &'a Value {
    let Value::Array(elements) = value else {
        panic!("{model}: oracle state `{name}` is not an array: {value:?}");
    };
    elements
        .get(index - 1)
        .unwrap_or_else(|| panic!("{model}: oracle state `{name}` has no element {index}"))
}

/// Fold the oracle's active signal set into the `uint32_t` bitmask the
/// generated C accumulates, so the two legs' signal channels are directly
/// comparable. An unmapped signal name is a hard failure: silently dropping
/// it would let a real §3.2.5 divergence read as agreement on `0`.
fn oracle_status(evaluator: &Evaluator<'_>, model: &str) -> u32 {
    evaluator
        .active_signals()
        .iter()
        .map(|signal| {
            SIGNAL_BITS
                .iter()
                .find(|(name, _)| name == signal)
                .map(|(_, bit)| *bit)
                .unwrap_or_else(|| {
                    panic!("{model}: oracle raised `{signal}`, which the C template cannot encode")
                })
        })
        .fold(0, |status, bit| status | bit)
}

/// No fixture in this file raises a signal outside `DoStep`, so both executing
/// legs must report a clear `ErrorSignalStatus` after `Startup` and after
/// `Recalibrate`. Anchoring that absolute keeps two distinct defects visible:
/// a template that forgets to clear the accumulator at method entry, and an
/// oracle that leaks a `DoStep` signal into a neighbouring method.
const LIFECYCLE_STATUS: u32 = 0;

/// Assert the oracle agrees with both other legs on every compared channel and
/// on the `ErrorSignalStatus` of every observation (GAL-027/GAL-038), and
/// anchor the absolute status so "both legs quietly report 0" cannot pass for
/// a fixture that must signal.
///
/// `Startup` and `Recalibrate` are compared oracle-vs-C only; the Modelica
/// reference has no counterpart to align them to (see the module docs).
///
/// The two legs are checked in two separate passes, executing-legs first, on
/// purpose: an outstanding reference-alignment defect must not mask the
/// oracle-vs-C result for the *later* ticks, which one interleaved loop would
/// do by panicking on tick 1's reference comparison.
fn assert_oracle_agrees(
    oracle: &Run,
    c_run: &Run,
    ref_ticks: &[Vec<f64>],
    fields: &[Field],
    expected_status: u32,
) {
    // Pass 1 — the two executing legs, over the whole life-cycle.
    assert_executing_legs_agree(oracle, c_run, fields, expected_status);

    // Pass 2 — the oracle against the Modelica reference, ticks only.
    assert_eq!(
        oracle.steps.len(),
        ref_ticks.len(),
        "oracle/reference tick count mismatch"
    );
    for (j, (tick, ref_row)) in oracle.steps.iter().zip(ref_ticks).enumerate() {
        let label = format!("tick {}", j + 1);
        for (i, field) in fields.iter().enumerate() {
            assert_channel(
                field,
                &label,
                "reference",
                tick.values[i],
                ref_row[i],
                F64_LEG,
            );
        }
    }
}

/// Pass 1 of [`assert_oracle_agrees`] on its own: the two *executing* legs —
/// the `rumoca-eval-galec` oracle and the generated C — over the whole block
/// life-cycle, values and `ErrorSignalStatus`.
///
/// Split out because one fixture is deliberately gated on these two legs
/// alone: `LimitSmoke` compares `ySat` oracle-vs-C-vs-closed-form because
/// saturating ranges are precisely where GALEC and Modelica differ (SPEC_0042
/// T3), so `simulate_dae` is not an oracle for that channel. Every other
/// fixture reaches this through [`assert_oracle_agrees`] and keeps all three.
fn assert_executing_legs_agree(oracle: &Run, c_run: &Run, fields: &[Field], expected_status: u32) {
    assert_eq!(
        oracle.steps.len(),
        c_run.steps.len(),
        "oracle/C tick count mismatch"
    );

    let ticks = oracle
        .steps
        .iter()
        .zip(&c_run.steps)
        .enumerate()
        .map(|(j, (tick, c_tick))| (format!("tick {}", j + 1), tick, c_tick, expected_status));
    let lifecycle = [
        (
            "startup".to_owned(),
            &oracle.startup,
            &c_run.startup,
            LIFECYCLE_STATUS,
        ),
        (
            "recalibrate".to_owned(),
            &oracle.recalibrate,
            &c_run.recalibrate,
            LIFECYCLE_STATUS,
        ),
    ];
    for (label, tick, c_tick, status) in lifecycle.into_iter().chain(ticks) {
        assert_status(&label, tick, c_tick, status);
        for (i, field) in fields.iter().enumerate() {
            assert_channel(
                field,
                &label,
                "C",
                tick.values[i],
                c_tick.values[i],
                F32_PROFILE,
            );
        }
    }
}

/// Both executing legs must raise exactly `expected` at this observation.
fn assert_status(label: &str, oracle: &Tick, c_tick: &Tick, expected: u32) {
    assert_eq!(
        oracle.status, expected,
        "{label}: oracle ErrorSignalStatus {} != expected {expected}",
        oracle.status
    );
    assert_eq!(
        c_tick.status, expected,
        "{label}: C ErrorSignalStatus {} != expected {expected}",
        c_tick.status
    );
}

/// `(atol, rtol)` for one comparison leg.
type Tolerance = (f64, f64);

/// Oracle vs generated C: f64 evaluator against binary32 C (see
/// [`F32_PROFILE_ATOL`]).
const F32_PROFILE: Tolerance = (F32_PROFILE_ATOL, F32_PROFILE_RTOL);
/// Oracle vs the Modelica reference: both legs evaluate in f64, but through
/// different engines (checked GALEC block vs the DAE solver), so the shared
/// reference tolerance applies.
const F64_LEG: Tolerance = (ATOL, RTOL);

fn assert_channel(field: &Field, at: &str, leg: &str, got: f64, want: f64, tol: Tolerance) {
    match field.kind {
        FieldKind::Integer => assert_eq!(
            got as i64,
            want.round() as i64,
            "{at} channel `{}`: oracle {got} != {leg} {want}",
            field.name
        ),
        FieldKind::Real => {
            let (atol, rtol) = tol;
            let bound = atol + rtol * want.abs();
            let delta = (got - want).abs();
            assert!(
                delta <= bound,
                "{at} channel `{}`: oracle {got} vs {leg} {want}, delta {delta} exceeds {bound}",
                field.name
            );
        }
    }
}
