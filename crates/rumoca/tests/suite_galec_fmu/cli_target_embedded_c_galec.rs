//! End-to-end CLI coverage for `rumoca compile --target embedded-c-galec`
//! (SPEC_0034 GAL-011/GAL-012/GAL-024).
//!
//! Invokes the real binary so the whole chain is exercised: CLI dispatch →
//! generic capability gate → GALEC projection → C mangler/printer → typed
//! template context → thin C templates. The emitted sources are then
//! compiled with `cc -Wall -Werror` and LINKED against a generated driver
//! (`-lm`), and the driver is executed to check the discrete dynamics —
//! the required compile check plus a behavioral check
//! (GAL-012: generated C is compile-checked, never skip-and-mark-covered).
//! Like the `galec` suite's `xmllint` requirement, a missing `cc` is a
//! hard failure, never a skip.
//!
//! This target is the non-eFMI track of GAL-024: a GALEC-derived embedded
//! C export that must self-describe as NOT an eFMI Production Code
//! container — the tests pin that honesty in both the emitted header and
//! the CLI completion message.

use std::fs;
use std::path::Path;
use std::process::{Command, Output};

use tempfile::tempdir;

// The shared helpers are declared once by the umbrella binary
// that owns this file (see `suite_galec_fmu/main.rs`), so the sibling suites share one
// copy instead of compiling the same file several times per binary.
use super::cc_support::assurance_c99_cc;
use super::cli_support::{run_compile_target, strip_ansi, write_fixture};

/// Fixed-sample discrete fixture: a parameter, a `pre()` state, an output,
/// and one `when sample(...)` clock — the shape the GALEC projection
/// admits (mirrors `cli_target_galec.rs`).
const DISCRETE_FIXTURE: &str = "\
model EmbeddedGalecSmoke
  constant Real samplePeriod = 0.1;
  parameter Real gain = 2.0;
  discrete output Real y(start = 0.0);
equation
  when sample(0.0, samplePeriod) then
    y = gain * (pre(y) + 1.0);
  end when;
end EmbeddedGalecSmoke;
";

const MODEL: &str = "EmbeddedGalecSmoke";

const MIN_MAX_MODEL: &str = "EmbeddedGalecMinMax";

const MIN_MAX_FIXTURE: &str = "\
model EmbeddedGalecMinMax
  constant Real samplePeriod = 0.1;
  input Real a;
  input Real b;
  discrete output Real lo(start = 0.0);
  discrete output Real hi(start = 0.0);
equation
  when sample(0.0, samplePeriod) then
    lo = min(a, b);
    hi = max(a, b);
  end when;
end EmbeddedGalecMinMax;
";

const SQUARE_MODEL: &str = "EmbeddedGalecSquare";

/// A squared base that is NOT free to write twice: `x ^ 2` reduces to a
/// multiply, and the operand is bound by `rumoca_galec_square` instead of being
/// duplicated. This is the shape the RDD2 navigation estimator squares.
const SQUARE_FIXTURE: &str = "\
model EmbeddedGalecSquare
  constant Real samplePeriod = 0.1;
  input Real u;
  discrete output Real y(start = 0.0);
equation
  when sample(0.0, samplePeriod) then
    y = max(u, 1.0) ^ 2;
  end when;
end EmbeddedGalecSquare;
";

const SQUARE_DRIVER: &str = r#"
#include <math.h>
#include <string.h>
#include "EmbeddedGalecSquare.h"

int main(void) {
    /* Squares that are exactly representable in binary32, so the multiply is
       the same value however the C implementation is allowed to evaluate it. */
    static EmbeddedGalecSquareState state;
    const float samples[6] = { 0.0f, 0.5f, 1.5f, 3.0f, -2.25f, 7.0f };
    memset(&state, 0, sizeof state);
    EmbeddedGalecSquare_startup(&state);
    for (int index = 0; index < 6; ++index) {
        const float base = samples[index] > 1.0f ? samples[index] : 1.0f;
        state.u = samples[index];
        EmbeddedGalecSquare_dostep(&state);
        if (state.y != base * base) {
            return 1;
        }
    }
    /* Beta 2 rmax propagates a quiet NaN from either operand. */
    state.u = NAN;
    EmbeddedGalecSquare_dostep(&state);
    if (!isnan(state.y) || state.rumoca_galec_error_signal_status != 0u) {
        return 2;
    }
    return 0;
}
"#;

/// Continuous model the capability gate must reject (GAL-006).
const CONTINUOUS_FIXTURE: &str = "\
model EmbeddedGalecContinuous
  Real x(start = 1.0);
  parameter Real k = 2.0;
equation
  der(x) = -k * x;
end EmbeddedGalecContinuous;
";

/// Driver exercising all five default initializers and three
/// dostep ticks of `y = gain * (pre(y) + 1)` with `gain = 2`, `y0 = 0`
/// (expected 2, 6, 14).
const DRIVER_MAIN: &str = "\
#include <stdio.h>
#include \"EmbeddedGalecSmoke.h\"

int main(void) {
    EmbeddedGalecSmokeState state = {0};
    EmbeddedGalecSmoke_initialize_constants(&state);
    if (state.rumoca_galec_error_signal_status != 0u) { return 1; }
    EmbeddedGalecSmoke_initialize_tunable_parameters(&state);
    if (state.rumoca_galec_error_signal_status != 0u) { return 2; }
    EmbeddedGalecSmoke_initialize_dependent_parameters(&state);
    if (state.rumoca_galec_error_signal_status != 0u) { return 3; }
    EmbeddedGalecSmoke_initialize_inputs(&state);
    if (state.rumoca_galec_error_signal_status != 0u) { return 4; }
    EmbeddedGalecSmoke_initialize_states_and_outputs(&state);
    if (state.rumoca_galec_error_signal_status != 0u) { return 5; }
    for (int step = 0; step < 3; ++step) {
        EmbeddedGalecSmoke_dostep(&state);
        if (state.rumoca_galec_error_signal_status != 0u) { return 6; }
        printf(\"%.1f\\n\", state.y);
    }
    return 0;
}
";

const MIN_MAX_DRIVER: &str = r#"
#include <math.h>
#include <string.h>
#include "EmbeddedGalecMinMax.h"

static EmbeddedGalecMinMaxState state;

/* One DoStep of the generated block: `lo = min(a, b)`, `hi = max(a, b)`. */
static void step(float a, float b) {
    state.a = a;
    state.b = b;
    EmbeddedGalecMinMax_dostep(&state);
}

int main(void) {
    const float qnan = NAN;

    memset(&state, 0, sizeof state);
    EmbeddedGalecMinMax_startup(&state);
    step(2.0f, 3.0f);
    if (state.lo != 2.0f || state.hi != 3.0f) {
        return 1;
    }
    step(3.0f, 2.0f);
    if (state.lo != 2.0f || state.hi != 3.0f) {
        return 1;
    }
    step(2.0f, 2.0f);
    if (state.lo != 2.0f || state.hi != 2.0f) {
        return 2;
    }
    /* Beta 2 rmin and rmax propagate either NaN without signaling. */
    step(qnan, 2.0f);
    if (!isnan(state.lo) || !isnan(state.hi) || state.rumoca_galec_error_signal_status != 0u) {
        return 3;
    }
    step(2.0f, qnan);
    if (!isnan(state.lo) || !isnan(state.hi) || state.rumoca_galec_error_signal_status != 0u) {
        return 4;
    }
    return 0;
}
"#;

fn run_compile_embedded_c_galec(file: &Path, out_dir: &Path) -> Output {
    run_compile_target(file, "embedded-c-galec", out_dir)
}

/// Compile the discrete fixture into `out_dir`, failing loudly on any CLI
/// error, and return the CLI stderr for message assertions.
fn build_sources(work_dir: &Path, out_dir: &Path) -> String {
    let file = write_fixture(work_dir, MODEL, DISCRETE_FIXTURE);
    let output = run_compile_embedded_c_galec(&file, out_dir);
    assert!(
        output.status.success(),
        "`compile --target embedded-c-galec` failed (status {:?}).\nstdout:\n{}\nstderr:\n{}",
        output.status.code(),
        String::from_utf8_lossy(&output.stdout),
        String::from_utf8_lossy(&output.stderr)
    );
    String::from_utf8_lossy(&output.stderr).into_owned()
}

#[test]
fn real_min_max_propagate_nan_from_either_argument_without_signaling() {
    let dir = tempdir().expect("tempdir");
    let out_dir = dir.path().join("out");
    let file = write_fixture(dir.path(), MIN_MAX_MODEL, MIN_MAX_FIXTURE);
    let output = run_compile_embedded_c_galec(&file, &out_dir);
    assert!(
        output.status.success(),
        "min/max fixture failed to compile: {}",
        String::from_utf8_lossy(&output.stderr)
    );

    let driver = out_dir.join("min_max.c");
    fs::write(&driver, MIN_MAX_DRIVER).expect("write min/max driver");
    let model_source = out_dir.join(format!("{MIN_MAX_MODEL}.c"));
    let generated_source = fs::read_to_string(&model_source).expect("read generated C source");
    let program = out_dir.join("min_max");
    let program_kernels = out_dir.join(super::cc_support::GALEC_KERNEL_LIBRARY);
    let compile = assurance_c99_cc()
        .arg("-o")
        .arg(&program)
        .arg(&driver)
        .arg(&model_source)
        .arg(&program_kernels)
        .arg("-lm")
        .output()
        .expect("run cc");
    assert!(
        compile.status.success(),
        "strict min/max probe compile failed.\nstderr:\n{}\nsource:\n{}",
        String::from_utf8_lossy(&compile.stderr),
        generated_source
    );

    let run = Command::new(&program).output().expect("run min/max probe");
    assert!(
        run.status.success(),
        "GALEC relational min/max probe exited with {:?}",
        run.status.code()
    );
}

/// `x ^ 2` never reaches `powf` in the emitted C: Solve lowers a Real square
/// to one multiply of a base evaluated once, here a `max` call.
#[test]
fn a_squared_call_result_is_bound_and_multiplied_rather_than_raised() {
    let dir = tempdir().expect("tempdir");
    let out_dir = dir.path().join("out");
    let file = write_fixture(dir.path(), SQUARE_MODEL, SQUARE_FIXTURE);
    let output = run_compile_embedded_c_galec(&file, &out_dir);
    assert!(
        output.status.success(),
        "square fixture failed to compile: {}",
        String::from_utf8_lossy(&output.stderr)
    );

    let model_source = out_dir.join(format!("{SQUARE_MODEL}.c"));
    let generated_source = fs::read_to_string(&model_source).expect("read generated C");
    assert!(
        !generated_source.contains("powf"),
        "a Real square must not reach powf: {generated_source}"
    );

    let driver = out_dir.join("square.c");
    fs::write(&driver, SQUARE_DRIVER).expect("write square driver");
    let program = out_dir.join("square");
    let program_kernels = out_dir.join(super::cc_support::GALEC_KERNEL_LIBRARY);
    let compile = assurance_c99_cc()
        .arg("-o")
        .arg(&program)
        .arg(&driver)
        .arg(&model_source)
        .arg(&program_kernels)
        .arg("-lm")
        .output()
        .expect("run cc");
    assert!(
        compile.status.success(),
        "strict square probe compile failed.\nstderr:\n{}\nsource:\n{}",
        String::from_utf8_lossy(&compile.stderr),
        generated_source
    );

    let run = Command::new(&program).output().expect("run square probe");
    assert!(
        run.status.success(),
        "bound square probe exited with {:?}",
        run.status.code()
    );
}

/// The emitted sources compile under strict ISO C99 warnings, link against libm
/// with a real driver, and the executed block reproduces the discrete
/// dynamics tick for tick.
#[test]
fn emitted_c_compiles_links_and_reproduces_the_discrete_dynamics() {
    let dir = tempdir().expect("tempdir");
    let out_dir = dir.path().join("out");
    build_sources(dir.path(), &out_dir);

    let header = out_dir.join(format!("{MODEL}.h"));
    let source = out_dir.join(format!("{MODEL}.c"));
    assert!(header.is_file(), "missing {}", header.display());
    assert!(source.is_file(), "missing {}", source.display());
    let source_text = fs::read_to_string(&source).expect("read generated C source");
    for unused_helper in [
        "static inline float rumoca_galec_sign",
        "static inline float rumoca_galec_min",
        "static inline float rumoca_galec_max",
        "static inline float rumoca_galec_square",
        "static inline bool rumoca_galec_compare_",
        "static inline int32_t rumoca_galec_imin",
        "static inline int32_t rumoca_galec_imax",
        "static inline int32_t rumoca_galec_division_towards_zero",
    ] {
        assert!(
            !source_text.contains(unused_helper),
            "unreachable helper `{unused_helper}` was emitted"
        );
    }
    for generated in [&header, &source] {
        let bytes = fs::read(generated).expect("read generated C artifact");
        assert!(
            bytes.ends_with(b"\n"),
            "{} must end with a newline for strict C toolchains",
            generated.display()
        );
    }

    let driver = out_dir.join("main.c");
    fs::write(&driver, DRIVER_MAIN).expect("write driver");
    let program = out_dir.join("smoke");
    // Both emitted translation units: the model unit calls into the shared
    // kernel library beside it, so a link that omits the library is not the
    // link an integrator following `target.toml`'s completion message performs.
    let kernels = out_dir.join(super::cc_support::GALEC_KERNEL_LIBRARY);
    assert!(kernels.is_file(), "missing {}", kernels.display());
    let compile = assurance_c99_cc()
        .arg("-o")
        .arg(&program)
        .arg(&driver)
        .arg(&source)
        .arg(&kernels)
        .arg("-lm")
        .output()
        .expect("run cc");
    assert!(
        compile.status.success(),
        "strict cc -std=c99 compile failed.\nstderr:\n{}\nheader:\n{}\nsource:\n{}",
        String::from_utf8_lossy(&compile.stderr),
        fs::read_to_string(&header).unwrap_or_default(),
        fs::read_to_string(&source).unwrap_or_default()
    );

    let run = Command::new(&program)
        .output()
        .expect("run generated block");
    assert!(
        run.status.success(),
        "generated block driver exited with {:?}",
        run.status.code()
    );
    assert_eq!(
        // Normalize CRLF: Windows text-mode stdio emits `\n` as `\r\n`.
        String::from_utf8_lossy(&run.stdout).replace("\r\n", "\n"),
        "2.0\n6.0\n14.0\n",
        "three dostep ticks of y := gain * (previous(y) + 1) with gain = 2"
    );
}

#[test]
fn generated_c_rejects_builds_that_discard_ieee_semantics() {
    let dir = tempdir().expect("tempdir");
    let out = dir.path().join("out");
    build_sources(dir.path(), &out);
    // Model an incompatible float implementation without requiring a
    // separate compiler or redefining implementation-owned macros.
    let incompatible = dir.path().join("incompatible");
    fs::create_dir(&incompatible).expect("include directory");
    fs::write(
        incompatible.join("float.h"),
        "#define FLT_RADIX 2\n#define FLT_MANT_DIG 53\n#define FLT_MIN_EXP (-1021)\n#define FLT_MAX_EXP 1024\n#define FLT_EVAL_METHOD 0\n",
    ).expect("incompatible float header");
    for (flags, expected) in [
        (vec!["-ffast-math"], "GALEC requires signed zero"),
        (vec!["-ffinite-math-only"], "GALEC requires signed zero"),
        (
            vec!["-I", incompatible.to_str().unwrap()],
            "GALEC requires binary32",
        ),
    ] {
        for source in [
            format!("{MODEL}.c"),
            super::cc_support::GALEC_KERNEL_LIBRARY.to_owned(),
        ] {
            let output = assurance_c99_cc()
                .args(&flags)
                .arg("-fsyntax-only")
                .arg(out.join(&source))
                .output()
                .expect("run cc");
            let diagnostic = String::from_utf8_lossy(&output.stderr);
            assert!(!output.status.success(), "accepted {flags:?} for {source}");
            assert!(diagnostic.contains(expected), "{flags:?}: {diagnostic}");
        }
    }
}

/// GAL-024/GAL-029 honesty: target scope and assurance claims stay explicit.
#[test]
fn export_self_describes_as_not_an_efmi_production_code_container() {
    let dir = tempdir().expect("tempdir");
    let out_dir = dir.path().join("out");
    let stderr = build_sources(dir.path(), &out_dir);

    let header = fs::read_to_string(out_dir.join(format!("{MODEL}.h"))).expect("read header");
    assert!(
        header.contains("NOT an eFMI Production Code container"),
        "header must carry the GAL-024 self-description:\n{header}"
    );
    for api_name in [
        "EmbeddedGalecSmokeState",
        "EmbeddedGalecSmoke_initialize_constants",
        "EmbeddedGalecSmoke_initialize_tunable_parameters",
        "EmbeddedGalecSmoke_initialize_dependent_parameters",
        "EmbeddedGalecSmoke_initialize_inputs",
        "EmbeddedGalecSmoke_initialize_states_and_outputs",
        "EmbeddedGalecSmoke_dostep",
    ] {
        assert!(
            header.contains(api_name),
            "header must expose {api_name}:\n{header}"
        );
    }
    assert!(!header.contains("#  define EFMI_"), "{header}");
    assert!(header.contains("MISRA compliance and DO-178C compliance are not claimed"));
    assert!(
        strip_ansi(&stderr).contains("NOT an eFMI Production Code"),
        "completion message must carry the GAL-024 self-description, got:\n{stderr}"
    );
    assert!(
        strip_ansi(&stderr).contains("MISRA compliance and DO-178C compliance are not claimed")
    );
}

#[test]
fn continuous_model_is_rejected_by_the_capability_gate() {
    let dir = tempdir().expect("tempdir");
    let file = write_fixture(dir.path(), "EmbeddedGalecContinuous", CONTINUOUS_FIXTURE);
    let out_dir = dir.path().join("out");

    let output = run_compile_embedded_c_galec(&file, &out_dir);
    assert!(
        !output.status.success(),
        "`compile --target embedded-c-galec` must fail for a continuous model.\nstdout:\n{}",
        String::from_utf8_lossy(&output.stdout)
    );
    let stderr = strip_ansi(&String::from_utf8_lossy(&output.stderr));
    assert!(
        stderr.contains("unsupported-feature:continuous_states"),
        "expected the generic capability diagnostic (GAL-006), got stderr:\n{stderr}"
    );
    // The gate runs before any rendering: nothing may be written on rejection.
    assert!(
        !out_dir.exists(),
        "capability rejection must happen before the output directory is created"
    );
}

/// A function loop that can fault after an earlier iteration raised NAN; the
/// Solve refinement still refuses it (EL007).
const REFUSED_REFINEMENT_FIXTURE: &str = r#"model EmbeddedGalecRefusedRefinement
  parameter Real zero = 0.0;
  function f
    input Real v[3];
    input Real z;
    output Real X[5];
  algorithm
    for i in 1:5 loop
      X[i] := v[i];
      if z / z < 0.01 then X[1] := 0.0; end if;
    end for;
  end f;
  discrete Real x[5](each start = 0.5);
equation
  when sample(0.0, 0.001) then
    x = f(pre(x[1:3]), zero);
  end when;
end EmbeddedGalecRefusedRefinement;
"#;

/// #483: a construct Solve IR cannot represent is refused with a located
/// diagnostic before any output exists, and no other generator takes over.
#[test]
fn a_refused_refinement_names_its_source_and_writes_nothing() {
    let dir = tempdir().expect("tempdir");
    let file = write_fixture(
        dir.path(),
        "EmbeddedGalecRefusedRefinement",
        REFUSED_REFINEMENT_FIXTURE,
    );
    let out_dir = dir.path().join("out");

    let output = run_compile_embedded_c_galec(&file, &out_dir);
    assert!(
        !output.status.success(),
        "`compile --target embedded-c-galec` must refuse the held raise.\nstdout:\n{}",
        String::from_utf8_lossy(&output.stdout)
    );
    let stderr = strip_ansi(&String::from_utf8_lossy(&output.stderr));
    assert!(
        stderr.contains("EL007") && stderr.contains("not refined into Solve IR here"),
        "expected the EL007 Solve refinement refusal, got stderr:\n{stderr}"
    );
    assert!(
        stderr.contains("EmbeddedGalecRefusedRefinement.mo:"),
        "the refusal must point into the model source, got stderr:\n{stderr}"
    );
    assert!(
        !out_dir.exists(),
        "a refused refinement must not create the output directory"
    );
}

/// A return-carrying function whose output declares a default (MLS §12.4.4),
/// driven from a fixed-sample `when` so the GALEC capability gate admits it.
///
/// The non-returning path stores nothing into `y`: it keeps the declaration
/// binding, which is exactly the path 55ea493c found returning `0` because the
/// generated return seed was emitted on top of the default.
const DEFAULTED_OUTPUT_MODEL: &str = "EmbeddedGalecDefaultedOutput";

/// `decoy` comes first on purpose, and has the same body shape: it satisfies
/// every assertion below on its own. A body reader that anchors on the
/// forward-declaration block instead of the definition lands on the decoy and
/// passes while never looking at `defaultedReturn` — the tautology
/// [`the_body_reader_selects_the_definition_not_a_neighbour`] pins, and which
/// review demonstrated against the first version of this test.
const DEFAULTED_OUTPUT_FIXTURE: &str = "\
function decoy
  input Real x;
  output Real h = 7.0;
algorithm
  if x > 0 then
    h := x;
    return;
  end if;
end decoy;

function defaultedReturn
  input Real x;
  output Real y = 7.0;
algorithm
  if x > 0 then
    y := x;
    return;
  end if;
end defaultedReturn;

model EmbeddedGalecDefaultedOutput
  constant Real samplePeriod = 0.1;
  input Real u;
  discrete output Real y(start = 0.0);
  discrete output Real shadow(start = 0.0);
equation
  when sample(0.0, samplePeriod) then
    shadow = decoy(u);
    y = defaultedReturn(u);
  end when;
end EmbeddedGalecDefaultedOutput;
";

/// End-to-end GALEC-production evidence for the §12.4.4 rule: the C the
/// shipped CLI writes must initialize a defaulted function output with its
/// declaration binding, and must not follow that with a zero store.
///
/// `crates/rumoca-phase-codegen/tests/integration/galec_c_output_defaults.rs` pins the same
/// property over a hand-built GALEC block, which is blind to the lowering; the
/// `function_return_checked` regressions pin the lowering and the simulated
/// values, which are blind to the C. This test is the one that sees the whole
/// chain: if the return seed comes back — in the DAE, in the GALEC projection,
/// or in the C printer — the emitted `defaultedReturn` body gains a second
/// constant store into its output and this fails with that body attached.
#[test]
fn a_defaulted_function_output_is_not_zeroed_in_the_emitted_c() {
    let dir = tempdir().expect("tempdir");
    let out_dir = dir.path().join("out");
    let file = write_fixture(dir.path(), DEFAULTED_OUTPUT_MODEL, DEFAULTED_OUTPUT_FIXTURE);
    let output = run_compile_embedded_c_galec(&file, &out_dir);
    assert!(
        output.status.success(),
        "defaulted-output fixture failed to compile.\nstderr:\n{}",
        strip_ansi(&String::from_utf8_lossy(&output.stderr))
    );

    let source = fs::read_to_string(out_dir.join(format!("{DEFAULTED_OUTPUT_MODEL}.c")))
        .expect("read generated C source");
    let body = emitted_definition_body(&source, "defaultedReturn", "embedded-c-galec");
    let constants = constant_stores(body);

    // Locate the output by the value it is declared with, not by guessing how
    // the C printer spells the parameter.
    let bindings = constants
        .iter()
        .filter(|store| store.is_value(7.0))
        .collect::<Vec<_>>();
    assert_eq!(
        bindings.len(),
        1,
        "the emitted body must store the declared 7.0 into its output exactly \
         once; losing it means the declaration binding is no longer the live \
         seed.\nEmitted body:\n{body}"
    );
    let declared = bindings[0];
    let overwrites = constants
        .iter()
        .filter(|store| store.target == declared.target && !store.is_value(7.0))
        .map(|store| store.value.as_str())
        .collect::<Vec<_>>();
    assert!(
        overwrites.is_empty(),
        "the defaulted output `{}` is stored a second constant {overwrites:?}; a \
         dead-value store over a live §12.4.4 default is exactly the defect \
         55ea493c removed.\nEmitted body:\n{body}",
        declared.target
    );
    let first_store = body
        .find(&format!("{} = ", declared.target))
        .expect("the target was just read out of this body");
    let declaration_binding = body
        .find(&format!("{} = {};", declared.target, declared.value))
        .expect("the declaration binding was just read out of this body");
    assert_eq!(
        declaration_binding, first_store,
        "the declaration binding must be the FIRST store into `{}`, so nothing \
         can seed the output ahead of it.\nEmitted body:\n{body}",
        declared.target
    );
}

/// The assertions above are only about `defaultedReturn` if the body reader
/// actually returns `defaultedReturn`'s body. It did not, in the first version
/// of this test: anchoring on the first `defaultedReturn(` landed on the
/// forward declaration, and the following `{` opened the neighbouring function
/// — whose body has the same shape and satisfies every assertion. The test
/// passed with the clobber restored.
///
/// This pins the reader against exactly that: prove the hazard is real (the
/// unit does contain a prototype ahead of the definition, and does define the
/// same-shaped `decoy` first), then require the returned body to store
/// `defaultedReturn`'s own output and never `decoy`'s.
#[test]
fn the_body_reader_selects_the_definition_not_a_neighbour() {
    let dir = tempdir().expect("tempdir");
    let out_dir = dir.path().join("out");
    let file = write_fixture(dir.path(), DEFAULTED_OUTPUT_MODEL, DEFAULTED_OUTPUT_FIXTURE);
    let output = run_compile_embedded_c_galec(&file, &out_dir);
    assert!(
        output.status.success(),
        "defaulted-output fixture failed to compile.\nstderr:\n{}",
        strip_ansi(&String::from_utf8_lossy(&output.stderr))
    );
    let source = fs::read_to_string(out_dir.join(format!("{DEFAULTED_OUTPUT_MODEL}.c")))
        .expect("read generated C source");

    let definition = definition_brace(&source, "defaultedReturn")
        .unwrap_or_else(|| panic!("the unit must define defaultedReturn:\n{source}"));
    let decoy = definition_brace(&source, "decoy")
        .unwrap_or_else(|| panic!("the unit must define decoy:\n{source}"));
    assert!(
        source
            .find("defaultedReturn(")
            .expect("the unit names defaultedReturn")
            < definition,
        "this test is only meaningful while the printer emits a forward \
         declaration ahead of the definition. If that changed, re-derive the \
         hazard rather than deleting the test.\n{source}"
    );
    assert!(
        decoy < definition,
        "the decoy must be defined AHEAD of defaultedReturn, or it cannot stand \
         in for it.\n{source}"
    );

    let body = emitted_definition_body(&source, "defaultedReturn", "embedded-c-galec");
    let decoy_body = emitted_definition_body(&source, "decoy", "embedded-c-galec");
    // Function slots print by id, so the bodies are told apart by the Modelica
    // traces of their output bindings: `h = 7.0` on line 3, `y = 7.0` on 13.
    let traces = |line: u32| format!("{DEFAULTED_OUTPUT_MODEL}.mo:{line}:");
    assert!(
        body.contains(&traces(13)) && !body.contains(&traces(3)),
        "the reader must return `defaultedReturn`'s own body, which binds its \
         output `y` and never `decoy`'s `h`.\nReturned body:\n{body}"
    );
    assert!(
        decoy_body.contains(&traces(3)) && !decoy_body.contains(&traces(13)),
        "reading `decoy` must return `decoy`'s body.\nReturned body:\n{decoy_body}"
    );
}

// ---------------------------------------------------------------------------
// Emitted-C readers.
//
// TWIN: everything between this banner and the closing one is duplicated
// verbatim across two files, which live in different crates:
//
//   * crates/rumoca-phase-codegen/tests/integration/galec_c_output_defaults.rs
//   * crates/rumoca/tests/suite_galec_fmu/cli_target_embedded_c_galec.rs
//
// A test-only reader has no home either crate can import without adding it to
// a shipped crate's public surface, so the copies are kept BYTE-identical
// instead — including this banner, so the two sections can simply be diffed.
// Change one, change the other.
// ---------------------------------------------------------------------------

/// Byte offset of the `{` opening the emitted C **definition** of `name`.
///
/// The GALEC C printer emits a forward-declaration block ahead of the
/// definition block, so the *first* occurrence of `name(` is the prototype and
/// the next `{` opens whichever function is defined first in the unit. A reader
/// anchored there returns some other function's body, and every assertion made
/// on it passes without ever looking at `name` — including with the clobber
/// these tests exist to catch fully restored. So: walk every occurrence,
/// balance its parameter list, and accept only the one whose `)` is followed by
/// `{` rather than `;`. Call sites (`name(a, b);`) fall out by the same rule.
fn definition_brace(source: &str, name: &str) -> Option<usize> {
    let needle = format!("{name}(");
    let mut cursor = 0;
    while let Some(offset) = source[cursor..].find(&needle) {
        let open = cursor + offset + needle.len() - 1;
        cursor = open + 1;
        let Some(close) = matching_parenthesis(source, open) else {
            continue;
        };
        let after = &source[close + 1..];
        if !after.trim_start().starts_with('{') {
            continue;
        }
        return Some(close + 1 + after.find('{').expect("the tail starts with a brace"));
    }
    None
}

/// The body of the emitted C definition of `name`. A missing definition is a
/// hard failure — an assertion that silently matched nothing would be worse
/// than no assertion.
fn emitted_definition_body<'a>(source: &'a str, name: &str, label: &str) -> &'a str {
    let brace = definition_brace(source, name)
        .unwrap_or_else(|| panic!("{label}: the emitted unit must define `{name}`:\n{source}"));
    let body = &source[brace + 1..];
    let end = body.find("\n}").unwrap_or_else(|| {
        panic!("{label}: the `{name}` definition must close its body:\n{source}")
    });
    &body[..end]
}

/// The index of the `)` that closes the `(` at `open`.
fn matching_parenthesis(source: &str, open: usize) -> Option<usize> {
    let mut depth = 0usize;
    for (offset, character) in source[open..].char_indices() {
        match character {
            '(' => depth += 1,
            ')' => {
                depth -= 1;
                if depth == 0 {
                    return Some(open + offset);
                }
            }
            _ => {}
        }
    }
    None
}

/// One `<lvalue> = <numeric literal>;` store found in an emitted body.
struct ConstantStore {
    target: String,
    value: String,
}

impl ConstantStore {
    fn is_value(&self, expected: f64) -> bool {
        self.value
            .trim_end_matches('f')
            .parse::<f64>()
            .is_ok_and(|value| (value - expected).abs() < 1.0e-9)
    }
}

/// Every constant store in an emitted body, keyed by lvalue.
///
/// Matched on the assignment form rather than on one expected spelling, so a
/// zero written `0`, `0.0f`, `-0.0f` or `0.0e0f` is caught the same way, and so
/// the test never depends on how the C printer spells the output.
fn constant_stores(body: &str) -> Vec<ConstantStore> {
    body.lines()
        .filter_map(|line| line.trim().strip_suffix(';'))
        .filter_map(|statement| statement.split_once(" = "))
        .filter(|(_, value)| {
            !value.is_empty()
                && value
                    .trim_start_matches('-')
                    .trim_end_matches('f')
                    .chars()
                    .all(|character| {
                        character.is_ascii_digit() || matches!(character, '.' | 'e' | '+')
                    })
        })
        .map(|(target, value)| ConstantStore {
            target: target.to_owned(),
            value: value.to_owned(),
        })
        .collect()
}

// ---------------------------------------------------------------------------
// End of the twinned section.
// ---------------------------------------------------------------------------

#[test]
fn targets_listing_includes_embedded_c_galec() {
    let output = Command::new(env!("CARGO_BIN_EXE_rumoca"))
        .arg("targets")
        .output()
        .expect("run rumoca targets");
    let stdout = String::from_utf8_lossy(&output.stdout);
    assert!(
        output.status.success(),
        "`rumoca targets` failed.\nstdout:\n{stdout}\nstderr:\n{}",
        String::from_utf8_lossy(&output.stderr)
    );
    assert!(
        stdout.contains("embedded-c-galec"),
        "`rumoca targets` must list the embedded-c-galec target:\n{stdout}"
    );
}

// ---------------------------------------------------------------------------
// Branch multi-write erasure (MLS §11.5 + §11.2.1).
//
// A branch of a function conditional is an ordinary algorithm section, so
// several element writes to one array run in sequence and each one lands.
// DAE keeps that sequence as one compact tensor SSA value — each write wraps
// the aggregate the previous one produced — and the GALEC projection has to
// unwrap the whole chain back into statements. Unwrapping only the outermost
// level kept a branch's *last* write and silently dropped every earlier one,
// which is wrong code with no diagnostic: the dropped outputs simply read as
// whatever the dead entry seed left behind.
//
// The three fixtures below pin the three shapes that matter: every write of a
// branch survives, branches that write *different* element subsets each keep
// their own writes without disturbing elements neither names, and the real
// quaternion-to-Euler conversion this was found in computes all three angles.
// ---------------------------------------------------------------------------

const BRANCH_WRITES_MODEL: &str = "EmbeddedGalecBranchWrites";

/// Three element writes per branch, in an order that differs between the
/// branches and is not the element order, with a distinct constant per
/// (branch, element) so a dropped write can never be mistaken for a kept one.
const BRANCH_WRITES_FIXTURE: &str = "\
model EmbeddedGalecBranchWrites
  function triple
    input Real u;
    output Real e[3];
  algorithm
    if u > 0.5 then
      e[2] := 20.0;
      e[3] := 30.0;
      e[1] := 10.0;
    else
      e[1] := 11.0;
      e[2] := 22.0;
      e[3] := 33.0;
    end if;
  end triple;

  constant Real samplePeriod = 0.1;
  input Real u;
  discrete output Real y1(start = 0.0);
  discrete output Real y2(start = 0.0);
  discrete output Real y3(start = 0.0);
protected
  discrete Real e[3];
equation
  when sample(0.0, samplePeriod) then
    e = triple(u);
    y1 = e[1];
    y2 = e[2];
    y3 = e[3];
  end when;
end EmbeddedGalecBranchWrites;
";

const BRANCH_WRITES_DRIVER: &str = "\
#include <stdio.h>
#include \"EmbeddedGalecBranchWrites.h\"

static void probe(float u) {
    EmbeddedGalecBranchWritesState state;
    EmbeddedGalecBranchWrites_startup(&state);
    EmbeddedGalecBranchWrites_recalibrate(&state);
    state.u = u;
    EmbeddedGalecBranchWrites_dostep(&state);
    printf(\"%.1f %.1f %.1f\\n\", (double)state.y1, (double)state.y2, (double)state.y3);
}

int main(void) {
    probe(1.0f);
    probe(0.0f);
    return 0;
}
";

const ELSE_IF_CHAIN_MODEL: &str = "EmbeddedGalecElseIfChain";

/// Links in the else-if chain: well past the depth the template engine's
/// recursion limit allowed when each `elseif` nested one more macro call.
const ELSE_IF_CHAIN_LINKS: usize = 60;

/// A function whose `if`/`elseif` chain has `links` branches.
/// Branch `k` writes element `(k - 1) mod 3 + 1` with `k`, so no two
/// neighbouring branches write the same element and each stays a lazy region:
/// the shape NavigationEstimator's entry-wise matrix assembly lowers to.
fn else_if_chain_fixture(links: usize) -> String {
    let branches = (1..=links)
        .map(|k| {
            let keyword = if k == 1 { "if" } else { "elseif" };
            format!(
                "    {keyword} u < {k}.0 then\n      e[{}] := {k}.0;\n",
                (k - 1) % 3 + 1
            )
        })
        .collect::<String>();
    format!(
        "model {ELSE_IF_CHAIN_MODEL}
  function pick
    input Real u;
    output Real e[3];
  algorithm
    e := {{0.0, 0.0, 0.0}};
{branches}    end if;
  end pick;

  constant Real samplePeriod = 0.1;
  input Real u;
  discrete output Real y1(start = 0.0);
  discrete output Real y2(start = 0.0);
  discrete output Real y3(start = 0.0);
protected
  discrete Real e[3];
equation
  when sample(0.0, samplePeriod) then
    e = pick(u);
    y1 = e[1];
    y2 = e[2];
    y3 = e[3];
  end when;
end {ELSE_IF_CHAIN_MODEL};
"
    )
}

const ELSE_IF_CHAIN_DRIVER: &str = "\
#include <stdio.h>
#include \"EmbeddedGalecElseIfChain.h\"

static void probe(float u) {
    EmbeddedGalecElseIfChainState state;
    EmbeddedGalecElseIfChain_startup(&state);
    EmbeddedGalecElseIfChain_recalibrate(&state);
    state.u = u;
    EmbeddedGalecElseIfChain_dostep(&state);
    printf(\"%.1f %.1f %.1f\\n\", (double)state.y1, (double)state.y2, (double)state.y3);
}

int main(void) {
    probe(0.5f);
    probe(1.5f);
    probe(59.5f);
    probe(100.0f);
    return 0;
}
";

/// #483: a long else-if chain renders (it exceeded the template recursion
/// limit when each link nested a macro call) and each branch keeps its write.
#[test]
fn a_long_else_if_chain_renders_and_selects_its_branch() {
    let fixture = else_if_chain_fixture(ELSE_IF_CHAIN_LINKS);
    let (_, stdout) = build_and_run(ELSE_IF_CHAIN_MODEL, &fixture, ELSE_IF_CHAIN_DRIVER);
    assert_eq!(
        stdout, "1.0 0.0 0.0\n0.0 2.0 0.0\n0.0 0.0 60.0\n0.0 0.0 0.0\n",
        "branch k writes k into element (k - 1) mod 3 + 1; no branch matches u = 100"
    );
}

/// Links in the long else-if chain: every link nests one more region, and
/// the frame of the function that holds them is declared from all of them.
const LONG_ELSE_IF_CHAIN_LINKS: usize = 120;

const LONG_ELSE_IF_CHAIN_DRIVER: &str = "\
#include <stdio.h>
#include \"EmbeddedGalecElseIfChain.h\"

static void probe(float u) {
    EmbeddedGalecElseIfChainState state;
    EmbeddedGalecElseIfChain_startup(&state);
    EmbeddedGalecElseIfChain_recalibrate(&state);
    state.u = u;
    EmbeddedGalecElseIfChain_dostep(&state);
    printf(\"%.1f %.1f %.1f\\n\", (double)state.y1, (double)state.y2, (double)state.y3);
}

int main(void) {
    probe(0.5f);
    probe(118.5f);
    probe(119.5f);
    probe(200.0f);
    return 0;
}
";

/// The frame of an owner is declared with one loop over its issued members,
/// so a chain twice as long as the one above still renders: declaring the
/// frame by recursing into every region exceeded the template recursion
/// limit from 90 links on.
#[test]
fn the_frame_of_a_deeply_nested_owner_is_declared() {
    let fixture = else_if_chain_fixture(LONG_ELSE_IF_CHAIN_LINKS);
    let (_, stdout) = build_and_run(ELSE_IF_CHAIN_MODEL, &fixture, LONG_ELSE_IF_CHAIN_DRIVER);
    assert_eq!(
        stdout, "1.0 0.0 0.0\n0.0 119.0 0.0\n0.0 0.0 120.0\n0.0 0.0 0.0\n",
        "branch k writes k into element (k - 1) mod 3 + 1; no branch matches u = 200"
    );
}

/// The CLI runs its command on a stack it sets itself, so the long chain
/// compiles under the 1 MiB main-thread stack Windows gives a process, here
/// imposed with `ulimit -s` (the chain's nested regions need more than that).
#[cfg(unix)]
#[test]
fn the_long_chain_compiles_under_a_one_mebibyte_main_stack() {
    let dir = tempdir().expect("tempdir");
    let file = write_fixture(
        dir.path(),
        ELSE_IF_CHAIN_MODEL,
        &else_if_chain_fixture(LONG_ELSE_IF_CHAIN_LINKS),
    );
    let output = Command::new("sh")
        .arg("-c")
        .arg("ulimit -s 1024 && exec \"$0\" compile \"$1\" --target embedded-c-galec -o \"$2\"")
        .arg(env!("CARGO_BIN_EXE_rumoca"))
        .arg(&file)
        .arg(dir.path().join("out"))
        .output()
        .expect("run rumoca under a 1 MiB main stack");
    assert!(
        output.status.success(),
        "status {:?}\nstderr:\n{}",
        output.status,
        String::from_utf8_lossy(&output.stderr)
    );
}

const PARTIAL_BRANCH_MODEL: &str = "EmbeddedGalecPartialBranchWrites";

/// Branches whose write sets *overlap partially*: the `then` branch writes
/// elements 1 and 2, the `else` branch writes 2 and 3. Element 3 on one path
/// and element 1 on the other are named by no branch write at all and must
/// keep the value the algorithm gave them before the conditional. This is the
/// shape a merge that reduced a branch to a single owning write would still
/// get wrong even after the last-write-only bug was gone.
const PARTIAL_BRANCH_FIXTURE: &str = "\
model EmbeddedGalecPartialBranchWrites
  function subsetWrites
    input Real u;
    output Real e[3];
  algorithm
    e[1] := 1.0;
    e[2] := 2.0;
    e[3] := 3.0;
    if u > 0.5 then
      e[1] := 10.0;
      e[2] := 20.0;
    else
      e[2] := 22.0;
      e[3] := 33.0;
    end if;
  end subsetWrites;

  constant Real samplePeriod = 0.1;
  input Real u;
  discrete output Real y1(start = 0.0);
  discrete output Real y2(start = 0.0);
  discrete output Real y3(start = 0.0);
protected
  discrete Real e[3];
equation
  when sample(0.0, samplePeriod) then
    e = subsetWrites(u);
    y1 = e[1];
    y2 = e[2];
    y3 = e[3];
  end when;
end EmbeddedGalecPartialBranchWrites;
";

const PARTIAL_BRANCH_DRIVER: &str = "\
#include <stdio.h>
#include \"EmbeddedGalecPartialBranchWrites.h\"

static void probe(float u) {
    EmbeddedGalecPartialBranchWritesState state;
    EmbeddedGalecPartialBranchWrites_startup(&state);
    EmbeddedGalecPartialBranchWrites_recalibrate(&state);
    state.u = u;
    EmbeddedGalecPartialBranchWrites_dostep(&state);
    printf(\"%.1f %.1f %.1f\\n\", (double)state.y1, (double)state.y2, (double)state.y3);
}

int main(void) {
    probe(1.0f);
    probe(0.0f);
    return 0;
}
";

const FROM_QUAT_MODEL: &str = "EmbeddedGalecFromQuat";

/// `LieGroups.SO3.EulerB321.from_Quat` verbatim in shape: the gimbal-lock
/// branch and the ordinary branch each assign all three Euler components, and
/// the component each branch writes *last* differs. Dropping all but the last
/// write per branch zeroes pitch on both paths and yaw on the ordinary one.
const FROM_QUAT_FIXTURE: &str = "\
model EmbeddedGalecFromQuat
  function fromQuat
    input Real q[4];
    output Real euler[3];
  protected
    Real a, b, c, d;
    Real sinp;
  algorithm
    a := q[1];
    b := q[2];
    c := q[3];
    d := q[4];
    sinp := 2.0*(a*c - d*b);
    sinp := min(max(sinp, -1.0), 1.0);
    if sinp * sinp > 0.9999 * 0.9999 then
      euler[2] := asin(sinp);
      euler[3] := 0.0;
      euler[1] := atan2(2.0*(b*c + a*d), 1.0 - 2.0*(c*c + d*d));
    else
      euler[1] := atan2(2.0*(a*d + b*c), 1.0 - 2.0*(c*c + d*d));
      euler[2] := asin(sinp);
      euler[3] := atan2(2.0*(a*b + c*d), 1.0 - 2.0*(b*b + c*c));
    end if;
  end fromQuat;

  constant Real samplePeriod = 0.1;
  input Real q[4];
  discrete output Real yaw(start = 0.0);
  discrete output Real pitch(start = 0.0);
  discrete output Real roll(start = 0.0);
protected
  discrete Real e[3];
equation
  when sample(0.0, samplePeriod) then
    e = fromQuat(q);
    yaw = e[1];
    pitch = e[2];
    roll = e[3];
  end when;
end EmbeddedGalecFromQuat;
";

/// Compile `fixture` to embedded C, build it with `driver`, run it, and return
/// the generated C source together with the program's stdout.
pub(super) fn build_and_run(model: &str, fixture: &str, driver: &str) -> (String, String) {
    let dir = tempdir().expect("tempdir");
    let out_dir = dir.path().join("out");
    let file = write_fixture(dir.path(), model, fixture);
    let output = run_compile_embedded_c_galec(&file, &out_dir);
    assert!(
        output.status.success(),
        "`compile --target embedded-c-galec` failed for {model}.\nstdout:\n{}\nstderr:\n{}",
        String::from_utf8_lossy(&output.stdout),
        String::from_utf8_lossy(&output.stderr)
    );

    let source = out_dir.join(format!("{model}.c"));
    let generated = fs::read_to_string(&source).expect("read generated C source");
    super::cc_support::assert_every_static_function_is_called(&generated);
    super::cc_support::assert_clang_formatted_when_available(&source);
    super::cc_support::assert_clang_formatted_when_available(&out_dir.join(format!("{model}.h")));
    let kernels = out_dir.join(super::cc_support::GALEC_KERNEL_LIBRARY);
    assert!(kernels.is_file(), "missing {}", kernels.display());
    let driver_path = out_dir.join("main.c");
    fs::write(&driver_path, driver).expect("write driver");
    let program = out_dir.join("probe");
    // The model unit is NOT self-contained: its whole-array moves and fills are
    // calls into the shared kernel library emitted beside it, so every link of a
    // generated unit takes both translation units — which is exactly what the
    // CLI's completion message tells an integrator to do. A link that omits the
    // library fails on `rumoca_galec_copy_real`/`rumoca_galec_fill_real` for any
    // fixture holding an array, which is every fixture below.
    let compile = assurance_c99_cc()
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
        "strict cc -std=c99 compile failed for {model}.\nstderr:\n{}\nsource:\n{generated}",
        String::from_utf8_lossy(&compile.stderr)
    );

    let run = Command::new(&program).output().expect("run probe");
    assert!(
        run.status.success(),
        "{model} probe exited with {:?}",
        run.status.code()
    );
    let stdout = String::from_utf8_lossy(&run.stdout).replace("\r\n", "\n");
    (generated, stdout)
}

/// Every element write of a conditional branch reaches the emitted code.
#[test]
fn every_element_write_of_a_function_branch_survives_projection() {
    let (_, stdout) = build_and_run(
        BRANCH_WRITES_MODEL,
        BRANCH_WRITES_FIXTURE,
        BRANCH_WRITES_DRIVER,
    );
    assert_eq!(
        stdout, "10.0 20.0 30.0\n11.0 22.0 33.0\n",
        "each branch of `triple` must leave all three of its writes behind"
    );
}

/// Branches that write different element subsets keep both their own writes
/// and the pre-conditional value of every element they do not name.
#[test]
fn partially_overlapping_branch_write_sets_keep_untouched_elements() {
    let (_, stdout) = build_and_run(
        PARTIAL_BRANCH_MODEL,
        PARTIAL_BRANCH_FIXTURE,
        PARTIAL_BRANCH_DRIVER,
    );
    assert_eq!(
        stdout, "10.0 20.0 3.0\n1.0 22.0 33.0\n",
        "an element no branch write names must keep its pre-conditional value"
    );
}

/// The original regression has unrestricted atan2 arguments inside
/// a helper. Preserve the input and refuse it until its domain can be
/// proved. The adjacent array-write controls still exercise both branches.
#[test]
fn unproved_atan2_in_a_reachable_helper_refuses_the_whole_export() {
    let dir = tempdir().expect("tempdir");
    let file = write_fixture(dir.path(), FROM_QUAT_MODEL, FROM_QUAT_FIXTURE);
    let out = dir.path().join("out");
    let output = run_compile_embedded_c_galec(&file, &out);
    let stderr = strip_ansi(&String::from_utf8_lossy(&output.stderr));
    assert!(
        !output.status.success() && stderr.contains("EGT017") && stderr.contains("`atan2-domain`"),
        "{stderr}"
    );
    assert!(!out.exists());
}

// ---------------------------------------------------------------------------
// Diverted update chains meeting the whole-array move (MLS §11.5 + §12.4.4).
//
// The chain-peel fix above emits a branch's element writes in place only when
// the peeled chain's ROOT is one of two things: the target's own current value,
// or a generated function-aggregate seed (a dead store analysis mints only
// after proving every declared element is written first). Any other root is a
// value the algorithm really assigned to the WHOLE target, which an in-place
// element sequence cannot stand in for, so the chain is DIVERTED to the
// aggregate path — the path that materializes the root and the updates together
// as one tensor loop, `y[i] := (i == k) ? written : root[i]`.
//
// That aggregate path is also where the whole-array-move collapse lives: when a
// projection turns out to be the identity at the loop indices, the assignment
// is a whole-array copy through the shared kernel library and no loop is built
// at all. The root guard and the move collapse landed independently, and the
// coverage corpus produces ZERO diversions, so no test reached the aggregate
// path through a diverted chain — the one place the two meet.
//
// The three fixtures below are that intersection, one per shape:
//
//   * `rootOther`     — root is ANOTHER variable's whole value (`y := a` then
//                       an element write, in one branch);
//   * `overwriteAfter`— a whole-array overwrite lands MID-branch, between
//                       element writes, so it both kills the writes before it
//                       and becomes the root of the writes after it;
//   * `condThenElem`  — the root is a nested conditional's join value, with
//                       element writes stacked on top of it.
//
// Each asserts the shape (the branch is a loop over the root, not a sequence of
// in-place stores — i.e. the guard really diverted) AND the executed values. If
// a shape assertion ever fails, re-derive what the guard now does before
// touching the expected numbers: the numbers are hand-computed from the
// Modelica and do not depend on which path lowers it.
// ---------------------------------------------------------------------------

const ADV_ROOT_OTHER_MODEL: &str = "EmbeddedGalecAdvRootOther";

/// `y := a` (a local the function itself filled) followed by element writes,
/// inside both branches. The chain peels down to a root that is `a`'s value,
/// not `y`'s, so the element writes may not run in place: dropping the root
/// would leave `y` holding the entry seed everywhere the branch does not name.
const ADV_ROOT_OTHER_FIXTURE: &str = "\
model EmbeddedGalecAdvRootOther
  function rootOther
    input Real u;
    output Real y[3];
  protected
    Real a[3];
  algorithm
    a[1] := 1.0;
    a[2] := 2.0;
    a[3] := 3.0;
    if u > 0.5 then
      y := a;
      y[2] := 5.0;
    else
      y := a;
      y[1] := 7.0;
      y[3] := 9.0;
    end if;
  end rootOther;

  constant Real samplePeriod = 0.1;
  input Real u;
  discrete output Real y1(start = 0.0);
  discrete output Real y2(start = 0.0);
  discrete output Real y3(start = 0.0);
protected
  discrete Real e[3];
equation
  when sample(0.0, samplePeriod) then
    e = rootOther(u);
    y1 = e[1];
    y2 = e[2];
    y3 = e[3];
  end when;
end EmbeddedGalecAdvRootOther;
";

const ADV_ROOT_OTHER_DRIVER: &str = "\
#include <stdio.h>
#include \"EmbeddedGalecAdvRootOther.h\"

static void probe(float u) {
    EmbeddedGalecAdvRootOtherState state;
    EmbeddedGalecAdvRootOther_startup(&state);
    EmbeddedGalecAdvRootOther_recalibrate(&state);
    state.u = u;
    EmbeddedGalecAdvRootOther_dostep(&state);
    printf(\"%.1f %.1f %.1f\\n\", (double)state.y1, (double)state.y2, (double)state.y3);
}

int main(void) {
    probe(1.0f);
    probe(0.0f);
    return 0;
}
";

const ADV_OVERWRITE_AFTER_MODEL: &str = "EmbeddedGalecAdvOverwriteAfter";

/// A whole-array overwrite in the MIDDLE of a branch: `y[1] := 10` is killed by
/// the `y := b` that follows it, and `y[3] := 30` is a write ON TOP of `b`.
/// This is the shape where the whole-array move and the diverted element writes
/// have to be materialized together — the move cannot be collapsed into a
/// standalone whole-array copy, because the writes stacked on it would then be
/// applied to the wrong base or dropped. The `else` branch names no whole value
/// and must still lower as a plain in-place store, keeping both regimes in one
/// emitted body.
const ADV_OVERWRITE_AFTER_FIXTURE: &str = "\
model EmbeddedGalecAdvOverwriteAfter
  function overwriteAfter
    input Real u;
    output Real y[3];
  protected
    Real b[3];
  algorithm
    b[1] := 100.0;
    b[2] := 200.0;
    b[3] := 300.0;
    y[1] := 1.0;
    y[2] := 2.0;
    y[3] := 3.0;
    if u > 0.5 then
      y[1] := 10.0;
      y := b;
      y[3] := 30.0;
    else
      y[2] := 20.0;
    end if;
  end overwriteAfter;

  constant Real samplePeriod = 0.1;
  input Real u;
  discrete output Real y1(start = 0.0);
  discrete output Real y2(start = 0.0);
  discrete output Real y3(start = 0.0);
protected
  discrete Real e[3];
equation
  when sample(0.0, samplePeriod) then
    e = overwriteAfter(u);
    y1 = e[1];
    y2 = e[2];
    y3 = e[3];
  end when;
end EmbeddedGalecAdvOverwriteAfter;
";

const ADV_OVERWRITE_AFTER_DRIVER: &str = "\
#include <stdio.h>
#include \"EmbeddedGalecAdvOverwriteAfter.h\"

static void probe(float u) {
    EmbeddedGalecAdvOverwriteAfterState state;
    EmbeddedGalecAdvOverwriteAfter_startup(&state);
    EmbeddedGalecAdvOverwriteAfter_recalibrate(&state);
    state.u = u;
    EmbeddedGalecAdvOverwriteAfter_dostep(&state);
    printf(\"%.1f %.1f %.1f\\n\", (double)state.y1, (double)state.y2, (double)state.y3);
}

int main(void) {
    probe(1.0f);
    probe(0.0f);
    return 0;
}
";

const ADV_COND_THEN_ELEM_MODEL: &str = "EmbeddedGalecAdvCondThenElem";

/// A conditional INSIDE a branch, followed by element writes of the same value.
/// Peeling `y[3] := 33` and `y[2] := 22` stops at the inner conditional's join
/// value, which is neither the target's current value nor a generated seed, so
/// the whole branch diverts and the join has to be materialized under the
/// writes stacked on it. The inner branches disagree only on `y[1]`, so a lost
/// join shows up as the wrong first component while the other two still look
/// right.
const ADV_COND_THEN_ELEM_FIXTURE: &str = "\
model EmbeddedGalecAdvCondThenElem
  function condThenElem
    input Real u;
    input Real v;
    output Real y[3];
  algorithm
    y[1] := 1.0;
    y[2] := 2.0;
    y[3] := 3.0;
    if u > 0.5 then
      if v > 0.5 then
        y[1] := 11.0;
      else
        y[1] := 12.0;
      end if;
      y[2] := 22.0;
      y[3] := 33.0;
    else
      y[3] := 44.0;
    end if;
  end condThenElem;

  constant Real samplePeriod = 0.1;
  input Real u;
  input Real v;
  discrete output Real y1(start = 0.0);
  discrete output Real y2(start = 0.0);
  discrete output Real y3(start = 0.0);
protected
  discrete Real e[3];
equation
  when sample(0.0, samplePeriod) then
    e = condThenElem(u, v);
    y1 = e[1];
    y2 = e[2];
    y3 = e[3];
  end when;
end EmbeddedGalecAdvCondThenElem;
";

const ADV_COND_THEN_ELEM_DRIVER: &str = "\
#include <stdio.h>
#include \"EmbeddedGalecAdvCondThenElem.h\"

static void probe(float u, float v) {
    EmbeddedGalecAdvCondThenElemState state;
    EmbeddedGalecAdvCondThenElem_startup(&state);
    EmbeddedGalecAdvCondThenElem_recalibrate(&state);
    state.u = u;
    state.v = v;
    EmbeddedGalecAdvCondThenElem_dostep(&state);
    printf(\"%.1f %.1f %.1f\\n\", (double)state.y1, (double)state.y2, (double)state.y3);
}

int main(void) {
    probe(1.0f, 1.0f);
    probe(1.0f, 0.0f);
    probe(0.0f, 1.0f);
    return 0;
}
";

/// A chain whose root is another variable's whole value diverts to the
/// root is materialized into the target before any element store runs, and the
/// result keeps that value under the element writes stacked on it.
#[test]
fn a_chain_rooted_in_another_value_diverts_and_keeps_that_value() {
    let (_, stdout) = build_and_run(
        ADV_ROOT_OTHER_MODEL,
        ADV_ROOT_OTHER_FIXTURE,
        ADV_ROOT_OTHER_DRIVER,
    );
    assert_eq!(
        stdout, "1.0 5.0 3.0\n7.0 2.0 9.0\n",
        "`y := a` must survive the element writes stacked on it"
    );
}

/// A whole-array overwrite between element writes kills what precedes it and
/// becomes the root of what follows it.
#[test]
fn a_mid_branch_whole_array_overwrite_roots_the_writes_after_it() {
    let (_, stdout) = build_and_run(
        ADV_OVERWRITE_AFTER_MODEL,
        ADV_OVERWRITE_AFTER_FIXTURE,
        ADV_OVERWRITE_AFTER_DRIVER,
    );
    assert_eq!(
        stdout, "100.0 200.0 30.0\n1.0 20.0 3.0\n",
        "the overwrite must erase `y[1] := 10` and carry `y[3] := 30` on top of `b`"
    );
}

/// A nested conditional's join value roots the element writes that follow it.
#[test]
fn element_writes_after_a_nested_conditional_keep_its_join() {
    let (_, stdout) = build_and_run(
        ADV_COND_THEN_ELEM_MODEL,
        ADV_COND_THEN_ELEM_FIXTURE,
        ADV_COND_THEN_ELEM_DRIVER,
    );
    assert_eq!(
        stdout, "11.0 22.0 33.0\n12.0 22.0 33.0\n1.0 2.0 44.0\n",
        "the inner conditional decides `y[1]` and the writes after it must not \
         erase that decision"
    );
}

const UPDATE_CHAIN_MODEL: &str = "UpdateChain";

/// A 15x15 concatenation of negated skew blocks and identities, the shape of
/// an error-state transition matrix: the Solve program fills its result
/// through one in-place element update per element.
const UPDATE_CHAIN_FIXTURE: &str = r#"
model UpdateChain
  constant Integer n = 15;
  function wedge
    input Real v[3];
    output Real S[3, 3];
  algorithm
    S := [0, -v[3], v[2]; v[3], 0, -v[1]; -v[2], v[1], 0];
  end wedge;
  function errorDynamics
    input Real w[3];
    input Real force[3];
    output Real A[n, n];
  protected
    Real omegaCross[3, 3];
    Real forceCross[3, 3];
  algorithm
    omegaCross := wedge(w);
    forceCross := wedge(force);
    A := cat(1,
      cat(2, -omegaCross, identity(3), zeros(3, 9)),
      cat(2, zeros(3, 3), -omegaCross, -forceCross, zeros(3, 3), -identity(3)),
      cat(2, zeros(3, 6), -omegaCross, -identity(3), zeros(3, 3)),
      zeros(6, n));
  end errorDynamics;
  discrete Real x[n, n](each start = 0.5);
equation
  when sample(0.0, 0.001) then
    x = errorDynamics(pre(x[1, 1:3]), pre(x[2, 1:3]));
  end when;
end UpdateChain;
"#;

/// #483 EC002: the template names an in-place update's storage through the
/// chain of updates before it. A chain as long as the filled matrix must
/// still render (it once exceeded the template's recursion limit) and the C
/// must compile.
#[test]
fn a_long_in_place_update_chain_renders_and_compiles() {
    let dir = tempdir().expect("tempdir");
    let out_dir = dir.path().join("out");
    let file = write_fixture(dir.path(), UPDATE_CHAIN_MODEL, UPDATE_CHAIN_FIXTURE);
    let output = run_compile_embedded_c_galec(&file, &out_dir);
    assert!(
        output.status.success(),
        "the update chain must render: {}",
        strip_ansi(&String::from_utf8_lossy(&output.stderr))
    );
    let model_source = out_dir.join(format!("{UPDATE_CHAIN_MODEL}.c"));
    let compile = assurance_c99_cc()
        .arg("-c")
        .arg("-o")
        .arg(out_dir.join(format!("{UPDATE_CHAIN_MODEL}.o")))
        .arg(&model_source)
        .output()
        .expect("run cc");
    assert!(
        compile.status.success(),
        "the rendered update chain must compile.\nstderr:\n{}",
        String::from_utf8_lossy(&compile.stderr)
    );
}

const DISTINCT_SIGNALS_MODEL: &str = "DistinctSignalsAcrossARegionCall";

const DISTINCT_SIGNALS_DRIVER: &str = r#"#include <stdio.h>
#include "DistinctSignalsAcrossARegionCall.h"
int main(void) {
    static DistinctSignalsAcrossARegionCallState state;
    DistinctSignalsAcrossARegionCall_startup(&state);
    DistinctSignalsAcrossARegionCall_recalibrate(&state);
    DistinctSignalsAcrossARegionCall_dostep(&state);
    printf("%lu\n", (unsigned long)state.rumoca_galec_error_signal_status);
    return 0;
}
"#;

/// Beta 2 real(k) can raise OVERFLOW on binary32. A loop cannot publish
/// that signal from an earlier iteration when a later v[i] access faults.
#[test]
fn a_potentially_lossy_conversion_in_a_faulting_loop_is_refused() {
    let source = super::galec_solve_refinement::pub_signals::DISTINCT_SIGNALS_ACROSS_A_REGION_CALL
        .replace("Real k;", "Integer k;");
    let dir = tempdir().expect("tempdir");
    let file = write_fixture(dir.path(), DISTINCT_SIGNALS_MODEL, &source);
    let out = dir.path().join("out");
    let result = run_compile_embedded_c_galec(&file, &out);
    let error = strip_ansi(&String::from_utf8_lossy(&result.stderr));
    assert!(!result.status.success());
    assert!(
        error.contains("EL007") && error.contains("fault after"),
        "{error}"
    );
    assert!(!out.exists());
}

/// #483 EL007 in C: the caller's NAN raised at its top level and the
/// callee's OVERFLOW raised before its fault inside a region both reach the
/// status word with the fault bit, as in the GALEC oracle.
#[test]
fn a_fault_keeps_the_caller_and_callee_signals_in_c() {
    let dir = tempdir().expect("tempdir");
    let out_dir = dir.path().join("out");
    let file = write_fixture(
        dir.path(),
        DISTINCT_SIGNALS_MODEL,
        super::galec_solve_refinement::pub_signals::DISTINCT_SIGNALS_ACROSS_A_REGION_CALL,
    );
    let output = run_compile_embedded_c_galec(&file, &out_dir);
    assert!(
        output.status.success(),
        "the fixture must export: {}",
        strip_ansi(&String::from_utf8_lossy(&output.stderr))
    );
    let driver = out_dir.join("distinct_signals.c");
    fs::write(&driver, DISTINCT_SIGNALS_DRIVER).expect("write driver");
    let program = out_dir.join("distinct_signals");
    let compile = assurance_c99_cc()
        .arg("-o")
        .arg(&program)
        .arg(&driver)
        .arg(out_dir.join(format!("{DISTINCT_SIGNALS_MODEL}.c")))
        .arg(out_dir.join(super::cc_support::GALEC_KERNEL_LIBRARY))
        .arg("-lm")
        .output()
        .expect("run cc");
    assert!(
        compile.status.success(),
        "driver compile failed:\n{}",
        String::from_utf8_lossy(&compile.stderr)
    );
    let run = Command::new(&program).output().expect("run driver");
    let status: u64 = String::from_utf8_lossy(&run.stdout)
        .trim()
        .parse()
        .expect("the driver prints the status word");
    // SIGNALS order: INVALID_ARGUMENT, OVERFLOW, NAN, ...; bit 31 is the fault.
    let (overflow, nan, fault) = (1 << 1, 1 << 2, 1 << 31);
    assert_eq!(
        status & (overflow | nan | fault),
        overflow | nan | fault,
        "status word {status:#x} must keep NAN, OVERFLOW and the fault bit"
    );
}

const PENDING_SIGNAL_MODEL: &str = "PendingSignalInAFunctionRegion";

const PENDING_SIGNAL_DRIVER: &str = r#"#include <stdio.h>
#include "PendingSignalInAFunctionRegion.h"
int main(void) {
    static PendingSignalInAFunctionRegionState state;
    PendingSignalInAFunctionRegion_startup(&state);
    PendingSignalInAFunctionRegion_recalibrate(&state);
    for (int tick = 1; tick <= 3; ++tick) {
        PendingSignalInAFunctionRegion_dostep(&state);
        printf("%lu\n", (unsigned long)state.rumoca_galec_error_signal_status);
    }
    return 0;
}
"#;

/// #483 EL007 B10 in C: inside a function's `if` a call raises NAN, then an
/// increment overflows at the third DoStep. The split `if` publishes the
/// call's bit first, so the faulting step's status word keeps NAN with the
/// fault bit, as in the GALEC oracle; the steps before it do not fault.
#[test]
fn a_raise_before_a_fault_in_a_function_if_reaches_the_c_status() {
    let dir = tempdir().expect("tempdir");
    let out_dir = dir.path().join("out");
    let file = write_fixture(
        dir.path(),
        PENDING_SIGNAL_MODEL,
        super::galec_solve_refinement::pub_signals::PENDING_SIGNAL_IN_A_FUNCTION_REGION,
    );
    let output = run_compile_embedded_c_galec(&file, &out_dir);
    assert!(
        output.status.success(),
        "the fixture must export: {}",
        strip_ansi(&String::from_utf8_lossy(&output.stderr))
    );
    let driver = out_dir.join("pending_signal.c");
    fs::write(&driver, PENDING_SIGNAL_DRIVER).expect("write driver");
    let program = out_dir.join("pending_signal");
    let compile = assurance_c99_cc()
        .arg("-o")
        .arg(&program)
        .arg(&driver)
        .arg(out_dir.join(format!("{PENDING_SIGNAL_MODEL}.c")))
        .arg(out_dir.join(super::cc_support::GALEC_KERNEL_LIBRARY))
        .arg("-lm")
        .output()
        .expect("run cc");
    assert!(
        compile.status.success(),
        "driver compile failed:\n{}",
        String::from_utf8_lossy(&compile.stderr)
    );
    let run = Command::new(&program).output().expect("run driver");
    let statuses: Vec<u64> = String::from_utf8_lossy(&run.stdout)
        .lines()
        .map(|line| line.trim().parse().expect("the driver prints status words"))
        .collect();
    // SIGNALS order: INVALID_ARGUMENT, OVERFLOW, NAN, ...; bit 31 is the fault.
    let (nan, fault) = (1 << 2, 1 << 31);
    assert_eq!(statuses.len(), 3, "{statuses:?}");
    for (tick, status) in statuses[..2].iter().enumerate() {
        assert_eq!(
            status & fault,
            0,
            "DoStep {} must not fault: {status:#x}",
            tick + 1
        );
    }
    assert_eq!(
        statuses[2] & (nan | fault),
        nan | fault,
        "DoStep 3's status word {:#x} must keep NAN with the fault bit",
        statuses[2]
    );
}

/// Traversing a nested array with a pointer into the first row is undefined
/// in C99. An execution test alone cannot reliably detect that misuse.
#[test]
fn nested_state_arrays_cross_row_and_plane_boundaries_in_flat_storage() {
    let dir = tempdir().unwrap();
    let out = dir.path().join("out");
    let model = "NestedStorage";
    let fixture = write_fixture(
        dir.path(),
        model,
        r#"
model NestedStorage
  input Real a[2,3];
  input Real b[2,3,2];
  discrete output Real y[2,3](each start=0.0);
  discrete output Real z[2,3,2](each start=0.0);
algorithm
  when sample(0.0, 0.1) then
    y := a;
    z := b;
  end when;
end NestedStorage;
"#,
    );
    let result = run_compile_embedded_c_galec(&fixture, &out);
    assert!(
        result.status.success(),
        "{}",
        String::from_utf8_lossy(&result.stderr)
    );
    let source = out.join("NestedStorage.c");
    let text = fs::read_to_string(&source).unwrap();
    for field in ["a", "b", "y", "z"] {
        assert!(!text.contains(&format!("&self->{field}[0][0]")), "{text}");
        assert!(text.contains(&format!("sizeof self->{field}")), "{text}");
    }
    let driver = out.join("rows.c");
    fs::write(
        &driver,
        r#"
#include "NestedStorage.h"
int main(void) {
    NestedStorageState s = {0};
    NestedStorage_startup(&s);
    s.a[0][2] = 1.0f;
    s.a[1][0] = 2.0f;
    s.b[0][2][1] = 3.0f;
    s.b[1][0][0] = 4.0f;
    s.b[1][2][1] = 5.0f;
    NestedStorage_dostep(&s);
    if (s.y[0][2] != 1.0f || s.y[1][0] != 2.0f) { return 1; }
    if (s.z[0][2][1] != 3.0f || s.z[1][0][0] != 4.0f || s.z[1][2][1] != 5.0f) { return 2; }
    return s.rumoca_galec_error_signal_status != 0u;
}
"#,
    )
    .unwrap();
    let binary = out.join("rows");
    let result = assurance_c99_cc()
        .arg(driver)
        .arg(source)
        .arg(out.join(super::cc_support::GALEC_KERNEL_LIBRARY))
        .arg("-lm")
        .arg("-o")
        .arg(&binary)
        .output()
        .unwrap();
    assert!(
        result.status.success(),
        "{}",
        String::from_utf8_lossy(&result.stderr)
    );
    assert!(Command::new(binary).status().unwrap().success());
}
