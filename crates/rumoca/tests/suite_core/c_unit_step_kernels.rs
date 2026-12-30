//! A generated C unit defines the numerical kernels it calls and no others.
//!
//! The kernels are `static inline`. Clang reports one that nothing calls under
//! `-Wunused-function` when the unit's own file defines it, not a header. GCC
//! reports both once `inline` is defined away, so the test reads the file of
//! each report. GCC finds an unused function only when it compiles the unit:
//! `-fsyntax-only` stays silent.
//!
//! The Solve IR lists the kernels a unit needs (`fmi::StepKernels`). A list that
//! is too long is an unused function here, and one that is too short leaves a
//! call without a definition.

use rumoca::Compiler;
use rumoca_compile::codegen::targets::RenderedTargetFile;

const SOURCE: &str = r#"
package Units
  model Plain "No projection, no event"
    Real x(start = 1, fixed = true);
  equation
    der(x) = -x;
  end Plain;

  model Settled "An initialization and no projection block"
    parameter Real p(fixed = false, start = 1);
    Real x(start = 1, fixed = true);
  initial equation
    p * p + p = 3;
  equation
    der(x) = -p * x;
  end Settled;

  model Loop "A nonlinear algebraic projection"
    Real x(start = 1, fixed = true);
    Real y(start = 0.5);
  equation
    der(x) = -y;
    y + y * y * y = x;
  end Loop;

  model LinearLoop "A linear algebraic projection"
    Real x(start = 1, fixed = true);
    Real y;
    Real z;
  equation
    der(x) = -y;
    2 * y + z = x;
    y - (1 + x * x) * z = 1;
  end LinearLoop;

  model SettledLoop "Both"
    parameter Real p(fixed = false, start = 1);
    Real x(start = 1, fixed = true);
    Real y(start = 0.5);
  initial equation
    p * p + p = 3;
  equation
    der(x) = -p * y;
    y + y * y * y = x;
  end SettledLoop;

  model Located "A state event"
    Real x(start = 1, fixed = true);
    Real v(start = 0, fixed = true);
  equation
    der(x) = v;
    der(v) = -9.81;
    when x < 0 then
      reinit(v, -0.8 * pre(v));
    end when;
  end Located;

  model Ticks "A periodic event and no state"
    discrete Real n(start = 0, fixed = true);
  equation
    when sample(0, 0.25) then
      n = pre(n) + 1;
    end when;
  end Ticks;
end Units;
"#;

/// Each target with the models it accepts: `c-ode` has no events, no
/// initial equations and no nonlinear solve.
const UNITS: [(&str, &[&str]); 3] = [
    ("fmi2", FMI),
    ("fmi3", FMI),
    ("c-ode", &["Plain", "LinearLoop"]),
];

const FMI: &[&str] = &[
    "Plain",
    "Settled",
    "Loop",
    "LinearLoop",
    "SettledLoop",
    "Located",
    "Ticks",
];

fn render(target: &str, model: &str) -> Vec<RenderedTargetFile> {
    let name = format!("Units.{model}");
    let compiled = Compiler::new()
        .model(&name)
        .compile_str(SOURCE, "Units.mo")
        .unwrap_or_else(|error| panic!("{name} compiles: {error:?}"));
    rumoca::render_target_files(&compiled, &name, target, None)
        .unwrap_or_else(|error| panic!("{target} {name}: {error:#}"))
}

#[test]
fn a_unit_defines_the_kernels_it_calls_and_no_others() {
    for (target, models) in UNITS {
        for model in models {
            compile(target, model, &render(target, model));
        }
    }
}

fn compile(target: &str, model: &str, files: &[RenderedTargetFile]) {
    let work = tempfile::tempdir().expect("work directory");
    let manifest = std::path::Path::new(env!("CARGO_MANIFEST_DIR"));
    let headers = match target {
        "fmi2" => manifest.join("tests/fixtures/fmi2-headers"),
        _ => manifest.join("../rumoca-phase-codegen/src/templates/fmi-ls-wasm/fmi3-headers"),
    };
    for file in files {
        let path = work.path().join(&file.path);
        std::fs::create_dir_all(path.parent().expect("rendered file directory")).unwrap();
        std::fs::write(&path, &file.content).unwrap();
    }
    for file in files.iter().filter(|file| file.path.ends_with(".c")) {
        let unit = work.path().join(&file.path);
        let compilation = std::process::Command::new("cc")
            .args(["-std=c11", "-Dinline=", "-Wunused-function"])
            // A call to a kernel the unit does not define.
            .arg("-Werror=implicit-function-declaration")
            .args(["-c", "-I"])
            .arg(&headers)
            .arg(&unit)
            .arg("-o")
            .arg(work.path().join("unit.o"))
            .env("LC_ALL", "C")
            .output()
            .expect("run cc");
        let reports = String::from_utf8_lossy(&compilation.stderr);
        assert!(
            compilation.status.success(),
            "{target} {model} {}:\n{reports}",
            file.path
        );
        let own = format!("{}:", unit.display());
        let unused: Vec<_> = reports
            .lines()
            .filter(|line| line.starts_with(&own) && line.contains("-Wunused-function"))
            .collect();
        assert!(
            unused.is_empty(),
            "{target} {model} defines functions nothing calls:\n{}",
            unused.join("\n")
        );
    }
}
