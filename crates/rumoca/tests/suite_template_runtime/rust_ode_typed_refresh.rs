//! rust-ode prints an algebraic refresh the scalar block cannot print the way
//! c-ode does: through the shared refresh's assignment steps, with every
//! typed pure-call owner a Rust function with loops. The two targets agree
//! bit for bit, and fail together.
use rumoca::Compiler;
use rumoca_compile::codegen::targets::RenderedTargetFile;
use std::path::Path;
use std::process::Command;

const SOURCE: &str = r#"
package TypedRefresh
  function weighted "A carry updated in place by a fold with a run-time trip count"
    input Integer n;
    input Real a;
    input Real w[4];
    output Real s;
    output Real at;
  protected
    Real v[4];
  algorithm
    v := w;
    for i in 1:min(n, 4) loop
      v[i] := v[i] * a + i;
    end for;
    s := sum(v) + div(7 * n, 3) + mod(-n, 3) + rem(-n, 4);
    at := v[n];
  end weighted;
  model Mixed "An algebraic refresh through the call, read by a state's derivative"
    parameter Integer n = 2;
    parameter Real w[4] = {1, 2, 3, 4};
    Real x(start = 1, fixed = true);
    Real z, t;
  equation
    (z, t) = weighted(n, x, w);
    der(x) = -0.5 * z + t;
  end Mixed;
  model Coupled "A linear algebraic block: the Rust refresh prints no block"
    parameter Integer n = 2;
    parameter Real w[4] = {1, 2, 3, 4};
    Real x(start = 1, fixed = true);
    Real z, t, a, b;
  equation
    (z, t) = weighted(n, x, w);
    2 * a + b = z;
    a - b = t;
    der(x) = -a;
  end Coupled;
end TypedRefresh;
"#;

fn render(target: &str, model: &str) -> Result<Vec<RenderedTargetFile>, String> {
    let compiled = Compiler::new()
        .model(model)
        .compile_str(SOURCE, "TypedRefresh.mo")
        .unwrap_or_else(|error| panic!("{model} compiles: {error:?}"));
    rumoca::render_target_files(&compiled, model, target, None)
        .map_err(|error| format!("{error:#}"))
}

fn write(files: &[RenderedTargetFile], directory: &Path) {
    for file in files {
        let path = directory.join(&file.path);
        std::fs::create_dir_all(path.parent().expect("rendered file directory")).unwrap();
        std::fs::write(&path, &file.content).unwrap();
    }
}

fn run(command: &mut Command, what: &str) -> String {
    let output = command
        .output()
        .unwrap_or_else(|error| panic!("{what}: {error}"));
    assert!(
        output.status.success(),
        "{what}: {}{}",
        String::from_utf8_lossy(&output.stdout),
        String::from_utf8_lossy(&output.stderr)
    );
    String::from_utf8_lossy(&output.stdout).into_owned()
}

/// The cases each driver evaluates: `n` (the run-time Integer argument) and
/// the state `x`. `n = 5` reads `v[5]` of a four-element array, a fault; a
/// huge `x` overflows to a non-finite refresh; `n = 2.5` is no Integer, and
/// the call refuses it.
const CASES: &str = "{2.0, 1.0}, {4.0, -0.75}, {1.0, 3.5}, {5.0, 1.0}, {2.0, 1e308}, {2.5, 1.0}";

/// Prints the slots the Rust driver needs, then one line per case: the bits
/// of `z`, `t` and `der(x)`, or `fail`.
const C_DRIVER: &str = r#"
#include <stdio.h>
#include <stdint.h>
#include <string.h>
#include "PREFIX_ode.h"
static unsigned long long bits(double value) {
    uint64_t word;
    memcpy(&word, &value, sizeof word);
    return (unsigned long long)word;
}
int main(void) {
    static const double cases[][2] = { CASES };
    double p[RUMOCA_UPPER_P_LEN], y[RUMOCA_UPPER_Y_LEN] = {0}, dx[1];
    int n = PREFIX_p_slot("n"), x = PREFIX_y_slot("x"), z = PREFIX_y_slot("z"), t = PREFIX_y_slot("t");
    if (n < 0 || x < 0 || z < 0 || t < 0) return 3;
    printf("%d %d %d %d\n", n, x, z, t);
    for (size_t c = 0; c < sizeof cases / sizeof cases[0]; ++c) {
        memcpy(p, PREFIX_default_p, sizeof p);
        p[n] = cases[c][0];
        y[x] = cases[c][1];
        if (PREFIX_init_params(p) != 0 || PREFIX_refresh_algebraics(0.0, y, p) != 0
            || PREFIX_derivative_rhs(0.0, y, p, dx) != 0) {
            printf("fail\n");
            continue;
        }
        printf("%016llx %016llx %016llx\n", bits(y[z]), bits(y[t]), bits(dx[0]));
    }
    return 0;
}
"#;

/// The same cases through the Rust module, given the slots the C driver
/// printed.
const RUST_DRIVER: &str = r#"
mod generated;
fn main() {
    let slots: Vec<usize> = std::env::args().skip(1).map(|s| s.parse().unwrap()).collect();
    let (n, x, z, t) = (slots[0], slots[1], slots[2], slots[3]);
    let cases: [[f64; 2]; _] = [CASES];
    let mut y = vec![0.0; generated::Y_LEN];
    let mut dx = [0.0; 1];
    for case in cases {
        let mut p = generated::DEFAULT_P.to_vec();
        p[n] = case[0];
        y[x] = case[1];
        let evaluated = generated::init_params(&mut p)
            .and_then(|()| generated::refresh_algebraics(0.0, &mut y, &p))
            .and_then(|()| generated::derivative_rhs(0.0, &y, &p, &mut dx));
        match evaluated {
            Ok(()) => println!("{:016x} {:016x} {:016x}", y[z].to_bits(), y[t].to_bits(), dx[0].to_bits()),
            Err(_) => println!("fail"),
        }
    }
}
"#;

/// The refresh through a fold that edits its carry in place: c-ode and
/// rust-ode print the same bits for every case, and fail on the same cases.
#[test]
fn rust_ode_prints_the_shared_refresh_with_typed_owners_bit_identical_to_c_ode() {
    let model = "TypedRefresh.Mixed";
    let work = tempfile::tempdir().expect("work directory");
    let c = work.path().join("c");
    let rust = work.path().join("rust");
    let c_files = render("c-ode", model).expect("c-ode prints the shared refresh");
    let rust_files = render("rust-ode", model).expect("rust-ode prints the shared refresh");
    // The fold's carry is consumed (`print.consumed_registers`), so its
    // element update moves the carry rather than copying it on every pass.
    let module = &rust_files
        .iter()
        .find(|file| file.path.ends_with(".rs"))
        .expect("a rust-ode module")
        .content;
    assert!(
        !module
            .lines()
            .any(|line| line.contains("::try_from(") && line.contains("] = ")),
        "an element update copies its consumed carry:\n{module}"
    );
    write(&c_files, &c);
    write(&rust_files, &rust);
    let header = c_files
        .iter()
        .find(|file| file.path.ends_with("_ode.h"))
        .expect("a c-ode header");
    let prefix = header.path.strip_suffix("_ode.h").expect("an _ode header");
    std::fs::write(
        c.join("driver.c"),
        C_DRIVER
            .replace("PREFIX", prefix)
            .replace("UPPER", &prefix.to_uppercase())
            .replace("CASES", CASES),
    )
    .unwrap();
    let units = c_files
        .iter()
        .filter(|file| file.path.ends_with(".c"))
        .map(|file| c.join(&file.path));
    run(
        Command::new("cc")
            .args(["-std=c11", "-Wall", "-Wextra", "-Werror", "-O2"])
            .arg(format!("-I{}", c.display()))
            .arg(c.join("driver.c"))
            .args(units)
            .args(["-lm", "-o"])
            .arg(c.join("driver")),
        "compile the c-ode driver",
    );
    let module = rust_files
        .iter()
        .find(|file| file.path.ends_with(".rs"))
        .expect("a rust-ode module");
    std::fs::rename(rust.join(&module.path), rust.join("generated.rs")).unwrap();
    std::fs::write(
        rust.join("main.rs"),
        RUST_DRIVER.replace("CASES", &CASES.replace('{', "[").replace('}', "]")),
    )
    .unwrap();
    run(
        Command::new("rustc")
            .args(["--edition=2024", "-Dwarnings", "-O"])
            .arg(rust.join("main.rs"))
            .arg("-o")
            .arg(rust.join("driver")),
        "compile the rust-ode driver",
    );
    let c_output = run(&mut Command::new(c.join("driver")), "run the c-ode driver");
    let (slots, c_cases) = c_output.split_once('\n').expect("slots, then cases");
    let rust_output = run(
        Command::new(rust.join("driver")).args(slots.split_whitespace()),
        "run the rust-ode driver",
    );
    assert_eq!(rust_output, c_cases);
    let outcomes = c_cases.lines().collect::<Vec<_>>();
    assert_eq!(outcomes.len(), 6, "{c_cases}");
    assert!(
        outcomes[..3].iter().all(|line| *line != "fail"),
        "{c_cases}"
    );
    assert_eq!(outcomes[3..], ["fail", "fail", "fail"], "{c_cases}");
}

/// A refresh with an algebraic block is printed by c-ode's shared kernel,
/// but rust-ode prints assignment steps only: it refuses before writing.
#[test]
fn rust_ode_refuses_a_refresh_block() {
    render("c-ode", "TypedRefresh.Coupled").expect("c-ode settles the linear block");
    let error = render("rust-ode", "TypedRefresh.Coupled").expect_err("rust-ode prints no block");
    assert!(
        error.contains("unsupported-feature:residual_equations")
            && error.contains("not an algebraic block"),
        "{error}"
    );
}
