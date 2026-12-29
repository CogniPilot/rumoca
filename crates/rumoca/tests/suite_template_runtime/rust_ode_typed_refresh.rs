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
    constant Integer offset[4] = {-10, -5, 0, 5};
  algorithm
    v := w;
    for i in 1:min(n, 4) loop
      v[i] := v[i] * a + offset[i];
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
    render_source(SOURCE, "TypedRefresh.mo", target, model)
}

fn render_source(
    source: &str,
    file: &str,
    target: &str,
    model: &str,
) -> Result<Vec<RenderedTargetFile>, String> {
    let compiled = Compiler::new()
        .model(model)
        .compile_str(source, file)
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

/// Three folds Solve proves independent (SPEC_0040 SOLVE-C104), one per
/// shape: an elimination whose passes edit their rows of the carry in place
/// behind an invariant guard, a pass that sums along its row and then writes
/// one contiguous row of each output, and a pass that writes two Integer
/// flags apart, which has no fork shape in rust-ode and runs in order. `N` is
/// set so that every fold's work reaches rust-ode's fork threshold. `B`'s
/// row goes through `rowScale` because c-ode copies a fused row update's
/// unwritten value into a fold's span (a separate fix).
const FORK_SOURCE: &str = r#"
package ForkShapes
  function eliminate "Pivoted elimination: each pass below the pivot edits its own row in place"
    input Real A0[N, N];
    output Real A[N, N];
  protected
    Real swapRow[N], scale;
    Integer pivot;
  algorithm
    A := A0;
    for column in 1:N loop
      pivot := column;
      for candidate in 1:N loop
        if candidate > column and abs(A[candidate, column]) > abs(A[pivot, column]) then
          pivot := candidate;
        end if;
      end for;
      if abs(A[pivot, column]) < 1e-8 then
        return;
      end if;
      if pivot <> column then
        swapRow := A[column, :];
        A[column, :] := A[pivot, :];
        A[pivot, :] := swapRow;
      end if;
      for lower in 1:N loop
        if lower > column then
          scale := A[lower, column] / A[column, column];
          A[lower, :] := A[lower, :] - scale * A[column, :];
        end if;
      end for;
    end for;
  end eliminate;
  function rowScale "A row times a scalar"
    input Real row[N];
    input Real s;
    output Real scaledRow[N];
  algorithm
    scaledRow := row * s;
  end rowScale;
  function scaled "Each pass sums along its row, then writes its row of each output once"
    input Real A[N, N];
    output Real B[N, N];
    output Real C[N, N];
  protected
    Real s;
  algorithm
    for i in 1:N loop
      s := 0;
      for j in 1:N loop
        if abs(A[i, j]) > 0 then
          s := s + A[i, j] * A[j, i];
        end if;
      end for;
      B[i, :] := rowScale(A[i, :], s);
      C[i, :] := A[i, :] / (1 + abs(s));
    end for;
  end scaled;
  function flags "Each pass writes two Integer flags N apart"
    input Real B[N, N];
    output Integer v[2 * N];
  algorithm
    for i in 1:N loop
      v[i] := if sum(B[i, :] .* B[i, :]) > sum(B[i, :]) then i else -i;
      v[N + i] := if max(B[i, :]) - min(B[i, :]) > 1 then i else 0;
    end for;
  end flags;
  function shapes "The three folds on one matrix, summarized"
    input Real x;
    output Real r[4];
  protected
    Real A[N, N], B[N, N], C[N, N];
    Integer v[2 * N];
  algorithm
    A := eliminate({{x * sin(i * j) + (if i == j then N else 0) for j in 1:N} for i in 1:N});
    (B, C) := scaled(A);
    v := flags(B);
    r := {sum(A), sum(B), sum(C), sum(v) + max(v)};
  end shapes;
  model Shapes
    parameter Real gain = 1e-9;
    Real x(start = 1, fixed = true);
    Real r[4] = shapes(x);
  equation
    der(x) = -x + gain * r[3];
  end Shapes;
end ForkShapes;
"#;

/// The panels of each fold, chosen so its work reaches the threshold.
const FORK_N: usize = 256;

/// Prints the bits of every entry of `y` after the refresh, as the Rust host
/// does, given the state's slot first.
const FORK_C_DRIVER: &str = r#"
#include <stdio.h>
#include <stdint.h>
#include <string.h>
#include "PREFIX_ode.h"
int main(void) {
    static double p[RUMOCA_UPPER_P_LEN], y[RUMOCA_UPPER_Y_LEN];
    int x = PREFIX_y_slot("x");
    if (x < 0) return 3;
    printf("%d\n", x);
    memcpy(p, PREFIX_default_p, sizeof p);
    y[x] = 1.0;
    if (PREFIX_init_params(p) != 0 || PREFIX_refresh_algebraics(0.0, y, p) != 0) {
        printf("fail\n");
        return 0;
    }
    for (size_t i = 0; i < RUMOCA_UPPER_Y_LEN; ++i) {
        uint64_t word;
        memcpy(&word, &y[i], sizeof word);
        printf("%016llx\n", (unsigned long long)word);
    }
    return 0;
}
"#;

/// An elseif chain in a loop whose four passes take every arm, and a chain
/// outside the loop.
const CHAINS_SOURCE: &str = r#"
package Chains
  function chain
    input Real x;
    input Integer n;
    output Real r[5];
  protected
    Real v[4], w[4], acc[4];
    Integer pick;
  algorithm
    v := {x, 2 * x, -x, 0.5};
    acc := zeros(4);
    for i in 1:min(n, 4) loop
      if i == 1 then
        acc := acc + v;
      elseif i == 2 then
        acc := acc - 2 * v;
      elseif sum(acc) < -2 then
        acc[i] := acc[i] + x;
      else
        acc := -acc;
      end if;
    end for;
    if x > 3 then
      w := v;
      pick := 1;
    elseif sum(v) > x then
      w := 2 * v;
      pick := 2;
    else
      w := -v;
      pick := 3;
    end if;
    r := {sum(acc), acc[1], acc[4], sum(w), pick};
  end chain;
  model Model
    parameter Real gain = 1e-9;
    parameter Integer n = 4;
    Real x(start = 1, fixed = true);
    Real r[5] = chain(x, n);
  equation
    der(x) = -x + gain * r[1];
  end Model;
end Chains;
"#;

/// An `elseif` chain prints as nested `else { guard; if .. }` blocks. At the
/// point the driver evaluates, the loop's chain takes every arm in turn
/// (`if` at i = 1, each `elseif`, then `else` at i = 4) over an array it
/// carries, and the top-level chain takes its `elseif`.
#[test]
fn rust_ode_elseif_chains_are_bit_identical_to_c_ode() {
    let module = rust_ode_gives_c_ode_bits(CHAINS_SOURCE, "Chains.mo", "Chains.Model");
    assert!(
        module.contains("g0_0 {") && module.contains("g1_0 {"),
        "each guard decides its arm:\n{module}"
    );
}

/// Render `model` of `source` to c-ode and rust-ode and refresh it with the
/// state at 1: rust-ode, run in order and on Rayon at 1, 8 and 15 threads,
/// gives c-ode's bits for every entry of `y`. Returns the rust-ode module.
fn rust_ode_gives_c_ode_bits(source: &str, file: &str, model: &str) -> String {
    let work = tempfile::tempdir().expect("work directory");
    let c = work.path().join("c");
    let host = work.path().join("host");
    let c_files = render_source(source, file, "c-ode", model).expect("c-ode prints it");
    let rust_files = render_source(source, file, "rust-ode", model).expect("rust-ode prints it");
    let module = rust_files
        .iter()
        .find(|file| file.path.ends_with(".rs"))
        .expect("a rust-ode module")
        .content
        .clone();
    write(&c_files, &c);
    let header = c_files
        .iter()
        .find(|file| file.path.ends_with("_ode.h"))
        .expect("a c-ode header");
    let prefix = header.path.strip_suffix("_ode.h").expect("an _ode header");
    std::fs::write(
        c.join("driver.c"),
        FORK_C_DRIVER
            .replace("PREFIX", prefix)
            .replace("UPPER", &prefix.to_uppercase()),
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
    let c_output = run(&mut Command::new(c.join("driver")), "run the c-ode driver");
    let (state, c_bits) = c_output
        .split_once('\n')
        .expect("the state slot, then bits");
    assert!(
        c_bits.lines().count() >= 5 && !c_bits.contains("fail"),
        "{c_bits}"
    );
    let fixture = Path::new(env!("CARGO_MANIFEST_DIR")).join("tests/fixtures/rust-ode-rayon-host");
    std::fs::create_dir_all(host.join("src")).unwrap();
    for file in ["Cargo.toml", "Cargo.lock", "src/main.rs"] {
        std::fs::copy(fixture.join(file), host.join(file)).unwrap();
    }
    std::fs::write(host.join("src/generated.rs"), &module).unwrap();
    // One target directory per model: tests run at once, and each host
    // builds the same binary from its own module.
    let target = std::env::var_os("CARGO_TARGET_DIR")
        .map(|root| Path::new(&root).join(format!("rumoca-rust-ode-rayon-host-{model}")))
        .unwrap_or_else(|| work.path().join("host-target"));
    let host_run = |features: &[&str], threads: &str| {
        run(
            Command::new("cargo")
                .args(["run", "--quiet", "--locked", "--manifest-path"])
                .arg(host.join("Cargo.toml"))
                .args(features)
                .args(["--", &format!("{state}=1")])
                .env("CARGO_TARGET_DIR", &target)
                .env("RUSTFLAGS", "-Dwarnings")
                .env("RAYON_NUM_THREADS", threads),
            "run the rust-ode host",
        )
    };
    assert_eq!(host_run(&[], "1"), c_bits, "{model}: the passes in order");
    for threads in ["1", "8", "15"] {
        assert_eq!(
            host_run(&["--features", "rayon"], threads),
            c_bits,
            "{model}: the passes on {threads} Rayon threads"
        );
    }
    module
}

/// rust-ode forks the folds Solve proves independent on Rayon when the host
/// enables `rayon`, and runs them in order without it. Each fork shape, at
/// 1, 8 and 15 threads and in order, gives c-ode's bits; the fold with no
/// shape runs in order, with Solve's reason printed beside it.
#[test]
fn rust_ode_forks_proven_folds_on_rayon_bit_identical_to_c_ode() {
    let source = FORK_SOURCE.replace('N', &FORK_N.to_string());
    let module = rust_ode_gives_c_ode_bits(&source, "ForkShapes.mo", "ForkShapes.Shapes");
    let forks = module
        .lines()
        .filter(|line| line.contains("passes as one fork"))
        .count();
    let serial: Vec<_> = module
        .lines()
        .filter(|line| line.contains("Solve forks this fold"))
        .collect();
    assert_eq!(
        forks, 2,
        "the elimination and the row writes fork:\n{module}"
    );
    assert!(
        module.contains("pass_cells(") && module.contains("copy_from_slice(&"),
        "one fork shares carry cells and one writes spans:\n{module}"
    );
    assert!(
        serial.len() == 1 && serial[0].contains("runs in order here: carry 0"),
        "the Integer flag writes run in order, with their reason: {serial:?}"
    );
}

/// Matrix products whose sums are as large as what they update, so the
/// order of each sum shows in the bits. A window update `M[w] := M[w] ∓ A * B`
/// is one kernel reading its operand windows in place (`print.window_products`):
/// one large enough for the vector path, with 4 x 8 blocks, an edge column
/// and remainder rows, its operands packed from rows 48 apart, and one small
/// enough to read them in place. A plain product goes through the same kernel.
/// Every element adds its products in `k` order from +0.0, as c-ode does. The
/// loop's run-time trip count keeps the call a typed owner.
const PRODUCTS_SOURCE: &str = r#"
package Products
  function products
    input Real x;
    input Integer n;
    output Real r[6];
  protected
    Real M[48, 48];
    Real A[13, 7];
    Real B[7, 11];
    Real C[13, 11];
  algorithm
    M := {{x * sin(i * j) + cos(i + 2 * j) for j in 1:48} for i in 1:48};
    for t in 0:min(n, 1) loop
      M[1 + t:21 + t, 30:48] := M[1 + t:21 + t, 30:48] - M[1 + t:21 + t, 1:13] * M[22 + t:34 + t, 30:48];
      M[40 + t:42 + t, 2:4] := M[1 + t:3 + t, 5:6] * M[7 + t:8 + t, 9:11] + M[40 + t:42 + t, 2:4];
    end for;
    A := {{x * cos(i * j) for j in 1:7} for i in 1:13};
    B := {{sin(i - x * j) for j in 1:11} for i in 1:7};
    C := A * B;
    r := {sum(M), M[1, 30], M[21, 48], M[41, 3], sum(C), C[13, 11]};
  end products;
  model Model
    parameter Real gain = 1e-9;
    parameter Integer n = 1;
    Real x(start = 1, fixed = true);
    Real r[6] = products(x, n);
  equation
    der(x) = -x + gain * r[1];
  end Model;
end Products;
"#;

#[test]
fn rust_ode_matrix_products_are_bit_identical_to_c_ode() {
    let module = rust_ode_gives_c_ode_bits(PRODUCTS_SOURCE, "Products.mo", "Products.Model");
    assert_eq!(
        module.matches("rumoca_typed_window_matmul(&").count(),
        2,
        "both window updates are kernels:\n{module}"
    );
}

/// Static slices with a nonzero origin on every axis, the shape of
/// `LinearAlgebra.factor`'s `LU := M[1:n, 1:n]` from a padded matrix, and a
/// rank-3 slice so each axis's stride counts. Every entry differs, so a wrong
/// offset shows in the bits.
const SLICES_SOURCE: &str = r#"
package Slices
  function slices
    input Real x;
    input Integer n;
    output Real r[5];
  protected
    Real M[7, 9];
    Real T[4, 5, 6];
    Real L[4, 4];
    Real W[3, 5];
    Real S[2, 3, 4];
  algorithm
    M := identity(9)[1:7, :];
    M[1:4, 1:4] := {{x * i + j * j for j in 1:4} for i in 1:4};
    T := {{{x * i + 10 * j + 100 * k for k in 1:6} for j in 1:5} for i in 1:4};
    for t in 0:min(n, 1) loop
      M[5 + t, 6 + t] := M[5 + t, 6 + t] + x;
    end for;
    L := M[1:4, 1:4];
    W := M[4:6, 3:7];
    S := T[2:3, 2:4, 3:6];
    r := {sum(L), L[4, 1], sum(W) + W[3, 5], sum(S), S[2, 3, 4]};
  end slices;
  model Model
    parameter Real gain = 1e-9;
    parameter Integer n = 1;
    Real x(start = 1, fixed = true);
    Real r[5] = slices(x, n);
  equation
    der(x) = -x + gain * r[1];
  end Model;
end Slices;
"#;

#[test]
fn rust_ode_static_slices_are_bit_identical_to_c_ode() {
    let module = rust_ode_gives_c_ode_bits(SLICES_SOURCE, "Slices.mo", "Slices.Model");
    assert!(
        // `identity(9)[1:7, :]` and the three named slices; a typed owner may
        // also be printed in more than one copy.
        module.matches("[offset]; }").count() >= 4,
        "each slice prints as a copy from its origin:\n{module}"
    );
}

#[test]
fn rust_ode_concatenates_at_the_selected_tensor_axis() {
    let source = r#"
package Join
  function combine
    input Real a[2,2];
    input Real b[2,4];
    output Real c[2,6];
  algorithm
    c := cat(2, a, b);
  end combine;
  model Test
    input Real a[2,2], b[2,4];
    output Real c[2,6];
    Real x(start=0, fixed=true);
  equation
    der(x) = c[1,1] - x;
    c = combine(a, b);
  end Test;
end Join;
"#;
    let files = render_source(source, "Join.mo", "rust-ode", "Join.Test").unwrap();
    let dir = tempfile::tempdir().unwrap();
    let root = dir.path();
    let module = files.iter().find(|f| f.path.ends_with(".rs")).unwrap();
    std::fs::write(root.join("generated.rs"), &module.content).unwrap();
    std::fs::write(
        root.join("main.rs"),
        r#"
mod generated;
use generated::*;
fn main() {
    let mut p = DEFAULT_P;
    let a = p_slot("a").unwrap();
    let b = p_slot("b").unwrap();
    p[a..a+4].copy_from_slice(&[1.,2.,7.,8.]);
    p[b..b+8].copy_from_slice(&[3.,4.,5.,6.,9.,10.,11.,12.]);
    let mut y = [0.; Y_LEN];
    refresh_algebraics(0., &mut y, &p).unwrap();
    let c = y_slot("c").unwrap();
    assert_eq!(&y[c..c+12], &[1.,2.,3.,4.,5.,6.,7.,8.,9.,10.,11.,12.]);
}
"#,
    )
    .unwrap();
    let exe = root
        .join("joined")
        .with_extension(std::env::consts::EXE_EXTENSION);
    run(
        Command::new("rustc")
            .arg(root.join("main.rs"))
            .arg("-o")
            .arg(&exe),
        "compile",
    );
    run(&mut Command::new(exe), "run");
}
