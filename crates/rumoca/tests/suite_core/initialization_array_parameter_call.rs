//! A parameter bound to an array-valued function call is initialized by one
//! program that evaluates the call once and stores every element (#963).
//! The Solve ODE targets assign it in their parameter initialization, as for a
//! binding of one element per program.

use rumoca::Compiler;

const SOURCE: &str = r#"
package ArrayParameterCall
  function doubled
    input Real a[:];
    output Real b[size(a, 1)];
  algorithm
    b := 2*a;
  end doubled;

  model Whole "binds the parameter to the array-valued call"
    parameter Real k[2] = {1, 2};
    final parameter Real g[2] = doubled(k);
    Real x(start = 1, fixed = true);
  equation
    der(x) = -g[1]*x - g[2];
  end Whole;

  model PerElement "binds each element to a subscript of the call"
    parameter Real k[2] = {1, 2};
    final parameter Real g[2] = {(doubled(k))[i] for i in 1:2};
    Real x(start = 1, fixed = true);
  equation
    der(x) = -g[1]*x - g[2];
  end PerElement;
end ArrayParameterCall;
"#;

const TARGETS: [&str; 5] = [
    "jax-ode",
    "casadi-ode",
    "c-ode",
    "rust-ode",
    "rust-fixed-ode",
];

fn compiled(model: &str) -> rumoca::CompilationResult {
    Compiler::new()
        .model(model)
        .compile_str(SOURCE, "ArrayParameterCall.mo")
        .unwrap_or_else(|error| panic!("{model} compiles: {error:?}"))
}

#[test]
fn the_solve_ode_targets_initialize_a_parameter_bound_to_an_array_valued_call() {
    for model in ["ArrayParameterCall.Whole", "ArrayParameterCall.PerElement"] {
        let compiled = compiled(model);
        for target in TARGETS {
            rumoca::render_target_files(&compiled, model, target, None)
                .unwrap_or_else(|error| panic!("{model} on {target}: {error:#}"));
        }
    }
}

/// The binding stays one program with two outputs, so the call runs once.
#[test]
fn the_whole_binding_is_one_update_with_both_elements() {
    let compiled = compiled("ArrayParameterCall.Whole");
    let package = rumoca_phase_solve::lower_solve_package(&compiled.dae).expect("Whole lowers");
    let assignments = package
        .problem
        .initialization
        .update_assignments()
        .expect("the update and its targets agree");
    let widths: Vec<usize> = assignments.iter().map(|a| a.targets.len()).collect();
    assert!(
        widths.contains(&2),
        "one update assigns both elements of g: {widths:?}"
    );
}

/// The rendered initialization computes the call's value, not only a program
/// that compiles: c-ode's `init_params`, from the declared defaults, gives
/// g = doubled({1, 2}) = {2, 4} for both bindings.
#[test]
fn the_rendered_c_ode_initialization_gives_the_called_array() {
    for model in ["ArrayParameterCall.Whole", "ArrayParameterCall.PerElement"] {
        let files = rumoca::render_target_files(&compiled(model), model, "c-ode", None)
            .unwrap_or_else(|error| panic!("{model} on c-ode: {error:#}"));
        let work = tempfile::tempdir().expect("work directory");
        let mut units = Vec::new();
        let mut header = None;
        for file in &files {
            let path = work.path().join(&file.path);
            std::fs::create_dir_all(path.parent().expect("rendered file directory")).unwrap();
            std::fs::write(&path, &file.content).unwrap();
            if file.path.ends_with(".c") {
                units.push(path);
            } else if file.path.ends_with("_ode.h") {
                header = Some(path);
            }
        }
        let header = header.unwrap_or_else(|| panic!("{model}: rendered c-ode header"));
        let prefix = header
            .file_name()
            .and_then(|name| name.to_str())
            .and_then(|name| name.strip_suffix("_ode.h"))
            .expect("header named <model>_ode.h")
            .to_string();
        let driver = INIT_DRIVER
            .replace("@HEADER@", &format!("{prefix}_ode.h"))
            .replace(
                "@P_LEN@",
                &format!("RUMOCA_{}_P_LEN", prefix.to_uppercase()),
            )
            .replace("@M@", &prefix);
        let input = work.path().join("init.c");
        let binary = work.path().join("init");
        std::fs::write(&input, driver).unwrap();
        let compilation = std::process::Command::new("cc")
            .args([
                "-std=c11",
                "-ffp-contract=off",
                "-Wall",
                "-Wextra",
                "-Werror",
            ])
            .arg(format!(
                "-I{}",
                header.parent().expect("header directory").display()
            ))
            .arg(&input)
            .args(&units)
            .args(["-lm", "-o"])
            .arg(&binary)
            .output()
            .expect("run cc");
        assert!(
            compilation.status.success(),
            "{model}: {}",
            String::from_utf8_lossy(&compilation.stderr)
        );
        let run = std::process::Command::new(&binary)
            .output()
            .expect("run the driver");
        assert!(run.status.success(), "{model}: {run:?}");
        // Windows writes stdout in text mode, so a line ends in CRLF there.
        assert_eq!(
            String::from_utf8_lossy(&run.stdout).replace("\r\n", "\n"),
            "g 2 4\n",
            "{model}"
        );
    }
}

/// Copies the declared defaults, runs the parameter initialization and prints
/// both elements of g.
const INIT_DRIVER: &str = r#"
#include <stdio.h>
#include <string.h>
#include "@HEADER@"
int main(void) {
    double p[@P_LEN@];
    memcpy(p, @M@_default_p, sizeof p);
    if (@M@_init_params(p) != 0) {
        return 2;
    }
    int g = @M@_p_slot("g");
    if (g < 0) {
        return 3;
    }
    printf("g %.17g %.17g\n", p[g], p[g + 1]);
    return 0;
}
"#;
