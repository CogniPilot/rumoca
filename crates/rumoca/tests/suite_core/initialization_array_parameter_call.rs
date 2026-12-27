//! A parameter bound to an array or record function result is initialized by one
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
    let source = if model == "RecordBinding" {
        RECORD_BINDING
    } else {
        SOURCE
    };
    Compiler::new()
        .model(model)
        .compile_str(source, "ArrayParameterCall.mo")
        .unwrap_or_else(|error| panic!("{model} compiles: {error:?}"))
}

#[test]
fn the_solve_ode_targets_initialize_a_parameter_bound_to_an_array_valued_call() {
    for model in [
        "ArrayParameterCall.Whole",
        "ArrayParameterCall.PerElement",
        "RecordBinding",
    ] {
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

const RECORD_BINDING: &str = r#"
record Triple
  Real a;
  Real b;
  Real c;
end Triple;

function expand
  input Real k;
  output Triple y;
algorithm
  y.a := k + 1;
  y.b := k * 2;
  y.c := k ^ 2;
end expand;

model RecordBinding
  parameter Real k = 3;
  parameter Triple left = expand(k);
  parameter Triple right = expand(left.a);
  Real x(start = 0, fixed = true);
equation
  der(x) = left.a + left.b + left.c + right.a + right.b + right.c;
end RecordBinding;
"#;

/// A field projection is part of its call. Separate invocations, even of the
/// same function, remain ordered when one consumes a field of the other.
#[test]
fn record_fields_share_their_own_call_and_keep_its_source_span() {
    use rumoca_ir_solve::LinearOp;
    let compiled = compiled("RecordBinding");
    let package = rumoca_phase_solve::lower_solve_package(&compiled.dae).unwrap();
    let problem = &package.problem;
    let assignments = problem.initialization.update_assignments().unwrap();
    assert_eq!(assignments.len(), 2);
    for (assignment, name, source) in [
        (&assignments[0], "left", "expand(k)"),
        (&assignments[1], "right", "expand(left.a)"),
    ] {
        let slots = ["a", "b", "c"]
            .map(|field| problem.layout.binding(&format!("{name}.{field}")).unwrap());
        assert_eq!(assignment.targets, slots);
        assert_eq!(
            assignment
                .program
                .iter()
                .filter(|op| matches!(op, LinearOp::PureCall { .. }))
                .count(),
            1
        );
        let span = assignment.span;
        assert_eq!(&RECORD_BINDING[span.start.0..span.end.0], source);
    }
}

/// Overriding a field takes it out of the original binding. A later call
/// reads the supplied value while all the other fields still have writers.
#[test]
fn a_record_field_override_keeps_its_own_parameter_coordinate() {
    use rumoca_ir_solve::ScalarSlot;
    let compiled = compiled("RecordBinding");
    let overrides = std::collections::HashMap::from([("left.a".to_owned(), 8.0)]);
    let lowered = rumoca_phase_solve::lower_solve_model(&compiled.dae, &overrides, |_| {}).unwrap();
    let model = lowered.model();
    let slot = |name| model.problem.layout.binding(name).unwrap();
    let updates = &model.problem.initialization;
    assert_eq!(
        updates.update_targets(),
        ["left.b", "left.c", "right.a", "right.b", "right.c"].map(slot)
    );
    for (name, expected) in [
        ("left.a", 8.0_f64),
        ("left.b", 6.0),
        ("left.c", 9.0),
        ("right.a", 9.0),
        ("right.b", 16.0),
        ("right.c", 64.0),
    ] {
        let ScalarSlot::P { index, .. } = slot(name) else {
            panic!("expected a parameter")
        };
        assert_eq!(
            model.parameters.value(index).unwrap().to_bits(),
            expected.to_bits(),
            "{name}"
        );
    }
}

/// The generated initialization evaluates the call with the current inputs.
#[test]
fn the_rendered_c_ode_initialization_gives_the_called_array() {
    for model in ["ArrayParameterCall.Whole", "ArrayParameterCall.PerElement"] {
        check_rendered_initialization(model, ARRAY_CHECK, "g 2 4\n");
    }
}

#[test]
fn the_rendered_c_ode_initialization_recomputes_each_record_after_a_parameter_change() {
    check_rendered_initialization("RecordBinding", RECORD_CHECK, "5 8 16 6 10 25\n");
}

fn check_rendered_initialization(model: &str, check: &str, expected: &str) {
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
        .replace("@CHECK@", check)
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
        expected,
        "{model}"
    );
}

const INIT_DRIVER: &str = r#"
#include <stdio.h>
#include <string.h>
#include "@HEADER@"
int main(void) {
    double p[@P_LEN@];
    memcpy(p, @M@_default_p, sizeof p);
    @CHECK@
    return 0;
}
"#;

const ARRAY_CHECK: &str = r#"
    if (@M@_init_params(p) != 0) {
        return 2;
    }
    int g = @M@_p_slot("g");
    if (g < 0) {
        return 3;
    }
    printf("g %.17g %.17g\n", p[g], p[g + 1]);
"#;

const RECORD_CHECK: &str = r#"
    int k = @M@_p_slot("k");
    if (k < 0) {
        return 3;
    }
    p[k] = 4;
    if (@M@_init_params(p) != 0) {
        return 2;
    }
    const char *fields[] = {"left.a", "left.b", "left.c", "right.a", "right.b", "right.c"};
    for (int i = 0; i < 6; ++i) {
        int slot = @M@_p_slot(fields[i]);
        if (slot < 0) {
            return 3;
        }
        printf("%.17g%c", p[slot], i == 5 ? '\n' : ' ');
    }
"#;
