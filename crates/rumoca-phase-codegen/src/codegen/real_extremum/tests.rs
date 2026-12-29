use super::*;

/// Operand pairs covering a signaling and a quiet NaN on either or both
/// sides, signed-zero ties, infinities and ordinary values.
fn cases() -> Vec<(f64, f64)> {
    let signaling = f64::from_bits(0x7ff0_0000_0000_0001);
    let values = [
        signaling,
        f64::NAN,
        -0.0,
        0.0,
        -1.5,
        2.0,
        f64::INFINITY,
        f64::NEG_INFINITY,
    ];
    values
        .iter()
        .flat_map(|&a| values.iter().map(move |&b| (a, b)))
        .collect()
}

/// The definitions of both helpers.
fn both(language: &str) -> Option<String> {
    let called = CalledExtrema {
        minimum: true,
        maximum: true,
        ..Default::default()
    };
    prelude_for(language, called, "f64")
}

/// Bits that agree with `real_extremum`: every NaN is one class (its payload
/// is not part of the rule), every other value compares bit for bit.
fn same(actual: f64, expected: f64) -> bool {
    (actual.is_nan() && expected.is_nan()) || actual.to_bits() == expected.to_bits()
}

#[test]
fn the_rendered_c_helpers_compute_real_extremum_on_every_nan_case() {
    let cases = cases();
    let mut source = String::from(
        "#include <math.h>\n#include <stdint.h>\n#include <stdio.h>\n#include <string.h>\n",
    );
    source.push_str(&both("c").unwrap());
    source.push_str(
        "static double value(uint64_t bits) { double out; memcpy(&out, &bits, 8); return out; }\n",
    );
    source.push_str("static uint64_t bits(double value) { uint64_t out; memcpy(&out, &value, 8); return out; }\n");
    source.push_str("int main(void) {\n");
    for (a, b) in &cases {
        for name in ["rumoca_real_min", "rumoca_real_max"] {
            source.push_str(&format!(
                "    printf(\"%llu\\n\", (unsigned long long)bits({name}(value({}ULL), value({}ULL))));\n",
                a.to_bits(),
                b.to_bits()
            ));
        }
    }
    source.push_str("    return 0;\n}\n");
    let directory = tempfile::tempdir().expect("a temporary directory");
    let path = directory.path().join("extremum.c");
    std::fs::write(&path, &source).expect("write the harness");
    let binary = directory.path().join("extremum");
    let compile = std::process::Command::new("cc")
        .args(["-std=c11", "-O2", "-Wall", "-Wextra", "-Werror"])
        .arg(&path)
        .args(["-lm", "-o"])
        .arg(&binary)
        .output()
        .expect("start the C compiler");
    assert!(
        compile.status.success(),
        "{}",
        String::from_utf8_lossy(&compile.stderr)
    );
    let run = std::process::Command::new(&binary)
        .output()
        .expect("run the harness");
    let actual = String::from_utf8(run.stdout)
        .unwrap()
        .lines()
        .map(|line| f64::from_bits(line.parse().unwrap()))
        .collect::<Vec<_>>();
    let expected = cases
        .iter()
        .flat_map(|&(a, b)| {
            [
                rumoca_ir_solve::real_extremum(a, b, true),
                rumoca_ir_solve::real_extremum(a, b, false),
            ]
        })
        .collect::<Vec<_>>();
    assert_eq!(actual.len(), expected.len());
    for (index, (actual, expected)) in actual.iter().zip(&expected).enumerate() {
        assert!(
            same(*actual, *expected),
            "case {index}: {:?} -> {actual} (bits {:x}), expected {expected}",
            cases[index / 2],
            actual.to_bits()
        );
    }
}

#[test]
fn expression_languages_print_the_same_rule() {
    // The helpers of every language are printed from one rule; each names
    // both helpers and the both-NaN sum.
    for language in ["c", "cuda", "rust", "jax", "casadi", "wgsl", "mlir"] {
        let text = both(language).unwrap();
        assert!(text.contains("rumoca_real_min") && text.contains("rumoca_real_max"));
        let sum = if language == "mlir" {
            "arith.addf %a, %b"
        } else {
            "(a + b)"
        };
        assert!(text.contains(sum), "{language}: {text}");
    }
    assert!(both("fortran").is_none());
}

/// A C translation unit defines the helpers only when its problem applies a
/// Real `min` or `max`; an unused `static inline` definition is an error
/// under `-Werror` on clang, which the generated C must compile under.
#[test]
fn the_c_helpers_are_declared_only_for_a_problem_that_applies_min_or_max() {
    use crate::codegen::codegen_test_support::{
        builtin_template, derivative_problem, render_solve_template_with_empty_dae,
    };
    use rumoca_ir_solve::{BinaryOp, LinearOp, SolveArtifacts};

    let render = |program: Vec<LinearOp>| {
        render_solve_template_with_empty_dae(
            &derivative_problem(program),
            &SolveArtifacts::default(),
            builtin_template("c-ode", "model_ode.c.jinja"),
            "Extremum",
        )
        .expect("the C target renders")
    };
    let operands = || {
        vec![
            LinearOp::Const { dst: 0, value: 1.0 },
            LinearOp::Const { dst: 1, value: 2.0 },
        ]
    };
    let binary = |op: BinaryOp| {
        let mut program = operands();
        program.push(LinearOp::Binary {
            dst: 2,
            op,
            lhs: 0,
            rhs: 1,
        });
        program.push(LinearOp::StoreOutput { src: 2 });
        program
    };

    let without = render(binary(BinaryOp::Add));
    assert!(!without.contains(helper_name(true)), "{without}");
    assert!(!without.contains(helper_name(false)), "{without}");
    for op in [BinaryOp::Min, BinaryOp::Max] {
        let with = render(binary(op));
        for minimum in [true, false] {
            assert_eq!(
                with.contains(&format!("static inline double {}(", helper_name(minimum))),
                minimum == (op == BinaryOp::Min),
                "{with}"
            );
        }
    }
}

#[test]
fn solve_collection_shares_definitions_across_independent_units() {
    use crate::codegen::SolveTemplateRenderer;

    let unit = |op, name| {
        let renderer = SolveTemplateRenderer::new(&Default::default(), &Default::default(), name)
            .expect("empty checked unit");
        (op, renderer)
    };
    let entries = [unit("min", "a"), unit("max", "b"), unit("min", "c")];
    let render = |entries: &[_]| {
        SolveTemplateRenderer::render_collection(
            "{% for unit in solve_units %}{{ unit.model_name }}:{{ real_extremum_name(unit.artifact) }}
{% endfor %}{{ real_extremum_prelude('rust') }}",
            entries,
        )
        .unwrap()
    };
    let text = render(&entries);
    for (entry, minimum) in [("a", true), ("b", false), ("c", true)] {
        let helper = helper_name(minimum);
        assert!(text.contains(&format!("{entry}:{helper}")));
        assert_eq!(text.matches(&format!("fn {helper}(")).count(), 1);
    }
    assert!(!render(&entries[..1]).contains(helper_name(false)));
}

/// A call is recorded in the render that prints it, and only there.
#[test]
fn a_render_defines_the_helpers_it_named() {
    let render = |body: &str| {
        crate::codegen::create_environment()
            .render_str(
                &format!(
                    "{{% set body %}}{body}{{% endset %}}{{{{ real_extremum_prelude('c') }}}}"
                ),
                (),
            )
            .unwrap()
    };
    let defined = |text: &str| {
        [
            "double rumoca_real_min(",
            "double rumoca_real_max(",
            "float rumoca_real_min32(",
            "float rumoca_real_max32(",
        ]
        .map(|definition| text.contains(definition))
    };
    let none = render("rumoca_real_min(a, b)");
    assert_eq!(defined(&none), [false; 4], "only the table names a helper");
    let minimum = render("{{ real_extremum_name('min') }}(a, b)");
    assert_eq!(defined(&minimum), [true, false, false, false]);
    let maximum32 = render("{{ real_extremum_name('max', true) }}(a, b)");
    assert_eq!(defined(&maximum32), [false, false, false, true]);
}

/// A template that defines before it prints its body is refused, whether the
/// body prints the call itself or through independently rendered partials.
#[test]
fn a_call_after_the_definitions_is_refused() {
    let mut environment = crate::codegen::create_environment();
    environment
        .add_template("item", "{{ real_extremum_name('min') }}(a, b)")
        .unwrap();
    for body in [
        "{{ real_extremum_name('min') }}(a, b)",
        "{{ render_items_in_order('item', [1, 2], {}) }}",
    ] {
        let error = environment
            .render_str(&format!("{{{{ real_extremum_prelude('c') }}}}{body}"), ())
            .unwrap_err();
        assert!(
            error.to_string().contains("print the unit's body first"),
            "{error}"
        );
        let text = environment
            .render_str(
                &format!("{{% set body %}}{body}{{% endset %}}{{{{ real_extremum_prelude('c') }}}}{{{{ body }}}}"),
                (),
            )
            .unwrap();
        assert_eq!(
            text.matches("static inline double rumoca_real_min(")
                .count(),
            1
        );
    }
}

mod typed;
