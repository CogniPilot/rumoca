//! Compact native stores preserve complete target mapping and first faults.

use std::sync::Arc;

use rumoca_ir_solve as solve;

use super::codegen_test_support::builtin_template;
use super::scalar_program_plan::ScalarProgramPlan;

const HARNESS: &str = r#"
{%- from "me.jinja" import assignment_functions %}
#include <math.h>
#include <stddef.h>
#define RMC_API
typedef struct { double y[{{ y_count }}]; double p[{{ count }}]; double time; } ModelInstance;
#define RMC_FATAL (-2)
#define RMC_NOINLINE
{% if calls >= 32 %}#define RMC_CUDA_NUMERIC_LANE 1{% endif %}
static int rmc_bad_program(ModelInstance* m, size_t program) { (void)m; (void)program; return RMC_FATAL; }
{{ assignment_functions(me) }}
int main(void) {
    ModelInstance m = {0};
    for (size_t k=0; k<{{ y_count }}; ++k) m.y[k] = -99.0;
    for (size_t k=0; k<{{ count }}; ++k) m.p[k] = (double)k + 0.5;
    if (rmc_assign(&m, 0, {{ calls }}) != 0) return 1;
{% if marker is not none %}
    if (m.y[{{ marker }}] != -99.0 + {{ calls - 1 }}) return 6;
{% endif %}
{% for target in targets %}
    if (m.y[{{ target }}] != {{ loop.index0 }}.5) return 2;
{% endfor %}
    for (size_t k=0; k<{{ y_count }}; ++k) m.y[k] = -99.0;
    m.p[1] = NAN;
    if (rmc_assign(&m, 0, {{ calls }}) != 1) return 3;
{% if marker is not none %}
    if (m.y[{{ marker }}] != -99.0 + 24) return 7;
{% endif %}
    if (m.y[{{ targets[0] }}] != 0.5 || !isnan(m.y[{{ targets[1] }}])) return 4;
{% for target in targets[2:] %}
    if (m.y[{{ target }}] != -99.0) return 5;
{% endfor %}
    return 0;
}
"#;

fn render(count: usize, targets: &[usize], with_harness: bool, calls: usize) -> String {
    let span = rumoca_core::Span::from_offsets(
        rumoca_core::SourceId::from_source_name("NativeRange.mo"),
        1,
        2,
    );
    let first_unused = targets.iter().copied().max().unwrap() + 1;
    let marker = (calls >= 32).then_some(first_unused);
    let mut programs = vec![vec![
        solve::LinearOp::TensorLoad {
            dst_start: 0,
            input: solve::TensorInputKind::P,
            input_start: 0,
            count,
            seed_start: None,
            lanes: 1,
        },
        solve::LinearOp::StoreOutputRange {
            start: 0,
            count,
            stride: 1,
        },
    ]];
    let mut indices = targets.to_vec();
    let sequence = if let Some(index) = marker {
        // Twenty-four successful writes precede the failing segment in the
        // second chunk. No later write may run after that fault.
        programs.push(vec![
            solve::LinearOp::LoadY { dst: 0, index },
            solve::LinearOp::Const { dst: 1, value: 1.0 },
            solve::LinearOp::Binary {
                dst: 2,
                op: solve::BinaryOp::Add,
                lhs: 0,
                rhs: 1,
            },
            solve::LinearOp::StoreOutput { src: 2 },
        ]);
        indices.push(index);
        let mut sequence = vec![1; calls];
        sequence[24] = 0;
        sequence
    } else {
        vec![0]
    };
    let spans = vec![span; programs.len()];
    let block = solve::ScalarProgramBlock::with_output_indices(programs, spans, indices).unwrap();
    let plan = ScalarProgramPlan::new(
        Arc::new(block),
        crate::codegen::scalar_program_plan::RegisterNumbering::Issued,
    )
    .unwrap();
    let mut environment = super::create_environment();
    environment
        .add_template(
            "fmi-c-kernel.jinja",
            builtin_template("fmi3", "scalar_kernel.jinja"),
        )
        .unwrap();
    environment
        .add_template("me.jinja", builtin_template("fmi3", "me_projection.jinja"))
        .unwrap();
    environment
        .add_template(
            "control.c",
            if with_harness {
                HARNESS
            } else {
                "{% from 'me.jinja' import assignment_functions %}{{ assignment_functions(me) }}"
            },
        )
        .unwrap();
    environment
        .get_template("control.c")
        .unwrap()
        .render(minijinja::context! {
            me => minijinja::context! {
                assign => minijinja::context! {
                    plan => minijinja::Value::from_object(plan), sequence => sequence,
                },
                algebraic => minijinja::context! { steps => vec![[0, 0, calls]] },
            },
            y_count => first_unused + usize::from(marker.is_some()),
            marker => marker,
            targets => targets,
            count => count,
            calls => calls,
        })
        .unwrap()
}

#[test]
fn native_range_emitted_size_follows_operations_not_tensor_extent() {
    let small = render(12, &(3..27).step_by(2).collect::<Vec<_>>(), false, 1);
    let large = render(120, &(3..243).step_by(2).collect::<Vec<_>>(), false, 1);
    assert!(
        large.len() <= small.len() + 16,
        "{} vs {} bytes",
        large.len(),
        small.len()
    );
    assert!(large.contains("k<120"));
    assert_eq!(large.matches("if (!isfinite(m->y[").count(), 1);
}

#[test]
fn native_range_c_preserves_strided_descending_and_irregular_first_faults() {
    for targets in [vec![3, 5, 7], vec![7, 5, 3], vec![3, 5, 8]] {
        run_c(&render(3, &targets, true, 1));
    }
}

#[test]
fn direct_algebraic_schedules_preserve_the_first_fault() {
    let source = render(3, &[7, 5, 3], true, 33);
    assert!(source.contains("count == 33"));
    assert!(source.contains("rmc_asg_block_0_1"));
    assert_eq!(source.matches("result = rmc_asg_p0(m);").count(), 1);
    assert_eq!(source.matches("result = rmc_asg_p1(m);").count(), 32);
    run_c(&source);
    run_c(&source.replace("#define RMC_CUDA_NUMERIC_LANE 1", "#define __wasm__ 1"));
}

fn run_c(source: &str) {
    let directory = tempfile::tempdir().unwrap();
    let path = directory.path().join("range.c");
    let binary = directory.path().join("range");
    std::fs::write(&path, source).unwrap();
    let compiled = std::process::Command::new("cc")
        .args([
            "-std=c11",
            "-O2",
            "-ffp-contract=off",
            "-Wall",
            "-Wextra",
            "-Werror",
            "-Wvla",
        ])
        .arg(&path)
        .args(["-lm", "-o"])
        .arg(&binary)
        .output()
        .unwrap();
    assert!(
        compiled.status.success(),
        "{}\n{source}",
        String::from_utf8_lossy(&compiled.stderr)
    );
    assert!(
        std::process::Command::new(&binary)
            .status()
            .unwrap()
            .success()
    );
}
