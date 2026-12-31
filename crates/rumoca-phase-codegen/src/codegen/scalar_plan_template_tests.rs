use super::codegen_test_support::{
    builtin_template, derivative_problem, render_solve_template_with_empty_dae,
};
use super::*;
use rumoca_ir_solve as solve;

fn fixture_provenance() -> rumoca_core::ProvenanceSpan {
    rumoca_core::Span::from_offsets(
        rumoca_core::SourceId::from_source_name("scalar_plan_fixture.mo"),
        1,
        2,
    )
    .require_provenance("scalar plan fixture")
    .expect("fixture span is source-backed")
}

#[test]
fn scalar_plan_preserves_indexed_load_semantics_output_mapping_and_provenance() {
    let program = vec![
        solve::LinearOp::Const { dst: 0, value: 1.6 },
        solve::LinearOp::LoadIndexedP {
            dst: 1,
            base: 1,
            count: 3,
            index: 0,
        },
        solve::LinearOp::StoreOutput { src: 1 },
    ];
    let problem = derivative_problem(program.clone());
    let artifacts = solve::SolveArtifacts::default();
    let rendered = render_solve_template_with_name(
        &problem,
        &artifacts,
        r#"{% for program in solve_blocks.continuous.derivative_rhs.scalar_plan.programs %}span={{ program.span.start }}:{{ program.span.end }};temps={{ program.temporary_count }};{% for op in program.ops %}{{ op.kind }}:{% if op.kind == "LoadIndexedP" %}{{ op.base }},{{ op.count }},r{{ op.index_ref }}{% elif op.kind == "StoreOutput" %}{{ op.output_index }}{% endif %};{% endfor %}{% endfor %}"#,
        "Indexed",
    )
    .expect("target-neutral scalar plan should render");

    assert!(rendered.contains("temps=2"));
    assert!(rendered.contains("LoadIndexedP:1,3,r0"));
    assert!(rendered.contains("StoreOutput:0"));
    assert!(rendered.contains("span=1:2"));

    let block = solve::ScalarProgramBlock::with_source_span(vec![program], fixture_provenance())
        .expect("fixture scalar program is checked");
    let mut out = [0.0];
    rumoca_eval_solve::eval_scalar_program_block(
        &block,
        &[],
        &[5.0, 10.0, 20.0, 30.0],
        0.0,
        None,
        &mut out,
    )
    .expect("reference evaluator accepts indexed program");
    assert_eq!(out, [30.0]);
}

#[test]
fn multi_output_program_emits_every_store_and_computes_shared_register_once() {
    let problem = derivative_problem(vec![
        solve::LinearOp::LoadP { dst: 0, index: 0 },
        solve::LinearOp::Const {
            dst: 1,
            value: -2.0,
        },
        solve::LinearOp::Binary {
            dst: 2,
            op: solve::BinaryOp::Mul,
            lhs: 0,
            rhs: 1,
        },
        solve::LinearOp::Binary {
            dst: 3,
            op: solve::BinaryOp::Add,
            lhs: 0,
            rhs: 2,
        },
        solve::LinearOp::StoreOutput { src: 2 },
        solve::LinearOp::StoreOutput { src: 3 },
    ]);
    let artifacts = solve::SolveArtifacts::default();
    let c = render_solve_template_with_empty_dae(
        &problem,
        &artifacts,
        builtin_template("c-ode", "model_ode.c.jinja"),
        "Shared",
    )
    .expect("C multi-output program should render");
    assert_eq!(c.matches("const double __r0 = p[0];").count(), 1);
    assert!(c.contains("const double __r1 = -2.0;"));
    assert!(c.contains("__out[0] = __r2;"));
    assert!(c.contains("__out[1] = __r3;"));

    let rust = render_solve_template_with_empty_dae(
        &problem,
        &artifacts,
        builtin_template("rust-ode", "model_ode.rs.jinja"),
        "Shared",
    )
    .expect("Rust multi-output program should render");
    assert_eq!(rust.matches("let __r0: f64 = p[0];").count(), 1);
    assert!(rust.contains("let __r1: f64 = -2.0;"));
    assert!(rust.contains("__out[0] = __r2;"));
    assert!(rust.contains("__out[1] = __r3;"));
}

#[test]
fn rust_fractional_constants_retain_the_solve_payload() {
    for value in [std::f64::consts::PI, -0.5, f64::from_bits(1)] {
        let problem = derivative_problem(vec![
            solve::LinearOp::Const { dst: 0, value },
            solve::LinearOp::StoreOutput { src: 0 },
        ]);
        let rust = render_solve_template_with_empty_dae(
            &problem,
            &solve::SolveArtifacts::default(),
            builtin_template("rust-ode", "model_ode.rs.jinja"),
            "Fractional",
        )
        .unwrap();
        assert!(rust.contains(&format!("f64::from_bits({})", value.to_bits())));
    }
}

#[test]
fn compact_output_range_expands_only_in_final_textual_rendering() {
    let problem = derivative_problem(vec![
        solve::LinearOp::Const { dst: 0, value: 1.0 },
        solve::LinearOp::Const { dst: 1, value: 2.0 },
        solve::LinearOp::Const { dst: 2, value: 3.0 },
        solve::LinearOp::StoreOutputRange {
            start: 0,
            count: 2,
            stride: 2,
        },
    ]);
    let artifacts = solve::SolveArtifacts::default();
    let plan = render_solve_template_with_name(
        &problem,
        &artifacts,
        r#"{% for program in solve_blocks.continuous.derivative_rhs.scalar_plan.programs %}{% for op in program.ops %}{% if op.kind == "StoreOutputRange" %}{{ op.start }}:{{ op.count }}:{{ op.stride }}:{% for output_index in op.output_indices %}{{ output_index }},{% endfor %}{% endif %}{% endfor %}{% endfor %}"#,
        "CompactRange",
    )
    .expect("checked compact output range should reach the target-neutral plan");
    assert!(plan.contains("0:2:2:0,1,"));

    let c = render_solve_template_with_empty_dae(
        &problem,
        &artifacts,
        builtin_template("c-ode", "model_ode.c.jinja"),
        "CompactRange",
    )
    .expect("C should render the checked range at its final boundary");
    assert!(c.contains("__out[0] = __r0;"));
    assert!(c.contains("__out[1] = __r2;"));

    let rust = render_solve_template_with_empty_dae(
        &problem,
        &artifacts,
        builtin_template("rust-ode", "model_ode.rs.jinja"),
        "CompactRange",
    )
    .expect("Rust should render the checked range at its final boundary");
    assert!(rust.contains("__out[0] = __r0;"));
    assert!(rust.contains("__out[1] = __r2;"));

    let mlir = render_solve_template_with_name(
        &problem,
        &artifacts,
        builtin_template("mlir", "mlir.mlir.jinja"),
        "CompactRange",
    )
    .expect("MLIR should render the checked range at its final boundary");
    assert!(mlir.contains("memref.store %r0_0, %out[%outi0]"));
    assert!(mlir.contains("memref.store %r1_2, %out[%outi1]"));

    let wgsl = render_solve_template_with_name(
        &problem,
        &artifacts,
        builtin_template("wgsl-ode", "model_ode.wgsl.jinja"),
        "CompactRange",
    )
    .expect("WGSL should render each checked range projection at its final boundary");
    assert!(wgsl.contains("out[0] = 1.0;"));
    assert!(wgsl.contains("out[1] = 3.0;"));
}

#[test]
fn textual_targets_fail_closed_on_an_unsupported_semantic_op() {
    let problem = derivative_problem(vec![
        solve::LinearOp::Const { dst: 0, value: 0.0 },
        solve::LinearOp::TableNextEvent {
            clock: None,
            dst: 1,
            table_id: 0,
            time: 0,
        },
        solve::LinearOp::StoreOutput { src: 1 },
    ]);
    let error = render_solve_template_with_empty_dae(
        &problem,
        &solve::SolveArtifacts::default(),
        builtin_template("c-ode", "model_ode.c.jinja"),
        "Unsupported",
    )
    .expect_err("unsupported operations must not be skipped")
    .to_string();

    assert!(error.contains("unsupported-feature:scalar.op.TableNextEvent"));

    // The MLIR template once dropped an operation it had no arm for, then
    // stored a register nothing computed: the text failed in mlir-opt, not
    // in the compiler. Its rows now arrive through the shared scalar
    // lowering, which refuses this row by name before the template sees it.
    let error = render_solve_template_with_name(
        &problem,
        &solve::SolveArtifacts::default(),
        builtin_template("mlir", "mlir.mlir.jinja"),
        "Unsupported",
    )
    .expect_err("MLIR must not skip an operation it cannot print")
    .to_string();
    assert!(
        error.contains("unsupported-feature:mlir.unlowerable-row")
            && error.contains("TableNextEvent"),
        "{error}"
    );
}

#[test]
fn linear_solve_targets_expose_explicit_failure_abis() {
    let problem = derivative_problem(vec![
        solve::LinearOp::Const { dst: 0, value: 0.0 },
        solve::LinearOp::Const { dst: 1, value: 1.0 },
        solve::LinearOp::LinearSolveComponent {
            dst: 2,
            matrix_start: 0,
            rhs_start: 1,
            n: 1,
            component: 0,
        },
        solve::LinearOp::StoreOutput { src: 2 },
    ]);
    let artifacts = solve::SolveArtifacts::default();
    let c = render_solve_template_with_empty_dae(
        &problem,
        &artifacts,
        builtin_template("c-ode", "model_ode.c.jinja"),
        "Singular",
    )
    .expect("C target should render an explicit status ABI");
    assert!(c.contains("int Singular_derivative_rhs("));
    assert!(c.contains("double __out["));
    assert!(c.contains("return 1;"));
    assert!(c.contains("out[i] = __out[i];"));
    assert!(!c.contains("return 0.0;"));

    let rust = render_solve_template_with_empty_dae(
        &problem,
        &artifacts,
        builtin_template("rust-ode", "model_ode.rs.jinja"),
        "Singular",
    )
    .expect("Rust target should render a Result ABI");
    assert!(rust.contains(") -> Result<(), SolveError>"));
    assert!(rust.contains("Err(SolveError::SingularLinearSystem)"));
    assert!(rust.contains("copy_from_slice(&__out)"));
    assert!(!rust.contains("return 0.0;"));

    let directory = tempfile::tempdir().expect("temporary generated-kernel directory");
    compile_and_run_c_failure_abi(&problem, &artifacts, &c, directory.path());
    compile_and_run_rust_failure_abi(&rust, directory.path());
}

fn compile_and_run_c_failure_abi(
    problem: &solve::SolveProblem,
    artifacts: &solve::SolveArtifacts,
    source: &str,
    directory: &std::path::Path,
) {
    let header = render_solve_template_with_empty_dae(
        problem,
        artifacts,
        builtin_template("c-ode", "model_ode.h.jinja"),
        "Singular",
    )
    .expect("C target header should render");
    std::fs::write(directory.join("Singular_ode.c"), source).expect("write generated C source");
    std::fs::write(directory.join("Singular_ode.h"), header).expect("write generated C header");
    std::fs::write(
        directory.join("c_driver.c"),
        r#"#include "Singular_ode.h"
int main(void) {
    double out = 42.0;
    int status = Singular_derivative_rhs(0.0, 0, 0, &out);
    return status == 1 && out == 42.0 ? 0 : 1;
}
"#,
    )
    .expect("write C failure-ABI driver");
    let binary = directory.join("c_failure_abi");
    let c_compile = std::process::Command::new("cc")
        .args(["-std=c11", "-Wall", "-Wextra", "-Werror"])
        .arg(directory.join("Singular_ode.c"))
        .arg(directory.join("c_driver.c"))
        .args(["-lm", "-o"])
        .arg(&binary)
        .output()
        .expect("start C compiler");
    assert!(
        c_compile.status.success(),
        "generated C failure ABI did not compile:\n{}",
        String::from_utf8_lossy(&c_compile.stderr)
    );
    assert!(
        std::process::Command::new(&binary)
            .status()
            .expect("run generated C failure-ABI check")
            .success(),
        "singular generated C kernel committed output or returned success"
    );
}

fn compile_and_run_rust_failure_abi(source: &str, directory: &std::path::Path) {
    std::fs::write(directory.join("generated.rs"), source).expect("write generated Rust source");
    std::fs::write(
        directory.join("rust_driver.rs"),
        r#"mod generated;
fn main() {
    let mut out = [42.0];
    let result = generated::derivative_rhs(0.0, &[], &[], &mut out);
    assert_eq!(result, Err(generated::SolveError::SingularLinearSystem));
    assert_eq!(out, [42.0]);
}
"#,
    )
    .expect("write Rust failure-ABI driver");
    let binary = directory.join("rust_failure_abi");
    let rust_compile = std::process::Command::new("rustc")
        .arg("--edition=2024")
        .arg(directory.join("rust_driver.rs"))
        .arg("-o")
        .arg(&binary)
        .output()
        .expect("start Rust compiler");
    assert!(
        rust_compile.status.success(),
        "generated Rust failure ABI did not compile:\n{}",
        String::from_utf8_lossy(&rust_compile.stderr)
    );
    assert!(
        std::process::Command::new(&binary)
            .status()
            .expect("run generated Rust failure-ABI check")
            .success(),
        "singular generated Rust kernel committed output or returned success"
    );
}

#[test]
fn indexed_python_targets_keep_indexing_inside_symbolic_array_dialects() {
    let problem = derivative_problem(vec![
        solve::LinearOp::Const { dst: 0, value: 1.6 },
        solve::LinearOp::LoadIndexedP {
            dst: 1,
            base: 0,
            count: 3,
            index: 0,
        },
        solve::LinearOp::StoreOutput { src: 1 },
    ]);
    let artifacts = solve::SolveArtifacts::default();
    let dae = dae::Dae::construct(rumoca_core::SourceMap::new(), |_| Ok(()))
        .expect("empty checked DAE is valid");
    let renderer = SolveTemplateRenderer::new_with_dae(&problem, &artifacts, &dae)
        .expect("checked Solve context constructs");
    let jax = renderer
        .render(builtin_template("jax-ode", "jax_ode.py.jinja"))
        .expect("JAX indexed target should render");
    assert!(jax.contains("jnp.where"));
    assert!(jax.contains(".astype(jnp.int64)"));
    assert!(!jax.contains("int(min(max(round("));

    let casadi = renderer
        .render(builtin_template("casadi-ode", "casadi_ode.py.jinja"))
        .expect("CasADi indexed target should render");
    assert!(casadi.contains("__index1 = fmin(fmax(if_else("));
    assert!(casadi.contains("if_else(__index1 == 0.0, P[0]"));
    assert!(!casadi.contains("int(min(max(round("));
}

/// Templates may introspect a scalar plan generically: the plan, each program
/// and each operation are mappings whose enumerated keys all resolve, and the
/// program and operation lists are sequences of the declared length.
#[test]
fn scalar_plan_objects_enumerate_only_keys_they_resolve() {
    let program = vec![
        solve::LinearOp::Const { dst: 0, value: 1.5 },
        solve::LinearOp::LoadY { dst: 1, index: 0 },
        solve::LinearOp::LoadIndexedP {
            dst: 2,
            base: 1,
            count: 2,
            index: 0,
        },
        solve::LinearOp::Binary {
            dst: 3,
            op: solve::BinaryOp::Add,
            lhs: 1,
            rhs: 2,
        },
        solve::LinearOp::Unary {
            dst: 4,
            op: solve::UnaryOp::Neg,
            arg: 3,
        },
        solve::LinearOp::StoreOutput { src: 4 },
    ];
    let rendered = render_solve_template_with_name(
        &derivative_problem(program),
        &solve::SolveArtifacts::default(),
        r#"{% set plan = solve_blocks.continuous.derivative_rhs.scalar_plan -%}
plan:{{ plan is mapping }}:{{ plan|list|join(",") }}
programs:{{ plan.programs is sequence }}:{{ plan.programs|length }}
device runs:{{ plan.device_runs | length }}:{{ plan.device_runs[0] | length }}
{% for program in plan.programs -%}
program:{{ program is mapping }}:{{ program|list|join(",") }}
ops:{{ program.ops is sequence }}:{{ program.ops|length }}
{% for op in program.ops -%}
op:{{ op is mapping }}:{% for key in op %}{{ key }}={{ op[key] is defined }},{% endfor %}
{% endfor %}{% endfor %}"#,
        "Introspection",
    )
    .expect("scalar plan introspection renders");
    let lines = rendered.lines().collect::<Vec<_>>();
    assert_eq!(
        lines[..5],
        [
            "plan:true:programs,device_runs,output_count,stored_output_count,uses_linear_solve_component",
            "programs:true:1",
            "device runs:1:1",
            "program:true:ops,span,output_count,output_indices,temporary_count,temporary_extent",
            "ops:true:6",
        ],
        "{rendered}"
    );
    let ops = &lines[5..];
    assert_eq!(ops.len(), 6, "{rendered}");
    for (line, kind) in ops.iter().zip([
        "Const",
        "LoadY",
        "LoadIndexedP",
        "Binary",
        "Unary",
        "StoreOutput",
    ]) {
        assert!(
            line.starts_with("op:true:kind=true,") && !line.contains("=false"),
            "{kind}: every enumerated key resolves: {line}"
        );
    }
    assert!(
        ops[2].contains("base=true,count=true,index_ref=true"),
        "{rendered}"
    );
    assert!(ops[5].contains("src=true,output_index=true"), "{rendered}");
}

/// The MLIR refusal of a row the scalar lowering cannot expand names the
/// source span of that row's equation, not a row index.
#[test]
fn an_unlowerable_mlir_row_is_refused_at_its_equation() {
    let span = rumoca_core::Span::from_offsets(
        rumoca_core::SourceId::from_source_name("unlowerable_row.mo"),
        10,
        42,
    );
    let row = vec![
        solve::LinearOp::Const { dst: 0, value: 0.0 },
        solve::LinearOp::TableNextEvent {
            clock: None,
            dst: 1,
            table_id: 0,
            time: 0,
        },
        solve::LinearOp::StoreOutput { src: 1 },
    ];
    let error = super::solve_lazy::scalar_lowered_rows(vec![row], &[span], None, "mlir")
        .expect_err("a table event has no scalar expansion");
    let CodegenError::SolveScalarizationFailed {
        message,
        span: Some(located),
    } = &error
    else {
        panic!("the refusal lost its span: {error}");
    };
    assert_eq!(*located, span);
    assert!(
        message.starts_with("unsupported-feature:mlir.unlowerable-row:")
            && message.contains("TableNextEvent"),
        "{message}"
    );
}

/// A pure call of two parameter tables of `WIDTH` reals, returning the first.
fn table_call_site() -> solve::SolvePureCallSite {
    const WIDTH: usize = 500;
    let arithmetic = solve::SolvePureCallTable::default().arithmetic();
    let real = solve::SolveScalarType::real(arithmetic);
    let table = solve::SolveValueType::tensor(real, vec![WIDTH as u32]).expect("a real table");
    let span = fixture_provenance().span();
    solve::SolvePureCallTable::construct(arithmetic, |calls| {
        calls.add_owner(
            solve::SolvePureCallIdentity::issued(std::num::NonZeroU64::new(1).unwrap()),
            vec![table.clone(), table.clone()],
            vec![solve::SolvePureCallOutput::result(table)],
            span,
            |builder, inputs, outputs| {
                let value = builder.load(inputs[0], span)?;
                builder.store(outputs[0], value, span)
            },
        )?;
        Ok(())
    })
    .expect("a passthrough owner constructs")
    .owners()[0]
        .call_site()
}

/// Every register the program's emitted operations name, with the width of
/// its register file: `temps;dst,...;inputs,...`.
fn emitted_registers(numbering: scalar_program_plan::RegisterNumbering) -> (usize, Vec<usize>) {
    let program = vec![
        solve::LinearOp::TensorLoad {
            dst_start: 0,
            input: solve::TensorInputKind::P,
            input_start: 10,
            count: 500,
            seed_start: None,
            lanes: 1,
        },
        solve::LinearOp::TensorLoad {
            dst_start: 500,
            input: solve::TensorInputKind::P,
            input_start: 600,
            count: 500,
            seed_start: None,
            lanes: 1,
        },
        solve::LinearOp::LoadY {
            dst: 1000,
            index: 0,
        },
        solve::LinearOp::PureCall {
            dst_start: 1001,
            input_starts: vec![0, 500].into(),
            site: table_call_site(),
        },
        solve::LinearOp::Binary {
            dst: 1501,
            op: solve::BinaryOp::Add,
            lhs: 1001,
            rhs: 1000,
        },
        solve::LinearOp::StoreOutput { src: 1501 },
    ];
    let block = solve::ScalarProgramBlock::with_source_span(vec![program], fixture_provenance())
        .expect("fixture scalar program is checked");
    let plan = scalar_program_plan::ScalarProgramPlan::new(std::sync::Arc::new(block), numbering)
        .expect("a scalar plan");
    let mut env = minijinja::Environment::new();
    env.add_template(
        "registers",
        "{% for program in plan.programs %}{{ program.temporary_count }};\
         {% for op in program.ops %}{% if not op.passed_away %}\
         {% if op.dst is not none %}{{ op.dst }},{% endif %}\
         {% if op.kind == 'PureCall' %}{% for start in op.input_starts %}\
         {% if op.passed_inputs[loop.index0] is none %}{{ start }},{% endif %}\
         {% endfor %}{% endif %}{% if op.kind == 'Binary' %}{{ op.lhs }},{{ op.rhs }},{% endif %}\
         {% if op.kind == 'StoreOutput' %}{{ op.src }},{% endif %}\
         {% endif %}{% endfor %}{% endfor %}",
    )
    .unwrap();
    let rendered = env
        .get_template("registers")
        .unwrap()
        .render(minijinja::context! { plan => minijinja::Value::from_object(plan) })
        .expect("the plan renders");
    let (temps, registers) = rendered.split_once(';').expect("a register file");
    (
        temps.parse().expect("a width"),
        registers
            .split(',')
            .filter(|register| !register.is_empty())
            .map(|register| register.parse().expect("a register"))
            .collect(),
    )
}

#[test]
fn the_c_kernel_register_file_excludes_the_tables_a_pure_call_reads_in_place() {
    // Issued: every load owns its registers, so the file spans all of them.
    let (issued, _) = emitted_registers(scalar_program_plan::RegisterNumbering::Issued);
    assert_eq!(issued, 1502);
    // The C kernel passes both tables where they are and emits neither
    // load: only the call result, the coordinate and the sum own registers.
    let (temps, registers) = emitted_registers(scalar_program_plan::RegisterNumbering::CKernel);
    assert!(temps <= 502, "{temps} registers");
    assert!(!registers.is_empty());
    assert!(
        registers.iter().all(|&register| register < temps),
        "{registers:?} outside r[{temps}]"
    );
}

#[test]
fn typed_rust_indices_follow_signed_modelica_ranges() {
    let mut env = minijinja::Environment::new();
    env.add_template(
        "owners",
        builtin_template("rust-ode", "typed_owners.rs.jinja"),
    )
    .unwrap();
    let source = env
        .render_str(
            r#"{% from "owners" import indices %}
fn main() {
{% for lower, step, upper, expected in cases %}
    let values: Vec<i64> = {{ indices({"lower": lower, "step": step, "upper": upper}) }}.collect();
    assert_eq!(values.as_slice(), &{{ expected }});
{% endfor %}
}"#,
            minijinja::context! { cases => [
                (1i64, 3i64, 9i64, "[1i64,4,7]"),
                (9, -3, 1, "[9i64,6,3]"),
                (-2, -3, -9, "[-2i64,-5,-8]"),
                (3, -1, 3, "[3i64]"),
                (1, -2, 5, "[0i64; 0]"),
                (5, 2, 1, "[0i64; 0]"),
                (0, i64::MIN, i64::MIN, "[0i64,i64::MIN]"),
            ]},
        )
        .expect("render signed binders");
    let dir = tempfile::tempdir().unwrap();
    let input = dir.path().join("ranges.rs");
    let binary = dir.path().join("ranges");
    std::fs::write(&input, source).unwrap();
    let compile = std::process::Command::new("rustc")
        .arg("--edition=2024")
        .arg(input)
        .arg("-o")
        .arg(&binary)
        .output()
        .unwrap();
    assert!(
        compile.status.success(),
        "{}",
        String::from_utf8_lossy(&compile.stderr)
    );
    assert!(
        std::process::Command::new(binary)
            .status()
            .unwrap()
            .success()
    );
}

#[test]
fn table_clock_registers_are_available_to_scalar_templates() {
    use rumoca_core::table_runtime::{TableClock, TableQuantity};

    let clock = Some(TableClock { start: 3, shift: 4 });
    for op in [
        solve::LinearOp::TableLookup {
            dst: 5,
            table_id: 0,
            column: 1,
            input: 2,
            quantity: TableQuantity::Slope,
            clock,
        },
        solve::LinearOp::TableNextEvent {
            dst: 5,
            table_id: 0,
            time: 2,
            clock,
        },
    ] {
        for (field, register) in [("start", 3_usize), ("shift", 4)] {
            assert!(scalar_program_plan::op_keys(&op).contains(&field));
            assert_eq!(
                scalar_program_plan::op_field(&op, None, field),
                Some(minijinja::Value::from(register))
            );
        }
    }
}
