//! The generated C of a tangent-lane program equals the linked evaluator bit
//! for bit on every widened aggregate kind.

use rumoca_ir_solve as solve;
use solve::{BinaryOp, LinearOp, TensorInputKind};

use super::table::{LaneFamily, ProgramTable};
use crate::codegen::codegen_test_support::builtin_template;

const LANES: usize = 3;
const Y: [f64; 6] = [0.7, -1.3, 2.1, 1.9, -0.4, 0.6];

fn load(dst: u32, input_start: usize) -> LinearOp {
    LinearOp::TensorLoad {
        dst_start: dst,
        input: TensorInputKind::Y,
        input_start,
        count: 3,
        seed_start: Some(input_start),
        lanes: 2,
    }
}

fn binary(dst: u32, op: BinaryOp, lhs: u32, rhs: u32) -> LinearOp {
    LinearOp::TensorBinary {
        dst_start: dst,
        op,
        lhs_start: lhs,
        rhs_start: rhs,
        count: 3,
        lhs_stride: 1,
        rhs_stride: 1,
        lanes: 2,
    }
}

fn tangents(start: u32, count: usize) -> LinearOp {
    LinearOp::StoreOutputRange {
        start: start + 1,
        count,
        stride: 2,
    }
}

/// A dual JVP over two loaded 3-vectors `a` and `b` exercising every
/// aggregate the C kernel widens: the four tensor binaries, a cross
/// product, a matrix product, and a transpose.
fn dual_program() -> Vec<LinearOp> {
    vec![
        load(0, 0),
        load(6, 3),
        binary(12, BinaryOp::Mul, 0, 6),
        binary(18, BinaryOp::Div, 12, 6),
        binary(24, BinaryOp::Sub, 18, 0),
        binary(30, BinaryOp::Add, 24, 6),
        LinearOp::TensorCross {
            dst_start: 36,
            lhs_start: 0,
            rhs_start: 30,
            lanes: 2,
        },
        LinearOp::MatrixMultiply {
            dst_start: 42,
            lhs_start: 0,
            rhs_start: 36,
            rows: 1,
            inner: 3,
            columns: 1,
            lanes: 2,
        },
        LinearOp::TensorTranspose {
            dst_start: 44,
            src_start: 0,
            rows: 2,
            columns: 3,
            element_width: 1,
            lanes: 2,
        },
        tangents(18, 3),
        tangents(30, 3),
        tangents(36, 3),
        tangents(42, 1),
        tangents(44, 6),
    ]
}

fn seed() -> Vec<f64> {
    (0..Y.len() * LANES)
        .map(|index| 0.25 + 0.5 * index as f64 - 0.03 * (index * index) as f64)
        .collect()
}

#[test]
fn cloned_lane_owner_emits_once() {
    let owner = std::sync::Arc::new(
        solve::TangentLaneProgram::replicate(&dual_program(), LANES)
            .expect("the checked lane owner"),
    );
    let mut family = LaneFamily::default();
    let span = solve::source_span_from_offsets(1, 0, 1);
    let first = family.intern(std::sync::Arc::clone(&owner), span);
    let second = family.intern(std::sync::Arc::clone(&owner), span);
    assert_eq!(
        first, second,
        "one issued lane owner has one emitted function"
    );
    assert_eq!(emitted_lane_count(family), 1);
}

fn lane_owner(lanes: usize) -> std::sync::Arc<solve::TangentLaneProgram> {
    std::sync::Arc::new(
        solve::TangentLaneProgram::replicate(&dual_program(), lanes)
            .expect("the checked lane owner"),
    )
}

fn emitted_lane_count(family: LaneFamily) -> usize {
    let plan = family
        .into_plan(crate::codegen::scalar_program_plan::RegisterNumbering::Issued)
        .expect("the checked render block");
    crate::codegen::create_environment()
        .render_str("{{ plan.programs | length }}", minijinja::context! { plan })
        .expect("render the program inventory")
        .parse()
        .expect("the emitted program count")
}

#[test]
fn independent_lane_owners_and_widths_stay_distinct() {
    let owner = lane_owner(LANES);
    let independent = lane_owner(LANES);
    assert_eq!(
        owner.as_ref(),
        independent.as_ref(),
        "identical checked bodies"
    );
    let wider = lane_owner(LANES + 1);
    let mut family = LaneFamily::default();
    let span = solve::source_span_from_offsets(1, 0, 1);
    assert_eq!(family.intern(owner, span), 0);
    assert_eq!(family.intern(independent, span), 1);
    assert_eq!(family.intern(wider, span), 2);
    assert_eq!(emitted_lane_count(family), 3);
}

#[test]
fn lane_owner_preserves_complete_diagnostic_provenance() {
    let owner = lane_owner(LANES);
    let mut family = LaneFamily::default();
    let spans = [
        solve::source_span_from_offsets(1, 0, 1),
        solve::source_span_from_offsets(2, 0, 1),
        solve::source_span_from_offsets(1, 1, 2),
        solve::source_span_from_offsets(1, 0, 2),
    ];
    for (id, span) in spans.into_iter().enumerate() {
        assert_eq!(family.intern(std::sync::Arc::clone(&owner), span), id);
        assert_eq!(family.intern(std::sync::Arc::clone(&owner), span), id);
    }
    assert_eq!(emitted_lane_count(family), spans.len());
}

#[test]
fn lane_family_retains_owner_until_its_identity_key_is_retired() {
    let owner = lane_owner(LANES);
    let weak = std::sync::Arc::downgrade(&owner);
    let mut family = LaneFamily::default();
    let span = solve::source_span_from_offsets(1, 0, 1);
    assert_eq!(family.intern(owner, span), 0);
    let retained = weak.upgrade().expect("the key retains its issued owner");
    assert_eq!(family.intern(retained, span), 0);
    assert_eq!(emitted_lane_count(family), 1);
    assert!(
        weak.upgrade().is_none(),
        "the consumed render view owns its checked block"
    );
}

const HARNESS: &str = r#"{%- from "fmi-c-kernel.jinja" import scalar_op %}
{%- from "fmi-me-projection.jinja" import lane_seed_slot_helper %}
#include <math.h>
#include <stdio.h>
#include <stddef.h>
typedef struct { const double* y; const double* p; double time; } ModelInstance;
{% if lane_seed_slots is not none -%}
#define RMC_UNUSED
{{ lane_seed_slot_helper(lane_seed_slots) }}
{% endif -%}
{%- set program = plan.programs[plan.programs|length - 1] %}
static int lane_program(ModelInstance* m, const double* seed, double* o) {
    double r[{{ program.temporary_count }}];
    (void)seed;
{%- for op in program.ops %}
{{ scalar_op(op, "o", "-1", lane_seed_slots=lane_seed_slots) }}
{%- endfor %}
    return 0;
}
int main(void) {
    static const double y[] = { {{ y | join(", ") }} };
    static const double seed[] = { {{ seed | join(", ") }} };
    double o[{{ outputs }}];
    ModelInstance m = { y, y, 0.0 };
    if (lane_program(&m, seed, o) != 0) return 1;
    for (size_t k = 0; k < {{ outputs }}; ++k) printf("%.17g\n", o[k]);
    return 0;
}
"#;

fn render(program: &solve::TangentLaneProgram, outputs: usize) -> String {
    render_inputs(lane_plan(program), outputs, &Y, &seed())
}

fn lane_plan(program: &solve::TangentLaneProgram) -> minijinja::Value {
    // The rendered program follows another, so its stores must address
    // its own outputs from zero.
    let mut family = LaneFamily::default();
    let span = solve::source_span_from_offsets(1, 0, 1);
    family.intern(std::sync::Arc::new(program.clone()), span);
    family.intern(std::sync::Arc::new(program.clone()), span);
    family
        .into_plan(crate::codegen::scalar_program_plan::RegisterNumbering::Issued)
        .expect("a checked tangent-lane plan")
}

fn render_inputs(plan: minijinja::Value, outputs: usize, y: &[f64], seed: &[f64]) -> String {
    render_with_seed_slots(
        plan,
        outputs,
        y,
        seed,
        minijinja::Value::from_serialize(None::<()>),
    )
}

fn render_with_seed_slots(
    plan: minijinja::Value,
    outputs: usize,
    y: &[f64],
    seed: &[f64],
    slots: minijinja::Value,
) -> String {
    let mut environment = crate::codegen::create_environment();
    environment
        .add_template(
            "fmi-c-kernel.jinja",
            builtin_template("fmi3", "scalar_kernel.jinja"),
        )
        .expect("the shared kernel template parses");
    environment
        .add_template("harness.c", HARNESS)
        .expect("the harness parses");
    let decimal = |values: &[f64]| {
        values
            .iter()
            .map(|value| format!("{value:.17e}"))
            .collect::<Vec<_>>()
    };
    environment
        .get_template("harness.c")
        .expect("the harness is registered")
        .render(minijinja::context! {
            plan => plan,
            y => decimal(y),
            seed => decimal(seed),
            outputs => outputs,
            lane_seed_slots => slots,
        })
        .expect("the tangent-lane program renders")
}

#[test]
fn compact_projection_seed_slots_preserve_scalar_and_indexed_tensor_loads() {
    let mut dual = dual_program();
    dual.extend([
        LinearOp::LoadSeed { dst: 56, index: 2 },
        LinearOp::StoreOutput { src: 56 },
    ]);
    for lanes in [1, LANES] {
        let program = solve::TangentLaneProgram::replicate(&dual, lanes).unwrap();
        let outputs = solve::ScalarProgramBlock::program_output_count(program.ops());
        let mut table = ProgramTable::default();
        let positions = [1, 2 * lanes, 5 * lanes + lanes - 1];
        let values = [0.75, -0.0, -1.25];
        table.lane_seed_writes.extend(positions);
        let layout = table.lane_seed_storage(Y.len(), lanes).unwrap();
        let slots = layout.get_attr("slots").unwrap();
        let mut dense = vec![0.0; Y.len() * lanes];
        let mut compact = vec![0.0; layout.get_attr("length").unwrap().as_usize().unwrap()];
        assert_eq!(compact.len(), 4);
        for (position, value) in positions.into_iter().zip(values) {
            dense[position] = value;
            let index = slots
                .get_attr(&position.to_string())
                .unwrap()
                .as_usize()
                .unwrap();
            compact[index] = value;
        }
        let plan = lane_plan(&program);
        let expected = run_c(&render_inputs(plan.clone(), outputs, &Y, &dense));
        let actual = run_c(&render_with_seed_slots(plan, outputs, &Y, &compact, slots));
        assert_eq!(
            actual
                .iter()
                .map(|value| value.to_bits())
                .collect::<Vec<_>>(),
            expected
                .iter()
                .map(|value| value.to_bits())
                .collect::<Vec<_>>(),
        );
    }
}

fn run_c(source: &str) -> Vec<f64> {
    let directory = tempfile::tempdir().expect("a temporary directory");
    let path = directory.path().join("lanes.c");
    std::fs::write(&path, source).expect("write the harness");
    let binary = directory.path().join("lanes");
    let compile = std::process::Command::new("cc")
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
        .expect("start the C compiler");
    assert!(
        compile.status.success(),
        "the tangent-lane C did not compile:\n{}\n{source}",
        String::from_utf8_lossy(&compile.stderr)
    );
    let run = std::process::Command::new(&binary)
        .output()
        .expect("run the harness");
    assert!(run.status.success(), "the tangent-lane C failed");
    String::from_utf8(run.stdout)
        .expect("decimal output")
        .lines()
        .map(|line| line.parse().expect("a decimal value"))
        .collect()
}

#[test]
fn every_widened_aggregate_matches_the_linked_evaluator_bit_for_bit() {
    let program = solve::TangentLaneProgram::replicate(&dual_program(), LANES)
        .expect("the dual program widens");
    let widened = program
        .ops()
        .iter()
        .filter_map(solve::tensor_lanes)
        .filter(|&lanes| lanes == LANES + 1)
        .count();
    assert!(widened >= 9, "every aggregate widens: {widened}");
    let outputs = solve::ScalarProgramBlock::program_output_count(program.ops());
    let mut linked = vec![0.0; outputs];
    let seed = seed();
    let context = rumoca_eval_solve::RowEvalContext {
        seed: Some(&seed),
        ..Default::default()
    };
    rumoca_eval_solve::PreparedTangentLaneProgram::new(program.clone())
        .eval(&Y, &Y, 0.0, context, &mut linked)
        .expect("the linked evaluator runs the lanes");
    let generated = run_c(&render(&program, outputs));
    assert_eq!(
        generated
            .iter()
            .map(|value| value.to_bits())
            .collect::<Vec<_>>(),
        linked
            .iter()
            .map(|value| value.to_bits())
            .collect::<Vec<_>>(),
        "generated {generated:?} linked {linked:?}"
    );
}

/// `[-1 -1 -1] · [0 0 0]` with every lhs seed `-1` and rhs seed `0`: each
/// product `l·r` and each tangent term `du_l·r + l·du_r` is `-0.0`, so the
/// first-term convention gives `-0.0` where a `+0.0` start gives `+0.0`.
fn signed_zero_dot(lanes: usize) -> Vec<LinearOp> {
    vec![
        LinearOp::TensorLoad {
            dst_start: 0,
            input: TensorInputKind::Y,
            input_start: 0,
            count: 6,
            seed_start: (lanes == 2).then_some(0),
            lanes,
        },
        LinearOp::MatrixMultiply {
            dst_start: 6 * lanes as u32,
            lhs_start: 0,
            rhs_start: 3 * lanes as u32,
            rows: 1,
            inner: 3,
            columns: 1,
            lanes,
        },
        LinearOp::StoreOutputRange {
            start: 6 * lanes as u32,
            count: lanes,
            stride: 1,
        },
    ]
}

#[test]
fn generated_matrix_products_start_each_output_from_its_first_term() {
    let y = [-1.0, -1.0, -1.0, 0.0, 0.0, 0.0];
    let span = solve::source_span_from_offsets(1, 0, 1);
    let mut mismatches = Vec::new();
    // One primal lane, one dual tangent, and a widened three-lane owner.
    for (lanes, width) in [(1, 1), (2, 2), (2, 3)] {
        let ops = signed_zero_dot(lanes);
        let seed = y
            .iter()
            .flat_map(|value| std::iter::repeat_n(*value, width.max(2) - 1))
            .collect::<Vec<_>>();
        let context = rumoca_eval_solve::RowEvalContext {
            seed: (lanes == 2).then_some(&seed[..]),
            ..Default::default()
        };
        let (plan, linked) = if width > 2 {
            let program = solve::TangentLaneProgram::replicate(&ops, width - 1)
                .expect("the dual product widens");
            assert!(
                program
                    .ops()
                    .iter()
                    .filter_map(solve::tensor_lanes)
                    .all(|lanes| lanes == width)
            );
            let outputs = solve::ScalarProgramBlock::program_output_count(program.ops());
            let mut linked = vec![0.0; outputs];
            rumoca_eval_solve::PreparedTangentLaneProgram::new(program.clone())
                .eval(&y, &y, 0.0, context, &mut linked)
                .expect("the linked evaluator runs the lanes");
            (lane_plan(&program), linked)
        } else {
            let block = std::sync::Arc::new(
                solve::ScalarProgramBlock::with_program_spans(vec![ops], vec![span]).unwrap(),
            );
            let mut linked = vec![0.0; width];
            rumoca_eval_solve::PreparedScalarProgramBlock::new((*block).clone())
                .unwrap()
                .eval_with_context(&y, &y, 0.0, context, &mut linked)
                .expect("the linked evaluator runs the product");
            let plan = crate::codegen::scalar_program_plan::ScalarProgramPlan::new(
                block,
                crate::codegen::scalar_program_plan::RegisterNumbering::Issued,
            )
            .unwrap();
            (minijinja::Value::from_object(plan), linked)
        };
        let bits = |values: &[f64]| values.iter().map(|v| v.to_bits()).collect::<Vec<_>>();
        let negative_zeros = bits(&vec![-0.0; linked.len()]);
        let generated = run_c(&render_inputs(plan, linked.len(), &y, &seed));
        if bits(&generated) != negative_zeros {
            mismatches.push(format!("generated C, width {width}: {generated:?}"));
        }
        if bits(&linked) != negative_zeros {
            mismatches.push(format!("linked, width {width}: {linked:?}"));
        }
    }
    assert!(mismatches.is_empty(), "{mismatches:#?}");
}

/// `y .^ n` for several literal exponents on one loaded vector, on `lanes`
/// interleaved lanes, every lane stored.
fn literal_powers(lanes: usize, exponents: &[i64]) -> (Vec<LinearOp>, usize) {
    let count = 6;
    let width = count * lanes;
    let mut ops = vec![LinearOp::TensorLoad {
        dst_start: 0,
        input: TensorInputKind::Y,
        input_start: 0,
        count,
        seed_start: (lanes == 2).then_some(0),
        lanes,
    }];
    for (index, &exponent) in exponents.iter().enumerate() {
        ops.push(LinearOp::TensorIntegerPower {
            dst_start: ((index + 1) * width) as u32,
            src_start: 0,
            count,
            power: solve::IntegerPower::new(exponent).expect("exponent has a product"),
            lanes,
        });
    }
    let stored = exponents.len() * width;
    ops.push(LinearOp::StoreOutputRange {
        start: width as u32,
        count: stored,
        stride: 1,
    });
    (ops, stored)
}

#[test]
fn generated_literal_powers_match_the_linked_evaluator_on_every_lane_width() {
    let y = [0.5, -1.75, 1.000_000_000_000_000_2, 0.03, -7.25, 1.3];
    let exponents = [-17, -3, -2, 2, 3, 4, 7, 16, 31, 63];
    let span = solve::source_span_from_offsets(1, 0, 1);
    // One primal lane, one dual tangent, and a widened four-lane owner.
    for (lanes, width) in [(1, 1), (2, 2), (2, 4)] {
        let (ops, stored) = literal_powers(lanes, &exponents);
        let seed = (0..y.len() * (width.max(2) - 1))
            .map(|index| 0.25 + 0.5 * index as f64 - 0.03 * (index * index) as f64)
            .collect::<Vec<_>>();
        let context = rumoca_eval_solve::RowEvalContext {
            seed: (lanes == 2).then_some(&seed[..]),
            ..Default::default()
        };
        let (plan, linked) = if width > 2 {
            let program = solve::TangentLaneProgram::replicate(&ops, width - 1)
                .expect("the dual powers widen");
            let outputs = solve::ScalarProgramBlock::program_output_count(program.ops());
            let mut linked = vec![0.0; outputs];
            rumoca_eval_solve::PreparedTangentLaneProgram::new(program.clone())
                .eval(&y, &y, 0.0, context, &mut linked)
                .expect("the linked evaluator runs the lanes");
            (lane_plan(&program), linked)
        } else {
            let block = std::sync::Arc::new(
                solve::ScalarProgramBlock::with_program_spans(vec![ops], vec![span]).unwrap(),
            );
            let mut linked = vec![0.0; stored];
            rumoca_eval_solve::PreparedScalarProgramBlock::new((*block).clone())
                .unwrap()
                .eval_with_context(&y, &y, 0.0, context, &mut linked)
                .expect("the linked evaluator runs the powers");
            let plan = crate::codegen::scalar_program_plan::ScalarProgramPlan::new(
                block,
                crate::codegen::scalar_program_plan::RegisterNumbering::Issued,
            )
            .unwrap();
            (minijinja::Value::from_object(plan), linked)
        };
        let generated = run_c(&render_inputs(plan, linked.len(), &y, &seed));
        assert_eq!(
            generated.iter().map(|v| v.to_bits()).collect::<Vec<_>>(),
            linked.iter().map(|v| v.to_bits()).collect::<Vec<_>>(),
            "width {width}: generated {generated:?} linked {linked:?}"
        );
    }
}
