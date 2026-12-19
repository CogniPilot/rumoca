use super::*;
use serde_json::{Value, json};

fn binary64() -> SolveArithmeticProfile {
    SolveArithmeticProfile::construct(
        SolveRealFormat::Binary64,
        crate::SolveIntegerDomain::construct(i32::MIN.into(), i32::MAX.into()).unwrap(),
    )
}

/// How the update's value is formed from the target view `t` and the
/// product `p`.
#[derive(Clone, Copy)]
enum Form {
    /// `t - p`, the trailing update of a factorization.
    TargetMinusProduct,
    /// `p + t`.
    ProductPlusTarget,
    /// `p - t`, which is not an update of `t` by `p`.
    ProductMinusTarget,
    /// `t - p` with the product also stored to a second output.
    ProductReadTwice,
    /// `t - p` with the left operand's view also stored to a second output.
    OperandReadTwice,
    /// `t - p` where `t` is read at `k` but written at `j`.
    TargetMoved,
}

/// `M[k:k+1, k:k+1] := M[k:k+1, k:k+1] ∓ M[k:k+1, 0:2] * M[0:2, k:k+1]` on
/// an 8 × 8 matrix, with `k` (and `j`) runtime inputs.
fn trailing_update(form: Form) -> TypedProgram {
    let arithmetic = binary64();
    let real = SolveScalarType::real(arithmetic);
    let matrix = SolveValueType::tensor(real, vec![8, 8]).unwrap();
    let integer = SolveValueType::scalar(SolveScalarType::integer(arithmetic));
    TypedProgram::construct(arithmetic, |builder| {
        let m_slot = input(builder, matrix.clone(), 0)?;
        let k_slot = input(builder, integer.clone(), 1)?;
        let j_slot = input(builder, integer, 2)?;
        let output = builder.declare_slot(
            matrix.clone(),
            SolveStorageClass::Output,
            SolveSlotAccess::ReadWrite,
            span(3),
        )?;
        let extra = builder.declare_slot(
            SolveValueType::tensor(real, vec![2, 3]).unwrap(),
            SolveStorageClass::Output,
            SolveSlotAccess::ReadWrite,
            span(4),
        )?;
        let product_out = builder.declare_slot(
            SolveValueType::tensor(real, vec![2, 2]).unwrap(),
            SolveStorageClass::Output,
            SolveSlotAccess::ReadWrite,
            span(5),
        )?;
        let m = builder.load(m_slot, span(6))?;
        let k = builder.load(k_slot, span(7))?;
        let j = builder.load(j_slot, span(8))?;
        let window = |start| ProgramTensorViewAxis::Window { start, extent: 2 };
        let span3 = ProgramTensorViewAxis::Span {
            origin: 0,
            extent: 3,
        };
        let read_at = [window(k), window(k)];
        let write_at = if matches!(form, Form::TargetMoved) {
            [window(j), window(k)]
        } else {
            read_at
        };
        let target = builder.project_view(m, &read_at, span(9))?;
        let left = builder.project_view(m, &[window(k), span3], span(10))?;
        let right = builder.project_view(m, &[span3, window(k)], span(11))?;
        let product = builder.matrix_multiply(left, right, span(12))?;
        let (operator, lhs, rhs) = match form {
            Form::ProductPlusTarget => (SolveBinaryOperator::Add, product, target),
            Form::ProductMinusTarget => (SolveBinaryOperator::Subtract, product, target),
            _ => (SolveBinaryOperator::Subtract, target, product),
        };
        let value = builder.binary(operator, lhs, rhs, span(13))?;
        let updated = builder.update_view(m, value, &write_at, span(14))?;
        if matches!(form, Form::ProductReadTwice) {
            builder.store(product_out, product, span(15))?;
        }
        if matches!(form, Form::OperandReadTwice) {
            builder.store(extra, left, span(16))?;
        }
        builder.store(output, updated, span(17))
    })
    .unwrap()
}

fn input<'p>(
    builder: &mut TypedProgramBuilder<'p>,
    value_type: SolveValueType,
    at: usize,
) -> Result<ProgramSlot<'p>, SolveProgramConstructionError> {
    builder.declare_slot(
        value_type,
        SolveStorageClass::Input,
        SolveSlotAccess::ReadOnly,
        span(at),
    )
}

/// The issued window products of `program`, as a printer reads them.
fn window_products(program: &TypedProgram) -> Value {
    serde_json::to_value(program.print_plan()).unwrap()["window_products"].clone()
}

/// The positions of the operations `wanted` selects.
fn positions(program: &TypedProgram, wanted: impl Fn(&SolveOperation) -> bool) -> Vec<usize> {
    let operations = program
        .operations()
        .iter()
        .map(|operation| operation.operation());
    operations
        .enumerate()
        .filter_map(|(at, operation)| wanted(operation).then_some(at))
        .collect()
}

/// The register a load at `slot` defines.
fn loaded(program: &TypedProgram, slot: usize) -> usize {
    program
        .operations()
        .iter()
        .find_map(|operation| match operation.operation() {
            SolveOperation::Load {
                destination,
                slot: at,
            } if at.index() == slot => Some(destination.index()),
            _ => None,
        })
        .unwrap()
}

/// The trailing update of a blocked factorization is issued as one kernel at
/// the update: three windows read in place, row-major strides of the 8 × 8
/// matrix, every view's coordinate checks kept at its own position, and the
/// views, product and difference omitted.
#[test]
fn a_window_updated_by_a_product_of_windows_is_one_kernel() {
    let program = trailing_update(Form::TargetMinusProduct);
    let plan = window_products(&program);
    let [update] = positions(&program, |op| {
        matches!(op, SolveOperation::UpdateView { .. })
    })[..] else {
        panic!("one update");
    };
    let m = loaded(&program, 0);
    let k = loaded(&program, 1);
    let at = |register, stride| json!({ "register": register, "stride": stride });
    let window = |base, row_stride, column_stride| {
        json!({ "aggregate": m, "base": base, "origin": 0,
                "row_stride": row_stride, "column_stride": column_stride })
    };
    assert_eq!(
        plan["kernels"][update.to_string()],
        json!({
            "operator": "subtract",
            "product_on_lhs": false,
            "rows": 2, "inner": 3, "columns": 2,
            "target": window(json!([at(k, 8), at(k, 1)]), 8, 1),
            "lhs": window(json!([at(k, 8)]), 8, 1),
            "rhs": window(json!([at(k, 1)]), 8, 1),
        }),
        "{plan:#}"
    );
    let views = positions(&program, |op| {
        matches!(op, SolveOperation::ProjectView { .. })
    });
    let omitted = positions(&program, |op| {
        matches!(
            op,
            SolveOperation::ProjectView { .. }
                | SolveOperation::MatrixMultiply { .. }
                | SolveOperation::Binary { .. }
        )
    });
    assert_eq!(views.len(), 3);
    assert_eq!(plan["omitted_operations"], json!(omitted));
    // A window of 2 starts at 1..=7 of 8; an index coordinate would be 1..=8.
    let check = |extent| json!({ "index": k, "extent": extent });
    assert_eq!(
        plan["checks"][views[0].to_string()],
        json!([check(7), check(7)])
    );
    assert_eq!(plan["checks"][views[1].to_string()], json!([check(7)]));
    assert_eq!(plan["checks"][views[2].to_string()], json!([check(7)]));
}

/// A sum is an update of the target from either side; a difference only
/// with the target on the left.
#[test]
fn only_a_sum_admits_the_product_on_the_left() {
    let sum = window_products(&trailing_update(Form::ProductPlusTarget));
    let kernels = sum["kernels"].as_object().unwrap();
    assert_eq!(kernels.len(), 1, "{sum:#}");
    let kernel = kernels.values().next().unwrap();
    assert_eq!(
        (&kernel["operator"], &kernel["product_on_lhs"]),
        (&json!("add"), &json!(true))
    );

    assert_eq!(
        window_products(&trailing_update(Form::ProductMinusTarget)),
        Value::Null
    );
}

/// The kernel evaluates its omitted operations only at the update, so a
/// product another operation reads, or a target view read at other
/// coordinates than the update writes, is no kernel.
#[test]
fn a_product_read_elsewhere_or_a_moved_target_is_no_kernel() {
    assert_eq!(
        window_products(&trailing_update(Form::ProductReadTwice)),
        Value::Null
    );
    assert_eq!(
        window_products(&trailing_update(Form::TargetMoved)),
        Value::Null
    );
}

/// An operand view another operation also reads stays issued, and the kernel
/// reads that view's register whole, in place.
#[test]
fn an_operand_view_read_elsewhere_is_read_whole() {
    let program = trailing_update(Form::OperandReadTwice);
    let plan = window_products(&program);
    let kernels = plan["kernels"].as_object().unwrap();
    assert_eq!(kernels.len(), 1, "{plan:#}");
    let left = program
        .operations()
        .iter()
        .enumerate()
        .find_map(|(at, operation)| match operation.operation() {
            SolveOperation::ProjectView {
                destination, axes, ..
            } if matches!(axes[1], SolveTensorViewAxis::Span { .. }) => {
                Some((at, destination.index()))
            }
            _ => None,
        })
        .unwrap();
    let kernel = kernels.values().next().unwrap();
    assert_eq!(
        kernel["lhs"],
        json!({ "aggregate": left.1, "base": [], "origin": 0, "row_stride": 3, "column_stride": 1 })
    );
    let omitted = plan["omitted_operations"].as_array().unwrap();
    assert!(!omitted.contains(&json!(left.0)), "{plan:#}");
    assert_eq!(omitted.len(), 4, "{plan:#}");
}
