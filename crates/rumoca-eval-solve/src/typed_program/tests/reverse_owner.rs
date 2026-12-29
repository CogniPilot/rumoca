//! The reverse owner of a straight-line typed program: the dot-product
//! identity `λᵀ(J v) = (Jᵀλ)ᵀ v` against the directional owner, its primal
//! outputs, its kink rules, and its admission.

mod columns;
mod concatenate;
mod inlined;
mod paired;
mod ranked;
mod slices;

use super::*;
use crate::reverse::eval_pure_call_reverse;
use rumoca_ir_solve::{SolveOperation, SolveSlotAccess, SolveStorageClass};

const A: [f64; 9] = [4.0, 1.0, 0.5, 1.0, 5.0, 2.0, 0.3, 2.0, 6.0];
const B: [f64; 3] = [1.0, 2.0, 3.0];
const S: f64 = 0.7;

fn real_type(dimensions: &[u32]) -> SolveValueType {
    let element = SolveScalarType::real(profile(SolveRealFormat::Binary64));
    if dimensions.is_empty() {
        SolveValueType::scalar(element)
    } else {
        SolveValueType::tensor(element, dimensions.to_vec()).unwrap()
    }
}

fn real_value(dimensions: &[u32], values: &[f64]) -> TypedValue {
    TypedValue::construct(
        real_type(dimensions),
        values
            .iter()
            .map(|&value| SolveValueKind::Real64(value.to_bits()))
            .collect(),
    )
    .unwrap()
}

fn elements(value: &TypedValue) -> Vec<f64> {
    value
        .elements()
        .iter()
        .map(|value| match *value {
            SolveValueKind::Real64(bits) => f64::from_bits(bits),
            _ => panic!("expected Real64"),
        })
        .collect()
}

/// `x = A⁻¹b`, then every 1a rule: `g = fill((Aᵀ r)·x · x[1]) + Aᵀ r + bᵀA`
/// with `r = s · sin(x) / b`, `Σr`, and `A Aᵀ`.
fn straight_line_table() -> SolvePureCallTable {
    let arithmetic = profile(SolveRealFormat::Binary64);
    SolvePureCallTable::construct(arithmetic, |table| {
        table.add_owner(
            identity(950),
            vec![real_type(&[3, 3]), real_type(&[3]), real_type(&[])],
            vec![
                SolvePureCallOutput::result(real_type(&[3])),
                SolvePureCallOutput::result(real_type(&[])),
                SolvePureCallOutput::result(real_type(&[3, 3])),
            ],
            span(950),
            |builder, inputs, outputs| {
                let a = builder.load(inputs[0], span(951))?;
                let b = builder.load(inputs[1], span(952))?;
                let s = builder.load(inputs[2], span(953))?;
                let x = builder.linear_solve(a, b, span(954))?;
                let sine = builder.unary(SolveUnaryOperator::Sin, x, span(955))?;
                let quotient = builder.binary(SolveBinaryOperator::Divide, sine, b, span(956))?;
                let r = builder.scale(quotient, s, span(957))?;
                let at = builder.transpose(a, span(958))?;
                let m = builder.matrix_multiply(at, r, span(959))?;
                let dot = builder.matrix_multiply(m, x, span(960))?;
                let first = builder.project_element(x, vec![1], span(961))?;
                let product =
                    builder.binary(SolveBinaryOperator::Multiply, dot, first, span(962))?;
                let filled = builder.fill(product, vec![3], span(963))?;
                let row = builder.matrix_multiply(b, a, span(964))?;
                let partial = builder.binary(SolveBinaryOperator::Add, filled, m, span(965))?;
                let g = builder.binary(SolveBinaryOperator::Add, partial, row, span(966))?;
                builder.store(outputs[0], g, span(967))?;
                let total = builder.reduce(SolveReductionOperator::Sum, r, span(968))?;
                builder.store(outputs[1], total, span(969))?;
                let gram = builder.matrix_multiply(a, at, span(970))?;
                builder.store(outputs[2], gram, span(971))
            },
        )?;
        Ok(())
    })
    .unwrap()
}

fn dot(lhs: &[f64], rhs: &[f64]) -> f64 {
    lhs.iter().zip(rhs).map(|(l, r)| l * r).sum()
}

#[test]
fn reverse_owner_satisfies_the_dot_product_identity_against_the_directional_owner() {
    assert!(straight_line_table().owners()[0].directional().is_some());
    assert_dot_product_identity(
        &straight_line_table(),
        &[
            (
                &[3, 3],
                &A,
                &[0.3, -0.2, 0.1, 0.05, 0.4, -0.1, 0.2, 0.0, -0.3],
            ),
            (&[3], &B, &[0.7, -0.4, 0.25]),
            (&[], &[S], &[-0.6]),
        ],
        &[
            (&[3], &[0.9, -1.1, 0.35]),
            (&[], &[1.3]),
            (
                &[3, 3],
                &[0.2, -0.5, 0.1, 0.0, 0.6, -0.3, 0.45, 0.15, -0.25],
            ),
        ],
    );
}

#[test]
fn reverse_owner_primal_outputs_are_the_primal_call_bit_for_bit() {
    let table = straight_line_table();
    let owner = &table.owners()[0];
    let inputs = [
        real_value(&[3, 3], &A),
        real_value(&[3], &B),
        real_value(&[], &[S]),
    ];
    let primal = eval_pure_call(&table, owner.id(), &inputs).unwrap();
    let mut arguments = inputs.to_vec();
    arguments.extend([
        real_value(&[3], &[0.0; 3]),
        real_value(&[], &[0.0]),
        real_value(&[3, 3], &[0.0; 9]),
    ]);
    let reverse = eval_pure_call_reverse(&table, owner.id(), &arguments).unwrap();
    for output in 0..3 {
        assert_eq!(reverse[output].elements(), primal[output].elements());
    }
}

/// `|x|` has no derivative at zero. The reverse owner reuses the directional
/// relation, so its cotangent at the kink is the directional tangent's.
#[test]
fn reverse_owner_takes_the_directional_kink_rule() {
    let arithmetic = profile(SolveRealFormat::Binary64);
    let table = SolvePureCallTable::construct(arithmetic, |table| {
        table.add_owner(
            identity(951),
            vec![real_type(&[3])],
            vec![SolvePureCallOutput::result(real_type(&[3]))],
            span(980),
            |builder, inputs, outputs| {
                let x = builder.load(inputs[0], span(981))?;
                let magnitude = builder.unary(SolveUnaryOperator::Abs, x, span(982))?;
                builder.store(outputs[0], magnitude, span(983))
            },
        )?;
        Ok(())
    })
    .unwrap();
    let owner = &table.owners()[0];
    let x = [-2.0, 0.0, 3.0];
    for component in 0..3 {
        let mut unit = [0.0; 3];
        unit[component] = 1.0;
        let column = eval_pure_call_directional(
            &table,
            owner.id(),
            &[real_value(&[3], &x), real_value(&[3], &unit)],
        )
        .unwrap();
        let row = eval_pure_call_reverse(
            &table,
            owner.id(),
            &[real_value(&[3], &x), real_value(&[3], &unit)],
        )
        .unwrap();
        assert_eq!(
            elements(&row[1]),
            elements(&column[1]),
            "a diagonal Jacobian: row {component} equals column {component}"
        );
    }
}

fn ordinal(upper: i64) -> StructuredIndexDomain {
    StructuredIndexDomain {
        binders: vec![StructuredIndexBinder {
            provenance: rumoca_core::IndexBinderProvenance::Generated,
            id: 0,
            display_name: "i".into(),
            lower: 1,
            upper,
            step: 1,
        }],
    }
}

/// `λᵀ(J v) = (Jᵀλ)ᵀ v` for the table's last owner, whose inputs and outputs
/// are all Real.
fn assert_dot_product_identity(
    table: &SolvePureCallTable,
    inputs: &[(&[u32], &[f64], &[f64])],
    outputs: &[(&[u32], &[f64])],
) {
    let owner = table.owners().last().expect("an owner");
    assert!(
        owner.reverse().is_some(),
        "every operation has a reverse rule"
    );
    let mut directional_arguments = Vec::new();
    for (shape, primal, tangent) in inputs {
        directional_arguments.push(real_value(shape, primal));
        directional_arguments.push(real_value(shape, tangent));
    }
    let directional =
        eval_pure_call_directional(table, owner.id(), &directional_arguments).unwrap();
    let forward: f64 = outputs
        .iter()
        .enumerate()
        .map(|(output, (_, cotangent))| dot(cotangent, &elements(&directional[2 * output + 1])))
        .sum();
    let mut reverse_arguments: Vec<_> = inputs
        .iter()
        .map(|(shape, primal, _)| real_value(shape, primal))
        .collect();
    reverse_arguments.extend(
        outputs
            .iter()
            .map(|(shape, cotangent)| real_value(shape, cotangent)),
    );
    let reverse = eval_pure_call_reverse(table, owner.id(), &reverse_arguments).unwrap();
    assert_eq!(reverse.len(), outputs.len() + inputs.len());
    for (output, value) in reverse.iter().take(outputs.len()).enumerate() {
        assert_eq!(
            elements(value),
            elements(&directional[2 * output]),
            "primal output {output}"
        );
    }
    let backward: f64 = inputs
        .iter()
        .enumerate()
        .map(|(input, (_, _, tangent))| dot(tangent, &elements(&reverse[outputs.len() + input])))
        .sum();
    let scale = forward.abs().max(backward.abs()).max(1.0);
    assert!(
        (forward - backward).abs() <= 1e-13 * scale,
        "λᵀ(J v) = {forward:e} but (Jᵀλ)ᵀ v = {backward:e}"
    );
}

/// `m[i] = s·sin(c[i]) + c[i]²` over `i ∈ 1..4`, and `Σ m⊙c`: the map gathers
/// one element of `c` per iteration, and `c` is also read after the map.
fn gathering_map_table() -> SolvePureCallTable {
    SolvePureCallTable::construct(profile(SolveRealFormat::Binary64), |table| {
        table.add_owner(
            identity(1000),
            vec![real_type(&[4]), real_type(&[])],
            vec![
                SolvePureCallOutput::result(real_type(&[4])),
                SolvePureCallOutput::result(real_type(&[])),
            ],
            span(1000),
            |builder, inputs, outputs| {
                let c = builder.load(inputs[0], span(1001))?;
                let s = builder.load(inputs[1], span(1002))?;
                let m = builder.map(
                    ordinal(4),
                    &[c, s],
                    real_type(&[]),
                    span(1003),
                    |builder, captures, binders, output| {
                        let c = builder.load(captures[0], span(1004))?;
                        let s = builder.load(captures[1], span(1005))?;
                        let i = builder.load(binders[0], span(1006))?;
                        let ci = builder.project_element_dynamic(c, &[i], span(1007))?;
                        let sine = builder.unary(SolveUnaryOperator::Sin, ci, span(1008))?;
                        let scaled =
                            builder.binary(SolveBinaryOperator::Multiply, s, sine, span(1009))?;
                        let square =
                            builder.binary(SolveBinaryOperator::Multiply, ci, ci, span(1010))?;
                        let value =
                            builder.binary(SolveBinaryOperator::Add, scaled, square, span(1011))?;
                        builder.store(output, value, span(1012))
                    },
                )?;
                builder.store(outputs[0], m, span(1013))?;
                let product = builder.binary(SolveBinaryOperator::Multiply, m, c, span(1014))?;
                let total = builder.reduce(SolveReductionOperator::Sum, product, span(1015))?;
                builder.store(outputs[1], total, span(1016))
            },
        )?;
        Ok(())
    })
    .unwrap()
}

#[test]
fn reverse_owner_pulls_back_a_gathering_map() {
    let table = gathering_map_table();
    assert_dot_product_identity(
        &table,
        &[
            (&[4], &[0.3, -1.2, 2.0, 0.7], &[0.5, 0.1, -0.4, 0.9]),
            (&[], &[1.7], &[-0.8]),
        ],
        &[(&[4], &[1.1, -0.3, 0.6, 0.25]), (&[], &[0.75])],
    );
}

/// The gathering map's pullback costs O(1) per pass in the adjoint of `c`:
/// its fold transition updates the carried adjoint element in place, with no
/// zero aggregate (`Fill`) and no aggregate sum.
#[test]
fn a_gathering_map_pulls_back_in_place() {
    let table = gathering_map_table();
    let reverse = table.owners()[0].reverse().expect("a reverse form");
    let transitions: Vec<_> = reverse
        .body()
        .operations()
        .iter()
        .filter_map(|operation| match operation.operation() {
            SolveOperation::Fold { transition, .. } => Some(transition),
            _ => None,
        })
        .collect();
    assert_eq!(transitions.len(), 1, "one fold pulls the map back");
    let body = transitions[0].body();
    for operation in body.operations() {
        match operation.operation() {
            SolveOperation::Fill { .. } => panic!("a pass builds a zero aggregate"),
            SolveOperation::Binary { destination, .. } => assert!(
                body.register_types()[destination.index()]
                    .dimensions()
                    .is_empty(),
                "a pass adds whole aggregates"
            ),
            _ => {}
        }
    }
    assert!(
        body.operations()
            .iter()
            .any(|operation| matches!(operation.operation(), SolveOperation::UpdateElement { .. })),
        "the carried adjoint is updated element by element"
    );
}

/// `y[i, :] = c[i]·x` over `i ∈ 1..2`: an aggregate-bodied map, whose
/// iteration's cotangent is one row of `λ`.
#[test]
fn reverse_owner_pulls_back_a_map_with_an_aggregate_body() {
    let table = SolvePureCallTable::construct(profile(SolveRealFormat::Binary64), |table| {
        table.add_owner(
            identity(1020),
            vec![real_type(&[2]), real_type(&[3])],
            vec![SolvePureCallOutput::result(real_type(&[2, 3]))],
            span(1020),
            |builder, inputs, outputs| {
                let c = builder.load(inputs[0], span(1021))?;
                let x = builder.load(inputs[1], span(1022))?;
                let y = builder.map(
                    ordinal(2),
                    &[c, x],
                    real_type(&[3]),
                    span(1023),
                    |builder, captures, binders, output| {
                        let c = builder.load(captures[0], span(1024))?;
                        let x = builder.load(captures[1], span(1025))?;
                        let i = builder.load(binders[0], span(1026))?;
                        let ci = builder.project_element_dynamic(c, &[i], span(1027))?;
                        let row = builder.scale(x, ci, span(1028))?;
                        builder.store(output, row, span(1029))
                    },
                )?;
                builder.store(outputs[0], y, span(1030))
            },
        )?;
        Ok(())
    })
    .unwrap();
    assert_dot_product_identity(
        &table,
        &[
            (&[2], &[0.4, -1.5], &[0.2, 0.7]),
            (&[3], &[1.0, 2.5, -0.5], &[-0.3, 0.6, 0.15]),
        ],
        &[(&[2, 3], &[0.9, -0.2, 0.4, 1.3, 0.05, -0.7])],
    );
}

#[test]
fn a_fold_whose_pullback_needs_its_carry_has_no_reverse_form() {
    let table = SolvePureCallTable::construct(profile(SolveRealFormat::Binary64), |table| {
        table.add_owner(
            identity(990),
            vec![real_type(&[])],
            vec![SolvePureCallOutput::result(real_type(&[]))],
            span(990),
            |builder, inputs, outputs| {
                let x = builder.load(inputs[0], span(991))?;
                let total = builder.fold(
                    ordinal(3),
                    &[x],
                    &[x],
                    span(992),
                    |builder, carried, captures, _binders, outputs| {
                        let acc = builder.load(carried[0], span(993))?;
                        let x = builder.load(captures[0], span(994))?;
                        let product =
                            builder.binary(SolveBinaryOperator::Multiply, acc, x, span(995))?;
                        builder.store(outputs[0], product, span(996))
                    },
                )?;
                builder.store(outputs[0], total[0], span(997))
            },
        )?;
        Ok(())
    })
    .unwrap();
    let owner = &table.owners()[0];
    assert!(owner.directional().is_some());
    assert!(
        owner.reverse().is_none(),
        "the capture's adjoint is acc·λ, which needs the carry no pass keeps"
    );
}

fn integer<'program>(
    builder: &mut TypedProgramBuilder<'program>,
    value: i64,
    at: usize,
) -> ProgramRegister<'program> {
    let value = SolveValue::integer(profile(SolveRealFormat::Binary64), value).unwrap();
    builder.constant(value, span(at)).unwrap()
}

/// The 1b-ii tensor rules, as the wing's kernels use them: a row view of
/// `M`, `c = a × M[1,:]`, `y = c·s` and `q = s / a` (broadcasts), the rows
/// `[y; q]`, the scalars `[s, a[1]]`, and `M` with `M[2,3] = s²` and then row
/// 2 replaced by `q`.
#[test]
fn reverse_owner_pulls_back_the_kernel_tensor_rules() {
    let table = SolvePureCallTable::construct(profile(SolveRealFormat::Binary64), |table| {
        table.add_owner(
            identity(1040),
            vec![real_type(&[2, 3]), real_type(&[3]), real_type(&[])],
            vec![
                SolvePureCallOutput::result(real_type(&[2, 3])),
                SolvePureCallOutput::result(real_type(&[2])),
                SolvePureCallOutput::result(real_type(&[2, 3])),
            ],
            span(1040),
            |builder, inputs, outputs| {
                let m = builder.load(inputs[0], span(1041))?;
                let a = builder.load(inputs[1], span(1042))?;
                let s = builder.load(inputs[2], span(1043))?;
                let one = integer(builder, 1, 1044);
                let two = integer(builder, 2, 1045);
                let three = integer(builder, 3, 1046);
                let full = ProgramTensorViewAxis::Span {
                    origin: 0,
                    extent: 3,
                };
                let first_row = builder.project_view(
                    m,
                    &[ProgramTensorViewAxis::Index(one), full],
                    span(1047),
                )?;
                let c = builder.cross(a, first_row, span(1048))?;
                let y = builder.broadcast_binary(
                    SolveBinaryOperator::Multiply,
                    c,
                    s,
                    false,
                    span(1049),
                )?;
                let q = builder.broadcast_binary(
                    SolveBinaryOperator::Divide,
                    a,
                    s,
                    true,
                    span(1050),
                )?;
                let rows = builder.construct_aggregate(&[y, q], vec![2, 3], span(1051))?;
                builder.store(outputs[0], rows, span(1052))?;
                let a1 = builder.project_element(a, vec![0], span(1053))?;
                let pair = builder.construct_aggregate(&[s, a1], vec![2], span(1054))?;
                builder.store(outputs[1], pair, span(1055))?;
                let square = builder.binary(SolveBinaryOperator::Multiply, s, s, span(1056))?;
                let updated = builder.update_element(m, square, &[two, three], span(1057))?;
                let replaced = builder.update_view(
                    updated,
                    q,
                    &[ProgramTensorViewAxis::Index(two), full],
                    span(1058),
                )?;
                builder.store(outputs[2], replaced, span(1059))
            },
        )?;
        Ok(())
    })
    .unwrap();
    assert_dot_product_identity(
        &table,
        &[
            (
                &[2, 3],
                &[0.5, -1.0, 2.0, 1.5, 0.25, -0.75],
                &[0.1, 0.3, -0.2, 0.4, -0.6, 0.05],
            ),
            (&[3], &[1.2, -0.4, 0.9], &[-0.5, 0.25, 0.7]),
            (&[], &[1.3], &[0.6]),
        ],
        &[
            (&[2, 3], &[0.3, -0.7, 1.1, 0.2, 0.45, -0.9]),
            (&[2], &[-1.2, 0.8]),
            (&[2, 3], &[0.15, 0.6, -0.35, 1.4, -0.25, 0.5]),
        ],
    );
}

/// Windows with a runtime start, as the LU wing's tiles use them: `w =
/// v[k:k+2]` with `k = 2`, the output `w·s`, and `v` with `v[j:j+2]`
/// replaced by `w·s` at `j = 4`, so the two windows overlap at `v[4]`.
#[test]
fn reverse_owner_pulls_back_windows_with_a_runtime_start() {
    let table = SolvePureCallTable::construct(profile(SolveRealFormat::Binary64), |table| {
        table.add_owner(
            identity(1070),
            vec![real_type(&[6]), real_type(&[])],
            vec![
                SolvePureCallOutput::result(real_type(&[3])),
                SolvePureCallOutput::result(real_type(&[6])),
            ],
            span(1070),
            |builder, inputs, outputs| {
                let v = builder.load(inputs[0], span(1071))?;
                let s = builder.load(inputs[1], span(1072))?;
                let k = integer(builder, 2, 1073);
                let j = integer(builder, 4, 1074);
                let w = builder.project_view(
                    v,
                    &[ProgramTensorViewAxis::Window {
                        start: k,
                        extent: 3,
                    }],
                    span(1075),
                )?;
                let scaled = builder.broadcast_binary(
                    SolveBinaryOperator::Multiply,
                    w,
                    s,
                    false,
                    span(1076),
                )?;
                builder.store(outputs[0], scaled, span(1077))?;
                let replaced = builder.update_view(
                    v,
                    scaled,
                    &[ProgramTensorViewAxis::Window {
                        start: j,
                        extent: 3,
                    }],
                    span(1078),
                )?;
                builder.store(outputs[1], replaced, span(1079))
            },
        )?;
        Ok(())
    })
    .unwrap();
    assert_dot_product_identity(
        &table,
        &[
            (
                &[6],
                &[0.5, -1.0, 2.0, 1.5, 0.25, -0.75],
                &[0.1, 0.3, -0.2, 0.4, -0.6, 0.05],
            ),
            (&[], &[1.3], &[0.6]),
        ],
        &[
            (&[3], &[-1.2, 0.8, 0.35]),
            (&[6], &[0.15, 0.6, -0.35, 1.4, -0.25, 0.5]),
        ],
    );
}

/// `f(x, a) = (select(x > 100, x, exp x), select(x > 100, a·x, exp(a·x)))`.
fn overflowing_select_table() -> SolvePureCallTable {
    SolvePureCallTable::construct(profile(SolveRealFormat::Binary64), |table| {
        table.add_owner(
            identity(1060),
            vec![real_type(&[]), real_type(&[3])],
            vec![
                SolvePureCallOutput::result(real_type(&[])),
                SolvePureCallOutput::result(real_type(&[3])),
            ],
            span(1060),
            |builder, inputs, outputs| {
                let x = builder.load(inputs[0], span(1061))?;
                let a = builder.load(inputs[1], span(1062))?;
                let bound = builder.constant(
                    SolveValue::real(profile(SolveRealFormat::Binary64), 100.0),
                    span(1063),
                )?;
                let large = builder.compare(SolveCompareOperator::Greater, x, bound, span(1064))?;
                let grown = builder.unary(SolveUnaryOperator::Exp, x, span(1065))?;
                let scalar = builder.select(large, x, grown, span(1066))?;
                builder.store(outputs[0], scalar, span(1067))?;
                let scaled = builder.broadcast_binary(
                    SolveBinaryOperator::Multiply,
                    a,
                    x,
                    false,
                    span(1068),
                )?;
                let grown = builder.unary(SolveUnaryOperator::Exp, scaled, span(1069))?;
                let vector = builder.select(large, scaled, grown, span(1070))?;
                builder.store(outputs[1], vector, span(1071))
            },
        )?;
        Ok(())
    })
    .unwrap()
}

/// At `x = 1000` the untaken `exp` overflows, and its partial is the
/// infinite primal. Its zero adjoint must pass back zero, as the directional
/// form's tangent does, not `0 · ∞ = NaN`: the gradient is the taken
/// branch's, `dx = 1 + Σ λᵢ aᵢ`, `da = λ x`. Where `exp` is taken the identity
/// holds.
#[test]
fn an_untaken_select_operand_passes_back_zero_not_nan() {
    let table = overflowing_select_table();
    let owner = &table.owners()[0];
    let (a, lambda) = ([1.0, -2.0, 0.5], [0.4, -0.3, 0.8]);
    let reverse = eval_pure_call_reverse(
        &table,
        owner.id(),
        &[
            real_value(&[], &[1000.0]),
            real_value(&[3], &a),
            real_value(&[], &[1.0]),
            real_value(&[3], &lambda),
        ],
    )
    .unwrap();
    let dx = elements(&reverse[2])[0];
    let expected = 1.0 + dot(&lambda, &a);
    assert!(
        (dx - expected).abs() <= 1e-15 * expected,
        "dx = {dx:e}, expected {expected:e}"
    );
    let da = elements(&reverse[3]);
    for (actual, weight) in da.iter().zip(lambda) {
        assert!((actual - weight * 1000.0).abs() <= 1e-12, "da = {da:?}");
    }
    assert_dot_product_identity(
        &table,
        &[(&[], &[0.5], &[0.3]), (&[3], &a, &[-0.4, 0.2, 0.9])],
        &[(&[], &[1.0]), (&[3], &lambda)],
    );
}

/// `leaf(x) = x² + sin x`; `child(x, v) = (exp(x)·v, leaf(x) + v₁v₂)`; and
/// `parent(c, v) = (child(c₁, v)₀, [child(cᵢ, v)₁ for i in 1..4])`: a call
/// that calls, and calls inside a map.
fn calling_table() -> SolvePureCallTable {
    SolvePureCallTable::construct(profile(SolveRealFormat::Binary64), |table| {
        let leaf = table.add_owner(
            identity(1080),
            vec![real_type(&[])],
            vec![SolvePureCallOutput::result(real_type(&[]))],
            span(1080),
            |builder, inputs, outputs| {
                let x = builder.load(inputs[0], span(1081))?;
                let square = builder.binary(SolveBinaryOperator::Multiply, x, x, span(1082))?;
                let sine = builder.unary(SolveUnaryOperator::Sin, x, span(1083))?;
                let value = builder.binary(SolveBinaryOperator::Add, square, sine, span(1084))?;
                builder.store(outputs[0], value, span(1085))
            },
        )?;
        let child = table.add_owner(
            identity(1086),
            vec![real_type(&[]), real_type(&[3])],
            vec![
                SolvePureCallOutput::result(real_type(&[3])),
                SolvePureCallOutput::result(real_type(&[])),
            ],
            span(1086),
            |builder, inputs, outputs| {
                let x = builder.load(inputs[0], span(1087))?;
                let v = builder.load(inputs[1], span(1088))?;
                let grown = builder.unary(SolveUnaryOperator::Exp, x, span(1089))?;
                let scaled = builder.broadcast_binary(
                    SolveBinaryOperator::Multiply,
                    v,
                    grown,
                    false,
                    span(1090),
                )?;
                builder.store(outputs[0], scaled, span(1091))?;
                let leafed = builder.call(leaf, &[x], span(1092))?;
                let first = builder.project_element(v, vec![0], span(1093))?;
                let second = builder.project_element(v, vec![1], span(1094))?;
                let product =
                    builder.binary(SolveBinaryOperator::Multiply, first, second, span(1095))?;
                let value =
                    builder.binary(SolveBinaryOperator::Add, leafed[0], product, span(1096))?;
                builder.store(outputs[1], value, span(1097))
            },
        )?;
        table.add_owner(
            identity(1098),
            vec![real_type(&[4]), real_type(&[3])],
            vec![
                SolvePureCallOutput::result(real_type(&[3])),
                SolvePureCallOutput::result(real_type(&[4])),
            ],
            span(1098),
            |builder, inputs, outputs| {
                let c = builder.load(inputs[0], span(1099))?;
                let v = builder.load(inputs[1], span(1100))?;
                let c1 = builder.project_element(c, vec![0], span(1101))?;
                let direct = builder.call(child, &[c1, v], span(1102))?;
                builder.store(outputs[0], direct[0], span(1103))?;
                let m = builder.map(
                    ordinal(4),
                    &[c, v],
                    real_type(&[]),
                    span(1104),
                    |builder, captures, binders, output| {
                        let c = builder.load(captures[0], span(1105))?;
                        let v = builder.load(captures[1], span(1106))?;
                        let i = builder.load(binders[0], span(1107))?;
                        let ci = builder.project_element_dynamic(c, &[i], span(1108))?;
                        let values = builder.call(child, &[ci, v], span(1109))?;
                        builder.store(output, values[1], span(1110))
                    },
                )?;
                builder.store(outputs[1], m, span(1111))
            },
        )?;
        Ok(())
    })
    .unwrap()
}

#[test]
fn reverse_owner_inlines_calls_and_calls_in_a_map() {
    let table = calling_table();
    assert!(
        table.owners().iter().all(|owner| owner.reverse().is_some()),
        "every owner has a reverse form"
    );
    let reverse = table.owners()[2].reverse().unwrap();
    assert!(
        !reverse
            .body()
            .operations()
            .iter()
            .any(|operation| matches!(operation.operation(), SolveOperation::Call { .. })),
        "the callees are inlined"
    );
    assert_dot_product_identity(
        &table,
        &[
            (&[4], &[0.3, -0.8, 1.1, 0.45], &[0.2, -0.5, 0.35, 0.9]),
            (&[3], &[1.2, -0.4, 0.7], &[-0.6, 0.15, 0.4]),
        ],
        &[(&[3], &[0.5, -1.1, 0.25]), (&[4], &[0.8, -0.3, 0.6, -0.45])],
    );
}

/// `f(c, s) = (Σᵢ s·sin cᵢ + cᵢ², M)` over a fold whose carries are the
/// running sum and a matrix `M` it fills row by row, `M[i, :] = (s cᵢ, cᵢ²)`.
/// No pass needs a carried value, so nothing is taped.
fn accumulating_fold_table() -> SolvePureCallTable {
    SolvePureCallTable::construct(profile(SolveRealFormat::Binary64), |table| {
        table.add_owner(
            identity(1120),
            vec![real_type(&[4]), real_type(&[])],
            vec![
                SolvePureCallOutput::result(real_type(&[])),
                SolvePureCallOutput::result(real_type(&[4, 2])),
            ],
            span(1120),
            |builder, inputs, outputs| {
                let c = builder.load(inputs[0], span(1121))?;
                let s = builder.load(inputs[1], span(1122))?;
                let zero = builder.constant(
                    SolveValue::real(profile(SolveRealFormat::Binary64), 0.0),
                    span(1123),
                )?;
                let rows = builder.fill(zero, vec![4, 2], span(1124))?;
                let totals = builder.fold(
                    ordinal(4),
                    &[zero, rows],
                    &[c, s],
                    span(1125),
                    |builder, carried, captures, binders, outputs| {
                        let sum = builder.load(carried[0], span(1126))?;
                        let rows = builder.load(carried[1], span(1127))?;
                        let c = builder.load(captures[0], span(1128))?;
                        let s = builder.load(captures[1], span(1129))?;
                        let i = builder.load(binders[0], span(1130))?;
                        let ci = builder.project_element_dynamic(c, &[i], span(1131))?;
                        let sine = builder.unary(SolveUnaryOperator::Sin, ci, span(1132))?;
                        let scaled =
                            builder.binary(SolveBinaryOperator::Multiply, s, sine, span(1133))?;
                        let square =
                            builder.binary(SolveBinaryOperator::Multiply, ci, ci, span(1134))?;
                        let term =
                            builder.binary(SolveBinaryOperator::Add, scaled, square, span(1135))?;
                        let next =
                            builder.binary(SolveBinaryOperator::Add, sum, term, span(1136))?;
                        builder.store(outputs[0], next, span(1137))?;
                        let first =
                            builder.binary(SolveBinaryOperator::Multiply, s, ci, span(1138))?;
                        let row =
                            builder.construct_aggregate(&[first, square], vec![2], span(1139))?;
                        let full = ProgramTensorViewAxis::Span {
                            origin: 0,
                            extent: 2,
                        };
                        let updated = builder.update_view(
                            rows,
                            row,
                            &[ProgramTensorViewAxis::Index(i), full],
                            span(1140),
                        )?;
                        builder.store(outputs[1], updated, span(1141))
                    },
                )?;
                builder.store(outputs[0], totals[0], span(1142))?;
                builder.store(outputs[1], totals[1], span(1143))
            },
        )?;
        Ok(())
    })
    .unwrap()
}

#[test]
fn reverse_owner_pulls_back_a_fold_without_a_tape() {
    let table = accumulating_fold_table();
    assert_dot_product_identity(
        &table,
        &[
            (&[4], &[0.3, -0.8, 1.1, 0.45], &[0.2, -0.5, 0.35, 0.9]),
            (&[], &[1.7], &[-0.6]),
        ],
        &[
            (&[], &[0.8]),
            (&[4, 2], &[0.5, -1.1, 0.25, 0.7, -0.3, 0.4, 1.2, -0.9]),
        ],
    );
}

/// `Σ_{i ≤ t} cᵢ·x` over `i` in 1..4 with an early exit once `i > t`: three
/// passes at `t = 3.5`, none at `t = 0.5`.
fn early_exit_table() -> SolvePureCallTable {
    SolvePureCallTable::construct(profile(SolveRealFormat::Binary64), |table| {
        table.add_owner(
            identity(1150),
            vec![real_type(&[4]), real_type(&[]), real_type(&[])],
            vec![SolvePureCallOutput::result(real_type(&[]))],
            span(1150),
            |builder, inputs, outputs| {
                let c = builder.load(inputs[0], span(1151))?;
                let x = builder.load(inputs[1], span(1152))?;
                let t = builder.load(inputs[2], span(1153))?;
                let zero = builder.constant(
                    SolveValue::real(profile(SolveRealFormat::Binary64), 0.0),
                    span(1154),
                )?;
                let total = builder.fold_while(
                    ordinal(4),
                    &[zero],
                    &[c, x, t],
                    span(1155),
                    |builder, _carried, captures, binders, outputs| {
                        let t = builder.load(captures[2], span(1156))?;
                        let i = builder.load(binders[0], span(1157))?;
                        let i = builder.convert(
                            SolveConversionOperator::IntegerToReal,
                            i,
                            span(1158),
                        )?;
                        let running =
                            builder.compare(SolveCompareOperator::LessEqual, i, t, span(1159))?;
                        builder.store(outputs[0], running, span(1160))
                    },
                    |builder, carried, captures, binders, outputs| {
                        let sum = builder.load(carried[0], span(1161))?;
                        let c = builder.load(captures[0], span(1162))?;
                        let x = builder.load(captures[1], span(1163))?;
                        let i = builder.load(binders[0], span(1164))?;
                        let ci = builder.project_element_dynamic(c, &[i], span(1165))?;
                        let term =
                            builder.binary(SolveBinaryOperator::Multiply, ci, x, span(1166))?;
                        let next =
                            builder.binary(SolveBinaryOperator::Add, sum, term, span(1167))?;
                        builder.store(outputs[0], next, span(1168))
                    },
                )?;
                builder.store(outputs[0], total[0], span(1169))
            },
        )?;
        Ok(())
    })
    .unwrap()
}

#[test]
fn reverse_owner_pulls_back_only_the_passes_an_early_exit_ran() {
    let table = early_exit_table();
    let owner = &table.owners()[0];
    let c = [0.3, -0.8, 1.1, 0.45];
    for (t, passes) in [(3.5, 3), (0.5, 0), (9.0, 4)] {
        let reverse = eval_pure_call_reverse(
            &table,
            owner.id(),
            &[
                real_value(&[4], &c),
                real_value(&[], &[2.0]),
                real_value(&[], &[t]),
                real_value(&[], &[1.0]),
            ],
        )
        .unwrap();
        let expected_c: Vec<f64> = (0..4).map(|i| if i < passes { 2.0 } else { 0.0 }).collect();
        assert_eq!(elements(&reverse[1]), expected_c, "dc at t = {t}");
        assert_eq!(
            elements(&reverse[2]),
            [c[..passes].iter().sum::<f64>()],
            "dx at t = {t}"
        );
        assert_eq!(elements(&reverse[3]), [0.0], "dt at t = {t}");
    }
    assert_dot_product_identity(
        &table,
        &[
            (&[4], &c, &[0.2, -0.5, 0.35, 0.9]),
            (&[], &[2.0], &[-0.6]),
            (&[], &[2.5], &[0.4]),
        ],
        &[(&[], &[0.8])],
    );
}

/// `c ← c·(1 + i/10) + xᵢ` over `i` in 1..4 from `c = 0`: the factor
/// depends on the pass only, so `∂c/∂xᵢ = Π_{q > i} (1 + q/10)`, which
/// depends on the order the passes pull back in.
#[test]
fn a_fold_pulls_its_passes_back_in_reverse_order() {
    let table = SolvePureCallTable::construct(profile(SolveRealFormat::Binary64), |table| {
        table.add_owner(
            identity(1170),
            vec![real_type(&[4])],
            vec![SolvePureCallOutput::result(real_type(&[]))],
            span(1170),
            |builder, inputs, outputs| {
                let x = builder.load(inputs[0], span(1171))?;
                let zero = builder.constant(
                    SolveValue::real(profile(SolveRealFormat::Binary64), 0.0),
                    span(1172),
                )?;
                let total = builder.fold(
                    ordinal(4),
                    &[zero],
                    &[x],
                    span(1173),
                    |builder, carried, captures, binders, outputs| {
                        let c = builder.load(carried[0], span(1174))?;
                        let x = builder.load(captures[0], span(1175))?;
                        let i = builder.load(binders[0], span(1176))?;
                        let xi = builder.project_element_dynamic(x, &[i], span(1177))?;
                        let i = builder.convert(
                            SolveConversionOperator::IntegerToReal,
                            i,
                            span(1178),
                        )?;
                        let real =
                            |value| SolveValue::real(profile(SolveRealFormat::Binary64), value);
                        let tenth = builder.constant(real(0.1), span(1179))?;
                        let one = builder.constant(real(1.0), span(1180))?;
                        let step =
                            builder.binary(SolveBinaryOperator::Multiply, i, tenth, span(1181))?;
                        let factor =
                            builder.binary(SolveBinaryOperator::Add, one, step, span(1182))?;
                        let scaled =
                            builder.binary(SolveBinaryOperator::Multiply, c, factor, span(1183))?;
                        let next =
                            builder.binary(SolveBinaryOperator::Add, scaled, xi, span(1184))?;
                        builder.store(outputs[0], next, span(1185))
                    },
                )?;
                builder.store(outputs[0], total[0], span(1186))
            },
        )?;
        Ok(())
    })
    .unwrap();
    let owner = &table.owners()[0];
    let reverse = eval_pure_call_reverse(
        &table,
        owner.id(),
        &[
            real_value(&[4], &[1.0, 2.0, 3.0, 4.0]),
            real_value(&[], &[1.0]),
        ],
    )
    .unwrap();
    let factor = |q: f64| 1.0 + q * 0.1;
    let expected = [
        factor(2.0) * factor(3.0) * factor(4.0),
        factor(3.0) * factor(4.0),
        factor(4.0),
        1.0,
    ];
    for (actual, expected) in elements(&reverse[1]).iter().zip(expected) {
        assert!(
            (actual - expected).abs() <= 1e-15,
            "dx = {actual}, expected {expected}"
        );
    }
    assert_dot_product_identity(
        &table,
        &[(&[4], &[1.0, 2.0, 3.0, 4.0], &[0.2, -0.5, 0.35, 0.9])],
        &[(&[], &[0.8])],
    );
}

/// `while acc < x: acc += 1` over at most four passes: the early exit reads
/// the carry, which no reverse pass has, so there is no reverse form; the
/// table still constructs.
#[test]
fn a_fold_whose_exit_reads_its_carry_has_no_reverse_form() {
    let table = SolvePureCallTable::construct(profile(SolveRealFormat::Binary64), |table| {
        table.add_owner(
            identity(1190),
            vec![real_type(&[])],
            vec![SolvePureCallOutput::result(real_type(&[]))],
            span(1190),
            |builder, inputs, outputs| {
                let x = builder.load(inputs[0], span(1191))?;
                let zero = builder.constant(
                    SolveValue::real(profile(SolveRealFormat::Binary64), 0.0),
                    span(1192),
                )?;
                let total = builder.fold_while(
                    ordinal(4),
                    &[zero],
                    &[x],
                    span(1193),
                    |builder, carried, captures, _binders, outputs| {
                        let acc = builder.load(carried[0], span(1194))?;
                        let x = builder.load(captures[0], span(1195))?;
                        let below =
                            builder.compare(SolveCompareOperator::Less, acc, x, span(1196))?;
                        builder.store(outputs[0], below, span(1197))
                    },
                    |builder, carried, _captures, _binders, outputs| {
                        let acc = builder.load(carried[0], span(1198))?;
                        let one = builder.constant(
                            SolveValue::real(profile(SolveRealFormat::Binary64), 1.0),
                            span(1199),
                        )?;
                        let next =
                            builder.binary(SolveBinaryOperator::Add, acc, one, span(1200))?;
                        builder.store(outputs[0], next, span(1201))
                    },
                )?;
                builder.store(outputs[0], total[0], span(1202))
            },
        )?;
        Ok(())
    })
    .unwrap();
    let owner = &table.owners()[0];
    assert!(owner.directional().is_some());
    assert!(owner.reverse().is_none(), "the exit test needs the carry");
}

/// `f(x, v) = if x > 0 then (x·v, sin x) else (eˣ·v, cos x)`.
fn branching_table() -> SolvePureCallTable {
    SolvePureCallTable::construct(profile(SolveRealFormat::Binary64), |table| {
        table.add_owner(
            identity(1210),
            vec![real_type(&[]), real_type(&[3])],
            vec![
                SolvePureCallOutput::result(real_type(&[3])),
                SolvePureCallOutput::result(real_type(&[])),
            ],
            span(1210),
            |builder, inputs, outputs| {
                let x = builder.load(inputs[0], span(1211))?;
                let v = builder.load(inputs[1], span(1212))?;
                let zero = builder.constant(
                    SolveValue::real(profile(SolveRealFormat::Binary64), 0.0),
                    span(1213),
                )?;
                let positive =
                    builder.compare(SolveCompareOperator::Greater, x, zero, span(1214))?;
                let results = builder.conditional(
                    positive,
                    &[x, v],
                    vec![real_type(&[3]), real_type(&[])],
                    span(1215),
                    |arm, inputs, outputs| {
                        let x = arm.load(inputs[0], span(1216))?;
                        let v = arm.load(inputs[1], span(1217))?;
                        let scaled = arm.scale(v, x, span(1218))?;
                        arm.store(outputs[0], scaled, span(1219))?;
                        let sine = arm.unary(SolveUnaryOperator::Sin, x, span(1220))?;
                        arm.store(outputs[1], sine, span(1221))
                    },
                    |arm, inputs, outputs| {
                        let x = arm.load(inputs[0], span(1222))?;
                        let v = arm.load(inputs[1], span(1223))?;
                        let grown = arm.unary(SolveUnaryOperator::Exp, x, span(1224))?;
                        let scaled = arm.scale(v, grown, span(1225))?;
                        arm.store(outputs[0], scaled, span(1226))?;
                        let cosine = arm.unary(SolveUnaryOperator::Cos, x, span(1227))?;
                        arm.store(outputs[1], cosine, span(1228))
                    },
                )?;
                builder.store(outputs[0], results[0], span(1229))?;
                builder.store(outputs[1], results[1], span(1230))
            },
        )?;
        Ok(())
    })
    .unwrap()
}

#[test]
fn reverse_owner_pulls_back_the_taken_arm() {
    let table = branching_table();
    for x in [0.7, -0.4] {
        assert_dot_product_identity(
            &table,
            &[
                (&[], &[x], &[0.3]),
                (&[3], &[1.2, -0.4, 0.9], &[-0.5, 0.25, 0.7]),
            ],
            &[(&[3], &[0.5, -1.1, 0.25]), (&[], &[0.8])],
        );
    }
}

/// A fold over `i` in 1..4 whose conditional updates the carry:
/// `m[i] = if i ≤ 2 then s·cᵢ else cᵢ²`. The arms capture the carry, which no
/// reverse pass has, and only update it.
#[test]
fn a_conditional_in_a_fold_updates_its_carry_without_a_tape() {
    let table = SolvePureCallTable::construct(profile(SolveRealFormat::Binary64), |table| {
        table.add_owner(
            identity(1240),
            vec![real_type(&[4]), real_type(&[])],
            vec![SolvePureCallOutput::result(real_type(&[4]))],
            span(1240),
            |builder, inputs, outputs| {
                let c = builder.load(inputs[0], span(1241))?;
                let s = builder.load(inputs[1], span(1242))?;
                let zero = builder.constant(
                    SolveValue::real(profile(SolveRealFormat::Binary64), 0.0),
                    span(1243),
                )?;
                let start = builder.fill(zero, vec![4], span(1244))?;
                let filled = builder.fold(
                    ordinal(4),
                    &[start],
                    &[c, s],
                    span(1245),
                    |builder, carried, captures, binders, outputs| {
                        let m = builder.load(carried[0], span(1246))?;
                        let c = builder.load(captures[0], span(1247))?;
                        let s = builder.load(captures[1], span(1248))?;
                        let i = builder.load(binders[0], span(1249))?;
                        let two = integer(builder, 2, 1250);
                        let early =
                            builder.compare(SolveCompareOperator::LessEqual, i, two, span(1251))?;
                        let updated = builder.conditional(
                            early,
                            &[m, c, s, i],
                            vec![real_type(&[4])],
                            span(1252),
                            |arm, inputs, outputs| update_at_binder(arm, inputs, outputs[0], true),
                            |arm, inputs, outputs| update_at_binder(arm, inputs, outputs[0], false),
                        )?;
                        builder.store(outputs[0], updated[0], span(1268))
                    },
                )?;
                builder.store(outputs[0], filled[0], span(1269))
            },
        )?;
        Ok(())
    })
    .unwrap();
    assert_dot_product_identity(
        &table,
        &[
            (&[4], &[0.3, -0.8, 1.1, 0.45], &[0.2, -0.5, 0.35, 0.9]),
            (&[], &[1.7], &[-0.6]),
        ],
        &[(&[4], &[0.5, -1.1, 0.25, 0.7])],
    );
}

/// `acc ← if acc > 1 then acc + x else 2·acc + x`: the branch reads the
/// carry, which no reverse pass has, so there is no reverse form.
#[test]
fn a_branch_on_a_carry_has_no_reverse_form() {
    let real = |value| SolveValue::real(profile(SolveRealFormat::Binary64), value);
    let table = SolvePureCallTable::construct(profile(SolveRealFormat::Binary64), |table| {
        table.add_owner(
            identity(1270),
            vec![real_type(&[])],
            vec![SolvePureCallOutput::result(real_type(&[]))],
            span(1270),
            |builder, inputs, outputs| {
                let x = builder.load(inputs[0], span(1271))?;
                let zero = builder.constant(real(0.0), span(1272))?;
                let total = builder.fold(
                    ordinal(3),
                    &[zero],
                    &[x],
                    span(1273),
                    |builder, carried, captures, _binders, outputs| {
                        let acc = builder.load(carried[0], span(1274))?;
                        let x = builder.load(captures[0], span(1275))?;
                        let one = builder.constant(real(1.0), span(1276))?;
                        let large =
                            builder.compare(SolveCompareOperator::Greater, acc, one, span(1277))?;
                        let next = builder.conditional(
                            large,
                            &[acc, x],
                            vec![real_type(&[])],
                            span(1278),
                            |arm, inputs, outputs| add_to_carry(arm, inputs, outputs[0], false),
                            |arm, inputs, outputs| add_to_carry(arm, inputs, outputs[0], true),
                        )?;
                        builder.store(outputs[0], next[0], span(1288))
                    },
                )?;
                builder.store(outputs[0], total[0], span(1289))
            },
        )?;
        Ok(())
    })
    .unwrap();
    assert!(table.owners()[0].directional().is_some());
    assert!(
        table.owners()[0].reverse().is_none(),
        "the branch needs the carry"
    );
}

/// An arm over `[m, c, s, i]`: `m` with `m[i] = s·cᵢ`, or `cᵢ²` when not
/// `scaled`.
fn update_at_binder<'region>(
    arm: &mut TypedProgramBuilder<'region>,
    inputs: &[ProgramSlot<'region>],
    output: ProgramSlot<'region>,
    scaled: bool,
) -> Result<(), SolveProgramConstructionError> {
    let m = arm.load(inputs[0], span(1253))?;
    let c = arm.load(inputs[1], span(1254))?;
    let i = arm.load(inputs[3], span(1255))?;
    let ci = arm.project_element_dynamic(c, &[i], span(1256))?;
    let factor = if scaled {
        arm.load(inputs[2], span(1257))?
    } else {
        ci
    };
    let value = arm.binary(SolveBinaryOperator::Multiply, factor, ci, span(1258))?;
    let updated = arm.update_element(m, value, &[i], span(1259))?;
    arm.store(output, updated, span(1260))
}

/// An arm over `[acc, x]`: `acc + x`, or `2·acc + x` when `doubled`.
fn add_to_carry<'region>(
    arm: &mut TypedProgramBuilder<'region>,
    inputs: &[ProgramSlot<'region>],
    output: ProgramSlot<'region>,
    doubled: bool,
) -> Result<(), SolveProgramConstructionError> {
    let acc = arm.load(inputs[0], span(1279))?;
    let x = arm.load(inputs[1], span(1280))?;
    let base = if doubled {
        arm.binary(SolveBinaryOperator::Add, acc, acc, span(1281))?
    } else {
        acc
    };
    let sum = arm.binary(SolveBinaryOperator::Add, base, x, span(1282))?;
    arm.store(output, sum, span(1283))
}

fn stepped(lower: i64, upper: i64, step: i64) -> StructuredIndexDomain {
    StructuredIndexDomain {
        binders: vec![StructuredIndexBinder {
            provenance: rumoca_core::IndexBinderProvenance::Generated,
            id: 0,
            display_name: "i".into(),
            lower,
            upper,
            step,
        }],
    }
}

/// `c ← c·(1 + i/10) + x[i]` over `domain`, from `c = 0`, for `x` of `size`:
/// each pass's binder value, not its ordinal, must reach the pullback.
fn order_table(domain: StructuredIndexDomain, size: u32) -> SolvePureCallTable {
    SolvePureCallTable::construct(profile(SolveRealFormat::Binary64), |table| {
        table.add_owner(
            identity(9170),
            vec![real_type(&[size])],
            vec![SolvePureCallOutput::result(real_type(&[]))],
            span(9170),
            |builder, inputs, outputs| {
                let x = builder.load(inputs[0], span(9171))?;
                let zero = builder.constant(
                    SolveValue::real(profile(SolveRealFormat::Binary64), 0.0),
                    span(9172),
                )?;
                let total = builder.fold(
                    domain.clone(),
                    &[zero],
                    &[x],
                    span(9173),
                    |builder, carried, captures, binders, outputs| {
                        let c = builder.load(carried[0], span(9174))?;
                        let x = builder.load(captures[0], span(9175))?;
                        let i = builder.load(binders[0], span(9176))?;
                        let xi = builder.project_element_dynamic(x, &[i], span(9177))?;
                        let i = builder.convert(
                            SolveConversionOperator::IntegerToReal,
                            i,
                            span(9178),
                        )?;
                        let real =
                            |value| SolveValue::real(profile(SolveRealFormat::Binary64), value);
                        let tenth = builder.constant(real(0.1), span(9179))?;
                        let one = builder.constant(real(1.0), span(9180))?;
                        let step =
                            builder.binary(SolveBinaryOperator::Multiply, i, tenth, span(9181))?;
                        let factor =
                            builder.binary(SolveBinaryOperator::Add, one, step, span(9182))?;
                        let scaled =
                            builder.binary(SolveBinaryOperator::Multiply, c, factor, span(9183))?;
                        let next =
                            builder.binary(SolveBinaryOperator::Add, scaled, xi, span(9184))?;
                        builder.store(outputs[0], next, span(9185))
                    },
                )?;
                builder.store(outputs[0], total[0], span(9186))
            },
        )?;
        Ok(())
    })
    .unwrap()
}

#[test]
fn a_stepped_or_descending_fold_pulls_back_each_pass_at_its_own_binder() {
    for (lower, upper, step) in [(2, 11, 3), (11, 2, -3), (4, 1, -1), (1, 0, 1), (5, 5, 1)] {
        let size = 11;
        let table = order_table(stepped(lower, upper, step), size);
        let owner = &table.owners()[0];
        assert!(
            owner.reverse().is_some(),
            "{lower}:{step}:{upper} has a reverse form"
        );
        let x: Vec<f64> = (1..=size).map(|k| f64::from(k) * 0.7 - 2.0).collect();
        let reverse = eval_pure_call_reverse(
            &table,
            owner.id(),
            &[real_value(&[size], &x), real_value(&[], &[1.0])],
        )
        .unwrap();
        let mut passes = Vec::new();
        let mut i = lower;
        while (step > 0 && i <= upper) || (step < 0 && i >= upper) {
            passes.push(i);
            i += step;
        }
        let mut expected = vec![0.0; size as usize];
        for (position, &binder) in passes.iter().enumerate() {
            let later: f64 = passes[position + 1..]
                .iter()
                .map(|&q| 1.0 + q as f64 * 0.1)
                .product();
            expected[(binder - 1) as usize] += later;
        }
        let actual = elements(&reverse[1]);
        for (index, (a, e)) in actual.iter().zip(&expected).enumerate() {
            assert!(
                (a - e).abs() <= 1e-14,
                "{lower}:{step}:{upper}: dx[{index}] = {a}, expected {e}"
            );
        }
        let tangent: Vec<f64> = (1..=size).map(|k| (f64::from(k) * 1.3).sin()).collect();
        assert_dot_product_identity(&table, &[(&[size], &x, &tangent)], &[(&[], &[0.8])]);
    }
}

/// `t ← t + a·x[j]`: the inner transition of the test below.
fn add_scaled_element<'region>(
    builder: &mut TypedProgramBuilder<'region>,
    carried: &[ProgramSlot<'region>],
    captures: &[ProgramSlot<'region>],
    binders: &[ProgramSlot<'region>],
    outputs: &[ProgramSlot<'region>],
) -> Result<(), SolveProgramConstructionError> {
    let t = builder.load(carried[0], span(9279))?;
    let x = builder.load(captures[0], span(9280))?;
    let a = builder.load(captures[1], span(9281))?;
    let j = builder.load(binders[0], span(9282))?;
    let xj = builder.project_element_dynamic(x, &[j], span(9283))?;
    let scaled = builder.binary(SolveBinaryOperator::Multiply, a, xj, span(9284))?;
    let next = builder.binary(SolveBinaryOperator::Add, t, scaled, span(9285))?;
    builder.store(outputs[0], next, span(9286))
}

/// Two outer passes of an inner fold `t ← t + a·x[j]` started from the outer
/// carry, with a Real capture `a`.
#[test]
fn an_inner_fold_started_from_the_outer_carry_pulls_back() {
    let real = |value| SolveValue::real(profile(SolveRealFormat::Binary64), value);
    let table = SolvePureCallTable::construct(profile(SolveRealFormat::Binary64), |table| {
        table.add_owner(
            identity(9270),
            vec![real_type(&[3]), real_type(&[])],
            vec![SolvePureCallOutput::result(real_type(&[]))],
            span(9270),
            |builder, inputs, outputs| {
                let x = builder.load(inputs[0], span(9271))?;
                let a = builder.load(inputs[1], span(9272))?;
                let zero = builder.constant(real(0.0), span(9273))?;
                let total = builder.fold(
                    ordinal(2),
                    &[zero],
                    &[x, a],
                    span(9274),
                    |builder, carried, captures, _, outputs| {
                        let s = builder.load(carried[0], span(9275))?;
                        let x = builder.load(captures[0], span(9276))?;
                        let a = builder.load(captures[1], span(9277))?;
                        let inner = builder.fold(
                            ordinal(3),
                            &[s],
                            &[x, a],
                            span(9278),
                            add_scaled_element,
                        )?;
                        builder.store(outputs[0], inner[0], span(9287))
                    },
                )?;
                builder.store(outputs[0], total[0], span(9288))
            },
        )?;
        Ok(())
    })
    .unwrap();
    let owner = &table.owners()[0];
    // s = 2·a·Σx: ds/da = 2·Σx, ds/dx[j] = 2a.
    let reverse = eval_pure_call_reverse(
        &table,
        owner.id(),
        &[
            real_value(&[3], &[0.5, -1.0, 2.0]),
            real_value(&[], &[1.1]),
            real_value(&[], &[1.0]),
        ],
    )
    .unwrap();
    assert!((elements(&reverse[0])[0] - 3.3).abs() <= 1e-14);
    assert_eq!(elements(&reverse[1]), [2.2, 2.2, 2.2]);
    assert_eq!(elements(&reverse[2]), [3.0]);
    assert_dot_product_identity(
        &table,
        &[
            (&[3], &[0.5, -1.0, 2.0], &[0.3, 0.1, -0.7]),
            (&[], &[1.1], &[0.4]),
        ],
        &[(&[], &[0.9])],
    );
}

/// Carries `a`, `b` from `(0, x)` over `i ∈ 1..2`, with `k = exp(250 i²)`
/// (`exp(1000) = ∞` in pass 2): `a ← if i < 2 then 1 else b`, `b ← b·k`.
/// Only `a` is returned, so `b`'s final value has no adjoint: the reverse
/// seeds it with an exact zero, and pass 2 scales that zero by `k = ∞`.
/// `a = x·exp(250)`, so `da/dx = exp(250)`, finite, as the directional form says.
#[test]
fn a_dead_carry_scaled_by_an_infinite_partial_passes_back_zero_not_nan() {
    let real = |value| SolveValue::real(profile(SolveRealFormat::Binary64), value);
    let table = SolvePureCallTable::construct(profile(SolveRealFormat::Binary64), |table| {
        table.add_owner(
            identity(9370),
            vec![real_type(&[])],
            vec![SolvePureCallOutput::result(real_type(&[]))],
            span(9370),
            |builder, inputs, outputs| {
                let x = builder.load(inputs[0], span(9371))?;
                let zero = builder.constant(real(0.0), span(9372))?;
                let carried = builder.fold(
                    ordinal(2),
                    &[zero, x],
                    &[],
                    span(9373),
                    |builder, carried, _, binders, outputs| {
                        let b = builder.load(carried[1], span(9374))?;
                        let i = builder.load(binders[0], span(9375))?;
                        let two = integer(builder, 2, 9376);
                        let first =
                            builder.compare(SolveCompareOperator::Less, i, two, span(9377))?;
                        let i = builder.convert(
                            SolveConversionOperator::IntegerToReal,
                            i,
                            span(9378),
                        )?;
                        let square =
                            builder.binary(SolveBinaryOperator::Multiply, i, i, span(9379))?;
                        let scale = builder.constant(real(250.0), span(9380))?;
                        let power = builder.binary(
                            SolveBinaryOperator::Multiply,
                            square,
                            scale,
                            span(9381),
                        )?;
                        let k = builder.unary(SolveUnaryOperator::Exp, power, span(9382))?;
                        let one = builder.constant(real(1.0), span(9383))?;
                        let a_next = builder.select(first, one, b, span(9384))?;
                        let b_next =
                            builder.binary(SolveBinaryOperator::Multiply, b, k, span(9385))?;
                        builder.store(outputs[0], a_next, span(9386))?;
                        builder.store(outputs[1], b_next, span(9387))
                    },
                )?;
                builder.store(outputs[0], carried[0], span(9388))
            },
        )?;
        Ok(())
    })
    .unwrap();
    let owner = &table.owners()[0];
    assert!(owner.reverse().is_some(), "admitted");
    let directional = eval_pure_call_directional(
        &table,
        owner.id(),
        &[real_value(&[], &[1.0]), real_value(&[], &[1.0])],
    )
    .unwrap();
    let reverse = eval_pure_call_reverse(
        &table,
        owner.id(),
        &[real_value(&[], &[1.0]), real_value(&[], &[1.0])],
    )
    .unwrap();
    assert_eq!(elements(&reverse[1]), elements(&directional[1]));
}

/// Where a pass reads back the row it just wrote into its carried matrix.
#[derive(Clone, Copy)]
enum ReadBack {
    /// At the binder, loaded again.
    Written,
    /// At the binder, after the matrix passes through a local.
    ThroughLocal,
    /// At row 1, which pass 1 alone wrote.
    FirstRow,
}

/// The matrix a pass reads back from, and the row it reads, as `read`
/// places them.
fn read_back<'region>(
    builder: &mut TypedProgramBuilder<'region>,
    read: ReadBack,
    written: ProgramRegister<'region>,
    binder: ProgramSlot<'region>,
) -> Result<(ProgramRegister<'region>, ProgramRegister<'region>), SolveProgramConstructionError> {
    Ok(match read {
        ReadBack::Written => (written, builder.load(binder, span(1474))?),
        ReadBack::ThroughLocal => {
            let local = builder.declare_slot(
                real_type(&[3, 2]),
                SolveStorageClass::MethodLocal,
                SolveSlotAccess::ReadWrite,
                span(1475),
            )?;
            builder.store(local, written, span(1476))?;
            let reloaded = builder.load(local, span(1477))?;
            (reloaded, builder.load(binder, span(1478))?)
        }
        ReadBack::FirstRow => (written, integer(builder, 1, 1479)),
    })
}

/// `M[i, :] = (s·cᵢ, cᵢ)`, then `M[i, :] = M[j, :] ⊙ M[j, :]` with `j` as
/// `read` places it, over `i ∈ 1..3` and a carried `M`.
fn rewritten_rows_table(read: ReadBack) -> SolvePureCallTable {
    SolvePureCallTable::construct(profile(SolveRealFormat::Binary64), |table| {
        table.add_owner(
            identity(1460),
            vec![real_type(&[3]), real_type(&[])],
            vec![SolvePureCallOutput::result(real_type(&[3, 2]))],
            span(1460),
            |builder, inputs, outputs| {
                let c = builder.load(inputs[0], span(1461))?;
                let s = builder.load(inputs[1], span(1462))?;
                let zero = builder.constant(
                    SolveValue::real(profile(SolveRealFormat::Binary64), 0.0),
                    span(1463),
                )?;
                let rows = builder.fill(zero, vec![3, 2], span(1464))?;
                let filled = builder.fold(
                    ordinal(3),
                    &[rows],
                    &[c, s],
                    span(1465),
                    |builder, carried, captures, binders, outputs| {
                        let rows = builder.load(carried[0], span(1466))?;
                        let c = builder.load(captures[0], span(1467))?;
                        let s = builder.load(captures[1], span(1468))?;
                        let i = builder.load(binders[0], span(1469))?;
                        let ci = builder.project_element_dynamic(c, &[i], span(1470))?;
                        let first =
                            builder.binary(SolveBinaryOperator::Multiply, s, ci, span(1471))?;
                        let row = builder.construct_aggregate(&[first, ci], vec![2], span(1472))?;
                        let full = ProgramTensorViewAxis::Span {
                            origin: 0,
                            extent: 2,
                        };
                        let written = builder.update_view(
                            rows,
                            row,
                            &[ProgramTensorViewAxis::Index(i), full],
                            span(1473),
                        )?;
                        let (source, j) = read_back(builder, read, written, binders[0])?;
                        let back = builder.project_view(
                            source,
                            &[ProgramTensorViewAxis::Index(j), full],
                            span(1480),
                        )?;
                        let square = builder.binary(
                            SolveBinaryOperator::Multiply,
                            back,
                            back,
                            span(1481),
                        )?;
                        let rewritten = builder.update_view(
                            source,
                            square,
                            &[ProgramTensorViewAxis::Index(i), full],
                            span(1482),
                        )?;
                        builder.store(outputs[0], rewritten, span(1483))
                    },
                )?;
                builder.store(outputs[0], filled[0], span(1484))
            },
        )?;
        Ok(())
    })
    .unwrap()
}

#[test]
fn a_pass_reads_back_the_row_it_wrote_into_its_carry() {
    for read in [ReadBack::Written, ReadBack::ThroughLocal] {
        assert_dot_product_identity(
            &rewritten_rows_table(read),
            &[
                (&[3], &[0.3, -0.8, 1.1], &[0.2, -0.5, 0.35]),
                (&[], &[1.7], &[-0.6]),
            ],
            &[(&[3, 2], &[0.5, -1.1, 0.25, 0.7, -0.3, 0.4])],
        );
    }
}

#[test]
fn a_pass_reading_a_row_it_did_not_write_has_no_reverse_form() {
    let table = rewritten_rows_table(ReadBack::FirstRow);
    let owner = &table.owners()[0];
    assert!(owner.directional().is_some());
    assert!(
        owner.reverse().is_none(),
        "row 1 holds the carry at every pass after the first"
    );
}
