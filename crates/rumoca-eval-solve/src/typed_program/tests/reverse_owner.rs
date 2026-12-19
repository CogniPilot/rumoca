//! The reverse owner of a straight-line typed program: the dot-product
//! identity `λᵀ(J v) = (Jᵀλ)ᵀ v` against the directional owner, its primal
//! outputs, its kink rules, and its admission.

use super::*;
use crate::reverse::eval_pure_call_reverse;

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
    let table = straight_line_table();
    let owner = &table.owners()[0];
    assert!(
        owner.directional().is_some(),
        "the program has a directional owner"
    );
    assert!(
        owner.reverse().is_some(),
        "every operation has a reverse rule"
    );
    let tangents: [&[f64]; 3] = [
        &[0.3, -0.2, 0.1, 0.05, 0.4, -0.1, 0.2, 0.0, -0.3],
        &[0.7, -0.4, 0.25],
        &[-0.6],
    ];
    let cotangents: [&[f64]; 3] = [
        &[0.9, -1.1, 0.35],
        &[1.3],
        &[0.2, -0.5, 0.1, 0.0, 0.6, -0.3, 0.45, 0.15, -0.25],
    ];
    let shapes: [&[u32]; 3] = [&[3, 3], &[3], &[]];
    let output_shapes: [&[u32]; 3] = [&[3], &[], &[3, 3]];
    let primals: [&[f64]; 3] = [&A, &B, &[S]];

    let mut directional_arguments = Vec::new();
    for input in 0..3 {
        directional_arguments.push(real_value(shapes[input], primals[input]));
        directional_arguments.push(real_value(shapes[input], tangents[input]));
    }
    let directional =
        eval_pure_call_directional(&table, owner.id(), &directional_arguments).unwrap();
    let forward: f64 = (0..3)
        .map(|output| dot(cotangents[output], &elements(&directional[2 * output + 1])))
        .sum();

    let mut reverse_arguments: Vec<_> = (0..3)
        .map(|input| real_value(shapes[input], primals[input]))
        .collect();
    reverse_arguments
        .extend((0..3).map(|output| real_value(output_shapes[output], cotangents[output])));
    let reverse = eval_pure_call_reverse(&table, owner.id(), &reverse_arguments).unwrap();
    assert_eq!(
        reverse.len(),
        6,
        "three primal outputs, then three input cotangents"
    );
    let backward: f64 = (0..3)
        .map(|input| dot(tangents[input], &elements(&reverse[3 + input])))
        .sum();

    let scale = forward.abs().max(backward.abs()).max(1.0);
    assert!(
        (forward - backward).abs() <= 1e-13 * scale,
        "λᵀ(J v) = {forward:e} but (Jᵀλ)ᵀ v = {backward:e}"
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

#[test]
fn a_mapped_program_has_no_reverse_owner_yet() {
    let arithmetic = profile(SolveRealFormat::Binary64);
    let table = SolvePureCallTable::construct(arithmetic, |table| {
        table.add_owner(
            identity(952),
            vec![real_type(&[])],
            vec![SolvePureCallOutput::result(real_type(&[2]))],
            span(990),
            |builder, inputs, outputs| {
                let x = builder.load(inputs[0], span(991))?;
                let mapped = builder.map(
                    StructuredIndexDomain {
                        binders: vec![StructuredIndexBinder {
                            provenance: rumoca_core::IndexBinderProvenance::Generated,
                            id: 0,
                            display_name: "i".into(),
                            lower: 1,
                            upper: 2,
                            step: 1,
                        }],
                    },
                    &[x],
                    real_type(&[]),
                    span(992),
                    |builder, captures, _binders, output| {
                        let x = builder.load(captures[0], span(993))?;
                        let square =
                            builder.binary(SolveBinaryOperator::Multiply, x, x, span(994))?;
                        builder.store(output, square, span(995))
                    },
                )?;
                builder.store(outputs[0], mapped, span(996))
            },
        )?;
        Ok(())
    })
    .unwrap();
    let owner = &table.owners()[0];
    assert!(owner.directional().is_some());
    assert!(
        owner.reverse().is_none(),
        "regions have no reverse rule in this stage, so the owner has no reverse form"
    );
}
