//! A proven bound covers the distance to the exact derivative, is as small as
//! the arithmetic allows, and is infinite wherever nothing is proven.

use super::*;
use crate::{directional_error_bounds, rounding, typed_program::ROUNDING_UNIT};
use rumoca_ir_solve::{ProgramRegister, TypedProgramBuilder};

type Built<'p> = Result<ProgramRegister<'p>, SolveProgramConstructionError>;

fn arithmetic() -> SolveArithmeticProfile {
    profile(SolveRealFormat::Binary64)
}

fn real_type() -> SolveValueType {
    SolveValueType::scalar(SolveScalarType::real(arithmetic()))
}

/// `body` over `count` scalar Reals, called once through a second owner.
fn table(
    count: usize,
    body: impl for<'p> Fn(&mut TypedProgramBuilder<'p>, &[ProgramRegister<'p>]) -> Built<'p>,
) -> SolvePureCallTable {
    let result = || vec![SolvePureCallOutput::result(real_type())];
    SolvePureCallTable::construct(arithmetic(), |table| {
        let inner = table.add_owner(
            identity(1),
            vec![real_type(); count],
            result(),
            span(1),
            |builder, inputs, outputs| {
                let inputs = inputs
                    .iter()
                    .map(|input| builder.load(*input, span(2)))
                    .collect::<Result<Vec<_>, _>>()?;
                let value = body(builder, &inputs)?;
                builder.store(outputs[0], value, span(3))
            },
        )?;
        table.add_owner(
            identity(2),
            vec![real_type(); count],
            result(),
            span(4),
            |builder, inputs, outputs| {
                let inputs = inputs
                    .iter()
                    .map(|input| builder.load(*input, span(5)))
                    .collect::<Result<Vec<_>, _>>()?;
                let value = builder.call(inner, &inputs, span(6))?;
                builder.store(outputs[0], value[0], span(7))
            },
        )?;
        Ok(())
    })
    .unwrap()
}

/// The derivative of the last owner at `point` along `direction`, and its
/// bound, for numbers as written.
fn derivative(table: &SolvePureCallTable, point: &[f64], direction: &[f64]) -> (f64, f64) {
    let errors = point.iter().map(|x| rounding(*x)).collect::<Vec<_>>();
    derivative_within(table, point, &errors, direction)
}

/// The same where each number of `point` is off by up to its entry of `errors`.
fn derivative_within(
    table: &SolvePureCallTable,
    point: &[f64],
    errors: &[f64],
    direction: &[f64],
) -> (f64, f64) {
    let owner = table.owners().last().unwrap().id();
    let arguments = point
        .iter()
        .zip(direction)
        .flat_map(|(x, dx)| [*x, *dx])
        .map(|x| {
            TypedValue::construct(real_type(), vec![real_kind(SolveRealFormat::Binary64, x)])
                .unwrap()
        })
        .collect::<Vec<_>>();
    let outputs = eval_pure_call_directional(table, owner, &arguments).unwrap();
    let errors = errors
        .iter()
        .flat_map(|error| [vec![*error], vec![0.0]])
        .collect::<Vec<_>>();
    let bounds = directional_error_bounds(table, owner, &arguments, &errors).unwrap();
    assert_eq!(bounds.len(), outputs.len());
    let SolveValueKind::Real64(tangent) = outputs[1].elements()[0] else {
        panic!("Binary64 fixture");
    };
    (f64::from_bits(tangent), bounds[1][0])
}

fn constant<'p>(builder: &mut TypedProgramBuilder<'p>, value: f64) -> Built<'p> {
    builder.constant(SolveValue::real(arithmetic(), value), span(10))
}

#[test]
fn what_is_left_where_terms_cancel_is_within_its_bound() {
    // 0.1 x + 0.2 x - 0.3 x: the exact derivative is zero.
    let table = table(1, |builder, x| {
        let terms = [0.1, 0.2, 0.3]
            .into_iter()
            .map(|factor| {
                let factor = constant(builder, factor)?;
                builder.binary(SolveBinaryOperator::Multiply, factor, x[0], span(11))
            })
            .collect::<Result<Vec<_>, _>>()?;
        let sum = builder.binary(SolveBinaryOperator::Add, terms[0], terms[1], span(12))?;
        builder.binary(SolveBinaryOperator::Subtract, sum, terms[2], span(13))
    });
    let (left, bound) = derivative(&table, &[7.0], &[1.0]);
    assert!(left != 0.0 && left.abs() <= bound, "{left:e} {bound:e}");
    assert!(bound < 20.0 * ROUNDING_UNIT, "{bound:e}");
}

#[test]
fn a_coefficient_is_as_uncertain_as_the_argument_it_reads() {
    // d x, along x: the derivative is d.
    let table = table(2, |builder, x| {
        builder.binary(SolveBinaryOperator::Multiply, x[0], x[1], span(11))
    });
    let left = 5.6e-17;
    let along = [0.0, 1.0];
    let (_, written) = derivative(&table, &[left, 7.0], &along);
    assert!(written < 1e-31, "{written:e}");
    let (_, computed) = derivative_within(&table, &[left, 7.0], &[1e-16, 0.0], &along);
    assert!((1e-16..2e-16).contains(&computed), "{computed:e}");
    let (_, unproven) = derivative_within(&table, &[left, 7.0], &[f64::INFINITY, 0.0], &along);
    assert_eq!(unproven, f64::INFINITY);
    // Along d, the derivative is x, and what d is off by does not matter.
    let (_, other) = derivative_within(&table, &[left, 7.0], &[f64::INFINITY, 0.0], &[1.0, 0.0]);
    assert!(other < 1e-14, "{other:e}");
}

#[test]
fn a_small_coefficient_is_known_to_its_last_digits() {
    let table = table(1, |builder, x| {
        let factor = constant(builder, 1e-20)?;
        builder.binary(SolveBinaryOperator::Multiply, factor, x[0], span(11))
    });
    let (tangent, bound) = derivative(&table, &[7.0], &[1.0]);
    assert_eq!(tangent, 1e-20);
    assert!((1.0..8.0).contains(&(bound / (ROUNDING_UNIT * tangent))));
    // The derivative along nothing is exactly zero.
    assert_eq!(derivative(&table, &[7.0], &[0.0]), (0.0, 0.0));
}

#[test]
fn the_bound_covers_every_input_the_given_ones_can_stand_for() {
    // sqrt(x y) / (x - y), at a point where the difference has lost digits.
    let table = table(2, |builder, x| {
        let product = builder.binary(SolveBinaryOperator::Multiply, x[0], x[1], span(11))?;
        let root = builder.unary(SolveUnaryOperator::Sqrt, product, span(12))?;
        let difference = builder.binary(SolveBinaryOperator::Subtract, x[0], x[1], span(13))?;
        let quotient = builder.binary(SolveBinaryOperator::Divide, root, difference, span(14))?;
        builder.unary(SolveUnaryOperator::Negate, quotient, span(15))
    });
    let point = [3.0 + 1e-6, 3.0];
    let (tangent, bound) = derivative(&table, &point, &[1.0, 0.0]);
    assert!(bound.is_finite() && bound > ROUNDING_UNIT * tangent.abs());
    for step in [-1.0, 1.0] {
        let moved = [point[0] * (1.0 + step * f64::EPSILON), point[1]];
        let (other, _) = derivative(&table, &moved, &[1.0, 0.0]);
        assert!(other != tangent && (other - tangent).abs() <= 3.0 * bound);
    }
}

#[test]
fn an_arcsine_covers_its_steep_end() {
    // x asin(c), as a program holds pi: its derivative is asin(c).
    let along = |c: f64| {
        let table = table(1, |builder, x| {
            let c = constant(builder, c)?;
            let angle = builder.unary(SolveUnaryOperator::Asin, c, span(11))?;
            builder.binary(SolveBinaryOperator::Multiply, angle, x[0], span(12))
        });
        derivative(&table, &[1.0], &[1.0])
    };
    for sign in [-1.0, 1.0] {
        // One rounding below 1 the arcsine has already moved by 1.5e-8.
        let (tangent, bound) = along(sign);
        assert!((tangent - sign * std::f64::consts::FRAC_PI_2).abs() < 1e-15);
        assert!((along(sign * (1.0 - ROUNDING_UNIT)).0 - tangent).abs() <= bound);
        assert!(bound < 1e-7);
        // Away from the ends it loses only its last digits.
        let (tangent, bound) = along(sign * 0.5);
        assert!((along(sign * (0.5 + ROUNDING_UNIT / 2.0)).0 - tangent).abs() <= bound);
        assert!(bound < 1e-15);
    }
    assert_eq!(along(1.5).1, f64::INFINITY);
}

#[test]
fn a_function_carries_the_error_of_its_argument() {
    use SolveUnaryOperator as Function;
    // f(x (1 + e) - x) y along y, where cancellation leaves the argument with
    // an error the function has to carry.
    let shift = 1e-9;
    type Exact = fn(f64) -> f64;
    let functions: [(Function, Exact); 6] = [
        (Function::Sin, f64::sin),
        (Function::Cos, f64::cos),
        (Function::Atan, f64::atan),
        (Function::Exp, f64::exp),
        (Function::Log, f64::ln),
        (Function::Log10, f64::log10),
    ];
    for (function, exact) in functions {
        let table = table(3, |builder, x| {
            let left = builder.binary(SolveBinaryOperator::Subtract, x[0], x[1], span(11))?;
            let value = builder.unary(function, left, span(12))?;
            builder.binary(SolveBinaryOperator::Multiply, value, x[2], span(13))
        });
        let point = [3.0 + shift, 3.0, 1.0];
        let (tangent, bound) = derivative(&table, &point, &[0.0, 0.0, 1.0]);
        assert!(bound.is_finite());
        for step in [-1.0, 1.0] {
            let left = point[0] - point[1] + step * 6.0 * ROUNDING_UNIT;
            assert!((exact(left) - tangent).abs() <= bound, "{function:?}");
        }
    }
}

#[test]
fn a_logarithm_whose_argument_may_be_zero_has_no_bound() {
    let table = table(3, |builder, x| {
        let left = builder.binary(SolveBinaryOperator::Subtract, x[0], x[1], span(11))?;
        let value = builder.unary(SolveUnaryOperator::Log, left, span(12))?;
        builder.binary(SolveBinaryOperator::Multiply, value, x[2], span(13))
    });
    let point = [1.0 + f64::EPSILON, 1.0, 1.0];
    let (_, bound) = derivative(&table, &point, &[0.0, 0.0, 1.0]);
    assert_eq!(bound, f64::INFINITY);
}

#[test]
fn a_branch_counts_only_when_the_bounds_decide_it() {
    // if x < y then 2 x else 3 x
    let table = table(2, |builder, x| {
        let less = builder.compare(SolveCompareOperator::Less, x[0], x[1], span(11))?;
        let terms = [2.0, 3.0]
            .into_iter()
            .map(|factor| {
                let factor = constant(builder, factor)?;
                builder.binary(SolveBinaryOperator::Multiply, factor, x[0], span(12))
            })
            .collect::<Result<Vec<_>, _>>()?;
        builder.select(less, terms[0], terms[1], span(13))
    });
    let (tangent, bound) = derivative(&table, &[1.0, 2.0], &[1.0, 0.0]);
    assert!(tangent == 2.0 && bound < 1e-14);
    // Zero is exact, so two zeros compare for certain; two rounded ones do not.
    let (tangent, bound) = derivative(&table, &[0.0, 0.0], &[1.0, 0.0]);
    assert!(tangent == 3.0 && bound < 1e-14);
    let (tangent, bound) = derivative(&table, &[1.0, 1.0], &[1.0, 0.0]);
    assert_eq!((tangent, bound), (3.0, f64::INFINITY));
}

#[test]
fn an_operation_without_a_rule_has_no_bound() {
    // The derivative of the hyperbolic sine is the hyperbolic cosine.
    let sine = table(1, |builder, x| {
        builder.unary(SolveUnaryOperator::Sinh, x[0], span(11))
    });
    assert_eq!(derivative(&sine, &[1.0], &[1.0]).1, f64::INFINITY);
    // A divisor that may be zero, and a root that may not exist.
    let quotient = table(2, |builder, x| {
        let difference = builder.binary(SolveBinaryOperator::Subtract, x[0], x[1], span(11))?;
        builder.binary(SolveBinaryOperator::Divide, x[0], difference, span(12))
    });
    let next = 1.0 + f64::EPSILON;
    assert_eq!(
        derivative(&quotient, &[next, 1.0], &[1.0, 0.0]).1,
        f64::INFINITY
    );
}

#[test]
fn integer_arithmetic_is_exact_on_exact_operands_only() {
    // The derivative of n x is n, where n = -(2 k - 7) and k is 1 or 2 by a
    // comparison of x and y.
    let table = table(2, |builder, x| {
        let [one, two, seven] = [1, 2, 7].map(|value| {
            let value = SolveValue::integer(arithmetic(), value).unwrap();
            builder.constant(value, span(10))
        });
        let less = builder.compare(SolveCompareOperator::Less, x[0], x[1], span(11))?;
        let k = builder.select(less, one?, two?, span(12))?;
        let twice = builder.binary(SolveBinaryOperator::Add, k, k, span(13))?;
        let left = builder.binary(SolveBinaryOperator::Subtract, twice, seven?, span(14))?;
        let n = builder.unary(SolveUnaryOperator::Negate, left, span(15))?;
        let n = builder.convert(SolveConversionOperator::IntegerToReal, n, span(16))?;
        builder.binary(SolveBinaryOperator::Multiply, n, x[0], span(17))
    });
    let along = [1.0, 0.0];
    let (tangent, bound) = derivative(&table, &[1.0, 2.0], &along);
    assert!(tangent == 5.0 && bound <= 8.0 * rounding(5.0), "{bound:e}");
    // Two rounded ones do not decide the comparison, so k is not known.
    let (tangent, bound) = derivative(&table, &[1.0, 1.0], &along);
    assert_eq!((tangent, bound), (3.0, f64::INFINITY));
}
