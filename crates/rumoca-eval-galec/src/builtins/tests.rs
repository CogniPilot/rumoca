use rumoca_ir_galec::ast::{Block, Name};
use rumoca_ir_galec::package::CheckedAlgorithmBlock;

use super::{
    lift_builtin, lu_factorize_builtin, lu_solve_builtin, pivot_value, scalar_builtin,
    select_pivot, solve_linear_equations,
};
use crate::{EvaluationError, Evaluator, IntegerDomain, Value};

fn scalar_array(values: &[f64]) -> Value {
    Value::Array(values.iter().copied().map(Value::Real).collect())
}

fn matrix(rows: &[&[f64]]) -> Value {
    Value::Array(rows.iter().map(|row| scalar_array(row)).collect())
}

fn all_nan(value: &Value) -> bool {
    match value {
        Value::Real(value) => value.is_nan(),
        Value::Array(values) => !values.is_empty() && values.iter().all(all_nan),
        _ => false,
    }
}

fn checked_block() -> CheckedAlgorithmBlock {
    CheckedAlgorithmBlock::construct(Block::new(Name::ident("BuiltinSignals")))
        .expect("empty builtin fixture must be checked")
}

fn real(value: Value) -> f64 {
    value.real().expect("expected Real result")
}

#[test]
fn pivot_selection_rejects_an_empty_candidate_range() {
    assert_eq!(
        select_pivot(&[vec![1.0]], 1),
        Err(EvaluationError::InvalidBuiltinArgument {
            name: "luFactorize",
            detail: "pivot column is outside the matrix",
        })
    );
}

#[test]
fn pivot_conversion_rejects_host_and_target_overflow() {
    let domain = IntegerDomain::signed_32();
    assert_eq!(
        pivot_value(usize::MAX, domain),
        Err(EvaluationError::IntegerOverflow)
    );
    assert_eq!(
        pivot_value(i32::MAX as usize, domain),
        Err(EvaluationError::IntegerOverflow)
    );
    assert_eq!(pivot_value(0, domain), Ok(Value::Integer(1)));
}

#[test]
fn integer_conversion_returns_zero_and_signals() {
    let block = checked_block();
    let mut evaluator =
        Evaluator::new(&block, IntegerDomain::signed_32()).expect("create evaluator");

    assert_eq!(
        scalar_builtin(&mut evaluator, "integer", vec![Value::Real(f64::NAN)]),
        Ok(Value::Integer(0))
    );
    assert!(evaluator.active_signals().contains("NAN"));

    assert_eq!(
        scalar_builtin(&mut evaluator, "integer", vec![Value::Real(f64::INFINITY)]),
        Ok(Value::Integer(0))
    );
    assert!(evaluator.active_signals().contains("OVERFLOW"));
}

#[test]
fn sign_matches_the_emitted_c_helper_at_zero_and_nan() {
    let block = checked_block();
    let mut evaluator =
        Evaluator::new(&block, IntegerDomain::signed_32()).expect("create evaluator");

    assert!(
        real(scalar_builtin(&mut evaluator, "sign", vec![Value::Real(f64::NAN)]).unwrap()).is_nan()
    );
    for (input, expected) in [(2.5, 1.0), (-2.5, -1.0), (0.0, 0.0), (-0.0, 0.0)] {
        assert_eq!(
            scalar_builtin(&mut evaluator, "sign", vec![Value::Real(input)]),
            Ok(Value::Real(expected)),
            "sign({input})"
        );
    }
}

#[test]
fn integer_conversion_checks_the_exact_signed_64_boundary() {
    let block = checked_block();
    let domain = IntegerDomain::new(i64::MIN, i64::MAX).expect("signed 64-bit domain");
    let mut evaluator = Evaluator::new(&block, domain).expect("create evaluator");
    let upper_exclusive = i64::MAX as f64;
    let largest_representable = f64::from_bits(upper_exclusive.to_bits() - 1);

    assert_eq!(
        scalar_builtin(
            &mut evaluator,
            "integer",
            vec![Value::Real(largest_representable)]
        ),
        Ok(Value::Integer(largest_representable as i64))
    );
    assert_eq!(
        scalar_builtin(
            &mut evaluator,
            "integer",
            vec![Value::Real(upper_exclusive)]
        ),
        Ok(Value::Integer(0))
    );
    assert!(evaluator.active_signals().contains("OVERFLOW"));
}

#[test]
fn real_min_max_use_galec_relational_selection() {
    let block = checked_block();
    let mut evaluator =
        Evaluator::new(&block, IntegerDomain::signed_32()).expect("create evaluator");

    assert_eq!(
        scalar_builtin(
            &mut evaluator,
            "rmin",
            vec![Value::Real(3.0), Value::Real(2.0)]
        ),
        Ok(Value::Real(2.0))
    );
    assert_eq!(
        scalar_builtin(
            &mut evaluator,
            "rmax",
            vec![Value::Real(3.0), Value::Real(2.0)]
        ),
        Ok(Value::Real(3.0))
    );
    assert_eq!(
        scalar_builtin(
            &mut evaluator,
            "rmin",
            vec![Value::Real(2.0), Value::Real(2.0)]
        ),
        Ok(Value::Real(2.0))
    );
    assert_eq!(
        scalar_builtin(
            &mut evaluator,
            "rmax",
            vec![Value::Real(2.0), Value::Real(2.0)]
        ),
        Ok(Value::Real(2.0))
    );
}

#[test]
fn real_min_max_propagate_nan_from_either_operand() {
    let block = checked_block();
    let mut evaluator =
        Evaluator::new(&block, IntegerDomain::signed_32()).expect("create evaluator");

    for name in ["rmin", "rmax"] {
        let lhs_nan = scalar_builtin(
            &mut evaluator,
            name,
            vec![Value::Real(f64::NAN), Value::Real(2.0)],
        )
        .expect("builtin evaluation");
        assert!(real(lhs_nan).is_nan());

        let rhs_nan = scalar_builtin(
            &mut evaluator,
            name,
            vec![Value::Real(2.0), Value::Real(f64::NAN)],
        )
        .expect("builtin evaluation");
        assert!(real(rhs_nan).is_nan());

        let both_nan = scalar_builtin(
            &mut evaluator,
            name,
            vec![Value::Real(f64::NAN), Value::Real(f64::NAN)],
        )
        .expect("builtin evaluation");
        assert!(real(both_nan).is_nan());
    }
}

#[test]
fn lifted_real_min_max_share_scalar_nan_selection() {
    let block = checked_block();
    let mut evaluator =
        Evaluator::new(&block, IntegerDomain::signed_32()).expect("create evaluator");

    for name in ["rmin", "rmax"] {
        let result = lift_builtin(
            &mut evaluator,
            name,
            vec![
                scalar_array(&[f64::NAN, 2.0]),
                scalar_array(&[3.0, f64::NAN]),
            ],
        )
        .expect("lifted builtin evaluation");
        let Value::Array(values) = result else {
            panic!("expected lifted Real array");
        };
        assert!(real(values[0].clone()).is_nan());
        assert!(real(values[1].clone()).is_nan());
    }
}

#[test]
fn failed_direct_solve_signals_and_returns_only_nan() {
    let block = checked_block();
    let mut evaluator =
        Evaluator::new(&block, IntegerDomain::signed_32()).expect("create evaluator");
    let result = solve_linear_equations(
        &mut evaluator,
        vec![
            matrix(&[&[1.0, 2.0], &[2.0, 4.0]]),
            scalar_array(&[3.0, 6.0]),
        ],
    )
    .expect("singularity is a GALEC signal, not an evaluator failure");

    assert!(all_nan(&result));
    assert!(
        evaluator
            .active_signals()
            .contains("SOLVE_LINEAR_EQUATIONS_FAILED")
    );
}

#[test]
fn regular_direct_solve_preserves_the_unique_solution() {
    let block = checked_block();
    let mut evaluator =
        Evaluator::new(&block, IntegerDomain::signed_32()).expect("create evaluator");
    let result = solve_linear_equations(
        &mut evaluator,
        vec![
            matrix(&[&[2.0, 0.0], &[0.0, 4.0]]),
            scalar_array(&[6.0, 8.0]),
        ],
    );

    assert_eq!(result, Ok(scalar_array(&[3.0, 2.0])));
    assert!(evaluator.active_signals().is_empty());
}

#[test]
fn failed_lu_factorization_signals_and_returns_only_nan_matrix() {
    let block = checked_block();
    let mut evaluator =
        Evaluator::new(&block, IntegerDomain::signed_32()).expect("create evaluator");
    let values = lu_factorize_builtin(
        &mut evaluator,
        vec![matrix(&[&[f64::NAN, 0.0], &[0.0, 1.0]])],
    )
    .expect("NaN input is a GALEC signal, not an evaluator failure");

    assert!(all_nan(&values[0]));
    assert!(
        evaluator
            .active_signals()
            .contains("SOLVE_LINEAR_EQUATIONS_FAILED")
    );
}

#[test]
fn failed_lu_solve_signals_and_returns_only_nan() {
    let block = checked_block();
    let mut evaluator =
        Evaluator::new(&block, IntegerDomain::signed_32()).expect("create evaluator");
    let result = lu_solve_builtin(
        &mut evaluator,
        vec![
            matrix(&[&[1.0, 0.0], &[0.0, 0.0]]),
            Value::Array(vec![Value::Integer(1), Value::Integer(2)]),
            scalar_array(&[2.0, 1.0]),
        ],
    )
    .expect("singularity is a GALEC signal, not an evaluator failure");

    assert!(all_nan(&result));
    assert!(
        evaluator
            .active_signals()
            .contains("SOLVE_LINEAR_EQUATIONS_FAILED")
    );
}

#[test]
fn numeric_signals_use_exact_range_and_precision() {
    let block = checked_block();
    let mut evaluator = Evaluator::new(&block, IntegerDomain::signed_32()).unwrap();
    for value in [f64::from(i32::MAX) + 0.5, f64::from(i32::MIN) - 0.5] {
        evaluator.active_signals.clear();
        assert_eq!(
            scalar_builtin(&mut evaluator, "integer", vec![Value::Real(value)]),
            Ok(Value::Integer(0))
        );
        assert!(evaluator.active_signals().contains("OVERFLOW"));
    }
    let mut eval = Evaluator::new(&block, IntegerDomain::new(i64::MIN, i64::MAX).unwrap()).unwrap();
    let value = (1_i64 << 53) + 1;
    assert_eq!(
        scalar_builtin(&mut eval, "real", vec![Value::Integer(value)]),
        Ok(Value::Real(value as f64))
    );
    assert!(eval.active_signals().contains("OVERFLOW"));
}

#[test]
fn integer_division_reports_signals_instead_of_host_faults() {
    let block = checked_block();
    for (a, b, signal) in [
        (0, 0, "NAN"),
        (5, 0, "OVERFLOW"),
        (i64::from(i32::MIN), -1, "OVERFLOW"),
    ] {
        for (op, expected) in [("divisionTowardZero", 0), ("remainderTowardZero", a)] {
            let mut eval = Evaluator::new(&block, IntegerDomain::signed_32()).unwrap();
            assert_eq!(
                scalar_builtin(&mut eval, op, vec![Value::Integer(a), Value::Integer(b)]),
                Ok(Value::Integer(expected))
            );
            assert!(eval.active_signals().contains(signal));
        }
    }
}

#[test]
fn lifted_conversion_walks_both_axes_and_accumulates_signals() {
    let checked = checked_block();
    let mut evaluator = Evaluator::new(&checked, IntegerDomain::signed_32()).unwrap();
    let result = lift_builtin(
        &mut evaluator,
        "integer",
        vec![matrix(&[&[2.5, f64::NAN], &[f64::INFINITY, -3.5]])],
    )
    .unwrap();
    assert_eq!(
        result,
        Value::Array(vec![
            Value::Array(vec![Value::Integer(2), Value::Integer(0)]),
            Value::Array(vec![Value::Integer(0), Value::Integer(-3)])
        ])
    );
    assert!(evaluator.active_signals().contains("NAN"));
    assert!(evaluator.active_signals().contains("OVERFLOW"));
}

#[test]
fn atan2_negative_axis_and_origin_return_quiet_nan_without_signaling() {
    use std::f64::consts::{FRAC_PI_2, FRAC_PI_4, PI};
    let block = checked_block();
    let mut evaluator = Evaluator::new(&block, IntegerDomain::signed_32()).unwrap();
    let mut atan2 = |y, x| {
        real(
            scalar_builtin(
                &mut evaluator,
                "atan2",
                vec![Value::Real(y), Value::Real(x)],
            )
            .unwrap(),
        )
    };
    for zero in [0.0, -0.0] {
        for x in [0.0, -0.0, -1.0, f64::NEG_INFINITY, f64::NAN] {
            assert!(atan2(zero, x).is_nan());
        }
        assert_eq!(atan2(zero, 1.0), 0.0);
        assert_eq!(atan2(1.0, zero), FRAC_PI_2);
    }
    for sign in [1.0, -1.0] {
        let infinity = sign * f64::INFINITY;
        assert_eq!(atan2(sign, f64::INFINITY), 0.0);
        assert_eq!(atan2(sign, f64::NEG_INFINITY), sign * PI);
        assert_eq!(atan2(infinity, f64::INFINITY), sign * FRAC_PI_4);
        assert_eq!(atan2(infinity, f64::NEG_INFINITY), sign * 3.0 * FRAC_PI_4);
        assert!(atan2(f64::NAN, sign).is_nan());
        assert!(atan2(sign, f64::NAN).is_nan());
    }
    assert!(evaluator.active_signals().is_empty());
}

#[test]
fn transcendental_limits_do_not_raise_error_signals() {
    use std::f64::consts::{FRAC_PI_2, PI};
    let block = checked_block();
    let mut evaluator = Evaluator::new(&block, IntegerDomain::signed_32()).unwrap();
    let mut eval =
        |name, x| real(scalar_builtin(&mut evaluator, name, vec![Value::Real(x)]).unwrap());
    for sign in [1.0, -1.0] {
        let infinity = sign * f64::INFINITY;
        for name in ["sin", "cos", "tan", "asin", "acos"] {
            assert!(eval(name, infinity).is_nan());
            assert!(eval(name, f64::NAN).is_nan());
        }
        assert_eq!(eval("atan", infinity), sign * FRAC_PI_2);
        assert_eq!(eval("sinh", infinity), infinity);
        assert_eq!(eval("cosh", infinity), f64::INFINITY);
        assert_eq!(eval("tanh", infinity), sign);
        assert_eq!(eval("asinSafe", infinity), sign * FRAC_PI_2);
        assert_eq!(
            eval("acosSafe", infinity),
            if sign < 0.0 { PI } else { 0.0 }
        );
        assert!(eval("tan", sign * FRAC_PI_2).is_finite());
        assert_eq!(eval("tanSafe", sign * FRAC_PI_2), infinity);
        assert_eq!(eval("tanSafe", infinity), infinity);
        for name in [
            "tanSafe", "asinSafe", "acosSafe", "atan", "sinh", "cosh", "tanh",
        ] {
            assert!(eval(name, f64::NAN).is_nan());
        }
    }
    assert!(evaluator.active_signals().is_empty());
}
