use super::{BinaryOp, CompareOp, LinearOp, UnaryOp};

#[test]
fn real_extremum_ignores_one_nan_and_quiets_two() {
    use super::real_extremum;
    let signaling = f64::from_bits(0x7ff0_0000_0000_0001);
    for minimum in [true, false] {
        assert_eq!(real_extremum(signaling, 1.0, minimum), 1.0);
        assert_eq!(real_extremum(-2.0, f64::NAN, minimum), -2.0);
        let both = real_extremum(signaling, signaling, minimum);
        assert!(both.is_nan() && both.to_bits() & (1 << 51) != 0);
    }
    assert_eq!(real_extremum(1.0, 2.0, true), 1.0);
    assert_eq!(real_extremum(1.0, 2.0, false), 2.0);
    assert_eq!(
        real_extremum(-0.0f64, 0.0, true).to_bits(),
        0.0f64.to_bits()
    );
    assert_eq!(real_extremum(f32::NAN, 3.0f32, true), 3.0);
}

#[test]
fn compare_op_equality_is_exact_not_epsilon_based() {
    let near_zero = f64::MIN_POSITIVE;

    assert!(!CompareOp::Eq.compare(0.0, near_zero));
    assert!(CompareOp::Ne.compare(0.0, near_zero));
    assert_eq!(CompareOp::Eq.compare_as_f64(0.0, near_zero), 0.0);
    assert_eq!(CompareOp::Ne.compare_as_f64(0.0, near_zero), 1.0);
}

#[test]
fn linear_op_kind_name_reports_stable_variant_name() {
    let op = LinearOp::TableNextEvent {
        clock: None,
        dst: 0,
        table_id: 1,
        time: 2,
    };

    assert_eq!(op.kind_name(), "TableNextEvent");
}

#[test]
fn binary_op_kind_name_reports_stable_variant_name() {
    assert_eq!(BinaryOp::Atan2.kind_name(), "Atan2");
}

#[test]
fn unary_op_kind_name_reports_stable_variant_name() {
    assert_eq!(UnaryOp::Log10.kind_name(), "Log10");
}

#[test]
fn compare_op_kind_name_reports_stable_variant_name() {
    assert_eq!(CompareOp::Ne.kind_name(), "Ne");
}
