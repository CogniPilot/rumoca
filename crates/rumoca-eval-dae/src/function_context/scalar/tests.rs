use super::equal_numeric_literals;
use rumoca_ir_dae::DaeLiteral::{Integer, Real};

#[test]
fn a_mixed_difference_never_cancels_by_rounding() {
    let boundary = 1_i64 << 53;
    for sign in [-1, 1] {
        let exact = sign * boundary;
        let rounded = sign * (boundary + 1);
        let real = Real(exact as f64);
        assert!(equal_numeric_literals(&Integer(exact), &real));
        assert!(equal_numeric_literals(&real, &Integer(exact)));
        assert!(!equal_numeric_literals(&Integer(rounded), &real));
        assert!(!equal_numeric_literals(&real, &Integer(rounded)));
        assert!(!equal_numeric_literals(&Integer(exact), &Integer(rounded)));
    }
    assert!(!equal_numeric_literals(
        &Integer(1),
        &Real(1.0_f64.next_up())
    ));
    assert!(!equal_numeric_literals(
        &Real(f64::INFINITY),
        &Real(f64::INFINITY)
    ));
}
