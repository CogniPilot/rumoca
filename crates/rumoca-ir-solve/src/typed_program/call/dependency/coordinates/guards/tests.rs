use super::super::super::operations::whole_access;
use super::*;

#[test]
fn guarded_whole_coverage_agrees_with_each_output_and_free_coordinate() {
    let whole = whole_access(1, &[3]);
    for coeffs in [[1, 1], [-1, 1], [1, -1], [-1, -1], [0, 1], [1, 0]] {
        let form = |constant| AffineForm {
            constant,
            coeffs: coeffs.to_vec(),
        };
        for end in -4..=4 {
            for start in -4..=4 {
                let parts = [
                    whole.clone().restricted(form(0), -10, end),
                    whole.clone().restricted(form(7), start + 7, 17),
                ];
                let expected = (0..2).all(|output| {
                    let inputs = IndexIntervals::of(
                        parts
                            .iter()
                            .flat_map(|part| part.input_elements(&[2], output, &[3]).unwrap()),
                    );
                    inputs == IndexIntervals::range(0, 3)
                });
                assert_eq!(
                    Coordinates::guards_cover_whole_access(&[2], &[3], parts.iter()),
                    expected,
                    "{parts:?}"
                );
            }
        }
    }
}

#[test]
fn complementary_bounds_on_different_axes_do_not_prove_coverage() {
    let whole = whole_access(1, &[2]);
    let by_output = AffineForm::unit_binder(0, 2);
    let by_input = AffineForm::unit_binder(1, 2);
    let first = whole.clone().restricted(by_output.clone(), 0, 0);
    let second = whole.restricted(by_input, 1, 1);
    for other in [second.clone(), second.restricted(by_output, 1, 1)] {
        assert!(!Coordinates::guards_cover_whole_access(
            &[2],
            &[2],
            [&first, &other].into_iter(),
        ));
    }
}

#[test]
fn guards_follow_selected_coordinates_through_composition() {
    let source = Coordinates::identity(1).restricted(AffineForm::unit_binder(0, 1), 2, 2);
    for selected in [0, 2] {
        let access = Coordinates::access(0, &[], vec![AffineForm::constant(selected, 0)]);
        let mapped = source.compose(&access).unwrap();
        assert_eq!(
            mapped.input_elements(&[], 0, &[3]),
            Some(if selected == 2 { vec![2] } else { vec![] })
        );
        assert_eq!(mapped.is_empty(), selected != 2);
    }
}

#[test]
fn guarded_multidimensional_reshape_does_not_scan_the_whole_box() {
    let relation = Coordinates::access(
        1,
        &[1_048_576, 4],
        vec![AffineForm::unit_binder(1, 3), AffineForm::unit_binder(2, 3)],
    )
    .restricted(
        AffineForm {
            constant: 0,
            coeffs: vec![1, -4, -1],
        },
        0,
        0,
    );
    assert_eq!(
        relation.complete_domain(&[4_194_304], &[1_048_576, 4]),
        Some(())
    );
    for selected in [0, 2_097_153, 4_194_302] {
        assert_eq!(
            relation.input_elements(&[4_194_304], selected, &[1_048_576, 4]),
            Some(vec![selected])
        );
    }
}

#[test]
fn negative_guard_coefficients_keep_both_interval_boundaries() {
    let relation = Coordinates::identity(1).restricted(
        AffineForm {
            constant: 0,
            coeffs: vec![-1],
        },
        -3,
        -1,
    );
    for selected in 0..4 {
        assert_eq!(
            relation.input_elements(&[4], selected, &[4]),
            Some(if selected == 0 {
                vec![]
            } else {
                vec![selected]
            })
        );
    }
}

#[test]
fn unused_input_axes_remain_live_when_the_guard_reads_them() {
    let relation = Coordinates::access(1, &[4], Vec::new()).restricted(
        AffineForm {
            constant: 0,
            coeffs: vec![0, 1],
        },
        2,
        2,
    );
    let selected = relation
        .compose(&Coordinates::access(
            0,
            &[],
            vec![AffineForm::constant(0, 0)],
        ))
        .unwrap();
    assert_eq!(selected.complete_domain(&[], &[]), Some(()));
    assert_eq!(selected.input_elements(&[], 0, &[]), Some(vec![0]));
}

#[test]
fn malformed_and_overflowing_guards_fail_closed() {
    let malformed = Coordinates::identity(1).restricted(
        AffineForm {
            constant: 0,
            coeffs: vec![1, 0],
        },
        0,
        1,
    );
    assert!(malformed.compose(&Coordinates::identity(1)).is_none());
    assert!(malformed.complete_domain(&[2], &[2]).is_none());
    let malformed_constant = Coordinates::identity(1).restricted(
        AffineForm {
            constant: 0,
            coeffs: vec![0, 0],
        },
        0,
        1,
    );
    assert!(
        malformed_constant
            .compose(&Coordinates::identity(1))
            .is_none()
    );
    let overflowing = Coordinates::identity(1).restricted(
        AffineForm {
            constant: i64::MAX,
            coeffs: vec![1],
        },
        0,
        i64::MAX,
    );
    assert!(overflowing.complete_domain(&[2], &[2]).is_none());
    assert!(
        overflowing
            .compose(&Coordinates::access(
                0,
                &[],
                vec![AffineForm::constant(1, 0)]
            ))
            .is_none()
    );
}
