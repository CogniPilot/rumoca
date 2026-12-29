use super::*;
use crate::measure::{Accuracy, Phase, median};
use crate::problems::Pattern;

#[test]
fn fixtures_have_two_different_operators_and_known_solutions() {
    let mut families = [0; 3];
    for case in cases() {
        families[case.family as usize] += 1;
        let p = case.make();
        assert!(p.coordinates.windows(2).all(|w| {
            let [(i, j), (k, l)] = [w[0], w[1]];
            (j, i) < (l, k)
        }));
        assert_ne!(p.samples[0].coefficients, p.samples[1].coefficients);
        for sample in &p.samples {
            Accuracy::default().check(&p, sample, &sample.exact);
            if case.pattern != Pattern::RankDeficient {
                continue;
            }
            let (m, n) = (case.rows, case.columns);
            let a = &sample.coefficients;
            if m < n {
                assert!((0..n).all(|c| a[c * m] == a[c * m + m - 1]));
            } else {
                assert_eq!(a[..m], a[m * (n - 1)..]);
            }
        }
    }
    assert_eq!(families, [17, 21, 20]);
}

#[test]
fn every_family_runs_its_own_backends_in_the_expected_phases() {
    for family in [Family::DenseLu, Family::SparseLu, Family::ThinSvd] {
        let p = cases()
            .into_iter()
            .find(|c| c.family == family && c.rows > 2)
            .unwrap()
            .make();
        let rows = compare(&p, &mut participants(&p), 2, Some(2));
        let sparse = family == Family::SparseLu;
        assert_eq!(rows.len(), if sparse { 4 } else { 3 });
        assert_eq!(rows[0].phase == Phase::Setup, sparse);
        let names = if sparse {
            vec!["Rumoca", "Faer"]
        } else {
            vec!["Rumoca", "Faer", "nalgebra"]
        };
        for row in rows {
            assert_eq!(row.repeats, 2);
            assert_eq!(
                row.participants.iter().map(|b| b.name).collect::<Vec<_>>(),
                names
            );
            let rumoca = row.participants[0].median_ns;
            for result in row.participants {
                assert_eq!(result.samples_ns.len(), 2);
                assert_eq!(result.median_ns, median(&result.samples_ns));
                assert_eq!(result.speedup, result.median_ns / rumoca);
            }
        }
    }
}

#[test]
fn medians_keep_the_middle_pair_in_even_rounds() {
    assert_eq!(median(&[5., 3., 7.]), 5.);
    assert_eq!(median(&[10., 1., 7., 5.]), 6.);
}

#[test]
#[should_panic(expected = "non-finite solution")]
fn reject_nonfinite_values_before_measuring() {
    let p = cases()[0].make();
    Accuracy::default().check(&p, &p.samples[0], &[f64::NAN]);
}

#[test]
#[should_panic(expected = "incorrect solution")]
fn reject_an_inexact_solution_even_if_all_backends_agree() {
    let p = cases()[0].make();
    Accuracy::default().check(&p, &p.samples[0], &[0.]);
}
