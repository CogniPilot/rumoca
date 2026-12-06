//! The backend's work accounting: diffsol's statistics restart with each method,
//! and the backend replaces its method at every (re)initialization.

use diffsol::ode_solver::bdf::BdfStatistics;
use rumoca_solver::fmi_me::MeWorkCounts;

use super::{WorkTotals, counts_of};

fn statistics(
    setups: usize,
    steps: usize,
    error_fails: usize,
    iterations: usize,
    newton_fails: usize,
) -> BdfStatistics {
    BdfStatistics {
        number_of_linear_solver_setups: setups,
        number_of_steps: steps,
        number_of_error_test_failures: error_fails,
        number_of_nonlinear_solver_iterations: iterations,
        number_of_nonlinear_solver_fails: newton_fails,
    }
}

#[test]
fn diffsol_statistics_map_onto_work_counts() {
    assert_eq!(
        counts_of(&statistics(3, 10, 2, 25, 1)),
        MeWorkCounts {
            steps: 10,
            // an error-test failure and a failed Newton solve each reject an attempt
            rejected_steps: 3,
            factorizations: 3,
            newton_iterations: 25,
            newton_failures: 1,
            ..MeWorkCounts::default()
        }
    );
}

#[test]
fn totals_keep_replaced_methods_and_count_host_calls_across_them() {
    let mut totals = WorkTotals::default();
    totals.calls.rhs.set(7);
    totals.calls.jacobian_products.set(2);
    // The first method did 10 steps; an event replaces it; the next has done 4.
    totals.replace_method(counts_of(&statistics(3, 10, 2, 25, 1)));
    totals.calls.rhs.set(12);
    let total = totals.total(counts_of(&statistics(1, 4, 0, 9, 0)));
    assert_eq!(
        total,
        MeWorkCounts {
            steps: 14,
            rejected_steps: 3,
            rhs_evaluations: 12,
            jacobian_products: 2,
            factorizations: 4,
            newton_iterations: 34,
            newton_failures: 1,
        }
    );
}
