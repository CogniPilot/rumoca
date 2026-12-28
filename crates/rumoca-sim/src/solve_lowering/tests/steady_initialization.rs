use super::{SimOptions, compile, simulate_dae};

fn initial_only() -> SimOptions {
    SimOptions {
        t_end: 0.0,
        rtol: 1e-10,
        atol: 1e-10,
        ..Default::default()
    }
}

fn problem(rows: &str, actual: &str, simplified: &str) -> std::sync::Arc<rumoca_ir_dae::Dae> {
    compile(
        &format!(
            r#"model SteadyFlow
                Real x(start=0.5);
                Real y(start=1);
                Real fx;
                Real fy;
              initial equation
                {rows}
              equation
                fx = homotopy(actual={actual}, simplified={simplified});
                fy = x - 2*y;
                der(x) = fx;
                der(y) = fy;
              end SteadyFlow;"#
        ),
        "SteadyFlow",
    )
}

#[test]
fn steady_equations_with_an_infeasible_simplified_endpoint_use_actual_rates() {
    for rows in ["der(y)=0; der(x)=0;", "der(x)=0; der(y)=0;"] {
        let model = problem(rows, "3 - 2*x + y", "1");
        let result = simulate_dae(&model, &initial_only())
            .expect("the actual system has a unique equilibrium");
        for (name, expected) in [("x", 2.0), ("y", 1.0), ("fx", 0.0), ("fy", 0.0)] {
            let column = result.names.iter().position(|n| n == name).unwrap();
            let initial = result.data[column][0];
            assert!(
                (initial - expected).abs() < 1e-8,
                "{rows} {name} = {initial}"
            );
        }
    }
}

#[test]
fn feasible_simplification_selects_its_equilibrium_even_when_the_seed_is_positive() {
    // At equilibrium y = x/2. The actual rate vanishes at both +1 and -1,
    // but only -1 satisfies the simplified rate throughout the sweep.
    let model = problem("der(x)=0; der(y)=0;", "1 - x*x + y - x/2", "x + 1");
    let result = simulate_dae(&model, &initial_only()).expect("feasible negative branch");
    let x = result.names.iter().position(|name| name == "x").unwrap();
    assert!((result.data[x][0] + 1.0).abs() < 1e-8);
}

#[test]
fn a_finite_pseudo_time_step_cannot_certify_an_infeasible_equilibrium() {
    let model = problem("der(y)=0; der(x)=0;", "1 + x*x + y*y", "1");
    let error = simulate_dae(&model, &initial_only()).unwrap_err();
    assert!(
        error.to_string().contains("initial variable projection"),
        "{error}"
    );
}
