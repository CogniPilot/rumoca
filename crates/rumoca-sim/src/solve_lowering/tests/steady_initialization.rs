use super::{SimOptions, compile, simulate_dae};

fn initial_only() -> SimOptions {
    SimOptions {
        t_end: 0.0,
        rtol: 1e-10,
        atol: 1e-10,
        ..Default::default()
    }
}

fn problem(rows: &str, rate: &str) -> std::sync::Arc<rumoca_ir_dae::Dae> {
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
                fx = homotopy(actual={rate}, simplified=1);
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
        let model = problem(rows, "3 - 2*x + y");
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
fn a_finite_pseudo_time_step_cannot_certify_an_infeasible_equilibrium() {
    let model = problem("der(y)=0; der(x)=0;", "1 + x*x + y*y");
    let error = simulate_dae(&model, &initial_only()).unwrap_err();
    assert!(
        error.to_string().contains("initial variable projection"),
        "{error}"
    );
}
