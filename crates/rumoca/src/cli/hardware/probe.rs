//! Measure the actual host-side Solve derivative executor on independent
//! checked models. These are separate from the hardware arithmetic sweeps.
use crate::Compiler;
use anyhow::{Result, ensure};
use rumoca_sim::{SimOptions, SimSolverMode, measure_derivative_rhs};

const SOURCE: &str = include_str!("DerivativeTiming.mo");

pub(super) fn measure() -> Result<String> {
    let mut probes = Vec::new();
    for name in ["Scalar", "Small", "Short", "Medium", "Long", "Large"] {
        probes.push(probe(name)?);
    }
    Ok(serde_json::to_string(&probes)?)
}

fn probe(name: &str) -> Result<serde_json::Value> {
    let class = format!("DerivativeTiming.{name}");
    let result = Compiler::new()
        .model(&class)
        .compile_str_dae(SOURCE, "DerivativeTiming.mo")?;
    let dae = result.dae.as_ref();
    let problem = rumoca_sim::lower_solve_problem(dae)
        .map_err(|e| anyhow::anyhow!("Lower timing probe: {e}"))?;
    let derivative = &problem.continuous.derivative_rhs;
    let width = derivative.len().map_err(|e| anyhow::anyhow!("{e:?}"))?;
    ensure!(width > 0, "Missing probe derivative");
    let opts = SimOptions {
        t_start: 0.,
        t_end: 1.,
        dt: Some(0.001),
        solver_mode: SimSolverMode::RkLike,
        ..Default::default()
    };
    let (result, timing) =
        measure_derivative_rhs(|| rumoca_sim::simulate_with_diagnostics_auto_nan_trace(dae, &opts));
    result.map_err(|e| anyhow::anyhow!("Measure timing probe: {e}"))?;
    let samples = super::warmed(&timing);
    ensure!(samples.len() >= 5, "Too few warm derivative observations");
    Ok(serde_json::json!({
        "scope": "rk-like/derivative/affine/f64",
        "width": width,
        "samples_ns": samples,
    }))
}

#[cfg(test)]
mod tests {
    #[test]
    fn measures_independent_scalar_and_vector_derivatives() {
        for (name, width) in [("Scalar", 1), ("Small", 8)] {
            let row = super::probe(name).unwrap();
            assert_eq!(row["width"], width);
            assert!(row["samples_ns"].as_array().unwrap().len() >= 5);
        }
    }
}
