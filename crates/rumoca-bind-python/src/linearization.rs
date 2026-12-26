use pyo3::prelude::*;
use rumoca_sim::Linearization as StateSpace;

/// Named state-space matrices and the operating point used to compute them.
#[pyclass(module = "rumoca")]
pub struct Linearization {
    #[pyo3(get)]
    model: String,
    #[pyo3(get)]
    t: f64,
    #[pyo3(get)]
    states: Vec<String>,
    #[pyo3(get)]
    inputs: Vec<String>,
    #[pyo3(get)]
    outputs: Vec<String>,
    #[pyo3(get)]
    state_values: Vec<f64>,
    #[pyo3(get)]
    input_values: Vec<f64>,
    #[pyo3(get, name = "A")]
    a: Vec<Vec<f64>>,
    #[pyo3(get, name = "B")]
    b: Vec<Vec<f64>>,
    #[pyo3(get, name = "C")]
    c: Vec<Vec<f64>>,
    #[pyo3(get, name = "D")]
    d: Vec<Vec<f64>>,
}

impl Linearization {
    pub(crate) fn new(model: String, matrices: StateSpace) -> Self {
        let StateSpace {
            t,
            states,
            inputs,
            outputs,
            state_values,
            input_values,
            a,
            b,
            c,
            d,
        } = matrices;
        Self {
            model,
            t,
            states,
            inputs,
            outputs,
            state_values,
            input_values,
            a,
            b,
            c,
            d,
        }
    }
}
