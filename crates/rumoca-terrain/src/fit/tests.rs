use super::*;

#[test]
fn all_weight_derivatives_match_central_differences() -> Result<()> {
    let mut model = Model {
        mean: [0.; 16],
        scale: [1.; 16],
        baseline: [0.25; 8],
        weights: (0..WEIGHTS).map(|i| (i as f64 - 70.) / 600.).collect(),
    };
    let x = std::array::from_fn(|i| 1. - i as f64 / 10.);
    let run = |m: &Model| m.sample(x, [1.2, 0.8]);
    let y = run(&model)?;
    assert_eq!(model.heights(x, true)?, y[..2]);
    assert!(y[0] >= y[1] && y[1] > 0.);
    for i in 0..WEIGHTS {
        let v = model.weights[i];
        model.weights[i] = v + 1e-6;
        let plus = run(&model)?[2];
        model.weights[i] = v - 1e-6;
        let minus = run(&model)?[2];
        model.weights[i] = v;
        assert!(
            ((plus - minus) / 2e-6 - y[i + 3]).abs() < 1e-7,
            "weight {i}"
        );
    }
    Ok(())
}
