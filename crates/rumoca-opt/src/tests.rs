use crate::{
    DifferentiableModel, GradientDescent, GradientMode, GradientStrategy, OptError,
    RhsMseObjective, TrainableSet, TrajectoryFit, rhs_mse_value_and_gradient,
};
use rumoca::Compiler;
use rumoca_solver::{SimOptions, SimSolverMode};

const LINEAR_FIT: &str = r#"
model LinearFit
  parameter Real a = 0.0;
  parameter Real b = 0.0;
  Real x(start = 2.0, fixed = true);
equation
  der(x) = a * x + b;
end LinearFit;
"#;

const OVERFLOW_GRADIENT: &str = r#"
model OverflowGradient
  parameter Real p = 1.0;
  Real x(start = 0.0, fixed = true);
equation
  der(x) = 1.0e155 * (p - 1.0);
end OverflowGradient;
"#;

const ARRAY_TRAINABLES: &str = r#"
model ArrayTrainables
  parameter Integer n = 2;
  parameter Real k[n] = {1.0, 2.0};
  Real x(start = 1.0, fixed = true);
equation
  der(x) = k[1] * x + k[2];
end ArrayTrainables;
"#;

const PARAMETER_DEPENDENCY: &str = r#"
model ParameterDependency
  parameter Real a = 1.0;
  parameter Real b = 2.0 * a;
  parameter Real c = 3.0;
  Real x(start = 1.0, fixed = true);
equation
  der(x) = b * x + c;
end ParameterDependency;
"#;

fn linear_model() -> DifferentiableModel {
    linear_model_with_options(&SimOptions::default())
}

fn linear_model_with_options(options: &SimOptions) -> DifferentiableModel {
    let result = Compiler::new()
        .model("LinearFit")
        .compile_str(LINEAR_FIT, "LinearFit.mo")
        .expect("LinearFit should compile");
    DifferentiableModel::from_dae_default(&result.dae, options)
        .expect("LinearFit should prepare for optimization")
}

#[test]
fn state_names_report_the_solver_states_in_state_order() {
    let model = linear_model();
    assert_eq!(model.state_names().expect("state names"), ["x"]);
    assert_eq!(model.state_names().unwrap().len(), model.state().len());
}

#[test]
fn reverse_rhs_mse_gradient_matches_analytic_linear_model() {
    let model = linear_model();
    let trainables = TrainableSet::by_names(&model, &["a", "b"]).expect("known trainables");
    let objective = RhsMseObjective::new(0.0, vec![5.0]);

    let report = rhs_mse_value_and_gradient(&model, &objective, &trainables, GradientMode::Reverse)
        .expect("reverse gradient should evaluate");

    assert_eq!(report.strategy, GradientStrategy::ReverseVjp);
    assert!((report.loss - 12.5).abs() < 1.0e-12);
    assert_eq!(report.trainable_names, ["a", "b"]);
    assert!((report.gradients[0] + 10.0).abs() < 1.0e-12);
    assert!((report.gradients[1] + 5.0).abs() < 1.0e-12);
}

#[test]
fn forward_and_reverse_rhs_mse_gradients_agree() {
    let model = linear_model();
    let trainables = TrainableSet::by_names(&model, &["a", "b"]).expect("known trainables");
    let objective = RhsMseObjective::new(0.0, vec![5.0]);

    let reverse =
        rhs_mse_value_and_gradient(&model, &objective, &trainables, GradientMode::Reverse)
            .expect("reverse gradient should evaluate");
    let forward =
        rhs_mse_value_and_gradient(&model, &objective, &trainables, GradientMode::Forward)
            .expect("forward gradient should evaluate");

    assert_eq!(forward.strategy, GradientStrategy::ForwardJacobian);
    assert_eq!(reverse.gradients.len(), forward.gradients.len());
    for (reverse, forward) in reverse.gradients.iter().zip(&forward.gradients) {
        assert!((reverse - forward).abs() < 1.0e-12);
    }
}

#[test]
fn reverse_rhs_mse_gradient_matches_the_modelica_ppo_loss() {
    let library = concat!(env!("CARGO_MANIFEST_DIR"), "/../../modelica/Rumoca");
    let standard = concat!(
        env!("CARGO_MANIFEST_DIR"),
        "/../../modelica/packs/RumPakStd"
    );
    // RumPakStd builds on the Modelica Standard Library, which CI's test legs
    // always provide; a missing copy fails here instead of skipping.
    let msl = concat!(
        env!("CARGO_MANIFEST_DIR"),
        "/../../target/msl/ModelicaStandardLibrary-4.1.0"
    );
    assert!(
        std::path::Path::new(msl).is_dir(),
        "MSL 4.1.0 missing at {msl}; run cargo xtask repo modelica-deps ensure"
    );
    let result = Compiler::new()
        .source_root(msl)
        .source_root(library)
        .source_root(standard)
        .model("RumPakStd.Tests.ReinforcementLearningTests.LossSlope")
        .compile_file(&format!("{standard}/Tests/ReinforcementLearningTests.mo"))
        .expect("the PPO loss should compile");
    let model = DifferentiableModel::from_dae_default(&result.dae, &SimOptions::default())
        .expect("the PPO loss should prepare for optimization");
    let trainables = TrainableSet::by_names(&model, &["logProbability"]).expect("log probability");
    let objective = RhsMseObjective::new(0.0, vec![0.0]);
    let reverse =
        rhs_mse_value_and_gradient(&model, &objective, &trainables, GradientMode::Reverse)
            .expect("the PPO loss should support reverse AD");
    assert_eq!(reverse.strategy, GradientStrategy::ReverseVjp);
    assert!((reverse.loss - 2.42).abs() < 1.0e-12);
    assert!((reverse.gradients[0] - 4.84).abs() < 1.0e-12);
}

#[test]
fn forward_gradient_keeps_artifacts_when_simulation_mode_is_rk_like() {
    let options = SimOptions {
        solver_mode: SimSolverMode::RkLike,
        ..SimOptions::default()
    };
    let model = linear_model_with_options(&options);
    let trainables = TrainableSet::by_names(&model, &["a", "b"]).expect("known trainables");
    let objective = RhsMseObjective::new(0.0, vec![5.0]);

    let report = rhs_mse_value_and_gradient(&model, &objective, &trainables, GradientMode::Forward)
        .expect("forward gradient should evaluate");

    assert_eq!(report.strategy, GradientStrategy::ForwardJacobian);
    assert!((report.gradients[0] + 10.0).abs() < 1.0e-12);
    assert!((report.gradients[1] + 5.0).abs() < 1.0e-12);
}

#[test]
fn reverse_rhs_mse_rejects_non_finite_gradient() {
    let result = Compiler::new()
        .model("OverflowGradient")
        .compile_str(OVERFLOW_GRADIENT, "OverflowGradient.mo")
        .expect("OverflowGradient should compile");
    let model = DifferentiableModel::from_dae_default(&result.dae, &SimOptions::default())
        .expect("OverflowGradient should prepare for optimization");
    let trainables = TrainableSet::by_names(&model, &["p"]).expect("known trainable");
    let objective = RhsMseObjective::new(0.0, vec![-1.0e154]);

    let error = rhs_mse_value_and_gradient(&model, &objective, &trainables, GradientMode::Reverse)
        .expect_err("reverse gradient should reject non-finite values");

    assert!(matches!(
        error,
        OptError::NonFinite {
            what: "gradient",
            ..
        }
    ));
}

#[test]
fn trainable_discovery_uses_independent_dae_parameters() {
    let result = Compiler::new()
        .model("ParameterDependency")
        .compile_str(PARAMETER_DEPENDENCY, "ParameterDependency.mo")
        .expect("ParameterDependency should compile");
    let model = DifferentiableModel::from_dae_default(&result.dae, &SimOptions::default())
        .expect("ParameterDependency should prepare for optimization");

    let names = model
        .parameter_slots()
        .iter()
        .map(|parameter| parameter.name.as_str())
        .collect::<Vec<_>>();

    assert_eq!(names, ["c"]);
    assert!(matches!(
        TrainableSet::by_names(&model, &["a"]),
        Err(OptError::UnknownTrainable { .. })
    ));
    assert!(matches!(
        TrainableSet::by_names(&model, &["b"]),
        Err(OptError::UnknownTrainable { .. })
    ));
}

/// Array parameters expose one trainable slot per scalar, and the `Integer`
/// dimension parameter `n` stays out of the trainable set.
///
/// `n` reaches the lowered parameter vector like every other declared
/// parameter, so trainable discovery has to reject it on its value type: MLS
/// §3.8.3 makes `Integer` parameters discrete-valued, a gradient with respect to
/// `n` is undefined, and `n` is additionally the dimension the model was
/// lowered with.
#[test]
fn trainable_discovery_exposes_array_parameter_scalars() {
    let result = Compiler::new()
        .model("ArrayTrainables")
        .compile_str(ARRAY_TRAINABLES, "ArrayTrainables.mo")
        .expect("ArrayTrainables should compile");
    let model = DifferentiableModel::from_dae_default(&result.dae, &SimOptions::default())
        .expect("ArrayTrainables should prepare for optimization");

    let names = model
        .parameter_slots()
        .iter()
        .map(|parameter| parameter.name.as_str())
        .collect::<Vec<_>>();

    assert_eq!(names, ["k[1]", "k[2]"]);
    assert!(
        !names.contains(&"n"),
        "the Integer dimension parameter is not trainable: {names:?}"
    );
    assert!(
        matches!(
            TrainableSet::by_names(&model, &["n"]),
            Err(OptError::UnknownTrainable { .. })
        ),
        "requesting the Integer dimension parameter as a trainable must fail"
    );
    let trainables =
        TrainableSet::by_names(&model, &["k[1]", "k[2]"]).expect("array scalar trainables");
    assert_eq!(trainables.len(), 2);
}

#[test]
fn gradient_descent_reduces_rhs_mse_loss() {
    let mut model = linear_model();
    let trainables = TrainableSet::by_names(&model, &["a", "b"]).expect("known trainables");
    let objective = RhsMseObjective::new(0.0, vec![5.0]);

    let report = GradientDescent::new(0.05, 20)
        .with_gradient_mode(GradientMode::Reverse)
        .optimize_rhs_mse(&mut model, &objective, &trainables)
        .expect("gradient descent should run");

    let initial = report.initial_loss().expect("initial loss");
    let final_loss = report.final_loss().expect("final loss");
    assert!(
        final_loss < initial * 0.05,
        "initial={initial}, final={final_loss}"
    );
    assert!(
        (model.parameter_value("a").expect("a") * 2.0 + model.parameter_value("b").expect("b")
            - 5.0)
            .abs()
            < 0.8
    );
}

const DECAY: &str = r#"
model Decay
  parameter Real a = 1.0;
  Real x(start = 1.0, fixed = true);
equation
  der(x) = -a * x;
end Decay;
"#;

/// Gradient descent on the adjoint gradient of a least-squares trajectory loss
/// recovers the decay rate that generated synthetic measurements.
#[test]
fn gradient_descent_fits_a_decay_rate_to_measured_trajectory() {
    let result = Compiler::new()
        .model("Decay")
        .compile_str(DECAY, "Decay.mo")
        .expect("Decay should compile");
    let options = SimOptions {
        t_end: 1.0,
        rtol: 1.0e-8,
        atol: 1.0e-10,
        ..SimOptions::default()
    };
    let mut model = DifferentiableModel::from_dae_default(&result.dae, &options)
        .expect("Decay should prepare for optimization");
    let trainables = TrainableSet::by_names(&model, &["a"]).expect("known trainable");

    // Measurements of x(t) = exp(-2 t), the model with a = 2.
    let times: Vec<f64> = (0..=50).map(|index| f64::from(index) / 50.0).collect();
    let measured: Vec<f64> = times.iter().map(|t| (-2.0 * t).exp()).collect();
    let series = rumoca_sim::DataSeries::new(times, measured).expect("measurements");
    let fit = TrajectoryFit::new(options, vec![("x".to_string(), series)]);

    let report = GradientDescent::new(8.0, 30)
        .fit_trajectory(&result.dae, &mut model, &fit, &trainables)
        .expect("trajectory fit should run");

    let initial = report.initial_loss().expect("initial loss");
    let final_loss = report.final_loss().expect("final loss");
    assert!(
        final_loss < initial * 1.0e-3,
        "initial={initial}, final={final_loss}"
    );
    let fitted = report.final_parameters().expect("final parameters")[0];
    assert!((fitted - 2.0).abs() < 0.05, "fitted a = {fitted}");
    assert!((model.parameter_value("a").expect("a") - fitted).abs() < 1.0e-12);
    assert_eq!(report.trainable_names, ["a"]);
}

#[test]
fn trajectory_fit_rejects_a_non_positive_learning_rate() {
    let result = Compiler::new()
        .model("Decay")
        .compile_str(DECAY, "Decay.mo")
        .expect("Decay should compile");
    let mut model = DifferentiableModel::from_dae_default(&result.dae, &SimOptions::default())
        .expect("Decay should prepare for optimization");
    let trainables = TrainableSet::by_names(&model, &["a"]).expect("known trainable");
    let fit = TrajectoryFit::new(SimOptions::default(), Vec::new());

    let error = GradientDescent::new(0.0, 1)
        .fit_trajectory(&result.dae, &mut model, &fit, &trainables)
        .expect_err("a zero learning rate is invalid");
    assert!(matches!(error, OptError::NonFinite { .. }));

    let error = GradientDescent::new(1.0, 1)
        .fit_trajectory(&result.dae, &mut model, &fit, &trainables)
        .expect_err("a fit with no measurement has no objective");
    assert!(matches!(error, OptError::Trajectory(_)));
}

#[test]
fn user_guide_rhs_fit_uses_the_authored_neural_model() {
    use crate as rumoca_opt;
    let compiled = Compiler::new()
        .model("NeuralODETensor")
        .compile_str(
            include_str!("../../../examples/models/NeuralODETensor.mo"),
            "NeuralODETensor.mo",
        )
        .expect("the documented neural model compiles");
    let target_derivatives = vec![0.0, 0.0];
    // ANCHOR: guide-rhs-fit
    let mut model = rumoca_opt::DifferentiableModel::from_dae_default(
        &compiled.dae,
        &rumoca_solver::SimOptions::default(),
    )
    .expect("prepare the compiled neural model");
    let trainables = rumoca_opt::TrainableSet::by_names(&model, &["b1[1]", "bmid[1]"])
        .expect("select the documented independent network biases");
    let objective = rumoca_opt::RhsMseObjective::new(0.0, target_derivatives);
    let gradient = rumoca_opt::rhs_mse_value_and_gradient(
        &model,
        &objective,
        &trainables,
        rumoca_opt::GradientMode::Auto,
    )
    .expect("differentiate the neural RHS fitting objective");
    // ANCHOR_END: guide-rhs-fit
    assert_eq!(gradient.gradients.len(), 2);
    assert_eq!(gradient.trainable_names, ["b1[1]", "bmid[1]"]);
    assert!(gradient.loss.is_finite());
    assert!(gradient.gradients.iter().all(|value| value.is_finite()));
    assert!(gradient.gradients.iter().all(|value| value.abs() > 1e-12));
    assert!(matches!(
        TrainableSet::by_names(&model, &["W1[1,1]"]),
        Err(OptError::UnknownTrainable { .. })
    ));
    let slots = ["b1[1]", "bmid[1]"].map(|name| {
        model
            .parameter_slots()
            .iter()
            .find(|parameter| parameter.name == name)
            .expect("the canonical parameter owner issues this independent bias")
            .slot
    });
    assert_eq!(gradient.trainable_slots, slots);
    let before = slots.map(|slot| model.parameters()[slot]);
    let loss = |model: &DifferentiableModel| {
        let rhs = model.eval_rhs(0.0).expect("evaluate the actual neural RHS");
        rhs.iter().map(|value| value * value).sum::<f64>() / (2.0 * rhs.len() as f64)
    };
    for (index, slot) in slots.iter().copied().enumerate() {
        let step = 1e-5;
        model.params_mut()[slot] = before[index] + step;
        let plus = loss(&model);
        model.params_mut()[slot] = before[index] - step;
        let minus = loss(&model);
        model.params_mut()[slot] = before[index];
        let expected = (plus - minus) / (2.0 * step);
        assert!(
            (gradient.gradients[index] - expected).abs() <= 1e-6 * (1.0 + expected.abs()),
            "bias {index}: actual={}, finite difference={expected}",
            gradient.gradients[index]
        );
    }
    let fitted = GradientDescent::new(1e-3, 2)
        .optimize_rhs_mse(&mut model, &objective, &trainables)
        .expect("update the actual neural bias parameters");
    assert!(
        fitted.final_loss().expect("final loss") < fitted.initial_loss().expect("initial loss")
    );
    for (index, slot) in slots.iter().copied().enumerate() {
        let after = model.parameters()[slot];
        assert!(after.is_finite() && after != before[index]);
    }
}

#[test]
fn trainables_cannot_be_used_with_foreign_same_shape_model() {
    let a = linear_model();
    let mut b = linear_model();
    let set = TrainableSet::all(&a).unwrap();
    let objective = RhsMseObjective::new(0.0, vec![5.0]);
    let before = b.parameters().to_vec();
    for mode in [GradientMode::Forward, GradientMode::Reverse] {
        assert!(matches!(
            rhs_mse_value_and_gradient(&b, &objective, &set, mode),
            Err(OptError::ForeignModel)
        ));
        assert!(matches!(
            GradientDescent::new(1.0, 1)
                .with_gradient_mode(mode)
                .optimize_rhs_mse(&mut b, &objective, &set),
            Err(OptError::ForeignModel)
        ));
    }
    assert_eq!(b.parameters(), before);
}

#[test]
fn trajectory_fit_refuses_different_dae_even_with_same_parameter_names() {
    let a = Compiler::new()
        .model("LinearFit")
        .compile_str(LINEAR_FIT, "LinearFit.mo")
        .unwrap();
    let source = LINEAR_FIT.replace("a * x + b", "a * x - b");
    let b = Compiler::new()
        .model("LinearFit")
        .compile_str(&source, "LinearFit.mo")
        .unwrap();
    let opts = SimOptions::default();
    let mut model = DifferentiableModel::from_dae_default(&a.dae, &opts).unwrap();
    let set = TrainableSet::all(&model).unwrap();
    let before = model.parameters().to_vec();
    let fit = TrajectoryFit::new(opts, Vec::new());
    assert!(matches!(
        GradientDescent::new(1.0, 1).fit_trajectory(&b.dae, &mut model, &fit, &set),
        Err(OptError::ForeignModel)
    ));
    assert_eq!(model.parameters(), before);
}

#[test]
fn failed_rhs_candidate_retains_the_last_accepted_parameter_point() {
    let source = Compiler::new()
        .model("OverflowGradient")
        .compile_str(OVERFLOW_GRADIENT, "OverflowGradient.mo")
        .unwrap();
    let mut model =
        DifferentiableModel::from_dae_default(&source.dae, &SimOptions::default()).unwrap();
    let trainables = TrainableSet::all(&model).unwrap();
    let before = model.parameters().to_vec();
    let fail = GradientDescent::new(1e150, 1).optimize_rhs_mse(
        &mut model,
        &RhsMseObjective::new(0.0, vec![-1.0]),
        &trainables,
    );
    assert!(fail.is_err());
    assert_eq!(model.parameters(), before);
}
