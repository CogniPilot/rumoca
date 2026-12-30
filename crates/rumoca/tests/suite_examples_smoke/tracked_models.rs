//! Actual shared examples run in the existing library-staged example CI lane.

use std::{collections::BTreeSet, fs, path::PathBuf};

use rumoca::{CompilationResult, Compiler};
use rumoca_sim::{SimOptions, SimResult, SimSolverMode, simulate_with_diagnostics};
use rumoca_solver::SimExecutionPolicy;

#[derive(Copy, Clone)]
enum DemoLibrary {
    Msl,
    Rumoca,
}

// File, standalone demo entrypoint, optional source root. Circuit's component models
// are exercised by Circuit.Test; they are not standalone connected circuits.
const EXAMPLES: &[(&str, &str, Option<DemoLibrary>)] = &[
    ("ACA01.mo", "ACA01", Some(DemoLibrary::Rumoca)),
    ("ACA01Guide.mo", "ACA01Guide", None),
    ("ACA02.mo", "ACA02", Some(DemoLibrary::Rumoca)),
    ("ACA05.mo", "ACA05", None),
    ("Ball.mo", "Ball", None),
    ("BouncingBall.mo", "BouncingBall.Sensitivities", None),
    ("BouncingBall.mo", "BouncingBall.Comparison", None),
    ("CantileverBuckling.mo", "CantileverBuckling", None),
    ("Circuit.mo", "Circuit.Test", None),
    (
        "ContactSensitivity.mo",
        "ContactSensitivity.Comparison",
        Some(DemoLibrary::Rumoca),
    ),
    ("FmiTensorDecay.mo", "FmiTensorDecay", None),
    ("GalecCounter.mo", "GalecCounter", None),
    ("KalmanFilter.mo", "KalmanFilter", Some(DemoLibrary::Rumoca)),
    ("NeuralLatentOscillator.mo", "NeuralLatentOscillator", None),
    ("NeuralODEBackprop.mo", "NeuralODEBackprop", None),
    ("NeuralODEBackprop.mo", "NeuralODEBackprop1k", None),
    ("NeuralODETensor.mo", "NeuralODETensor", None),
    ("NeuralODETensor.mo", "NeuralODETensor100k", None),
    ("NeuralPredatorPrey.mo", "NeuralPredatorPrey", None),
    ("PIDMSL.mo", "PIDMSL", Some(DemoLibrary::Msl)),
    ("SwitchedRLC.mo", "SwitchedRLC", None),
    (
        "SwitchedRLC_MSL.mo",
        "SwitchedRLC_MSL",
        Some(DemoLibrary::Msl),
    ),
    ("SympyDecay.mo", "SympyDecay", None),
];

fn repository_root() -> PathBuf {
    PathBuf::from(env!("CARGO_MANIFEST_DIR")).join("../..")
}

fn required_msl_root() -> PathBuf {
    let root = repository_root();
    let text = fs::read_to_string(root.join("examples/modelica_dependencies.toml"))
        .expect("tracked library dependency manifest");
    let manifest: toml::Value = toml::from_str(&text).expect("library dependency TOML");
    let msl = &manifest["libraries"]["msl"];
    let cache = root.join(msl["cache_dir"].as_str().expect("MSL cache directory"));
    let required = msl["required_files"]
        .as_array()
        .expect("MSL required files");
    assert!(!required.is_empty(), "MSL has explicit required files");
    for file in required {
        let path = cache.join(file.as_str().expect("required MSL file path"));
        assert!(
            path.is_file(),
            "required pinned MSL fixture is missing: {}; run cargo xtask repo modelica-deps ensure",
            path.display()
        );
    }
    cache
}

fn compile(name: &str) -> Result<CompilationResult, String> {
    let &(file, _, library) = EXAMPLES
        .iter()
        .find(|(_, model, _)| *model == name)
        .expect("the requested model belongs to the explicit tracked roster");
    let mut compiler = Compiler::new().model(name);
    if let Some(library) = library {
        let root = match library {
            DemoLibrary::Msl => required_msl_root(),
            DemoLibrary::Rumoca => repository_root().join("modelica/Rumoca"),
        };
        compiler = compiler.source_root(root.to_str().expect("library root path is UTF-8"));
    }
    let path = repository_root().join("examples/models").join(file);
    assert!(path.is_file(), "required tracked source {}", path.display());
    compiler
        .compile_file(path.to_str().expect("tracked model path is UTF-8"))
        .map_err(|error| format!("{name}: {error}"))
}

#[test]
fn every_tracked_shared_model_demo_compiles_with_its_authored_defaults() {
    let expected: BTreeSet<_> = EXAMPLES
        .iter()
        .map(|(file, _, _)| (*file).to_owned())
        .collect();
    let actual: BTreeSet<_> = fs::read_dir(repository_root().join("examples/models"))
        .expect("tracked models directory")
        .map(|entry| entry.expect("tracked model entry").file_name())
        .map(|name| {
            name.into_string()
                .expect("tracked model filenames are UTF-8")
        })
        .filter(|name| name.ends_with(".mo"))
        .collect();
    assert_eq!(
        actual, expected,
        "new files require explicit demo expectations"
    );
    assert_eq!(expected.len(), 20);
    assert_eq!(EXAMPLES.len(), 23);
    let mut failures = Vec::new();
    for &(_, name, _) in EXAMPLES {
        match compile(name) {
            Ok(compiled) if compiled.is_balanced() => {
                eprintln!("[tracked-example] {name}: checked balanced compilation passed");
            }
            Ok(compiled) => failures.push(format!("{name}: balance {}", compiled.balance())),
            Err(error) => failures.push(error),
        }
    }
    assert!(
        failures.is_empty(),
        "tracked examples failed:\n{}",
        failures.join("\n")
    );
}

fn simulate(name: &str, end: f64) -> (SimResult, SimOptions) {
    let (result, options) = simulate_by(SimSolverMode::RkLike, name, end);
    // Only BDF keeps work statistics, so none here means RK45 ran.
    assert_eq!(result.work_counts, None, "{name} ran the method it names");
    (result, options)
}

fn simulate_by(solver_mode: SimSolverMode, name: &str, end: f64) -> (SimResult, SimOptions) {
    let compiled = compile(name).unwrap_or_else(|error| panic!("{error}"));
    let options = SimOptions {
        execution_policy: SimExecutionPolicy::Interpreter,
        solver_mode,
        t_end: end,
        dt: Some(0.01),
        rtol: 1e-9,
        atol: 1e-9,
        ..SimOptions::default()
    };
    let result = simulate_with_diagnostics(&compiled.dae, &options)
        .unwrap_or_else(|error| panic!("actual {name} simulates: {error:?}"));
    assert!(result.termination.is_none(), "{name} ended early");
    assert!(!result.times.is_empty());
    assert_eq!(result.times[0], 0.0);
    assert_eq!(*result.times.last().unwrap(), end);
    assert!(result.times.iter().all(|time| time.is_finite()));
    assert!(result.times.windows(2).all(|pair| pair[0] <= pair[1]));
    (result, options)
}

fn assert_curve(
    result: &SimResult,
    options: &SimOptions,
    name: &str,
    expected: impl Fn(f64) -> f64,
) {
    assert_curve_within(result, name, expected, |expected| {
        20.0 * (options.atol + options.rtol * expected.abs())
    });
}

fn assert_curve_within(
    result: &SimResult,
    name: &str,
    expected: impl Fn(f64) -> f64,
    bound: impl Fn(f64) -> f64,
) {
    let index = result
        .names
        .iter()
        .position(|column| column == name)
        .unwrap_or_else(|| panic!("actual trace must contain {name}: {:?}", result.names));
    let values = &result.data[index];
    assert_eq!(
        values.len(),
        result.times.len(),
        "rectangular trace for {name}"
    );
    for (&time, &actual) in result.times.iter().zip(values) {
        let expected = expected(time);
        let bound = bound(expected);
        assert!(
            actual.is_finite() && expected.is_finite() && (actual - expected).abs() <= bound,
            "{name}({time})={actual}, expected {expected}, bound {bound}"
        );
    }
}

#[test]
fn actual_decay_examples_follow_independent_scalar_and_tensor_exponentials() {
    let (scalar, options) = simulate("SympyDecay", 0.1);
    assert_curve(&scalar, &options, "x", |time| (-0.5 * time).exp());
    let (tensor, options) = simulate("FmiTensorDecay", 0.1);
    assert_curve(&tensor, &options, "x[1]", |time| (-0.5 * time).exp());
    assert_curve(&tensor, &options, "x[2]", |time| (-time).exp());
}

// From rest, the speed at ground level on arc n is e^n w and the total
// impulse per unit mass is b_n w. Differentiate velocity and energy on that
// arc independently of the event-time update. Either side of a jump can
// occur at the same time, so the recorded count selects the arc.
fn verify_bouncing_ball(result: &SimResult) {
    let column = |name: &str| {
        let index = result.names.iter().position(|x| x == name).unwrap();
        &result.data[index]
    };
    let g = 9.81_f64;
    let e = 0.8_f64;
    let w = (2.0 * g * 5.0).sqrt();
    let mut count = 0;
    for (i, &t) in result.times.iter().enumerate() {
        let n = column("impacts")[i] as i32;
        let scale = e.powi(n);
        let b = (1.0 + e) * (1.0 - scale) / (1.0 - e);
        let v = b * w - g * t;
        let close = |name: &str, actual: f64, expected: f64| {
            assert!(
                (actual - expected).abs() < 1e-8,
                "{name} at {t} on arc {n}: {actual}, expected {expected}"
            );
        };
        if n != count {
            assert_eq!(n, count + 1);
            close("impact time", t, (b - scale) * w / g);
            count = n;
        }
        for (name, value) in [
            ("h", ((scale * w).powi(2) - v * v) / (2.0 * g)),
            ("v", v),
            ("dh_dh0", scale * scale - v * b / w),
            ("dv_dh0", b * g / w),
            ("dh_dv0", -v / g),
            ("dv_dv0", 1.0),
            ("dT_dh0", if n == 0 { 0.0 } else { (b - scale) / w }),
            ("dT_dv0", if n == 0 { 0.0 } else { 1.0 / g }),
        ] {
            close(name, column(name)[i], value);
        }
    }
    assert_eq!(count, 7);
}

#[test]
fn bouncing_ball_sensitivities_follow_all_seven_impacts() {
    let (standalone, _) = simulate("BouncingBall.Sensitivities", 7.0);
    verify_bouncing_ball(&standalone);
    let (comparison, _) = simulate("BouncingBall.Comparison", 7.0);
    verify_bouncing_ball(&comparison);
    assert_eq!(value_after(&comparison, "higher.impacts", 7.0), 6.0);
    assert_eq!(value_after(&comparison, "faster.impacts", 7.0), 7.0);
    // At equal impact counts the finite change in launch speed changes
    // the accumulated impulse through the first impact speed sqrt(w² + Δv²).
    let delta = 0.1_f64;
    let w = (2.0 * 9.81_f64 * 5.0).sqrt();
    let impulse = 1.8 * (1.0 - 0.8_f64.powi(7)) / 0.2;
    let slope = 1.0 + impulse * delta / (w.hypot(delta) + w);
    assert!((value_after(&comparison, "fd_v_v0", 7.0) - slope).abs() < 1e-8);
}

/// The contact of ContactSensitivity.Comparison, computed independently: a
/// unit mass touches down after gap/|speed|, then rides the spring and damper
/// x'' = -k x - b x' from x = 0, x' = speed until the compressive force
/// k x + b x' vanishes, and flies freely to the 20 ms clock. Returns the
/// time in contact and the state at release.
fn contact_release(speed: f64) -> (f64, f64, f64) {
    let (k, b) = (90000.0_f64, 120.0_f64);
    let decay = b / 2.0;
    let frequency = (k - decay * decay).sqrt();
    let state = |time: f64| {
        let envelope = speed * (-decay * time).exp();
        let (sin, cos) = (frequency * time).sin_cos();
        (
            envelope * sin / frequency,
            envelope * (cos - decay / frequency * sin),
        )
    };
    let force = |time: f64| {
        let (x, v) = state(time);
        k * x + b * v
    };
    // Compressive from touchdown, and positive again within half a period.
    let (mut low, mut high) = (1e-9, std::f64::consts::PI / frequency);
    assert!(force(low) < 0.0 && force(high) > 0.0);
    for _ in 0..200 {
        let middle = 0.5 * (low + high);
        if force(middle) < 0.0 {
            low = middle;
        } else {
            high = middle;
        }
    }
    let (x, v) = state(high);
    (high, x, v)
}

#[test]
fn contact_sensitivity_relocates_the_contact_it_differentiates() {
    let (result, _) = simulate("ContactSensitivity.Comparison", 0.02);
    let (gap, speed, period) = (0.004_f64, -1.0_f64, 0.020_f64);
    let touchdown = gap / -speed;
    let (duration, x, v) = contact_release(speed);
    let release = touchdown + duration;
    let close = |name: &str, expected: f64, bound: f64| {
        let actual = value_after(&result, name, 0.0);
        assert!(
            (actual - expected).abs() <= bound,
            "{name}: {actual}, expected {expected}"
        );
    };
    // The example stops refining release at a force residual of 1e-9,
    // which the force rate near 5e4 per second turns into about 2e-14 s.
    close("trace[1]", x + v * (period - release), 1e-12);
    close("trace[2]", v, 1e-10);
    close("trace[3]", touchdown, 1e-14);
    close("trace[4]", release, 1e-12);
    // A larger gap delays the whole contact by the change over |speed|, so
    // only the final free flight is shorter, at the release speed.
    close("fromGap[1]", -v / -speed, 1e-9);
    close("fromGap[2]", 0.0, 1e-9);
    close("fdGap[1]", -v / -speed, 1e-7);
    // The values the guide prints.
    close("trace[4]", 0.013317848, 5e-10);
    close("fromGap[1]", -0.571740, 5e-7);
    close("frozen[1]", -0.938716, 5e-7);
    close("frozen[2]", -68.6088, 5e-5);
}

#[test]
fn actual_ball_follows_free_fall_before_its_first_impact() {
    let (result, options) = simulate("Ball", 0.1);
    assert_curve(&result, &options, "x", |time| {
        10.0 + time - 0.5 * 9.81 * time * time
    });
    assert_curve(&result, &options, "v", |time| 1.0 - 9.81 * time);
}

#[test]
fn actual_circuit_follows_its_independent_rc_charging_curve() {
    let (result, options) = simulate("Circuit.Test", 0.1);
    assert_curve(&result, &options, "cap.v", |time| {
        5.0 * (1.0 - (-40.0 * time).exp())
    });
}

/// Authored L=1, C=0.001 and R=100 give V''+10V'+1000V=1000Vs, with the 24 V
/// step at 0.5.
fn switched_rlc_voltage(time: f64) -> f64 {
    if time <= 0.5 {
        return 0.0;
    }
    let elapsed = time - 0.5;
    let frequency = 975.0_f64.sqrt();
    24.0 * (1.0
        - (-5.0 * elapsed).exp()
            * ((frequency * elapsed).cos() + 5.0 / frequency * (frequency * elapsed).sin()))
}

#[test]
fn actual_local_switched_rlc_follows_the_independent_voltage_step_response() {
    let (result, options) = simulate("SwitchedRLC", 0.6);
    assert_curve(&result, &options, "V", switched_rlc_voltage);
}

/// BDF controls the error of one step, so the global bound follows from the
/// steps it took. Between events an error (v, i) obeys the source-free circuit,
/// whose energy C*v^2 + L*i^2 only falls: an error once made never grows in
/// the norm sqrt(v^2 + L/C*i^2). An accepted step has a root mean square error
/// of at most one tolerance over the two states, which is at most
/// sqrt(2)*max(tol_v, sqrt(L/C)*tol_i) in that norm.
#[test]
fn bdf_switched_rlc_stays_within_its_accumulated_step_tolerances() {
    let (result, options) = simulate_by(SimSolverMode::Bdf, "SwitchedRLC", 0.6);
    let steps = result
        .work_counts
        .expect("a BDF run reports its work")
        .steps;
    let tolerance = |name: &str| {
        let index = result
            .names
            .iter()
            .position(|column| column == name)
            .unwrap_or_else(|| panic!("actual trace must contain {name}: {:?}", result.names));
        let peak = result.data[index]
            .iter()
            .fold(0.0_f64, |peak, value| peak.max(value.abs()));
        options.atol + options.rtol * peak
    };
    let impedance = 1000.0_f64.sqrt();
    let step = 2.0_f64.sqrt() * tolerance("V").max(impedance * tolerance("i_L"));
    let bound = steps as f64 * step;
    assert_curve_within(&result, "V", switched_rlc_voltage, |_| bound);
}

/// The value a held output shows just after `time`.
fn value_after(result: &SimResult, name: &str, time: f64) -> f64 {
    let column = result
        .names
        .iter()
        .position(|column| column == name)
        .unwrap_or_else(|| panic!("actual trace must contain {name}: {:?}", result.names));
    let row = result
        .times
        .iter()
        .position(|&sample| sample >= time)
        .unwrap_or_else(|| panic!("{name} has no sample at or after {time}"));
    result.data[column][row]
}

/// One step of the example's filter covariance, computed independently: the
/// constant-velocity predict, then, on a measurement step, the position update.
fn kalman_covariance_step(p: [[f64; 2]; 2], measured: bool) -> [[f64; 2]; 2] {
    let (dt, q, r) = (0.1, 0.05, 0.25);
    let fp = [
        [p[0][0] + dt * p[1][0], p[0][1] + dt * p[1][1]],
        [p[1][0], p[1][1]],
    ];
    let mut predicted = [
        [fp[0][0] + dt * fp[0][1], fp[0][1]],
        [fp[1][0] + dt * fp[1][1], fp[1][1]],
    ];
    predicted[0][0] += q * dt.powi(3) / 3.0;
    predicted[0][1] += q * dt.powi(2) / 2.0;
    predicted[1][0] += q * dt.powi(2) / 2.0;
    predicted[1][1] += q * dt;
    if !measured {
        return predicted;
    }
    let s = predicted[0][0] + r;
    let gain = [predicted[0][0] / s, predicted[1][0] / s];
    [
        [
            predicted[0][0] - gain[0] * s * gain[0],
            predicted[0][1] - gain[0] * s * gain[1],
        ],
        [
            predicted[1][0] - gain[1] * s * gain[0],
            predicted[1][1] - gain[1] * s * gain[1],
        ],
    ]
}

#[test]
fn actual_kalman_filter_covariance_grows_between_and_shrinks_at_measurements() {
    // Step k (1-based) runs at tick time (k - 1) * 0.1 and measures when k is a
    // multiple of 10. Each held value is read just after its tick.
    let (result, _) = simulate("KalmanFilter", 30.05);
    let trace_at = |step: u32| {
        value_after(
            &result,
            "covarianceTrace",
            f64::from(step - 1) / 10.0 + 0.05,
        )
    };
    for step in 2..=100 {
        let (before, after) = (trace_at(step - 1), trace_at(step));
        if step % 10 == 0 {
            assert!(
                after < before,
                "trace(P) must drop at measurement step {step}: {before} -> {after}"
            );
        } else {
            assert!(
                after > before,
                "trace(P) must grow at predict step {step}: {before} -> {after}"
            );
        }
    }
    // Every step matches the covariance recursion run independently from the
    // model's initial covariance.
    let mut covariance = [[4.0, 0.0], [0.0, 1.0]];
    for step in 1..=300 {
        covariance = kalman_covariance_step(covariance, step % 10 == 0);
        let expected = covariance[0][0] + covariance[1][1];
        let actual = trace_at(step);
        assert!(
            (actual - expected).abs() <= 1e-9 * expected,
            "trace(P) at step {step}: {actual}, recursion {expected}"
        );
    }
    // After 30 measurements it sits on the discrete Riccati recursion's
    // periodic fixed point, at a measurement step.
    for step in 301..=100_000 {
        covariance = kalman_covariance_step(covariance, step % 10 == 0);
    }
    let steady = covariance[0][0] + covariance[1][1];
    let actual = trace_at(300);
    assert!(
        (actual - steady).abs() <= 1e-6 * steady,
        "steady trace(P) {actual}, Riccati {steady}"
    );
    for step in [280, 290, 300] {
        let time = f64::from(step - 1) / 10.0 + 0.05;
        let error = value_after(&result, "estimatedPosition", time)
            - value_after(&result, "position", time);
        assert!(error.abs() < 0.5, "estimate error {error} at step {step}");
    }
}
