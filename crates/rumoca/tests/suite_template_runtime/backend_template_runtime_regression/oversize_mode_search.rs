//! SPEC_0044 ME-EVENT-008. A cycling relation joins all 65 guards through x.
//! The first joint mode must include even the guards past a machine word.
//! At x = 0 this mode is consistent. At x = 1.5 it fails and the executors
//! must restore the input and signal the search limit.

use super::*;

fn wide_neighborhood() -> String {
    let mut source = String::from("model Wide\nReal x(start=0, fixed=true);\n");
    for i in (1..=65).rev() {
        source.push_str(&format!("output Boolean r{i} = x > {i};\n"));
    }
    source.push_str("equation der(x)=1; end Wide;");
    source
}

#[test]
fn fmi3_exact_runtime_oversize_mode_search() {
    let rendered = render_fmi3_model("Wide", &wide_neighborhood());
    execute_emitted_fmi3_kernel(
        &rendered,
        r#"
    if (RMC_ROOTS != 65) return 1;
    double saved[RMC_SURFACE_WINDOW * (Y_LEN + RMC_SURFACE_PARAMS)] = {0};
    RmcSurface surface;
    rmc_surface_open(&surface, saved, &model, false);
    const long first = rmc_root_memory[0];
    if (first < 0) return 2;
    model.p[first] = 1.0;
    rmc_on_surface(&model, &surface);
    model.p[first] = 0.0;
    bool found = false;
    if (rmc_mode_search(&model, &surface, &found, false) != fmi3OK || !found) return 3;
    if (model.rmc_override_count != RMC_ROOTS) return 4;
    for (size_t k = 0; k < RMC_ROOTS; ++k)
        if (model.rmc_override_root[k] != k || model.rmc_override_value[k] != 0.0) return 5;
    model.rmc_override_count = 0;
    model.y[0] = 1.5;
    model.p[rmc_root_memory[1]] = 1.0;
    if (rmc_mode_search(&model, &surface, &found, false) != fmi3Error || found) return 6;
    if (model.rmc_override_count != 0 || model.p[rmc_root_memory[1]] != 1.0) return 7;
"#,
    );
}

#[test]
fn rust_fixed_ode_oversize_mode_search() {
    let result = Compiler::new()
        .model("Wide")
        .compile_str(&wide_neighborhood(), "Wide.mo")
        .expect("compile the wide neighborhood");
    let (directory, files) = rendered_model_target(&result, "Wide", "rust-fixed-ode");
    let module = files
        .iter()
        .find(|file| file.path.ends_with(".rs"))
        .expect("rust-fixed-ode emits a module");
    let driver = r#"
fn main() {
    assert_eq!(N_ROOTS, 65);
    let mut events = EventMemory::new();
    let mut surface = EvSurface::new();
    let mut y = [0.0; Y_LEN];
    let mut p = DEFAULT_P;
    let first = ROOT_MEMORY[0].unwrap();
    p[first] = 1.0;
    surface.repeats(&y, &p);
    p[first] = 0.0;
    assert_eq!(ev_mode_search(&mut events, &surface, 0.0, &mut y, &mut p, false), Ok(true));
    assert_eq!(events.overrides.count, N_ROOTS);
    for k in 0..N_ROOTS {
        assert_eq!((events.overrides.root[k], events.overrides.value[k]), (k, 0.0));
    }
    events.overrides.clear();
    y[0] = 1.5;
    let second = ROOT_MEMORY[1].unwrap();
    p[second] = 1.0;
    let before = (y, p);
    assert_eq!(ev_mode_search(&mut events, &surface, 0.0, &mut y, &mut p, false), Err(SimError::EventIteration));
    assert_eq!(events.overrides.count, 0);
    assert_eq!((y, p), before);
}
"#;
    let source = directory.path().join("main.rs");
    let program = directory.path().join("mode");
    fs::write(&source, format!("{}\n{driver}", module.content)).expect("write driver");
    run_checked(
        Command::new("rustc")
            .args(["--edition=2024", "-Dwarnings"])
            .arg(&source)
            .arg("-o")
            .arg(&program),
        "compile the fixed ODE driver",
    );
    run_checked(&mut Command::new(program), "execute the fixed ODE driver");
}
