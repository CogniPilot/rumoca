//! The resource drives one real retained component through the FMI lifecycle.

use super::*;
use rumoca_compile::compile::{Session, SessionConfig};
use rumoca_ir_solve::SolveVariableValueKind;
use rumoca_solver::fmi_me::{MeModelSource, MeOutputCursor};

const PLANT: &str = r#"
model Plant
  input Real gain = 2;
  type Setting = enumeration(slow, fast);
  input Setting setting = Setting.fast;
  input Integer count = 3;
  input Boolean enabled = true;
  output Real y;
equation
  y = gain * time;
end Plant;
"#;

struct Fixture {
    resource: FmiLsResource,
    gain: u32,
    setting: u32,
    count: u32,
    enabled: u32,
}

fn reference(variables: &[rumoca_ir_solve::fmi::FmiVariable], name: &str) -> u32 {
    variables
        .iter()
        .find(|variable| variable.name() == name)
        .unwrap_or_else(|| panic!("{name} is published"))
        .value_reference_fmi3()
}

fn compile(source: &str) -> rumoca_ir_solve::fmi::FmiComponent {
    let mut session = Session::new(SessionConfig::default());
    session.add_document("Plant.mo", source).unwrap();
    let dae = session.compile_model("Plant").unwrap().dae;
    rumoca_sim::lower_fmi_export_component(&dae).unwrap()
}

fn prepare(component: &rumoca_ir_solve::fmi::FmiComponent) -> FmiLsResource {
    let root = component.runtime_view().retain_assertion_root();
    let code = rumoca_exec_wasm::compile_retained_native_preparation_wasm(
        root.fmi_native_preparation().unwrap(),
    )
    .unwrap();
    let retained =
        rumoca_solver::fmi_me::session::MeRetainedComponent::prepare_retained_native_wasm(
            MeModelSource::new(component),
            &code,
        )
        .unwrap();
    FmiLsResource::from_retained(retained)
}

fn fixture() -> Fixture {
    let component = compile(PLANT);
    let root = component.runtime_view().retain_assertion_root();
    let variables = root.metadata().variables();
    let (gain, count, enabled) = (
        reference(variables, "gain"),
        reference(variables, "count"),
        reference(variables, "enabled"),
    );
    Fixture {
        resource: prepare(&component),
        gain,
        setting: reference(variables, "setting"),
        count,
        enabled,
    }
}

fn config(start: f64, stop: f64) -> MeInstanceConfig {
    MeInstanceConfig::new("plant", 1e-6, start, stop).unwrap()
}

fn session_options() -> rumoca_solver::fmi_me::MeSessionOptions {
    rumoca_solver::fmi_me::driver::live_session_options(
        &rumoca_ir_solve::fmi::RootLocationPlan::STANDARD,
        0.0,
        1e-6,
        1e-6,
        1e-10,
        None,
    )
    .unwrap()
}

fn read_gain(fixture: &Fixture) -> f64 {
    let mut value = [f64::NAN];
    fixture
        .resource
        .get_native_float64(&[fixture.gain], &mut value)
        .unwrap();
    value[0]
}

#[test]
fn unaddressable_float64_result_refuses_without_panicking_or_allocating() {
    assert!(matches!(
        result_buffer::<f64>(usize::MAX),
        Err(FmiLsResourceError::ResultBuffer(_))
    ));
}

#[test]
fn typed_values_round_trip_before_initialization_and_count_by_kind() {
    let mut f = fixture();
    f.resource.set_native_float64(&[f.gain], &[4.5]).unwrap();
    f.resource.set_native_integer(&[f.count], &[7]).unwrap();
    f.resource.set_boolean(&[f.enabled], &[false]).unwrap();
    let (mut real, mut integer, mut boolean) = ([0.0], [0], [true]);
    f.resource.get_native_float64(&[f.gain], &mut real).unwrap();
    f.resource
        .get_native_integer(&[f.count], &mut integer)
        .unwrap();
    f.resource.get_boolean(&[f.enabled], &mut boolean).unwrap();
    assert_eq!((real, integer, boolean), ([4.5], [7], [false]));
    assert_eq!(
        f.resource
            .value_count(&[f.gain, f.gain], SolveVariableValueKind::Real)
            .unwrap(),
        2
    );
    assert!(
        f.resource
            .value_count(&[f.gain], SolveVariableValueKind::Integer)
            .is_err()
    );
    assert!(f.resource.set_boolean(&[f.gain], &[true]).is_err());
    assert_eq!(f.resource.diagnostics_since(0).0.len(), 0);
}

#[test]
fn enumeration_ordinals_share_integer_access_without_partial_writes() {
    let mut f = fixture();
    let references = [f.count, f.setting];
    let mut values = [0; 2];
    f.resource
        .get_native_integer(&references, &mut values)
        .unwrap();
    assert_eq!(values, [3, 2]);
    f.resource.set_native_integer(&references, &[7, 1]).unwrap();
    f.resource
        .enter_initialization_mode(&config(0.0, 1.0))
        .unwrap();
    for active in [false, true] {
        if active {
            f.resource.complete_initialization().unwrap();
        }
        assert_eq!(
            f.resource
                .value_count(&references, SolveVariableValueKind::Integer)
                .unwrap(),
            2
        );
        for bad in [i64::MIN, 0, 3, i64::MAX] {
            assert!(
                f.resource
                    .set_native_integer(&references, &[9, bad])
                    .is_err()
            );
            f.resource
                .get_native_integer(&references, &mut values)
                .unwrap();
            assert_eq!(values, [7, 1]);
        }
    }
    f.resource
        .set_native_integer(&references, &[-5, 2])
        .unwrap();
    f.resource
        .get_native_integer(&references, &mut values)
        .unwrap();
    assert_eq!(values, [-5, 2]);
}

#[test]
fn a_retained_component_refuses_session_only_operations() {
    let mut f = fixture();
    assert!(f.resource.do_step(0.0, 0.1).is_err());
    assert!(
        f.resource
            .advance_to(0.1, &mut MeOutputCursor::empty())
            .is_err()
    );
    assert_eq!(read_gain(&f), 2.0);
}

#[test]
fn reset_restores_the_original_source_and_termination_is_final() {
    let mut f = fixture();
    f.resource.set_native_float64(&[f.gain], &[9.0]).unwrap();
    f.resource.reset().unwrap();
    assert_eq!(read_gain(&f), 2.0);
    f.resource.terminate().unwrap();
    assert!(f.resource.terminate().is_err());
}

#[test]
fn a_hosted_engine_runs_the_lifecycle_through_do_step_and_a_session_reset() {
    let mut f = fixture();
    f.resource.set_native_float64(&[f.gain], &[3.0]).unwrap();
    f.resource
        .enter_initialization_mode(&config(0.0, 1.0))
        .unwrap();
    f.resource.complete_initialization().unwrap();

    // The session now owns the component; the retained-only entries refuse.
    assert!(f.resource.complete_initialization().is_err());
    assert!(
        f.resource
            .enter_initialization_mode(&config(0.0, 1.0))
            .is_err()
    );
    assert!(
        f.resource
            .exit_initialization_mode(session_options())
            .is_err()
    );

    let step = f.resource.do_step(0.0, 0.25).unwrap();
    assert_eq!(step.last_successful_time, 0.25);
    assert!(!step.terminate_simulation && !step.early_return);
    assert!(
        f.resource.do_step(0.0, 0.25).is_err(),
        "a step must start at the actual communication point"
    );
    assert!(f.resource.do_step(0.25, 0.0).is_err());
    assert!(
        f.resource.do_step(0.25, 2.0).is_err(),
        "a step past the horizon is refused"
    );
    f.resource
        .advance_to(0.5, &mut MeOutputCursor::empty())
        .unwrap();

    // Typed inputs are written and read through the session.
    f.resource.set_native_float64(&[f.gain], &[5.0]).unwrap();
    f.resource.set_native_integer(&[f.count], &[8]).unwrap();
    f.resource.set_boolean(&[f.enabled], &[false]).unwrap();
    let (mut real, mut integer, mut boolean) = ([0.0], [0], [true]);
    f.resource.get_native_float64(&[f.gain], &mut real).unwrap();
    f.resource
        .get_native_integer(&[f.count], &mut integer)
        .unwrap();
    f.resource.get_boolean(&[f.enabled], &mut boolean).unwrap();
    assert_eq!((real, integer, boolean), ([5.0], [8], [false]));
    assert_eq!(
        f.resource
            .value_count(&[f.gain], SolveVariableValueKind::Real)
            .unwrap(),
        1
    );
    assert!(f.resource.set_native_float64(&[f.count], &[1.0]).is_err());

    // Reset releases the session and restores the source defaults.
    f.resource.reset().unwrap();
    assert_eq!(read_gain(&f), 2.0);
    assert!(f.resource.do_step(0.0, 0.1).is_err());

    // The next run takes its own start time.
    f.resource
        .enter_initialization_mode(&config(1.0, 2.0))
        .unwrap();
    f.resource.complete_initialization().unwrap();
    assert_eq!(
        f.resource.do_step(1.0, 0.5).unwrap().last_successful_time,
        1.5
    );
    f.resource.terminate().unwrap();
}

const READ_ASSIGNED: &str = r#"
function ReadAssigned
  input Real u;
  output Real y;
protected
  Real x;
algorithm
  if u > 0 then
    x := 1;
  end if;
  y := x;
end ReadAssigned;

model Plant
  output Real y;
equation
  y = ReadAssigned(0.125 - time);
end Plant;
"#;

/// A checked native assertion (here: a function reads a local no path
/// assigned) fails at the endpoint of the communication step that reaches it,
/// with its source span, whether or not the caller reads an output there
/// (#692). Before, DoStep accepted the endpoint and only a later output read
/// revealed the fault.
#[test]
fn a_step_whose_endpoint_fails_a_checked_native_assertion_is_refused() {
    let component = compile(READ_ASSIGNED);
    let root = component.runtime_view().retain_assertion_root();
    let y = reference(root.metadata().variables(), "y");
    let mut resource = prepare(&component);
    resource
        .enter_initialization_mode(&config(0.0, 1.0))
        .unwrap();
    resource.complete_initialization().unwrap();

    resource.do_step(0.0, 0.0625).unwrap();
    let mut value = [f64::NAN];
    resource.get_native_float64(&[y], &mut value).unwrap();
    assert_eq!(value[0], 1.0);

    let error = match resource.do_step(0.0625, 0.1875) {
        Ok(step) => panic!(
            "the endpoint t = 0.25 fails the assertion, yet DoStep accepted t = {}",
            step.last_successful_time
        ),
        Err(error) => format!("{error:?}"),
    };
    assert!(error.contains("AssertionFailed"), "{error}");
}

#[test]
fn continuous_decay_steps_and_resets_on_the_emitted_wasm_entry() {
    let component =
        compile("model Plant Real x(start=1, fixed=true); equation der(x)=-x; end Plant;");
    let root = component.runtime_view().retain_assertion_root();
    assert!(root.native_preparation().is_err());
    let x = reference(root.metadata().variables(), "x");
    let dx = root.metadata().derivative_value_reference_base_fmi3();
    let mut resource = prepare(&component);
    for start in [0.0, 2.0] {
        resource
            .enter_initialization_mode(&config(start, start + 1.0))
            .unwrap();
        resource.complete_initialization().unwrap();
        for i in 0..4 {
            let t = start + f64::from(i) * 0.25;
            let step = resource.do_step(t, 0.25).unwrap();
            assert_eq!(step.last_successful_time, t + 0.25);
            assert!(!step.terminate_simulation);
            let mut values = [f64::NAN; 3];
            resource
                .get_native_float64(&[x, dx, x], &mut values)
                .unwrap();
            assert_eq!(values[1], -values[0]);
            assert_eq!(values[2], values[0]);
            let expected = (start - step.last_successful_time).exp();
            assert!((values[0] - expected).abs() < 1e-6, "{t}: {values:?}");
        }
        resource.reset().unwrap();
    }
}

#[test]
fn continuous_exact_assignments_settle_before_the_derivative() {
    let component = compile(
        "model Plant
       Real x(start=1); Real a; output Real y;
    equation der(x)=a; a=2*x+3; y=4*x; end Plant;",
    );
    let root = component.runtime_view().retain_assertion_root();
    let refs = ["x", "a", "y"].map(|name| reference(root.metadata().variables(), name));
    let mut resource = prepare(&component);
    resource
        .enter_initialization_mode(&config(0.0, 1.0))
        .unwrap();
    resource.complete_initialization().unwrap();
    resource.do_step(0.0, 0.25).unwrap();
    let mut values = [f64::NAN; 3];
    resource.get_native_float64(&refs, &mut values).unwrap();
    let [x, a, y] = values;
    assert!((x - (2.5 * 0.5_f64.exp() - 1.5)).abs() < 5e-6, "{values:?}");
    assert_eq!(a, 2.0 * x + 3.0);
    assert_eq!(y, 4.0 * x);
}

#[test]
fn continuous_vectors_keep_their_state_order_and_only_publish_complete_reads() {
    let component = compile(
        "model Plant
        Real x[2](start={2, -3}, each fixed=true);
    equation der(x)={1, 2}; end Plant;",
    );
    let root = component.runtime_view().retain_assertion_root();
    let x = reference(root.metadata().variables(), "x");
    let dx = root.metadata().derivative_value_reference_base_fmi3();
    let mut resource = prepare(&component);
    let mut unchanged = [12.0, 13.0];
    assert!(resource.get_native_float64(&[dx], &mut unchanged).is_err());
    resource
        .enter_initialization_mode(&config(0.0, 1.0))
        .unwrap();
    resource.complete_initialization().unwrap();
    resource.do_step(0.0, 0.5).unwrap();
    let refs = [dx, x, dx];
    assert_eq!(
        resource
            .value_count(&refs, SolveVariableValueKind::Real)
            .unwrap(),
        6
    );
    assert!(
        resource
            .value_count(&[dx], SolveVariableValueKind::Boolean)
            .is_err()
    );
    assert!(resource.get_native_float64(&refs, &mut unchanged).is_err());
    assert!(
        resource
            .get_native_float64(&[dx + 1], &mut unchanged)
            .is_err()
    );
    assert_eq!(unchanged, [12.0, 13.0]);
    let mut values = [f64::NAN; 6];
    resource.get_native_float64(&refs, &mut values).unwrap();
    for (value, expected) in values.into_iter().zip([1.0, 2.0, 2.5, -2.0, 1.0, 2.0]) {
        assert!((value - expected).abs() < 1e-10, "{values:?}");
    }
    resource.terminate().unwrap();
}

#[test]
fn continuous_input_changes_reach_the_next_integration_trial() {
    let component = compile(
        "model Plant
        input Real u = 1; Real x(start=0, fixed=true);
    equation der(x)=u; end Plant;",
    );
    let root = component.runtime_view().retain_assertion_root();
    let variables = root.metadata().variables();
    let u = reference(variables, "u");
    let x = reference(variables, "x");
    let dx = root.metadata().derivative_value_reference_base_fmi3();
    let mut resource = prepare(&component);
    resource
        .enter_initialization_mode(&config(0.0, 1.0))
        .unwrap();
    resource.complete_initialization().unwrap();
    let mut values = [f64::NAN; 2];
    resource.do_step(0.0, 0.5).unwrap();
    resource.set_native_float64(&[u], &[3.0]).unwrap();
    resource.get_native_float64(&[x, dx], &mut values).unwrap();
    assert!(
        (values[0] - 0.5).abs() < 1e-8 && values[1] == 3.0,
        "{values:?}"
    );
    resource.do_step(0.5, 0.5).unwrap();
    resource.get_native_float64(&[x, dx], &mut values).unwrap();
    assert!(
        (values[0] - 2.0).abs() < 1e-8 && values[1] == 3.0,
        "{values:?}"
    );
    resource.terminate().unwrap();
}

#[test]
fn continuous_preparation_refuses_projection_and_event_owners() {
    for (equations, reason) in [
        (
            "Real a(start=1); equation der(x)=a; a*a=x;",
            "exact causal refresh",
        ),
        (
            "equation der(x)=-x; when x < 0.5 then reinit(x, 1); end when;",
            "native evaluation",
        ),
    ] {
        let component = compile(&format!(
            "model Plant Real x(start=1); {equations} end Plant;"
        ));
        let root = component.runtime_view().retain_assertion_root();
        let refusal = root
            .fmi_native_preparation()
            .err()
            .expect("unowned operation")
            .to_string();
        assert!(refusal.contains(reason), "{refusal}");
    }
}

#[test]
fn coupled_derivatives_read_the_same_trial_state_and_respect_the_stop_time() {
    let component = compile(
        "model Plant
            Real x(start=1, fixed=true); Real v(start=0, fixed=true);
        equation der(x)=v; der(v)=-x; end Plant;",
    );
    let root = component.runtime_view().retain_assertion_root();
    let inventory = root.metadata();
    let [x, v] = ["x", "v"].map(|name| reference(inventory.variables(), name));
    let base = inventory.derivative_value_reference_base_fmi3();
    let [dx, dv] = [x, v].map(|vr| {
        let storage = inventory.variables()[vr as usize - 1].storage().unwrap();
        (base..base + 2)
            .find(|id| inventory.derivative_storage_fmi3(*id) == Some(storage))
            .unwrap()
    });
    let mut resource = prepare(&component);
    resource
        .enter_initialization_mode(&config(0.0, 1.0))
        .unwrap();
    resource.complete_initialization().unwrap();
    let mut values = [f64::NAN; 4];
    for i in 0..4 {
        let t = f64::from(i) * 0.25;
        let step = resource.do_step(t, 0.25).unwrap();
        let end = step.last_successful_time;
        resource
            .get_native_float64(&[x, v, dv, dx], &mut values)
            .unwrap();
        let [position, velocity, acceleration, speed] = values;
        assert_eq!(acceleration, -position);
        assert_eq!(speed, velocity);
        assert!((position - end.cos()).abs() < 1e-6, "{values:?}");
        assert!((velocity + end.sin()).abs() < 1e-6, "{values:?}");
    }
    assert!(resource.do_step(1.0, 0.25).is_err());
    let mut after = [f64::NAN; 4];
    resource
        .get_native_float64(&[x, v, dv, dx], &mut after)
        .unwrap();
    assert_eq!(after, values);
    resource.terminate().unwrap();
}
