//! A changed input that reaches no event owner stays in Continuous-Time Mode
//! and leaves the session bit for bit where the input event would.

use rumoca_solver::fmi_me::{
    MeInstanceConfig, MeIntegratorBackend, MeNumericalSetup,
    driver::{advance_live_session, live_session_options},
    session::{
        MeRetainedComponent,
        input_write_audit::{InputWriteAudit, force_input_event, input_write_counts},
    },
};

use super::{SimOptions, SimSolverMode, compile};

#[derive(Clone, Copy, Debug)]
enum Step {
    Set(&'static [(&'static str, f64)]),
    Advance(f64),
}

/// What one run of a script leaves behind.
#[derive(Debug, PartialEq)]
struct Run {
    reach: Vec<bool>,
    skips_root_scans: bool,
    audits: Vec<InputWriteAudit>,
    trace: String,
    /// Changed batches as `[continuous, input event]`.
    writes: [usize; 2],
}

fn plugin(solver_mode: SimSolverMode, setup: MeNumericalSetup) -> Box<dyn MeIntegratorBackend> {
    match solver_mode {
        SimSolverMode::Bdf => rumoca_solver::fmi_me::bdf::model_exchange_integrator(setup),
        _ => rumoca_solver::fmi_me::embedded::model_exchange_integrator(setup),
    }
}

/// The FMI component of `dae`, optionally round-tripped through the canonical
/// component wire the precompiled runtime loads.
fn component(
    dae: &rumoca_ir_dae::Dae,
    opts: &SimOptions,
    decoded: bool,
) -> (
    rumoca_ir_solve::fmi::FmiComponent,
    Option<rumoca_solver::fmi_me::MeExecutionBackend>,
) {
    let lowered = super::super::lower_correlated_for_simulation_with_overrides(dae, opts)
        .expect("fixture lowers");
    let backend =
        crate::native_execution::admitted_native_execution_backend(opts, lowered.model()).unwrap();
    let component =
        rumoca_phase_solve::fmi::finish_fmi_component(lowered).expect("fixture is a component");
    if !decoded {
        return (component, backend);
    }
    let root = component.runtime_view().retain_assertion_root();
    let wire = serde_json::to_value(
        rumoca_eval_solve::fmi_wire::retained_fmi_component_wire(&root).expect("component wire"),
    )
    .unwrap();
    let decoded = rumoca_eval_solve::fmi_wire::deserialize_fmi_component(wire)
        .expect("the component wire replays");
    // The compiled backend binds to the decoded model's own call table.
    let backend = crate::native_execution::admitted_native_execution_backend(
        opts,
        decoded.runtime_view().retain_assertion_root().model(),
    )
    .unwrap();
    (decoded, backend)
}

fn run(
    source: &str,
    model: &str,
    solver_mode: SimSolverMode,
    forced: bool,
    decoded: bool,
    script: &[Step],
) -> Run {
    let opts = SimOptions {
        solver_mode,
        t_end: 1.0,
        dt: Some(0.1),
        atol: 1e-9,
        rtol: 1e-9,
        ..SimOptions::default()
    };
    let dae = compile(source, model);
    let (component, backend) = component(&dae, &opts, decoded);
    let artifact = rumoca_solver::fmi_me::MeModelArtifact::new(component);
    let backend =
        rumoca_solver::fmi_me::admit_execution_backend(opts.execution_policy, backend).unwrap();
    let config = MeInstanceConfig::open_ended("continuous-input-write", opts.rtol, opts.t_start)
        .unwrap()
        .with_model_state_jacobian_request(match solver_mode {
            SimSolverMode::Bdf => rumoca_solver::ModelStateJacobianRequest::FiniteAssembly,
            _ => rumoca_solver::ModelStateJacobianRequest::NotRequested,
        });
    let retained = MeRetainedComponent::instantiate(artifact.source(), &config, backend).unwrap();
    let options = live_session_options(
        &artifact.root_location(),
        opts.t_start,
        opts.rtol,
        opts.atol,
        opts.t_end - opts.t_start,
        opts.max_wall_seconds,
    )
    .unwrap();
    let host = retained.into_lease(options).unwrap();
    // A stateless component runs without a numerical plugin.
    let plugin = (host.state_count() != 0).then(|| {
        let setup = host
            .numerical_setup(Some(crate::me_backend::default_step_size(&opts)))
            .unwrap();
        plugin(solver_mode, setup)
    });
    let mut session = host.into_session(plugin).unwrap();
    force_input_event(forced);
    let before = input_write_counts();
    let reach = session.input_event_reach().unwrap();
    let skips_root_scans = session.skips_root_scans().unwrap();
    let mut audits = vec![session.input_write_audit().unwrap()];
    for step in script {
        match *step {
            Step::Set(inputs) => session.set_inputs(inputs).unwrap(),
            Step::Advance(time) => {
                advance_live_session(&mut session, time).unwrap();
            }
        }
        audits.push(
            session
                .input_write_audit()
                .unwrap_or_else(|error| panic!("{model} {solver_mode:?} after {step:?}: {error}")),
        );
        // The name-free visible vector is the keyed view, value for value.
        let keyed = session.visible_values().unwrap();
        let mut vector = Vec::new();
        session.visible_value_vector(&mut vector).unwrap();
        assert_eq!(
            session.visible_value_names().unwrap(),
            keyed.keys().cloned().collect::<Vec<_>>(),
            "{model} {solver_mode:?} after {step:?}: visible names"
        );
        assert_eq!(
            vector
                .iter()
                .map(|value| value.to_bits())
                .collect::<Vec<_>>(),
            keyed
                .values()
                .map(|value| value.to_bits())
                .collect::<Vec<_>>(),
            "{model} {solver_mode:?} after {step:?}: visible values"
        );
    }
    let after = input_write_counts();
    force_input_event(false);
    Run {
        reach,
        skips_root_scans,
        audits,
        trace: format!("{:?}", session.finish()),
        writes: [after[0] - before[0], after[1] - before[1]],
    }
}

/// Run `script` with the continuous path and with every changed batch forced
/// through the input event; both must leave identical bits after every step.
/// Returns the continuous run's reach, write counts and the number of
/// batches written while the session stood on a deferred yield.
fn assert_paths_agree(
    source: &str,
    model: &str,
    decoded: bool,
    script: &[Step],
) -> Vec<(SimSolverMode, Vec<bool>, [usize; 2], usize)> {
    [SimSolverMode::RkLike, SimSolverMode::Bdf]
        .into_iter()
        .map(|solver_mode| {
            let continuous = run(source, model, solver_mode, false, decoded, script);
            let event = run(source, model, solver_mode, true, decoded, script);
            assert_eq!(continuous.reach, event.reach);
            assert_eq!(event.writes[0], 0, "{model} {solver_mode:?}: forced run");
            assert_eq!(
                continuous.writes[0] + continuous.writes[1],
                event.writes[1],
                "{model} {solver_mode:?}: both runs see the same changed batches"
            );
            for (index, (plain, evented)) in continuous.audits.iter().zip(&event.audits).enumerate()
            {
                assert_eq!(
                    plain,
                    evented,
                    "{model} {solver_mode:?}: first difference after step {index} ({:?})",
                    index.checked_sub(1).map(|step| script[step])
                );
            }
            assert_eq!(
                continuous.trace, event.trace,
                "{model} {solver_mode:?}: trace"
            );
            let deferred = script
                .iter()
                .zip(&continuous.audits)
                .filter(|(step, before)| matches!(step, Step::Set(_)) && before.deferred_yield)
                .count();
            (solver_mode, continuous.reach, continuous.writes, deferred)
        })
        .collect()
}

/// The issued reach of each declared input of `model`, in declaration order.
fn reach(source: &str, model: &str) -> Vec<bool> {
    run(source, model, SimSolverMode::RkLike, false, false, &[]).reach
}

#[test]
fn input_event_reach_follows_event_owners_through_algebraic_definitions() {
    let mut mismatches = Vec::new();
    for (source, model, expected) in [
        (
            "model DerivativeOnly input Real u = 0; Real x(start=0, fixed=true); \
             equation der(x) = u; end DerivativeOnly;",
            "DerivativeOnly",
            vec![false],
        ),
        (
            "model TwoSteps input Real u = 0; input Real w = 0; Real x(start=0, fixed=true); \
             Real a; Real b; output Real y; \
             equation a = 2*u; b = a + 1; y = if b > 0 then x else -x; der(x) = w; end TwoSteps;",
            "TwoSteps",
            vec![true, false],
        ),
        (
            "model WhenCondition input Real u = 0; input Real w = 0; Real x(start=0, fixed=true); \
             discrete Real d(start=0, fixed=true); \
             equation der(x) = w; when u > 0.5 then d = pre(d) + 1; end when; end WhenCondition;",
            "WhenCondition",
            vec![true, false],
        ),
        (
            "model WhenBody input Real u = 0; input Real w = 1; Real x(start=0, fixed=true); \
             discrete Real d(start=0, fixed=true); \
             equation der(x) = w; when x > 0.5 then d = u; end when; end WhenBody;",
            "WhenBody",
            vec![true, false],
        ),
        (
            "model Reinit input Real u = 0; input Real w = 1; Real x(start=0, fixed=true); \
             equation der(x) = w; when x > 0.5 then reinit(x, u); end when; end Reinit;",
            "Reinit",
            vec![true, false],
        ),
        (
            "model PreCopy input Real u = 0; input Real w = 1; Real x(start=0, fixed=true); \
             discrete Real d(start=0, fixed=true); discrete Real e(start=0, fixed=true); \
             equation der(x) = w; when x > 0.5 then d = pre(d) + u; end when; \
             when x > 0.75 then e = pre(e) + 1; end when; end PreCopy;",
            "PreCopy",
            vec![true, false],
        ),
        (
            "model PreFree input Real u = 0; Real x(start=0, fixed=true); \
             discrete Real e(start=0, fixed=true); \
             equation der(x) = 1 + u; when x > 0.75 then e = pre(e) + 1; end when; end PreFree;",
            "PreFree",
            vec![false],
        ),
        (
            "model BooleanCopy input Boolean on = false; input Real w = 1; \
             Real x(start=0, fixed=true); Boolean active; \
             equation der(x) = w; active = on; end BooleanCopy;",
            "BooleanCopy",
            vec![true, false],
        ),
        (
            "model LoopRelation input Real u = 0; input Real w = 1; Real x(start=0, fixed=true); \
             Real a; Real b; output Real y; \
             equation a = u - 0.1*sin(b); b = a + 0.1*cos(a); y = if b > 0 then x else -x; \
             der(x) = w; end LoopRelation;",
            "LoopRelation",
            vec![true, true],
        ),
    ] {
        let actual = reach(source, model);
        if actual != expected {
            mismatches.push((model, actual, expected));
        }
    }
    assert!(
        mismatches.is_empty(),
        "(model, issued, expected): {mismatches:?}"
    );
}

const NO_EVENTS: &str = "model NoEvents input Real u = 1; input Real w = 0; \
    Real x(start=1, fixed=true); Real z; output Real y; \
    equation z = 2*u + w; der(x) = -x + z; y = x + z; end NoEvents;";

#[test]
fn a_model_without_events_writes_inputs_continuously() {
    let script = [
        Step::Advance(0.1),
        Step::Set(&[("u", 2.0)]),
        Step::Advance(0.2),
        Step::Set(&[("u", 2.0), ("w", -1.0)]),
        Step::Set(&[("w", 0.5)]),
        // Off the output grid: the yield may be deferred inside a step.
        Step::Advance(0.233),
        Step::Set(&[("u", -3.0)]),
        Step::Advance(0.31),
        Step::Set(&[("u", 0.0), ("u", 4.0)]),
        Step::Advance(0.5),
    ];
    for (solver_mode, reach, writes, deferred) in
        assert_paths_agree(NO_EVENTS, "NoEvents", false, &script)
    {
        assert_eq!(reach, [false, false]);
        assert_eq!(writes, [5, 0], "{solver_mode:?}");
        assert!(
            deferred > 0,
            "{solver_mode:?}: no write met a deferred yield"
        );
    }
}

const STATE_RELATIONS: &str = "model StateRelations input Real u = 0; \
    Real x(start=0, fixed=true); Real v(start=1, fixed=true); \
    discrete Real hits(start=0, fixed=true); output Real y; \
    equation der(x) = u; der(v) = -1; y = if x > 0 then 1 else -1; \
    when v < 0.75 then hits = pre(hits) + 1; end when; end StateRelations;";

#[test]
fn state_relations_at_zero_and_inside_tolerance_keep_the_input_event_bits() {
    let script = [
        Step::Advance(0.1),
        // `x > 0` sits exactly at zero.
        Step::Set(&[("u", 1e-13)]),
        Step::Advance(0.2),
        // `x` is 1e-14: inside the location tolerance of `x > 0`.
        Step::Set(&[("u", -1e-13)]),
        Step::Advance(0.3),
        Step::Set(&[("u", 1.0)]),
        Step::Advance(0.4),
        Step::Set(&[("u", -1.0)]),
        Step::Advance(0.6),
    ];
    for (solver_mode, reach, writes, _) in
        assert_paths_agree(STATE_RELATIONS, "StateRelations", false, &script)
    {
        assert_eq!(reach, [false]);
        assert_eq!(writes, [4, 0], "{solver_mode:?}");
    }
}

const TICKS: &str = "model Ticks input Real u = 0; Real x(start=0, fixed=true); \
    discrete Real s(start=0, fixed=true); \
    equation der(x) = u; when sample(0, 0.1) then s = pre(s) + x; end when; end Ticks;";

#[test]
fn a_write_on_a_periodic_tick_keeps_the_input_event_bits() {
    let script = [
        Step::Advance(0.1),
        Step::Set(&[("u", 1.0)]),
        Step::Advance(0.15),
        Step::Set(&[("u", 2.0)]),
        Step::Advance(0.2),
        Step::Set(&[("u", -1.0)]),
        Step::Advance(0.35),
    ];
    for (solver_mode, reach, writes, _) in assert_paths_agree(TICKS, "Ticks", false, &script) {
        assert_eq!(reach, [false]);
        // The ticks at 0.1 and 0.2 are still due when those writes arrive.
        assert_eq!(writes, [1, 2], "{solver_mode:?}");
    }
}

const MIXED: &str = "model Mixed input Real u = 0; input Real g = 1; \
    Real x(start=0, fixed=true); output Real y; \
    equation der(x) = u; y = if g > 0.5 then x else -x; end Mixed;";

#[test]
fn an_identically_rewritten_reached_input_does_not_force_the_input_event() {
    let script = [
        Step::Advance(0.1),
        // `g` reaches a relation but keeps its bits; only `u` changes.
        Step::Set(&[("u", 2.0), ("g", 1.0)]),
        Step::Advance(0.2),
        Step::Set(&[("g", 0.0)]),
        Step::Advance(0.3),
        Step::Set(&[("g", 0.0), ("u", -1.0)]),
        Step::Advance(0.4),
    ];
    for (solver_mode, reach, writes, _) in assert_paths_agree(MIXED, "Mixed", false, &script) {
        assert_eq!(reach, [false, true]);
        assert_eq!(writes, [2, 1], "{solver_mode:?}");
    }
}

const STATELESS: &str = "model Stateless input Real a = 0; input Real h = 1; input Real o = 0; \
    output Real y; output Real z; output Real w; \
    equation y = if abs(a) > h then 1 else 0; w = 3*o; z = 2*w + 1; end Stateless;";

#[test]
fn a_decoded_model_derives_the_same_input_event_reach_as_a_fresh_one() {
    for (source, model, expected) in [
        (NO_EVENTS, "NoEvents", vec![false, false]),
        (STATE_RELATIONS, "StateRelations", vec![false]),
        (TICKS, "Ticks", vec![false]),
        (MIXED, "Mixed", vec![false, true]),
        (STATELESS, "Stateless", vec![true, true, false]),
    ] {
        let session_reach =
            |decoded| run(source, model, SimSolverMode::RkLike, false, decoded, &[]).reach;
        assert_eq!(session_reach(false), expected, "{model}: fresh");
        assert_eq!(session_reach(true), expected, "{model}: decoded");
    }
}

/// Each component derives the reach from its own checked refresh owners; no
/// fact travels with a model or can be bound to another one. Two models with
/// the same input width and opposite reach keep their own facts.
#[test]
fn a_component_never_takes_another_models_input_event_reach() {
    let feeds_relation = "model FeedsRelation input Real u = 0; input Real w = 0; \
        Real x(start=0, fixed=true); output Real y; \
        equation der(x) = w; y = if u > 0.5 then x else -x; end FeedsRelation;";
    let feeds_derivative = "model FeedsDerivative input Real u = 0; input Real w = 0; \
        Real x(start=0, fixed=true); output Real y; \
        equation der(x) = u; y = if w > 0.5 then x else -x; end FeedsDerivative;";
    assert_eq!(reach(feeds_relation, "FeedsRelation"), [true, false]);
    assert_eq!(reach(feeds_derivative, "FeedsDerivative"), [false, true]);
    // A write that one model may keep continuous is an event in the other.
    let script = [
        Step::Advance(0.1),
        Step::Set(&[("u", 1.0)]),
        Step::Advance(0.2),
    ];
    for (solver_mode, _, writes, _) in
        assert_paths_agree(feeds_relation, "FeedsRelation", true, &script)
    {
        assert_eq!(writes, [0, 1], "{solver_mode:?}");
    }
    for (solver_mode, _, writes, _) in
        assert_paths_agree(feeds_derivative, "FeedsDerivative", true, &script)
    {
        assert_eq!(writes, [1, 0], "{solver_mode:?}");
    }
}

#[test]
fn a_decoded_model_writes_unreached_inputs_continuously() {
    let mixed = [
        Step::Advance(0.1),
        Step::Set(&[("u", 2.0), ("g", 1.0)]),
        Step::Advance(0.2),
        Step::Set(&[("g", 0.0)]),
        Step::Advance(0.3),
        Step::Set(&[("g", 0.0), ("u", -1.0)]),
        Step::Advance(0.4),
    ];
    for (solver_mode, reach, writes, _) in assert_paths_agree(MIXED, "Mixed", true, &mixed) {
        assert_eq!(reach, [false, true]);
        assert_eq!(writes, [2, 1], "{solver_mode:?}");
    }
}

#[test]
fn a_stateless_model_writes_unreached_inputs_continuously() {
    let script = [
        Step::Set(&[("o", 1.0)]),
        Step::Set(&[("a", 2.0)]),
        // `h` reaches the relation but keeps its bits; only `o` changes.
        Step::Set(&[("o", 2.0), ("h", 1.0)]),
        Step::Advance(0.1),
        Step::Set(&[("o", 3.0)]),
        Step::Set(&[("a", 0.5), ("o", 4.0)]),
        Step::Advance(0.2),
    ];
    for decoded in [false, true] {
        for (solver_mode, reach, writes, _) in
            assert_paths_agree(STATELESS, "Stateless", decoded, &script)
        {
            assert_eq!(reach, [true, true, false]);
            assert_eq!(writes, [3, 2], "{solver_mode:?} decoded={decoded}");
        }
    }
}

/// `a` reads only a parameter and an input; `b` reads only a parameter.
const INPUT_STATIC: &str = "model InputStatic input Real u = 1; parameter Real k = 2; \
    Real a; Real b; Real x(start=0, fixed=true); Boolean ra; Boolean rb; output Real y; \
    equation a = k*u*u + sin(u); b = k*k + 1; der(x) = 1; ra = a > 10; rb = b > 1; \
    y = a + x; end InputStatic;";

#[test]
fn an_input_static_value_is_cached_by_input_and_its_roots_stay_searched() {
    let opts = SimOptions {
        t_end: 1.0,
        ..SimOptions::default()
    };
    let dae = compile(INPUT_STATIC, "InputStatic");
    let lowered =
        super::super::lower_correlated_for_simulation_with_overrides(&dae, &opts).unwrap();
    let problem = &lowered.model().problem;
    let a = (0..problem.solve_layout.solver_scalar_count())
        .find(|index| problem.solver_name(*index).as_deref() == Some("a"))
        .expect("`a` is a solver coordinate");
    let plan = problem.continuous.refresh_owners.root();
    assert!(
        plan.static_causal_rows()
            .iter()
            .any(|row| row.target_index() == a),
        "`a` reads only a parameter and an input, so its value is cached"
    );
    let layout = &problem.solve_layout;
    let inputs = layout.parameter_count..layout.parameter_count + layout.input_scalar_names().len();
    assert!(
        !plan
            .input_free_static_targets(&problem.continuous.implicit_rhs, &inputs)
            .contains(a),
        "`a` reads an input, so it is not fixed within an accepted interval"
    );
    let roots = &problem.events.root_conditions;
    let roles = rumoca_ir_solve::RootSearchPlan::derive(problem);
    for (ordinal, program) in roots.programs().iter().enumerate() {
        let reads_a = program
            .iter()
            .any(|op| matches!(op, rumoca_ir_solve::LinearOp::LoadY { index, .. } if *index == a));
        if reads_a {
            assert_eq!(
                roles.roles()[ordinal],
                rumoca_ir_solve::RootSearchRole::Search,
                "a root over an input-static value is searched"
            );
        }
    }

    let script = [
        Step::Advance(0.1),
        Step::Set(&[("u", 3.0)]),
        Step::Advance(0.2),
        Step::Set(&[("u", 3.0)]),
        Step::Advance(0.25),
        Step::Set(&[("u", -1.5)]),
        Step::Advance(0.4),
    ];
    assert_paths_agree(INPUT_STATIC, "InputStatic", false, &script);
    let continuous = run(
        INPUT_STATIC,
        "InputStatic",
        SimSolverMode::RkLike,
        false,
        false,
        &script,
    );
    let value = |audit: &InputWriteAudit, name: &str| {
        audit
            .visible
            .iter()
            .find(|(visible, _)| visible == name)
            .map(|(_, bits)| f64::from_bits(*bits))
            .unwrap_or_else(|| panic!("`{name}` is visible"))
    };
    for (after, u) in [(2, 3.0_f64), (4, 3.0), (6, -1.5)] {
        let expected = 2.0 * u * u + u.sin();
        assert_eq!(
            value(&continuous.audits[after], "a").to_bits(),
            expected.to_bits(),
            "after step {after}: `a` follows the written input"
        );
    }
}

/// A root scan is skipped only when every indicator is fixed between input
/// writes; an event located inside an interval must still be found.
#[test]
fn root_scans_are_skipped_only_when_held_inputs_fix_every_indicator() {
    let script = [
        Step::Advance(0.1),
        Step::Set(&[("u", 0.35)]),
        Step::Advance(0.3),
        Step::Set(&[("u", 0.45)]),
        Step::Advance(0.7),
        Step::Set(&[("u", 0.2)]),
        Step::Advance(0.9),
    ];
    for (body, held, expected_hits) in [
        // Input only: crossings happen at writes, as input events.
        (
            "a = 2*u; when a > 0.8 then hits = pre(hits) + 1; end when;",
            true,
            1.0,
        ),
        // State: crosses inside an interval.
        (
            "a = 2*u; when x > 0.5 then hits = pre(hits) + 1; end when;",
            false,
            1.0,
        ),
        // Time against an input: no schedule announces it.
        (
            "a = 2*u; when time > u then hits = pre(hits) + 1; end when;",
            false,
            1.0,
        ),
        // One moving indicator keeps the whole scan.
        (
            "a = 2*u; when {a > 0.8, x > 0.5} then hits = pre(hits) + 1; end when;",
            false,
            2.0,
        ),
    ] {
        let source = format!(
            "model Held input Real u = 0.25; Real a; Real x(start=0, fixed=true); \
             discrete Real hits(start=0, fixed=true); output Real y; \
             equation der(x) = 1; y = x + a; {body} end Held;"
        );
        assert_paths_agree(&source, "Held", false, &script);
        for mode in [SimSolverMode::RkLike, SimSolverMode::Bdf] {
            let run = run(&source, "Held", mode, false, false, &script);
            assert_eq!(run.skips_root_scans, held, "{mode:?}: {body}");
            let hits = run.audits.last().unwrap().visible.iter();
            let hits = hits.clone().find(|(name, _)| name == "hits").unwrap().1;
            assert_eq!(f64::from_bits(hits), expected_hits, "{mode:?}: {body}");
        }
    }
}
