use super::super::omc_session;
use super::*;
use rumoca_sim::sim_trace_compare::load_trace_json;

fn paths_in(root: &std::path::Path) -> MslPaths {
    MslPaths::current().with_results_dir(&root.join("results"))
}

fn settings() -> OmcSimSettings {
    OmcSimSettings {
        tolerance: Some(1e-6),
        start_time: Some(0.0),
        stop_time: Some(1.0),
        method: Some("dassl".into()),
        cflags: Some(String::new()),
        simflags: Some(String::new()),
        number_of_intervals: Some(2),
    }
}

#[test]
fn a_rerun_only_changes_the_tolerance() {
    let base = settings();
    assert!(Request::tighter(&OmcSimSettings::default(), 1e-8, None).is_none());
    for value in [0., -1., 1e-6, 1e-5, f64::NAN, f64::INFINITY] {
        assert!(Request::tighter(&base, value, None).is_none());
    }
    let requested = Request::tighter(&base, 1e-8, None).unwrap();
    assert!(requested.validate(None).is_err());
    assert!(requested.validate(Some(&base)).is_err());
    let mut actual = requested.settings.clone();
    actual.number_of_intervals = Some(3);
    assert!(requested.validate(Some(&actual)).is_err());
    actual.number_of_intervals = Some(2);
    actual.method = Some("ida".into());
    assert!(requested.validate(Some(&actual)).is_err());
}

fn tight_job<'a>(paths: &'a MslPaths, model: &str, sim_timeout: Duration) -> Simulation<'a> {
    Simulation {
        paths,
        run: Value::Null,
        stop_starting_after: None,
        purpose: Purpose::Tight,
        requests: BTreeMap::from([(
            model.to_string(),
            Request::tighter(&settings(), 1e-8, None).unwrap(),
        )]),
        sim_timeout,
    }
}

/// A tight rerun asks the session for the model's tight options under its
/// own file prefix, and declares the trace written from the result file
/// that same request produced, at the tight tolerance.
#[test]
fn a_tight_rerun_declares_the_trace_of_its_own_result_file() {
    let temp = tempfile::tempdir().expect("tempdir");
    let paths = paths_in(temp.path());
    let job = tight_job(&paths, "Event", Duration::from_secs(5));
    let (mut session, server) = omc_session::fake_session(
        &paths.sim_work_dir,
        omc_session::finishing_omc(&paths.sim_work_dir),
    );
    let (declared, poisoned) = job.run(&mut session, "Event");
    assert!(!poisoned);
    let relative = Purpose::Tight.relative("Event", 1e-8, None);
    assert_eq!(
        declared,
        ReferenceTrace::Trace {
            file: relative.to_string_lossy().replace('\\', "/"),
            tolerance: 1e-8,
            diagnostics: None,
        }
    );
    let written = load_trace_json(&paths.results_dir.join(&relative)).expect("tight trace");
    assert_eq!(written.names, vec!["u".to_string()]);
    drop(session);
    let requests = server.join().expect("fake omc thread");
    assert_eq!(
        requests[0],
        format!(
            "simulate(Event, tolerance=1e-8, startTime=0, stopTime=1, numberOfIntervals=2, outputFormat=\"csv\", fileNamePrefix=\"{}\")",
            Purpose::Tight.prefix("Event")
        )
    );
    assert_eq!(Purpose::Tight.prefix("Event"), "Event_tight");
}

/// A tight rerun that never answers, or whose run failed, declares why it
/// has no reference; only the unanswered one poisons its session.
#[test]
fn a_tight_rerun_without_a_result_declares_why() {
    let temp = tempfile::tempdir().expect("tempdir");
    let paths = paths_in(temp.path());
    let job = tight_job(&paths, "Event", Duration::from_millis(200));
    let (mut hung, server) = omc_session::fake_session(&paths.sim_work_dir, |_| None);
    let (declared, poisoned) = job.run(&mut hung, "Event");
    assert!(poisoned);
    assert!(
        matches!(&declared, ReferenceTrace::Unavailable { reason, .. } if reason == "Timeout"),
        "{declared:?}"
    );
    drop(hung);
    server.join().expect("fake omc thread");

    let failed = SimModelResult {
        status: "error".to_string(),
        error: Some("division by zero".to_string()),
        ..super::super::empty_omc_result()
    };
    assert_eq!(
        job.declare("Event", &job.requests["Event"], failed),
        Err("division by zero".to_string())
    );
    assert_eq!(
        job.spawn_failed("no omc".to_string()),
        ReferenceTrace::Unavailable {
            reason: "no omc".to_string(),
            attempted_in: Value::Null,
        }
    );
}

#[test]
fn integration_controls_preserve_the_grid_and_require_the_reported_settings() {
    let mut base = settings();
    base.start_time = Some(-1.0);
    base.number_of_intervals = Some(4);
    for (profile, method, flags) in [
        (Integration::DasslHybrid, "dassl", "-nls=hybrid"),
        (
            Integration::DasslHybridMaxStepSeconds(MaxStep::try_from(1e-4).unwrap()),
            "dassl",
            "-nls=hybrid -maxStepSize=1e-4",
        ),
        (Integration::Gbode, "gbode", ""),
        (
            Integration::GbodeRadau3Defect,
            "gbode",
            "-gbm=radauIIA3 -gbint=hermite_errctrl -gberr=contractive_defect",
        ),
        (
            Integration::GbodeMaxStepSeconds(MaxStep::try_from(1e-4).unwrap()),
            "gbode",
            "-maxStepSize=1e-4",
        ),
        (
            Integration::MaxStepSeconds(MaxStep::try_from(2.5e-6).unwrap()),
            "dassl",
            "-maxStepSize=2.5e-6",
        ),
    ] {
        let control = Some(Control::Integration(profile));
        let request = Request::tighter(&base, 1e-8, control).unwrap();
        let ordinary = request.with_original_solver(&base).unwrap();
        let mut reply = base.clone();
        reply.tolerance = Some(1e-8);
        assert!(ordinary.with_original_solver(&base).is_none());
        assert!(ordinary.validate(Some(&reply)).is_ok());
        assert!(request.validate(Some(&reply)).is_err());
        reply.method = Some(method.into());
        if !flags.is_empty() {
            assert!(request.validate(Some(&reply)).is_err());
        }
        reply.simflags = Some(flags.into());
        assert_eq!(request.validate(Some(&reply)).unwrap(), 1e-8);
        assert_ne!(
            Purpose::Comparison.relative("M", 1e-8, control),
            Purpose::Comparison.relative("M", 1e-8, None),
        );
        assert!(request.options().contains("numberOfIntervals=4"));
        if method != "dassl" {
            assert!(request.options().contains(method));
        }
        if flags.is_empty() {
            assert!(!request.options().contains("simflags="));
        } else {
            assert!(request.options().contains(flags));
        }
        assert!(Request::tighter(&reply, 1e-10, control).is_none());
    }
}

#[test]
fn a_dassl_control_must_be_confirmed_and_cannot_overwrite_another_profile() {
    let base = settings();
    let method = Some(Control::Jacobian(Jacobian::InternalNumerical));
    let request = Request::tighter(&base, 1e-8, method).unwrap();
    assert_eq!(base.simflags.as_deref(), Some(""));
    assert!(
        request
            .options()
            .contains("simflags=\"-jacobian=internalNumerical\"")
    );
    let mut reply = base.clone();
    reply.tolerance = Some(1e-8);
    assert!(request.validate(Some(&reply)).is_err());
    reply.simflags = Some("-jacobian=internalNumerical".into());
    assert_eq!(request.validate(Some(&reply)).unwrap(), 1e-8);
    assert_ne!(
        Purpose::Tight.relative("Machine", 1e-8, method),
        Purpose::Tight.relative("Machine", 1e-8, None)
    );
    reply.simflags = Some("-maxStepSize=0.01".into());
    assert!(Request::tighter(&reply, 1e-10, method).is_none());
    reply.simflags = Some(String::new());
    reply.method = Some("ida".into());
    assert!(Request::tighter(&reply, 1e-10, method).is_none());
}

#[test]
fn a_session_with_a_compiler_override_is_always_retired() {
    for workaround in [
        CompilerWorkaround::DisableSimplifyIfEquations,
        CompilerWorkaround::LegacyInstantiation,
        CompilerWorkaround::OmcTearing,
        CompilerWorkaround::RealAsscBeforeAliasElimination,
    ] {
        check_session_retirement(workaround);
    }
}

fn check_session_retirement(workaround: CompilerWorkaround) {
    let temp = tempfile::tempdir().unwrap();
    let paths = paths_in(temp.path());
    let mut job = tight_job(&paths, "M", Duration::from_secs(5));
    job.purpose = Purpose::Comparison;
    job.requests.insert(
        "M".into(),
        Request::original_tolerance(&settings(), Control::Compiler(workaround)).unwrap(),
    );
    for accept in [false, true] {
        let finish = omc_session::finishing_omc(&paths.sim_work_dir);
        let (mut session, server) =
            omc_session::fake_session(&paths.sim_work_dir, move |request| {
                if !accept && request == workaround.command() {
                    return Some("false".into());
                }
                finish(request)
            });
        let (declared, retire) = job.run(&mut session, "M");
        assert!(retire);
        drop(session);
        let requests = server.join().unwrap();
        assert_eq!(requests[0], workaround.command());
        if accept {
            assert!(requests[1].starts_with("simulate(M, tolerance=1e-6,"));
            let path = declared.path(&paths, 1e-6).unwrap();
            assert_eq!(
                path,
                paths.results_dir.join(Purpose::Comparison.relative(
                    "M",
                    1e-6,
                    Some(Control::Compiler(workaround))
                ))
            );
        } else {
            assert!(matches!(declared, ReferenceTrace::Unavailable { .. }));
            assert!(requests.iter().all(|r| !r.starts_with("simulate(")));
        }
    }
}
