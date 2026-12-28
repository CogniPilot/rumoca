use super::*;

const FAILURE: &str = include_str!("../../diagnostics/linear-retries.txt");
const CLEAN: &str =
    "LOG_SUCCESS | info | The initialization finished successfully without homotopy method.
LOG_SUCCESS | info | The simulation finished successfully.";

fn settings() -> Target {
    Target {
        compiler_workaround: Some(CompilerWorkaround::RealAsscBeforeAliasElimination),
        investigation: Investigation::Openmodelica,
        ..target()
    }
}

fn failed(paths: &MslPaths) -> SimModelResult {
    let mut result = internal_error(paths);
    result.error = Some(FAILURE.into());
    result.omc_diagnostics = result.error.clone();
    let original = result.omc_settings.as_mut().unwrap();
    original.method = Some("dassl".into());
    original.simflags = Some(String::new());
    original.number_of_intervals = Some(2);
    result
}

#[test]
fn linear_retry_requires_a_single_failed_system_before_the_first_output() {
    let dir = tempfile::tempdir().unwrap();
    let paths = MslPaths::current().with_results_dir(dir.path());
    let mut result = failed(&paths);
    let policy = settings();
    assert!(policy.applies_to(&result));
    result.omc_diagnostics = Some(FAILURE.replace("185", "321"));
    assert!(policy.applies_to(&result));
    for invalid in [
        FAILURE.replacen("185", "184", 1),
        FAILURE.replace("6.49236e-10", "0.6"),
        FAILURE.replace("1.48396850163984e-09", "NaN"),
        FAILURE.replace("MINUS ONE", "MINUS TWO"),
        FAILURE.replace("without homotopy method", "with 3 homotopy steps"),
        FAILURE.replace("model terminate", "incomplete log"),
        format!("{FAILURE}LOG_ASSERT | error | model assertion failed"),
        format!("{FAILURE}| | | unexpected diagnostic"),
    ] {
        result.omc_diagnostics = Some(invalid);
        assert!(!policy.applies_to(&result));
    }
    result.omc_diagnostics = Some(FAILURE.into());
    result.status = "success".into();
    assert!(!policy.applies_to(&result));
}

#[test]
fn linear_recovery_keeps_the_failed_attempt_and_requires_a_clean_pair() {
    let dir = tempfile::tempdir().unwrap();
    let paths = MslPaths::current().with_results_dir(dir.path());
    let policy = settings();
    let name = &policy.model_name;
    let mut result = failed(&paths);
    let selected = result
        .plan_reference(&paths, Some(&policy), &json!("run"))
        .unwrap();
    assert!(result.requires_confirmation());
    assert_eq!(
        selected.options(),
        ", tolerance=1e-8, startTime=0, stopTime=1, numberOfIntervals=2"
    );
    let file = |purpose: Purpose, tol| {
        let path = purpose.relative(name, tol, policy.control());
        let file = path.to_string_lossy().into_owned();
        write(
            &paths,
            &file,
            &[0., 0.5, 1.],
            &[Some(0.), Some(1.), Some(2.)],
        );
        ReferenceTrace::Trace {
            file,
            tolerance: tol,
            diagnostics: Some(CLEAN.into()),
        }
    };
    result.comparison_reference.as_mut().unwrap().outcome = file(Purpose::Comparison, 1e-8);
    assert!(!result.reference_assertions(&paths, name).is_empty());
    let tighter = tight_tolerance(&result).unwrap();
    result.tight_reference = Some(file(Purpose::Comparison, tighter));
    assert!(!result.reference_assertions(&paths, name).is_empty());
    result.tight_reference = Some(file(Purpose::Tight, tighter));
    assert!(result.reference_assertions(&paths, name).is_empty());
    assert_eq!(result.status, "error");
    assert_eq!(result.error.as_deref(), Some(FAILURE));
    assert_eq!(result.omc_settings.as_ref().unwrap().tolerance, Some(1e-6));

    let ReferenceTrace::Trace { diagnostics, .. } =
        &mut result.comparison_reference.as_mut().unwrap().outcome
    else {
        panic!("missing comparison trace");
    };
    *diagnostics = Some(format!(
        "{CLEAN}\nLOG_ASSERT | error | model assertion failed"
    ));
    assert!(!result.reference_assertions(&paths, name).is_empty());
    assert!(result.comparison_path(&paths, name).is_err());
}
