//! A checked calibration must follow the actual parameter coordinates.

use super::*;

const SOURCE: &str =
    include_str!("../../fixtures/fmi-parameter-observation/RightLimitBindingProbe.mo");

#[test]
fn fmi3_parameter_check_follows_a_right_limit_restore() {
    run_probe(SOURCE);
}

#[test]
fn fmi3_parameter_check_follows_commits_of_dependent_bindings() {
    run_probe(&SOURCE.replace(
        "final parameter Real gain = checkedGain(calibration);",
        "final parameter Real shifted = calibration - 1;\n  \
         final parameter Real restored = shifted + 1;\n  \
         final parameter Real gain = checkedGain(restored);",
    ));
}

fn run_probe(source: &str) {
    const MODEL: &str = "RightLimitBindingProbe";
    let compiled = rumoca::Compiler::new()
        .model(MODEL)
        .compile_str(source, "RightLimitBindingProbe.mo")
        .expect("compile the checked calibration model");
    let work = tempdir().expect("parameter observation work directory");
    let fmu = build_named_fmu(work.path(), &compiled, "fmi3", MODEL);
    let model = fmu.root.join("sources/model.c");
    let text = fs::read_to_string(&model).expect("read generated FMI implementation");
    let point = "static void rmc_record_assertion_receipt_0(ModelInstance* m) {";
    assert_eq!(text.matches(point).count(), 1);
    fs::write(
        model,
        text.replace(
            point,
            &format!("size_t assertion_checks;\n{point}\n    ++assertion_checks;"),
        ),
    )
    .expect("observe when the original assertion runs");
    let xml = fs::read_to_string(fmu.root.join("modelDescription.xml")).unwrap();
    let reference = |name: &str| {
        let variable = xml
            .lines()
            .find(|line| line.contains(&format!("name=\"{name}\"")))
            .expect("fixture exposes the variable");
        lifecycle::attribute(variable, "valueReference")
    };
    let driver = work.path().join("calibration.c");
    fs::write(
        &driver,
        OWNED_EPOCH_DRIVER
            .replace("@TOKEN@", lifecycle::attribute(&xml, "instantiationToken"))
            .replace("@CALIBRATION@", reference("calibration"))
            .replace("@GAIN@", reference("exposedGain")),
    )
    .unwrap();
    let headers =
        workspace_root().join("crates/rumoca-phase-codegen/src/templates/fmi-ls-wasm/fmi3-headers");
    let exe = work.path().join("calibration");
    checked_output(
        Command::new("cc")
            .args([
                "-std=c11",
                "-Wall",
                "-Wextra",
                "-Werror",
                "-ffp-contract=off",
            ])
            .arg("-I")
            .arg(headers)
            .arg("-I")
            .arg(fmu.root.join("sources"))
            .arg(driver)
            .args(lifecycle::source_units(&fmu.root))
            .args(["-lm", "-o"])
            .arg(&exe),
        "compile parameter calibration and right-limit regression",
    );
    checked_output(
        &mut Command::new(exe),
        "check recalibration, restore, invalid writes, fault and reset",
    );
}

const OWNED_EPOCH_DRIVER: &str = r#"
#include <assert.h>
#include <string.h>
#include "model.h"

extern size_t assertion_checks;
static bool logged;

static void logger(fmi3InstanceEnvironment environment, fmi3Status status,
    fmi3String category, fmi3String message) {
    (void)environment;
    logged |= status == fmi3Error && strcmp(category, "assertion") == 0
        && strcmp(message, "Calibration must be positive") == 0;
}

static double update_event(fmi3Instance instance) {
    fmi3Boolean need, terminate, nominals_changed, values_changed, next_defined;
    fmi3Float64 next;
    assert(fmi3UpdateDiscreteStates(instance, &need, &terminate, &nominals_changed,
        &values_changed, &next_defined, &next) == fmi3OK);
    assert(!need && !terminate);
    return next_defined ? next : -1.0;
}

static double read(fmi3Instance instance, fmi3ValueReference reference) {
    double result;
    assert(fmi3GetFloat64(instance, &reference, 1, &result, 1) == fmi3OK);
    return result;
}

int main(void) {
    const fmi3ValueReference calibration = @CALIBRATION@, gain = @GAIN@;
    fmi3Instance instance = fmi3InstantiateModelExchange(
        "right limit", "@TOKEN@", NULL, fmi3False, fmi3True, NULL, logger);
    assert(instance);
    assert(fmi3EnterInitializationMode(instance, fmi3False, 0.0, 0.0, fmi3False, 0.0) == fmi3OK);
    assert(fmi3ExitInitializationMode(instance) == fmi3OK);
    assert(update_event(instance) == 0.02);
    assert(fmi3EnterContinuousTimeMode(instance) == fmi3OK);
    assert(assertion_checks == 1);

    /* The state root captures the event-entry parameter image before the
       importer changes the rig at the coincident scheduled instant. */
    const double state = 0.04;
    fmi3Boolean crossed, terminate;
    assert(fmi3SetTime(instance, 0.02) == fmi3OK);
    assert(fmi3SetContinuousStates(instance, &state, 1) == fmi3OK);
    assert(fmi3CompletedIntegratorStep(instance, fmi3False, &crossed, &terminate) == fmi3OK);
    assert(crossed && !terminate);
    assert(fmi3EnterEventMode(instance) == fmi3OK);
    assert(assertion_checks == 1);

    const fmi3ValueReference invalid_write[] = {calibration, gain};
    const double values[] = {16.0, 1.0};
    assert(fmi3SetFloat64(instance, invalid_write, 2, values, 2) == fmi3Error);
    assert(read(instance, calibration) == 4.0);
    assert(assertion_checks == 1);
    assert(fmi3SetFloat64(instance, &calibration, 1, values, 1) == fmi3OK);
    assert(read(instance, gain) == 4.0);
    assert(assertion_checks == 2);

    update_event(instance);
    assert(read(instance, calibration) == 4.0);
    assert(read(instance, gain) == 2.0);
    assert(assertion_checks == 3);

    const double invalid = -1.0;
    double unused;
    assert(fmi3SetFloat64(instance, &calibration, 1, &invalid, 1) == fmi3OK);
    assert(fmi3GetFloat64(instance, &gain, 1, &unused, 1) == fmi3Error);
    assert(logged);

    assert(fmi3Reset(instance) == fmi3OK);
    assert(fmi3EnterInitializationMode(instance, fmi3False, 0.0, 0.0, fmi3False, 0.0) == fmi3OK);
    assert(fmi3ExitInitializationMode(instance) == fmi3OK);
    assert(read(instance, gain) == 2.0);
    assert(assertion_checks == 4);
    fmi3FreeInstance(instance);
    return 0;
}
"#;
