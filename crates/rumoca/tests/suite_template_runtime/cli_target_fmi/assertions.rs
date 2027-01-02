//! Parameter assertions survive source packaging and typed function emission.

use super::*;

#[test]
fn packaged_fmi_parameter_assertions_preserve_validation_and_free_fall() {
    if !conformance_prerequisites_are_available() {
        return;
    }
    assert_pinned_fmpy();
    let standards = standard_roots();
    let work = tempdir().expect("assertion FMI work directory");
    let compiled = rumoca::Compiler::new()
        .model("GuardedBody")
        .compile_str(SOURCE, "GuardedBody.mo")
        .expect("compile parameter-guarded tensor functions");
    let driver = work.path().join("assertions.py");
    fs::write(&driver, DRIVER).expect("write independent assertion importer");
    for (target, standard) in [("fmi2", &standards.0), ("fmi3", &standards.1)] {
        let fmu = build_named_fmu(work.path(), &compiled, target, "GuardedBody");
        validate_source_package(&fmu, standard);
        checked_output(
            Command::new("python3").arg(&driver).arg(&fmu.archive),
            &format!("{target} assertion validation and analytic free fall"),
        );
    }
}

/// A predicate that changes with time, a state, or an input and that no event
/// tracks, a call or a `noEvent` relation, owns no event (MLS §8.3.7): the
/// component admits it and advertises no indicator for it (#593).
#[test]
fn packaged_fmi_admits_changing_assertion_predicates_without_indicators() {
    for argument in [
        "valid(time)",
        "valid(x)",
        "valid(u)",
        "noEvent(time < 0.5)",
        "noEvent(x < 0.5)",
        "noEvent(u < 0.5)",
    ] {
        let source = format!(
            r#"
function valid
 input Real value;
 output Boolean accepted;
algorithm
 accepted := value > -1;
end valid;
model ChangingAssertion
 input Real u = 0;
 Real x(start=0,fixed=true);
equation
 der(x)=1;
 assert({argument}, "changing predicate");
end ChangingAssertion;
"#
        );
        let compiled = rumoca::Compiler::new()
            .model("ChangingAssertion")
            .compile_str(&source, "ChangingAssertion.mo")
            .expect("compile changing assertion");
        let work = tempdir().expect("changing assertion work directory");
        for target in ["fmi2", "fmi3"] {
            let destination = work.path().join(target);
            rumoca::compile_packaged_target(
                &compiled,
                "ChangingAssertion",
                target,
                destination.clone(),
            )
            .unwrap_or_else(|error| panic!("{target}/{argument}: {error:#}"));
            let description = fs::read_to_string(
                destination
                    .join("ChangingAssertion")
                    .join("modelDescription.xml"),
            )
            .expect("the packaged component describes itself");
            assert_eq!(
                indicator_count(target, &description),
                0,
                "{target}/{argument}: {description}"
            );
        }
    }
}

/// Such an assertion is checked only at accepted points (#593): a trial
/// evaluation past its failure passes, and the first accepted point at or
/// after t = 0.06 fails with the message, in Model Exchange and in
/// Co-Simulation, with no event in the model and next to an unrelated one.
#[test]
fn packaged_fmi_checks_a_noevent_assertion_at_accepted_points() {
    for (label, declaration, event) in [
        ("without_events", "", ""),
        (
            "with_an_event",
            "discrete Real k(start=0,fixed=true);",
            "when x > 0.05 then k = pre(k) + 1; end when;",
        ),
    ] {
        let source = format!(
            r#"
model AcceptedAssertion
 Real x(start=0,fixed=true,nominal=100,unit="m");
 {declaration}
equation
 der(x)=sin(10*time);
 {event}
 assert(noEvent(time < 0.06 or x > 10), "must hold before 0.06");
end AcceptedAssertion;
"#
        );
        let compiled = rumoca::Compiler::new()
            .model("AcceptedAssertion")
            .compile_str(&source, "AcceptedAssertion.mo")
            .expect("compile accepted-point assertion");
        let work = tempdir().expect("accepted assertion work directory");
        for target in ["fmi2", "fmi3"] {
            let destination = work.path().join(target);
            rumoca::compile_packaged_target(
                &compiled,
                "AcceptedAssertion",
                target,
                destination.clone(),
            )
            .unwrap_or_else(|error| panic!("{label}/{target}: {error:#}"));
            let root = destination.join("AcceptedAssertion");
            let description = fs::read_to_string(root.join("modelDescription.xml"))
                .expect("the packaged component describes itself");
            assert_eq!(
                indicator_count(target, &description),
                usize::from(!event.is_empty()),
                "{label}/{target}: only the when-clause owns an indicator"
            );
            assert!(
                description.contains("<Unit name=\"m\"><BaseUnit m=\"1\"/>"),
                "{description}"
            );
            assert!(description.contains("unit=\"m\""), "{description}");
            assert!(description.contains("nominal=\"100.0\""), "{description}");
            run_accepted_driver(label, target, &root, &description);
        }
    }
}

/// A completed-step callback is unnecessary for an event-free explicit
/// state, but is necessary for a warning checked at accepted points.
#[test]
fn fmi3_completed_step_flag_matches_accepted_point_work() {
    for (assertion, required) in [
        ("", false),
        (
            r#"assert(noEvent(time < 0.06), "late warning", AssertionLevel.warning);"#,
            true,
        ),
    ] {
        let source = format!(
            "model AcceptedWarning\nReal x(start=0,fixed=true);\nequation\nder(x)=1;\n{assertion}\nend AcceptedWarning;"
        );
        let compiled = rumoca::Compiler::new()
            .model("AcceptedWarning")
            .compile_str(&source, "AcceptedWarning.mo")
            .expect("compile warning fixture");
        let work = tempdir().expect("temporary FMI target");
        rumoca::compile_packaged_target(
            &compiled,
            "AcceptedWarning",
            "fmi3",
            work.path().to_owned(),
        )
        .expect("package warning fixture");
        let text = fs::read_to_string(work.path().join("AcceptedWarning/modelDescription.xml"))
            .expect("read XML");
        assert_eq!(indicator_count("fmi3", &text), 0, "{text}");
        assert_eq!(
            text.contains("needsCompletedIntegratorStep=\"true\""),
            required,
            "{text}"
        );
    }
}

/// Builds the packaged component in `root` with its Model Exchange and
/// Co-Simulation driver and checks where the assertion fails in each.
fn run_accepted_driver(label: &str, target: &str, root: &std::path::Path, description: &str) {
    let (driver, token, headers) = match target {
        "fmi2" => (
            ACCEPTED_FMI2,
            lifecycle::attribute(description, "guid"),
            "crates/rumoca/tests/fixtures/fmi2-headers",
        ),
        _ => (
            ACCEPTED_FMI3,
            lifecycle::attribute(description, "instantiationToken"),
            "crates/rumoca-phase-codegen/src/templates/fmi-ls-wasm/fmi3-headers",
        ),
    };
    let input = root.join("accepted.c");
    let binary = root.join("accepted");
    let needs_completed_step = if target == "fmi2" {
        !description.contains("completedIntegratorStepNotNeeded=\"true\"")
    } else {
        description.contains("needsCompletedIntegratorStep=\"true\"")
    };
    fs::write(
        &input,
        driver.replace("@TOKEN@", token).replace(
            "@NEEDS_COMPLETED_STEP@",
            if needs_completed_step { "1" } else { "0" },
        ),
    )
    .unwrap();
    checked_output(
        Command::new("cc")
            .args([
                "-std=c11",
                "-ffp-contract=off",
                "-Wall",
                "-Wextra",
                "-Werror",
            ])
            .arg(format!("-I{}", root.join("sources").display()))
            .arg(format!("-I{}", workspace_root().join(headers).display()))
            .arg(&input)
            .args(lifecycle::source_units(root))
            .args(["-lm", "-o"])
            .arg(&binary),
        "compile accepted-point assertion driver",
    );
    for mode in ["me", "cs"] {
        let output = checked_output(
            Command::new(&binary).arg(mode),
            "execute accepted-point assertion driver",
        );
        let report = String::from_utf8_lossy(&output.stdout);
        let expected = if mode == "me" {
            "trial ok\nfailed at 0.060\n"
        } else {
            "step 0.02 ok\nstep 0.04 ok\nfailed at 0.060\n"
        };
        assert_eq!(report, expected, "{label}/{target}/{mode}");
    }
}

fn indicator_count(target: &str, description: &str) -> usize {
    if target == "fmi2" {
        lifecycle::attribute(description, "numberOfEventIndicators")
            .parse()
            .expect("an FMI 2 indicator count")
    } else {
        description.matches("<EventIndicator ").count()
    }
}

/// Model Exchange: a trial derivative evaluation at t = 0.07, then explicit
/// Euler steps of 1 ms from 0, each completed; Co-Simulation: steps of 20 ms.
/// The assertion message must reach the logger.
const ACCEPTED_FMI2: &str = r#"
#include <stdarg.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include "model.h"
#include "fmi2Functions.h"
static int logged = 0;
static void logger(fmi2ComponentEnvironment e, fmi2String n, fmi2Status s, fmi2String category, fmi2String message, ...) {
    (void)e; (void)n; (void)s; (void)category;
    char text[512];
    va_list arguments;
    va_start(arguments, message);
    vsnprintf(text, sizeof text, message, arguments);
    va_end(arguments);
    if (strstr(text, "must hold before 0.06")) logged = 1;
}
int main(int argc, char** argv) {
    const int cs = argc > 1 && strcmp(argv[1], "cs") == 0;
    fmi2CallbackFunctions callbacks = {0};
    callbacks.logger = logger; callbacks.allocateMemory = calloc; callbacks.freeMemory = free;
    fmi2Component m = fmi2Instantiate("accepted", cs ? fmi2CoSimulation : fmi2ModelExchange, "@TOKEN@", NULL, &callbacks, 0, 1);
    if (!m || fmi2SetupExperiment(m, 0, 0, 0, 0, 0) != fmi2OK || fmi2EnterInitializationMode(m) != fmi2OK || fmi2ExitInitializationMode(m) != fmi2OK) return 2;
    if (cs) {
        for (int k = 0; k < 5; ++k) {
            const double t = 0.02 * k;
            if (fmi2DoStep(m, t, 0.02, fmi2True) != fmi2OK) { printf("failed at %.3f\n", t + 0.02); return logged ? 0 : 3; }
            printf("step %.2f ok\n", t + 0.02);
        }
        return 4;
    }
    fmi2EventInfo info;
    if (fmi2NewDiscreteStates(m, &info) != fmi2OK || fmi2EnterContinuousTimeMode(m) != fmi2OK) return 2;
    double x = 0.0, dx = 0.0;
    fmi2Boolean enter, terminate;
    double nominal;
    if (fmi2GetNominalsOfContinuousStates(m, &nominal, 1) != fmi2OK || nominal != 100.0) return 7;
    if (fmi2SetTime(m, 0.07) != fmi2OK || fmi2SetContinuousStates(m, &x, 1) != fmi2OK || fmi2GetDerivatives(m, &dx, 1) != fmi2OK) return 5;
    printf("trial ok\n");
    for (int k = 1; k <= 100; ++k) {
        const double t = 0.001 * k;
        x += 0.001 * dx;
        if (fmi2SetTime(m, t) != fmi2OK || fmi2SetContinuousStates(m, &x, 1) != fmi2OK || fmi2GetDerivatives(m, &dx, 1) != fmi2OK) return 6;
        if (@NEEDS_COMPLETED_STEP@ && fmi2CompletedIntegratorStep(m, fmi2True, &enter, &terminate) != fmi2OK) { printf("failed at %.3f\n", t); return logged ? 0 : 3; }
    }
    return 4;
}
"#;

const ACCEPTED_FMI3: &str = r#"
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include "model.h"
#include "fmi3Functions.h"
static int logged = 0;
static void logger(fmi3InstanceEnvironment e, fmi3Status s, fmi3String category, fmi3String message) {
    (void)e; (void)s; (void)category;
    if (strstr(message, "must hold before 0.06")) logged = 1;
}
int main(int argc, char** argv) {
    const int cs = argc > 1 && strcmp(argv[1], "cs") == 0;
    fmi3Instance m = cs
        ? fmi3InstantiateCoSimulation("accepted", "@TOKEN@", NULL, fmi3False, fmi3True, fmi3False, fmi3False, NULL, 0, NULL, logger, NULL)
        : fmi3InstantiateModelExchange("accepted", "@TOKEN@", NULL, fmi3False, fmi3True, NULL, logger);
    if (!m || fmi3EnterInitializationMode(m, fmi3False, 0, 0, fmi3False, 0) != fmi3OK || fmi3ExitInitializationMode(m) != fmi3OK) return 2;
    if (cs) {
        for (int k = 0; k < 5; ++k) {
            const double t = 0.02 * k;
            fmi3Boolean event, terminate, early;
            double last;
            if (fmi3DoStep(m, t, 0.02, fmi3True, &event, &terminate, &early, &last) != fmi3OK) { printf("failed at %.3f\n", t + 0.02); return logged ? 0 : 3; }
            printf("step %.2f ok\n", t + 0.02);
        }
        return 4;
    }
    fmi3Boolean b1, b2, b3, b4, b5;
    double next;
    if (fmi3UpdateDiscreteStates(m, &b1, &b2, &b3, &b4, &b5, &next) != fmi3OK || fmi3EnterContinuousTimeMode(m) != fmi3OK) return 2;
    double x = 0.0, dx = 0.0;
    fmi3Boolean enter, terminate;
    double nominal;
    if (fmi3GetNominalsOfContinuousStates(m, &nominal, 1) != fmi3OK || nominal != 100.0) return 7;
    if (fmi3SetTime(m, 0.07) != fmi3OK || fmi3SetContinuousStates(m, &x, 1) != fmi3OK || fmi3GetContinuousStateDerivatives(m, &dx, 1) != fmi3OK) return 5;
    printf("trial ok\n");
    for (int k = 1; k <= 100; ++k) {
        const double t = 0.001 * k;
        x += 0.001 * dx;
        if (fmi3SetTime(m, t) != fmi3OK || fmi3SetContinuousStates(m, &x, 1) != fmi3OK || fmi3GetContinuousStateDerivatives(m, &dx, 1) != fmi3OK) return 6;
        if (@NEEDS_COMPLETED_STEP@ && fmi3CompletedIntegratorStep(m, fmi3True, &enter, &terminate) != fmi3OK) { printf("failed at %.3f\n", t); return logged ? 0 : 3; }
    }
    return 4;
}
"#;

#[test]
fn packaged_fmi_reports_state_events_independently_of_a_static_assertion() {
    for assertion in ["", "assert(mass > 0, \"mass must be positive\");"] {
        let source = format!(
            r#"
model StaticAssertConditional
 parameter Real mass=1;
 Real z(start=0);
equation
 {assertion}
 der(z)=if z < 0 then 1 else -1;
end StaticAssertConditional;
"#
        );
        let compiled = rumoca::Compiler::new()
            .model("StaticAssertConditional")
            .compile_str(&source, "StaticAssertConditional.mo")
            .unwrap();
        let work = tempdir().unwrap();
        for target in ["fmi2", "fmi3"] {
            let destination = work.path().join(target);
            rumoca::compile_packaged_target(
                &compiled,
                "StaticAssertConditional",
                target,
                destination.clone(),
            )
            .unwrap_or_else(|error| panic!("{target}: {error:#}"));
            let description = fs::read_to_string(
                destination
                    .join("StaticAssertConditional")
                    .join("modelDescription.xml"),
            )
            .expect("the packaged component describes itself");
            let advertised = if target == "fmi2" {
                description.contains("numberOfEventIndicators=\"1\"")
            } else {
                description.matches("<EventIndicator ").count() == 1
            };
            assert!(
                advertised,
                "{target} advertises its one state event: {description}"
            );
        }
    }
}

const SOURCE: &str = r#"
function validParameters
 input Real mass;
 input Real gravity;
 output Boolean accepted;
algorithm
 accepted := mass > 0 and gravity >= 0;
end validParameters;

function solveInertia
 input Real J[3,3];
 input Real b[3];
 output Real x[3];
 output Boolean accepted;
 protected Real L[3,3]; Real z[3]; Real pivot;
algorithm
 L := zeros(3,3);
 x := zeros(3);
 z := zeros(3);
 accepted := true;
 for i in 1:3 loop
   for j in 1:3 loop
    if j <= i then
     pivot := J[i,j];
     for k in 1:3 loop
       if k < j then
         pivot := pivot - L[i,k]*L[j,k];
       end if;
     end for;
     if i == j then
       if pivot > 0 then
         L[i,j] := sqrt(pivot);
       else
         accepted := false;
         L[i,j] := 1;
       end if;
     else
       L[i,j] := pivot/L[j,j];
     end if;
    end if;
   end for;
 end for;
 for i in 1:3 loop
   pivot := b[i];
   for k in 1:3 loop
     if k < i then
       pivot := pivot - L[i,k]*z[k];
     end if;
   end for;
   z[i] := pivot/L[i,i];
 end for;
 for i in 3:-1:1 loop
   pivot := z[i];
   for k in 1:3 loop
     if k > i then
       pivot := pivot - L[k,i]*x[k];
     end if;
   end for;
   x[i] := pivot/L[i,i];
 end for;
end solveInertia;

function acceleration
 input Real mass;
 input Real J[3,3];
 input Real force[3];
 output Real a[3];
 protected Boolean accepted;
algorithm
 assert(mass > 0,"mass must be positive");
 (a,accepted) := solveInertia(J,force);
 assert(accepted,"inertia must be positive definite");
 a := a/mass;
end acceleration;

model GuardedBody
 parameter Real mass = 1;
 parameter Real g = 9.8;
 parameter Real inertia = 2;
 Real p[3](each start=0,each fixed=true);
 Real v[3](each start=0,each fixed=true);
 parameter Real J[3,3] = {{inertia,0,0},{0,3,0},{0,0,4}};
equation
 assert(validParameters(mass,g),"physical parameters must be valid");
 der(p)=v;
 der(v)=acceleration(mass,J,cross(v,v))+{0,0,-g};
end GuardedBody;
"#;

const DRIVER: &str = r#"
import sys
import numpy as np
from fmpy import extract, read_model_description, simulate_fmu
from fmpy.simulation import instantiate_fmu
from fmpy.fmi1 import FMICallException
import shutil

description = read_model_description(sys.argv[1])
variables = {v.name:v for v in description.modelVariables}
fmi3 = description.fmiVersion.startswith('3.')
inertia_vr = variables['inertia'].valueReference
matrix_variables = [variables['J']] if fmi3 else [variables[f'J[{i},{j}]'] for i in range(1,4) for j in range(1,4)]
assert all(v.causality == 'calculatedParameter' for v in matrix_variables)

def check_parameter_lifecycle(interface):
    directory = extract(sys.argv[1])
    fmu = instantiate_fmu(directory, description, fmi_type=interface)
    get = fmu.getFloat64 if fmi3 else fmu.getReal
    set_value = fmu.setFloat64 if fmi3 else fmu.setReal
    def initialize():
        if not fmi3:
            fmu.setupExperiment(startTime=0.0)
        fmu.enterInitializationMode()
        fmu.exitInitializationMode()
    def matrix():
        references = [v.valueReference for v in matrix_variables]
        return get(references, nValues=9) if fmi3 else get(references)
    try:
        initialize()
        assert matrix() == [2,0,0,0,3,0,0,0,4]
        set_value([inertia_vr], [5.0])
        assert matrix() == [5,0,0,0,3,0,0,0,4], (interface, matrix())
        set_value([inertia_vr], [-1.0])
        try:
            matrix()
        except FMICallException as error:
            assert error.status == 3, error
        else:
            raise AssertionError((interface, 'changed invalid inertia was accepted'))
        fmu.reset()
        initialize()
        assert matrix() == [2,0,0,0,3,0,0,0,4]
    finally:
        fmu.freeInstance()
        shutil.rmtree(directory)

for interface in ['ModelExchange', 'CoSimulation']:
    check_parameter_lifecycle(interface)
    result = simulate_fmu(sys.argv[1], fmi_type=interface, stop_time=1.0,
        output_interval=0.01, output=['p', 'v', 'p[1]', 'p[2]', 'p[3]', 'v[1]', 'v[2]', 'v[3]'],
        relative_tolerance=1e-9)
    def vector(row, name):
        return np.asarray(row[name]) if name in result.dtype.names else np.array([row[f'{name}[{i}]'] for i in range(1,4)])
    for row in result:
        t=float(row['time'])
        assert np.max(np.abs(vector(row,'p')-[0,0,-4.9*t*t])) < 1e-6, (interface,t,row)
        assert np.max(np.abs(vector(row,'v')-[0,0,-9.8*t])) < 1e-6, (interface,t,row)
    for parameters in [{'mass':-1}, {'mass':0}, {'g':-1}, {'inertia':-1}, {'inertia':0}]:
        try:
            simulate_fmu(sys.argv[1], fmi_type=interface, stop_time=0.01, start_values=parameters)
        except FMICallException as error:
            assert error.status == 3, (parameters,error)
        else:
            raise AssertionError((interface,parameters,'invalid physical parameters were accepted'))
"#;

#[test]
fn a_retained_assertion_in_a_sampled_call_uses_its_clock_lane() {
    let source = r#"
model ClockedCheck
  function check
    input Real u;
    output Real y;
  algorithm
    assert(u>0,"clocked test");
    y:=u;
  end check;
  input Real u(start=1);
  discrete output Real y(start=0,fixed=true);
equation
  when sample(.5,.5) then y=check(u); end when;
end ClockedCheck;
"#;
    let compiled = rumoca::Compiler::new()
        .model("ClockedCheck")
        .compile_str(source, "ClockedCheck.mo")
        .unwrap();
    let work = tempdir().unwrap();
    for target in ["fmi2", "fmi3"] {
        let destination = work.path().join(target);
        rumoca::compile_packaged_target(&compiled, "ClockedCheck", target, destination.clone())
            .unwrap();
        let root = destination.join("ClockedCheck");
        let xml = fs::read_to_string(root.join("modelDescription.xml")).unwrap();
        let input = xml.split_once("name=\"u\"").unwrap().1;
        let (token, headers) = if target == "fmi2" {
            ("guid", "crates/rumoca/tests/fixtures/fmi2-headers")
        } else {
            (
                "instantiationToken",
                "crates/rumoca-phase-codegen/src/templates/fmi-ls-wasm/fmi3-headers",
            )
        };
        let driver = destination.join("clocked-check.c");
        fs::write(
            &driver,
            SAMPLED_ASSERTION_DRIVER
                .replace("@TOKEN@", lifecycle::attribute(&xml, token))
                .replace("@INPUT@", lifecycle::attribute(input, "valueReference")),
        )
        .unwrap();
        let binary = destination.join("clocked-check");
        checked_output(
            Command::new("cc")
                .args(["-std=c11", "-Wall", "-Wextra", "-Werror"])
                .arg(if target == "fmi2" { "-DFMI2" } else { "-DFMI3" })
                .arg(format!("-I{}", root.join("sources").display()))
                .arg(format!("-I{}", workspace_root().join(headers).display()))
                .args(lifecycle::source_units(&root))
                .arg(driver)
                .args(["-lm", "-o"])
                .arg(&binary),
            "compile sampled assertion driver",
        );
        checked_output(&mut Command::new(binary), "check sampled assertion timing");
    }
}

const SAMPLED_ASSERTION_DRIVER: &str = r#"
#include <assert.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include "model.h"

static unsigned failures;
#ifdef FMI2
#include <stdarg.h>
#include "fmi2Functions.h"
static void logger(fmi2ComponentEnvironment env, fmi2String name, fmi2Status status,
                   fmi2String category, fmi2String format, ...) {
    (void)env; (void)name; (void)category;
    char message[256];
    va_list args;
    va_start(args, format);
    vsnprintf(message, sizeof message, format, args);
    va_end(args);
    if (status == fmi2Error && strcmp(message, "clocked test") == 0) ++failures;
}
int main(void) {
    fmi2CallbackFunctions callbacks = {logger, calloc, free, NULL, NULL};
    fmi2Component m = fmi2Instantiate("sampled", fmi2CoSimulation, "@TOKEN@", NULL, &callbacks, 0, 1);
    const fmi2ValueReference input = @INPUT@;
    const double invalid = -1;
    assert(m && fmi2SetupExperiment(m, 0, 0, 0, 0, 0) == fmi2OK);
    assert(fmi2EnterInitializationMode(m) == fmi2OK && fmi2ExitInitializationMode(m) == fmi2OK);
    assert(fmi2SetReal(m, &input, 1, &invalid) == fmi2OK);
    assert(fmi2DoStep(m, 0, 0.25, fmi2True) == fmi2OK && failures == 0);
    assert(fmi2DoStep(m, 0.25, 0.25, fmi2True) == fmi2Error && failures == 1);
    fmi2FreeInstance(m);
    return 0;
}
#else
#include "fmi3Functions.h"
static void logger(fmi3InstanceEnvironment env, fmi3Status status, fmi3String category, fmi3String message) {
    (void)env; (void)category;
    if (status == fmi3Error && strcmp(message, "clocked test") == 0) ++failures;
}
int main(void) {
    fmi3Instance m = fmi3InstantiateCoSimulation("sampled", "@TOKEN@", NULL,
        false, true, false, false, NULL, 0, NULL, logger, NULL);
    const fmi3ValueReference input = @INPUT@;
    const double invalid = -1;
    bool event, terminate, early;
    double last;
    assert(m && fmi3EnterInitializationMode(m, false, 0, 0, false, 0) == fmi3OK);
    assert(fmi3ExitInitializationMode(m) == fmi3OK);
    assert(fmi3SetFloat64(m, &input, 1, &invalid, 1) == fmi3OK);
    assert(fmi3DoStep(m, 0, 0.25, true, &event, &terminate, &early, &last) == fmi3OK && failures == 0);
    assert(last == 0.25 && !event && !terminate && !early);
    assert(fmi3DoStep(m, 0.25, 0.25, true, &event, &terminate, &early, &last) == fmi3Error && failures == 1);
    fmi3FreeInstance(m);
    return 0;
}
#endif
"#;

#[test]
fn generated_fmi_event_assertions_preserve_failure_priority() {
    const SOURCE: &str = r#"
model EventAssertionPriority
  Real x(start=0, fixed=true);
  parameter Boolean ordinaryEnabled=true annotation(Evaluate=false);
  Boolean inBounds(start=true, fixed=true);
equation
  der(x) = 1;
  when sample(0.1, 1) then
    inBounds = false;
  end when;
  assert(noEvent(inBounds or time < 0.1), "accepted assertion failed");
  assert(inBounds or not ordinaryEnabled, "ordinary assertion failed");
end EventAssertionPriority;
"#;
    let model = "EventAssertionPriority";
    let compiled = rumoca::Compiler::new()
        .model(model)
        .compile_str(SOURCE, "EventAssertionPriority.mo")
        .unwrap();
    let work = tempdir().unwrap();
    let out = work.path().join("out");
    rumoca::compile_packaged_target(&compiled, model, "fmi3", out.clone()).unwrap();
    let root = out.join(model);
    let xml = fs::read_to_string(root.join("modelDescription.xml")).unwrap();
    let enabled = xml.split_once("name=\"ordinaryEnabled\"").unwrap().1;
    let driver = work.path().join("driver.c");
    fs::write(
        &driver,
        PRIORITY_DRIVER
            .replace(
                "@IDENTIFIER@",
                lifecycle::attribute(&xml, "modelIdentifier"),
            )
            .replace("@TOKEN@", lifecycle::attribute(&xml, "instantiationToken"))
            .replace("@ENABLED@", lifecycle::attribute(enabled, "valueReference")),
    )
    .unwrap();
    let headers =
        workspace_root().join("crates/rumoca-phase-codegen/src/templates/fmi-ls-wasm/fmi3-headers");
    let binary = work.path().join("assertion-priority");
    checked_output(
        Command::new("cc")
            .args(["-std=c11", "-Wall", "-Wextra", "-Werror"])
            .arg(format!("-I{}", headers.display()))
            .args(lifecycle::source_units(&root))
            .arg(driver)
            .args(["-lm", "-o"])
            .arg(&binary),
        "build event assertion priority test",
    );
    checked_output(&mut Command::new(binary), "check event assertion priority");
}

const PRIORITY_DRIVER: &str = r#"
#define FMI3_FUNCTION_PREFIX @IDENTIFIER@_
#include "fmi3Functions.h"
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#define CHECK(ok) do { if (!(ok)) { fprintf(stderr, "check failed at %d\n", __LINE__); exit(1); } } while (0)
typedef struct { unsigned ordinary; unsigned accepted; } Failures;

static void logger(fmi3InstanceEnvironment environment, fmi3Status status,
                   fmi3String category, fmi3String message) {
    (void)category;
    Failures *failures = environment;
    if (status == fmi3Error) {
        failures->ordinary += strstr(message, "ordinary assertion failed") != NULL;
        failures->accepted += strstr(message, "accepted assertion failed") != NULL;
    }
}

static void run(bool ordinary) {
    Failures failures = {0};
    fmi3Instance m = fmi3InstantiateCoSimulation("priority", "@TOKEN@", NULL,
        false, true, false, false, NULL, 0, &failures, logger, NULL);
    const fmi3ValueReference enabled = @ENABLED@;
    CHECK(m);
    CHECK(fmi3EnterInitializationMode(m, false, 0, 0, false, 0) == fmi3OK);
    CHECK(fmi3SetBoolean(m, &enabled, 1, &ordinary, 1) == fmi3OK);
    CHECK(fmi3ExitInitializationMode(m) == fmi3OK);
    bool event, terminate, early;
    double last;
    CHECK(fmi3DoStep(m, 0, 0.05, true, &event, &terminate, &early, &last) == fmi3OK);
    CHECK(fmi3DoStep(m, 0.05, 0.05, true, &event, &terminate, &early, &last) == fmi3Error);
    CHECK(failures.ordinary == ordinary && failures.accepted == !ordinary);
    fmi3FreeInstance(m);
}

int main(void) {
    run(true);
    run(false);
    return 0;
}
"#;

#[test]
fn fmi3_exact_refresh_reuses_only_covered_error_assertions() {
    const SOURCE: &str = r#"
model RefreshAssertion
  function reciprocal
    input Real x;
    output Real y;
  algorithm
    assert(x >= 0, "Nonnegative input required: " + String(x));
    @FUNCTION_ASSERTION@
    y := 1 / x;
  end reciprocal;
  function relay
    input Real x;
    output Real y;
  algorithm
    y := reciprocal(x);
  end relay;
  input Real x = 1;
  input Real z = 1;
  output Real y = @CALL@(x);
  @DECLARATION@
equation
  @EQUATION@
end RefreshAssertion;
"#;
    let cases = [
        ("covered", "", "", "", 1),
        ("nested", "", "", "", 1),
        ("distinct", "", "output Real w;", "w = reciprocal(z);", 2),
        (
            "independent",
            "",
            "",
            r#"assert(z >= 0, "Independent assertion");"#,
            1,
        ),
        (
            "warning",
            r#"assert(x >= 1, "Low input warning", AssertionLevel.warning);"#,
            "",
            "",
            0,
        ),
    ];
    let work = tempdir().unwrap();
    for (case, function_assertion, declaration, equation, covered_programs) in cases {
        let source = SOURCE
            .replace("@FUNCTION_ASSERTION@", function_assertion)
            .replace(
                "@CALL@",
                if case == "nested" {
                    "relay"
                } else {
                    "reciprocal"
                },
            )
            .replace("@DECLARATION@", declaration)
            .replace("@EQUATION@", equation);
        let compiled = rumoca::Compiler::new()
            .model("RefreshAssertion")
            .compile_str(&source, "RefreshAssertion.mo")
            .unwrap();
        let case_root = work.path().join(case);
        let fmu = build_named_fmu(&case_root, &compiled, "fmi3", "RefreshAssertion");
        let code = fs::read_to_string(fmu.root.join("sources/model.c")).unwrap();
        assert_public_refresh_coverage(&code, covered_programs, case);
        if case == "covered" || case == "nested" {
            assert_value_only_entry(&fmu.root, case == "nested");
        }
        run_refresh_assertion_driver(&fmu.root, &case_root, case);
    }
}

fn run_refresh_assertion_driver(root: &Path, case_root: &Path, case: &str) {
    let xml = fs::read_to_string(root.join("modelDescription.xml")).unwrap();
    let reference = |name| {
        let variable = xml.split_once(&format!("name=\"{name}\"")).unwrap().1;
        lifecycle::attribute(variable, "valueReference")
    };
    let driver = case_root.join("driver.c");
    fs::write(
        &driver,
        REFRESH_ASSERTION_DRIVER
            .replace(
                "@IDENTIFIER@",
                lifecycle::attribute(&xml, "modelIdentifier"),
            )
            .replace("@TOKEN@", lifecycle::attribute(&xml, "instantiationToken"))
            .replace("@X@", reference("x"))
            .replace("@Y@", reference("y"))
            .replace("@Z@", reference("z"))
            .replace("@CASE@", case),
    )
    .unwrap();
    let headers =
        workspace_root().join("crates/rumoca-phase-codegen/src/templates/fmi-ls-wasm/fmi3-headers");
    let binary = case_root.join("assertion-refresh");
    checked_output(
        Command::new("cc")
            .args(["-std=c11", "-Wall", "-Wextra", "-Werror"])
            .arg("-I")
            .arg(headers)
            .args(lifecycle::source_units(root))
            .arg(driver)
            .args(["-lm", "-o"])
            .arg(&binary),
        "compile FMI public read with a retained assertion",
    );
    checked_output(&mut Command::new(binary), case);
}

fn assert_value_only_entry(root: &Path, nested: bool) {
    let assignments = fs::read_to_string(root.join("sources/rmc_assign.c")).unwrap();
    let entry = assignments
        .lines()
        .find_map(|line| line.split_once("status=rumoca_scalar_pure_"))
        .and_then(|(_, call)| call.split_once('('))
        .map(|(entry, _)| entry)
        .unwrap();
    assert!(entry.ends_with("_reads_0"), "{assignments}");
    if !nested {
        return;
    }
    let functions = fs::read_to_string(root.join("sources/rmc_functions.c")).unwrap();
    let signature = format!("int rumoca_pure_{entry}(");
    let start = functions
        .match_indices(&signature)
        .map(|(start, _)| &functions[start..])
        .find(|tail| tail.lines().next().is_some_and(|line| line.ends_with('{')))
        .unwrap();
    let body = start.split_once("\nreturn 0;").unwrap().0;
    assert!(
        body.lines().any(|line| {
            line.split_once("status=rumoca_pure_")
                .is_some_and(|(_, call)| {
                    call.split_once('(')
                        .is_some_and(|(callee, _)| callee.ends_with("_reads_0"))
                })
        }),
        "{body}"
    );
}

#[test]
fn fmi3_exact_refresh_reuses_assertions_with_literal_tensor_arguments() {
    const SOURCE: &str = r#"
model LiteralTensorAssertion
  function scaledReciprocal
    input Real x;
    input Real weights[2];
    output Real y;
  algorithm
    assert(x >= 0, "Nonnegative input required");
    y := weights[1] / x + weights[2];
  end scaledReciprocal;
  input Real x = 1;
  output Real y = scaledReciprocal(x, {1, 2});
end LiteralTensorAssertion;
"#;
    let work = tempdir().unwrap();
    let compiled = rumoca::Compiler::new()
        .model("LiteralTensorAssertion")
        .compile_str(SOURCE, "LiteralTensorAssertion.mo")
        .unwrap();
    let fmu = build_named_fmu(work.path(), &compiled, "fmi3", "LiteralTensorAssertion");
    let code = fs::read_to_string(fmu.root.join("sources/model.c")).unwrap();
    assert_public_refresh_coverage(&code, 1, "literal tensor");
}

fn assert_public_refresh_coverage(code: &str, covered_programs: usize, case: &str) {
    let public_read = code
        .split_once("Status settle_public_values(")
        .unwrap()
        .1
        .split_once("\n}")
        .unwrap()
        .0;
    assert_eq!(
        public_read.contains("check_public_assertions(m)"),
        covered_programs != 0,
        "{case} public read: {public_read}"
    );
    assert_eq!(
        code.matches("if (!assignments_checked)").count(),
        covered_programs,
        "{case}"
    );
}

const REFRESH_ASSERTION_DRIVER: &str = r#"
#define FMI3_FUNCTION_PREFIX @IDENTIFIER@_
#include "fmi3Functions.h"
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#define CHECK(ok) do { if (!(ok)) { fprintf(stderr, "check failed at %d\n", __LINE__); exit(1); } } while (0)
typedef struct { unsigned function_errors, independent_errors, warnings; } Logs;

static void logger(fmi3InstanceEnvironment environment, fmi3Status status,
                   fmi3String category, fmi3String message) {
    (void)category;
    Logs *logs = environment;
    if (status == fmi3Error) {
        logs->function_errors += strstr(message, "Nonnegative input required: -3") != NULL;
        logs->independent_errors += strstr(message, "Independent assertion") != NULL;
    }
    if (status == fmi3Warning)
        logs->warnings += strstr(message, "Low input warning") != NULL;
}

static void initialize(fmi3Instance m) {
    CHECK(fmi3EnterInitializationMode(m, false, 0, 0, false, 0) == fmi3OK);
    CHECK(fmi3ExitInitializationMode(m) == fmi3OK);
}

static void set(fmi3Instance m, fmi3ValueReference ref, double x) {
    CHECK(fmi3SetFloat64(m, &ref, 1, &x, 1) == fmi3OK);
}

static fmi3Status get(fmi3Instance m, double *y) {
    const fmi3ValueReference ref = @Y@;
    return fmi3GetFloat64(m, &ref, 1, y, 1);
}

int main(void) {
    Logs logs = {0};
    fmi3Instance m = fmi3InstantiateCoSimulation("refresh", "@TOKEN@", NULL,
        false, true, false, false, NULL, 0, &logs, logger, NULL);
    CHECK(m);
    initialize(m);
    double y;
    if (strcmp("@CASE@", "covered") == 0 || strcmp("@CASE@", "nested") == 0) {
        set(m, @X@, 2.0);
        CHECK(get(m, &y) == fmi3OK && y == 0.5);
        set(m, @X@, 0.0);
        CHECK(get(m, &y) == fmi3Error && logs.function_errors == 0);
        set(m, @X@, 4.0);
        CHECK(get(m, &y) == fmi3OK && y == 0.25);
        set(m, @X@, -3.0);
        CHECK(get(m, &y) == fmi3Error && logs.function_errors == 1);
        CHECK(fmi3Reset(m) == fmi3OK);
        initialize(m);
        set(m, @X@, 8.0);
        CHECK(get(m, &y) == fmi3OK && y == 0.125);
    } else if (strcmp("@CASE@", "distinct") == 0) {
        set(m, @X@, 4.0);
        set(m, @Z@, -3.0);
        CHECK(get(m, &y) == fmi3Error && logs.function_errors == 1);
    } else {
        bool event, terminate, early;
        double last;
        if (strcmp("@CASE@", "warning") == 0) {
            set(m, @X@, 0.5);
            CHECK(get(m, &y) == fmi3OK && y == 2.0);
            CHECK(fmi3DoStep(m, 0, 0.02, true, &event, &terminate, &early, &last) == fmi3OK);
            CHECK(logs.warnings > 0);
        } else {
            set(m, @Z@, -2.0);
            CHECK(fmi3DoStep(m, 0, 0.02, true, &event, &terminate, &early, &last) == fmi3Error);
            CHECK(logs.independent_errors == 1);
        }
    }
    fmi3FreeInstance(m);
    return 0;
}
"#;
