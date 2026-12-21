//! Both modes of an fmi-ls-dae FMU execute from the packaged sources, through
//! the FMI 3 C API (SPEC_0044 §3): the default ODE mode, and the DAE mode an
//! importer enables in Configuration Mode, where it sets the algebraic
//! variables and reads the residuals.

use std::path::{Path, PathBuf};
use std::process::Command;

use super::fmi_ls_dae_contract::render;

/// The example of fmi-ls-dae #72, with a start of `z` from which the FMU's
/// own initialization converges in ODE mode.
const SOURCE: &str = r#"
model InitialResidualExample
  Real x(start = 1);
  Real z(start = -2);
initial equation
  0 = sin(x*z) + cos(z) + 1;
equation
  der(x) = x + z;
  0 = z^2 + z - 1 - x;
end InitialResidualExample;
"#;

/// Drives one FMU instance per mode. Arguments: the instantiation token and
/// the value references of `x`, `z`, `der(x)`, the residual, the initial
/// residual and the DAE-mode switch.
const HOST: &str = r#"
#include <math.h>
#include <stdio.h>
#include <stdlib.h>
#define FMI3_FUNCTION_PREFIX @IDENTIFIER@_
#include "fmi3Functions.h"

#define CHECK(condition, ...) \
    do { if (!(condition)) { printf("FAILED: " __VA_ARGS__); printf("\n"); exit(1); } } while (0)
#define OK(call) CHECK((call) == fmi3OK, "%s", #call)

static void logger(fmi3InstanceEnvironment env, fmi3Status status, fmi3String category,
                   fmi3String message) {
    (void)env; (void)status;
    printf("  [fmu] %s: %s\n", category, message);
}

static fmi3ValueReference X, Z, DER, RES, IRES, SWITCH;
static const char* token;

static fmi3Instance instantiate(void) {
    fmi3Instance m = fmi3InstantiateModelExchange("m", token, NULL, fmi3False, fmi3False, NULL,
                                                  logger);
    CHECK(m != NULL, "instantiate");
    return m;
}

static double get(fmi3Instance m, fmi3ValueReference vr) {
    double value = NAN;
    OK(fmi3GetFloat64(m, &vr, 1, &value, 1));
    return value;
}

static void set(fmi3Instance m, fmi3ValueReference vr, double value) {
    OK(fmi3SetFloat64(m, &vr, 1, &value, 1));
}

/* The model at (x, z): der(x), the residual and the initial residual (the
   FMU's residuals are right-hand side minus left-hand side), and their
   Jacobian with respect to (x, z). */
static void exact(double x, double z, double value[3], double jacobian[3][2]) {
    value[0] = x + z;
    value[1] = -(z * z + z - 1 - x);
    value[2] = -(sin(x * z) + cos(z) + 1);
    jacobian[0][0] = 1; jacobian[0][1] = 1;
    jacobian[1][0] = 1; jacobian[1][1] = -(2 * z + 1);
    jacobian[2][0] = -cos(x * z) * z; jacobian[2][1] = -(cos(x * z) * x - sin(z));
}

/* In DAE mode at (x, z): the values, the directional derivative per known
   and the adjoint derivative per unknown are exact, and the FMU leaves the
   importer's algebraic variable alone. */
static void check_dae(fmi3Instance m, const char* stage, double x, double z) {
    fmi3ValueReference unknowns[3] = {DER, RES, IRES}, knowns[2] = {X, Z};
    double value[3], jacobian[3][2], worst = 0;
    exact(x, z, value, jacobian);
    set(m, Z, z);
    for (int i = 0; i < 3; i++) {
        double got = get(m, unknowns[i]);
        CHECK(fabs(got - value[i]) < 1e-13, "%s: unknown %d is %.17g, expected %.17g", stage, i,
              got, value[i]);
    }
    CHECK(get(m, Z) == z, "%s: the FMU changed the importer's algebraic variable", stage);
    for (int k = 0; k < 2; k++) {
        double seed[2] = {k == 0, k == 1}, column[3];
        OK(fmi3GetDirectionalDerivative(m, unknowns, 3, knowns, 2, seed, 2, column, 3));
        for (int i = 0; i < 3; i++) worst = fmax(worst, fabs(column[i] - jacobian[i][k]));
    }
    for (int i = 0; i < 3; i++) {
        double seed[3] = {i == 0, i == 1, i == 2}, row[2];
        OK(fmi3GetAdjointDerivative(m, unknowns, 3, knowns, 2, seed, 3, row, 2));
        for (int k = 0; k < 2; k++) worst = fmax(worst, fabs(row[k] - jacobian[i][k]));
    }
    CHECK(worst < 1e-12, "%s: derivatives differ from the exact Jacobian by %.3g", stage, worst);
    printf("%s: values and derivatives exact (%.1e)\n", stage, worst);
}

int main(int argc, char** argv) {
    CHECK(argc == 8, "arguments");
    token = argv[1];
    X = (fmi3ValueReference)atoi(argv[2]);
    Z = (fmi3ValueReference)atoi(argv[3]);
    DER = (fmi3ValueReference)atoi(argv[4]);
    RES = (fmi3ValueReference)atoi(argv[5]);
    IRES = (fmi3ValueReference)atoi(argv[6]);
    SWITCH = (fmi3ValueReference)atoi(argv[7]);
    fmi3Boolean on = fmi3True;

    /* ODE mode, the default: the FMU solves its initialization and its
       algebraic equation. */
    fmi3Instance ode = instantiate();
    OK(fmi3EnterInitializationMode(ode, fmi3False, 0, 0, fmi3False, 0));
    CHECK(fmi3SetBoolean(ode, &SWITCH, 1, &on, 1) != fmi3OK,
          "the DAE mode is enabled in Configuration Mode only");
    OK(fmi3ExitInitializationMode(ode));
    OK(fmi3EnterContinuousTimeMode(ode));
    double x = get(ode, X), z = get(ode, Z), der = get(ode, DER);
    double value[3], jacobian[3][2];
    exact(x, z, value, jacobian);
    CHECK(fabs(value[1]) < 1e-8 && fabs(value[2]) < 1e-8,
          "ODE mode: residuals %.3g and %.3g at x = %.17g, z = %.17g", value[1], value[2], x, z);
    CHECK(fabs(der - value[0]) < 1e-12, "ODE mode: der(x) is %.17g", der);
    printf("ODE mode: x = %.17g, z = %.17g, der(x) = %.17g\n", x, z, der);
    fmi3FreeInstance(ode);

    /* DAE mode: the importer sets the algebraic variable. */
    fmi3Instance dae = instantiate();
    OK(fmi3EnterConfigurationMode(dae));
    OK(fmi3SetBoolean(dae, &SWITCH, 1, &on, 1));
    OK(fmi3ExitConfigurationMode(dae));
    OK(fmi3EnterInitializationMode(dae, fmi3False, 0, 0, fmi3False, 0));

    /* The same model in both modes: at the point ODE mode computed, the
       residuals vanish and the derivative is the one ODE mode gave. */
    set(dae, X, x);
    set(dae, Z, z);
    CHECK(fabs(get(dae, RES)) < 1e-8 && fabs(get(dae, IRES)) < 1e-8,
          "DAE mode: residuals at the ODE-mode point are %.3g and %.3g", get(dae, RES),
          get(dae, IRES));
    CHECK(fabs(get(dae, DER) - der) < 1e-12, "DAE mode: der(x) differs from ODE mode");
    printf("DAE mode at the ODE-mode point: residuals vanish, der(x) agrees\n");

    set(dae, X, 1.0);
    check_dae(dae, "Initialization Mode", 1.0, 0.0);
    /* fmi-ls-dae #72: nonzero initial residuals do not fail the exit, and
       the FMU does not solve for the importer's variables. */
    OK(fmi3ExitInitializationMode(dae));
    CHECK(get(dae, X) == 1.0 && get(dae, Z) == 0.0, "Exit Initialization changed x or z");
    OK(fmi3EnterContinuousTimeMode(dae));
    double state = 0.7;
    OK(fmi3SetContinuousStates(dae, &state, 1));
    check_dae(dae, "Continuous-Time Mode", 0.7, -1.3);
    fmi3FreeInstance(dae);
    printf("OK\n");
    return 0;
}
"#;

fn workspace_root() -> PathBuf {
    Path::new(env!("CARGO_MANIFEST_DIR"))
        .parent()
        .and_then(Path::parent)
        .expect("workspace root")
        .to_path_buf()
}

/// The value of `attribute` on the first line of `description` that has it
/// and contains `marker`.
fn attribute(description: &str, marker: &str, attribute: &str) -> String {
    let start = format!(r#"{attribute}=""#);
    description
        .lines()
        .filter(|line| line.contains(marker))
        .find_map(|line| line.split_once(&start))
        .and_then(|(_, rest)| rest.split('"').next())
        .unwrap_or_else(|| panic!("no {attribute} on a line with {marker}"))
        .to_string()
}

#[test]
fn fmi_ls_dae_executes_its_ode_mode_and_its_dae_mode() {
    let cc = Command::new("cc").arg("--version").output().is_ok();
    if !super::template_runtime_policy::prerequisites_are_available(
        "fmi-ls-dae execution",
        &[("cc", cc)],
    ) {
        return;
    }
    let (work, fmu) = render(SOURCE, "InitialResidualExample");
    let description = std::fs::read_to_string(fmu.join("modelDescription.xml")).unwrap();
    let token = description
        .split_once(r#"instantiationToken=""#)
        .and_then(|(_, rest)| rest.split('"').next())
        .expect("an instantiation token");
    let sources = fmu.join("sources");
    let build = std::fs::read_to_string(sources.join("buildDescription.xml")).unwrap();
    let files = build
        .split(r#"<SourceFile name=""#)
        .skip(1)
        .map(|rest| sources.join(rest.split('"').next().unwrap()));
    let host = work.path().join("host.c");
    let identifier = attribute(&description, "<ModelExchange ", "modelIdentifier");
    std::fs::write(&host, HOST.replace("@IDENTIFIER@", &identifier)).unwrap();
    let executable = work.path().join("host");
    let headers =
        workspace_root().join("crates/rumoca-phase-codegen/src/templates/fmi-ls-wasm/fmi3-headers");
    let compiled = Command::new("cc")
        .args(["-std=c99", "-O1", "-o"])
        .arg(&executable)
        .arg("-I")
        .arg(&sources)
        .arg("-I")
        .arg(headers)
        .arg(&host)
        .args(files)
        .arg("-lm")
        .output()
        .expect("run cc");
    assert!(
        compiled.status.success(),
        "{}",
        String::from_utf8_lossy(&compiled.stderr)
    );
    let references = [
        "x",
        "z",
        "der(x)",
        "__residual0",
        "__initial_residual0",
        "__dae_mode",
    ]
    .map(|name| {
        attribute(
            &description,
            &format!(r#" name="{name}""#),
            "valueReference",
        )
    });
    let run = Command::new(&executable)
        .arg(token)
        .args(references)
        .output()
        .expect("run the host");
    let stdout = String::from_utf8_lossy(&run.stdout);
    eprint!("{stdout}");
    assert!(
        run.status.success() && stdout.lines().last() == Some("OK"),
        "{stdout}{}",
        String::from_utf8_lossy(&run.stderr)
    );
}
