//! Use the standard numeric lane code on the host to check the CUDA read path.

use super::*;

#[test]
fn cuda_calls_share_constants_and_read_each_instances_parameters() {
    let compiled = rumoca::Compiler::new()
        .model("ConstantCall")
        .compile_str(SOURCE, "ConstantCall.mo")
        .expect("compile the constant and tunable input model");
    let work = tempdir().unwrap();
    let fmu = build_named_fmu(work.path(), &compiled, "fmi3", "ConstantCall");
    let source = fmu.root.join("sources");
    let calls = fs::read_to_string(source.join("rmc_assign.c")).unwrap();
    let cuda_call = calls
        .lines()
        .find(|line| line.contains("call_in[]={ &rmc_constant_parameters[0],"))
        .expect("the call borrows its first argument from shared storage");
    assert_eq!(cuda_call.matches("&m->p[").count(), 2);

    let xml = fs::read_to_string(fmu.root.join("modelDescription.xml")).unwrap();
    let token = attribute(&xml, "instantiationToken");
    let driver = work.path().join("driver.c");
    fs::write(
        &driver,
        format!(
            "#define TOKEN {token:?}\n#define GAIN {}\n#define SCALE {}\n#define U {}\n#define Y {}\n{DRIVER}",
            reference(&xml, "gain"),
            reference(&xml, "scale"),
            reference(&xml, "u"),
            reference(&xml, "y"),
        ),
    )
    .unwrap();
    run_generated_sources(work.path(), &source, &driver);
}

fn run_generated_sources(work: &Path, source: &Path, driver: &Path) {
    let headers =
        workspace_root().join("crates/rumoca-phase-codegen/src/templates/fmi-ls-wasm/fmi3-headers");
    let mut c_units: Vec<_> = fs::read_dir(source)
        .unwrap()
        .map(|entry| entry.unwrap().path())
        .filter(|file| file.extension().is_some_and(|extension| extension == "c"))
        .collect();
    c_units.sort();
    for mode in ["host", "cuda"] {
        let binary = work.join(mode);
        let mut command = Command::new("cc");
        command.args(["-std=c11", "-O2", "-ffp-contract=off"]);
        if mode == "cuda" {
            command.arg("-DRMC_CUDA_NUMERIC_LANE");
        }
        checked_output(
            command
                .arg("-I")
                .arg(&headers)
                .arg("-I")
                .arg(source)
                .arg(driver)
                .args(&c_units)
                .arg("-lm")
                .arg("-o")
                .arg(&binary),
            "compile the generated FMI constant input control",
        );
        checked_output(
            &mut Command::new(binary),
            "run the generated FMI constant input control",
        );
    }
}

fn reference(xml: &str, name: &str) -> u32 {
    let name = format!("name=\"{name}\"");
    attribute(
        xml.lines().find(|line| line.contains(&name)).unwrap(),
        "valueReference",
    )
    .parse()
    .unwrap()
}

#[test]
fn fmi_calls_bind_only_the_proven_constant_boolean() {
    let compiled = rumoca::Compiler::new()
        .model("BooleanControl")
        .compile_str(BOOLEAN_SOURCE, "BooleanControl.mo")
        .unwrap();
    let work = tempdir().unwrap();
    let fmu = build_named_fmu(work.path(), &compiled, "fmi3", "BooleanControl");
    let source = fmu.root.join("sources");
    for (file, kind) in [("rmc_assign.c", "pure"), ("model.c", "observe")] {
        let code = fs::read_to_string(source.join(file)).unwrap();
        let prefix = format!("int status=rumoca_scalar_{kind}_");
        let calls: Vec<_> = code.lines().filter(|line| line.contains(&prefix)).collect();
        assert!(calls.iter().any(|line| line.contains("_b0_0(")));
        assert!(calls.iter().any(|line| !line.contains("_b0_0(")));
    }
    let xml = fs::read_to_string(fmu.root.join("modelDescription.xml")).unwrap();
    let token = attribute(&xml, "instantiationToken");
    let mut driver = format!("#define TOKEN {token:?}\n");
    for name in [
        "editable",
        "enabled",
        "speed",
        "fixedPressure",
        "editablePressure",
        "livePressure",
    ] {
        use std::fmt::Write;
        writeln!(driver, "#define REF_{name} {}", reference(&xml, name)).unwrap();
    }
    let path = work.path().join("boolean.c");
    fs::write(&path, driver + BOOLEAN_DRIVER).unwrap();
    run_generated_sources(work.path(), &source, &path);
}

fn attribute<'a>(line: &'a str, name: &str) -> &'a str {
    line.split_once(&format!("{name}=\""))
        .unwrap()
        .1
        .split('"')
        .next()
        .unwrap()
}

const SOURCE: &str = r#"
model ConstantCall
  function apply
    input Real coefficients[3];
    input Real scale;
    input Real gain[3];
    input Real x[3];
    output Real result[3];
  algorithm
    for i in 1:3 loop
      result[i] := scale * coefficients[i] * x[i] + gain[i];
    end for;
    annotation(Inline=false);
  end apply;
  constant Real coefficients[3] = {1.25, -0.0, 3.5};
  parameter Real gain[3] = {4, 5, 6};
  input Real scale;
  input Real u[3];
  output Real y[3] = apply(coefficients, scale, gain, u);
end ConstantCall;
"#;

const BOOLEAN_SOURCE: &str = r#"
model BooleanControl
  function pressure
    input Boolean active;
    input Real speed;
    input Real coefficients[3];
    output Real result;
  algorithm
    assert(speed < 10, "speed exceeded range");
    result := if active then sum(coefficients .* {speed,speed^2,speed^3}) else speed;
    annotation(Inline=false);
  end pressure;
  constant Boolean fixedOff = false;
  parameter Boolean editable = false annotation(Evaluate=false);
  input Boolean enabled(start=false);
  input Real speed(start=2);
  Real position(start=0,fixed=true);
  output Real fixedPressure = pressure(fixedOff,speed,{2,3,4});
  output Real editablePressure = pressure(editable,speed,{2,3,4});
  output Real livePressure = pressure(enabled,speed,{2,3,4});
equation
  der(position) = fixedPressure;
end BooleanControl;
"#;

const BOOLEAN_DRIVER: &str = r#"
#include "model.h"
#include <assert.h>

static void pressures(fmi3Instance instance, double live) {
    const fmi3ValueReference refs[] = {REF_fixedPressure, REF_editablePressure, REF_livePressure};
    double actual[3];
    assert(fmi3GetFloat64(instance, refs, 3, actual, 3) == fmi3OK);
    assert(actual[0] == 2 && actual[1] == 48 && actual[2] == live);
}

int main(void) {
    fmi3Instance m = fmi3InstantiateCoSimulation("control", TOKEN, NULL,
        false, false, false, false, NULL, 0, NULL, NULL, NULL);
    assert(m);
    assert(fmi3SetBoolean(m, (fmi3ValueReference[]){REF_editable}, 1, (fmi3Boolean[]){true}, 1) == fmi3OK);
    assert(fmi3SetFloat64(m, (fmi3ValueReference[]){REF_speed}, 1, (double[]){2}, 1) == fmi3OK);
    assert(fmi3EnterInitializationMode(m, false, 0, 0, false, 0) == fmi3OK);
    assert(fmi3ExitInitializationMode(m) == fmi3OK);
    pressures(m, 2);
    const fmi3ValueReference enabled = REF_enabled;
    fmi3Boolean value = true;
    assert(fmi3SetBoolean(m, &enabled, 1, &value, 1) == fmi3OK);
    pressures(m, 48);
    value = false;
    assert(fmi3SetBoolean(m, &enabled, 1, &value, 1) == fmi3OK);
    pressures(m, 2);
    fmi3FreeInstance(m);
    return 0;
}
"#;

const DRIVER: &str = r#"
#include "model.h"
#include <assert.h>

static void run(double gain) {
    fmi3Instance m = fmi3InstantiateCoSimulation("static", TOKEN, NULL,
        false, false, false, false, NULL, 0, NULL, NULL, NULL);
    assert(m != NULL);
    assert(fmi3EnterInitializationMode(m, false, 0, 0, false, 0) == fmi3OK);
    assert(fmi3SetFloat64(m, (fmi3ValueReference[]){GAIN}, 1, (double[]){gain, 2, 3}, 3) == fmi3OK);
    assert(fmi3SetFloat64(m, (fmi3ValueReference[]){SCALE}, 1, (double[]){2}, 1) == fmi3OK);
    assert(fmi3SetFloat64(m, (fmi3ValueReference[]){U}, 1, (double[]){2, 1, 4}, 3) == fmi3OK);
    assert(fmi3ExitInitializationMode(m) == fmi3OK);
    double out[3];
    assert(fmi3GetFloat64(m, (fmi3ValueReference[]){Y}, 1, out, 3) == fmi3OK);
    assert(out[0] == gain + 5 && out[1] == 2 && out[2] == 31);
    fmi3FreeInstance(m);
}

int main(void) {
#ifdef RMC_CUDA_NUMERIC_LANE
    assert(signbit(rmc_constant_parameters[1]));
#endif
    run(10);
    run(40);
    return 0;
}
"#;
