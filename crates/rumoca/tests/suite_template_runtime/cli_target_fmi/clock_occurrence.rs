//! MLS §3.7.5 and SPEC_0044 ME-EVENT-002: a periodic occurrence is consumed at
//! its event even if a nearby state event is also within the clock tolerance.

use super::*;

#[test]
fn generated_fmi_clock_occurrences_survive_nearby_state_events_and_rollback() {
    let work = tempdir().unwrap();
    let model = "CloseClock";
    let compiled = rumoca::Compiler::new()
        .model(model)
        .compile_str(MODEL, "CloseClock.mo")
        .unwrap();
    let out = work.path().join("out");
    rumoca::compile_packaged_target(&compiled, model, "fmi3", out.clone()).unwrap();
    let root = out.join(model);
    let xml = fs::read_to_string(root.join("modelDescription.xml")).unwrap();
    let reference = |name: &str| {
        lifecycle::attribute(
            xml.split_once(&format!("name=\"{name}\"")).unwrap().1,
            "valueReference",
        )
    };
    let driver = work.path().join("driver.c");
    fs::write(
        &driver,
        DRIVER
            .replace(
                "@IDENTIFIER@",
                lifecycle::attribute(&xml, "modelIdentifier"),
            )
            .replace("@TOKEN@", lifecycle::attribute(&xml, "instantiationToken"))
            .replace("@FAST@", reference("fastTicks"))
            .replace("@SLOW@", reference("slowTicks"))
            .replace("@CROSSINGS@", reference("crossings")),
    )
    .unwrap();
    let binary = work.path().join("test-clock-occurrence");
    let headers =
        workspace_root().join("crates/rumoca-phase-codegen/src/templates/fmi-ls-wasm/fmi3-headers");
    checked_output(
        Command::new("cc")
            .args(["-std=c11", "-Wall", "-Wextra", "-Werror"])
            .arg(format!("-I{}", headers.display()))
            .args(lifecycle::source_units(&root))
            .arg(driver)
            .args(["-lm", "-o"])
            .arg(&binary),
        "build clock occurrence fixture",
    );
    checked_output(&mut Command::new(binary), "check clock occurrences");
}

const MODEL: &str = r#"
model CloseClock
  Real x(start=0, fixed=true);
  output Integer fastTicks(start=0, fixed=true);
  output Integer slowTicks(start=0, fixed=true);
  output Integer crossings(start=0, fixed=true);
equation
  der(x) = 1;
  when sample(0.00390625, 0.00390625) then
    fastTicks = pre(fastTicks) + 1;
  end when;
  when sample(0, 0.0078125) then
    slowTicks = pre(slowTicks) + 1;
  end when;
  when x > 0.0039062500000004 then
    crossings = pre(crossings) + 1;
  end when;
end CloseClock;
"#;

const DRIVER: &str = r#"
#define FMI3_FUNCTION_PREFIX @IDENTIFIER@_
#include "fmi3Functions.h"
#include <stdio.h>
#include <stdlib.h>

#define CHECK(ok) do { if (!(ok)) { fprintf(stderr, "check failed at %d\n", __LINE__); exit(1); } } while (0)
static const double tick = 0.00390625;

static void counts(fmi3Instance instance, fmi3Int64 fast, fmi3Int64 slow, fmi3Int64 crossings) {
    const fmi3ValueReference refs[] = {@FAST@, @SLOW@, @CROSSINGS@};
    fmi3Int64 values[3];
    CHECK(fmi3GetInt64(instance, refs, 3, values, 3) == fmi3OK);
    CHECK(values[0] == fast && values[1] == slow && values[2] == crossings);
}

static void initialize(fmi3Instance instance) {
    CHECK(instance);
    CHECK(fmi3EnterInitializationMode(instance, false, 0, 0, true, 2*tick) == fmi3OK);
    CHECK(fmi3ExitInitializationMode(instance) == fmi3OK);
}

static void step(fmi3Instance instance, double time) {
    bool event, terminate, early;
    double last;
    CHECK(fmi3DoStep(instance, time, tick, false, &event, &terminate, &early, &last) == fmi3OK);
    CHECK(last == time+tick && !event && !terminate && !early);
}

static void co_simulation(void) {
    fmi3Instance m = fmi3InstantiateCoSimulation("cs", "@TOKEN@", NULL, false, false,
        false, false, NULL, 0, NULL, NULL, NULL);
    initialize(m);
    counts(m, 0, 1, 0);
    fmi3FMUState before_tick = NULL;
    CHECK(fmi3GetFMUState(m, &before_tick) == fmi3OK);
    step(m, 0);
    counts(m, 1, 1, 0);
    step(m, tick);
    counts(m, 2, 2, 1);
    CHECK(fmi3SetFMUState(m, before_tick) == fmi3OK);
    CHECK(fmi3FreeFMUState(m, &before_tick) == fmi3OK);
    step(m, 0);
    counts(m, 1, 1, 0);
    step(m, tick);
    counts(m, 2, 2, 1);
    fmi3FreeInstance(m);
}

static void update(fmi3Instance m, double expected_next) {
    bool need, terminate, nominals, values, defined;
    double next;
    CHECK(fmi3UpdateDiscreteStates(m, &need, &terminate, &nominals, &values, &defined, &next) == fmi3OK);
    CHECK(!need && !terminate && defined && next == expected_next);
    CHECK(fmi3EnterContinuousTimeMode(m) == fmi3OK);
}

static void enter(fmi3Instance m, double time, bool state_event) {
    bool event, terminate;
    CHECK(fmi3SetTime(m, time) == fmi3OK);
    CHECK(fmi3SetContinuousStates(m, &time, 1) == fmi3OK);
    CHECK(fmi3CompletedIntegratorStep(m, false, &event, &terminate) == fmi3OK);
    CHECK(event == state_event && !terminate);
    CHECK(fmi3EnterEventMode(m) == fmi3OK);
}

int main(void) {
    co_simulation();
    fmi3Instance m = fmi3InstantiateModelExchange("me", "@TOKEN@", NULL, false, false, NULL, NULL);
    initialize(m);
    update(m, tick);
    counts(m, 0, 1, 0);
    enter(m, tick, false);
    update(m, 2*tick);
    counts(m, 1, 1, 0);
    enter(m, 0.0039062500000005083, true);
    update(m, 2*tick);
    counts(m, 1, 1, 1);
    enter(m, 2*tick, false);
    update(m, 3*tick);
    counts(m, 2, 2, 1);
    fmi3FreeInstance(m);
    return 0;
}
"#;
