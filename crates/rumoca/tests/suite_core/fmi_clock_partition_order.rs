//! SOLVE-C57 in the FMI 3 C component: clock-owned producers run once per
//! tick in the issued same-tick order, so a consumer listed before its
//! producer still reads this tick's value, bit for bit as the Rust runtime,
//! and a tick reads what an unclocked equation set at the tick's own instant.

use std::path::{Path, PathBuf};
use std::process::Command;

const SOURCE: &str = r#"
model SameTickOrder
  function step
    input Real x[2];
    input Real k;
    output Real y[2];
  algorithm
    y := {x[1] + k, 2*x[2] + k};
  end step;
  discrete Real follow[2](start={0,0}, each fixed=true);
  discrete Real lead[2](start={0,0}, each fixed=true);
  output Real first = follow[1];
  output Real second = follow[2];
equation
  when sample(0.1, 0.1) then
    follow = step(lead, 1);
  end when;
  when sample(0.1, 0.1) then
    lead = step(pre(lead), 0.5);
  end when;
end SameTickOrder;
"#;

/// An unclocked time instant on a tick: `b` changes at 0.4, which is also a
/// tick of `r = b`, so the tick reads the new `b` and `r == b` throughout.
const TICK_AT_INSTANT: &str = r#"
model TickAtInstant
  discrete Real b(start = 0, fixed = true);
  discrete Real r(start = 0, fixed = true);
equation
  when time >= 0.4 then
    b = pre(b) + 5;
  end when;
  when sample(0, 0.2) then
    r = b;
  end when;
end TickAtInstant;
"#;

/// Steps an FMI 3 (or, with `FMI2`, an FMI 2) co-simulation to
/// `FIRST_STOP + k * STEP` (exact points) or by `STEP` from the previous point
/// (`ACCUMULATE`, so 0.4 is reached as 0.39999999999999997), printing the bits
/// of outputs `FIRST` and `SECOND` after each step.
const DRIVER: &str = r#"
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <stdint.h>
#if FMI2
#include "fmi2Functions.h"
#else
#include "fmi3Functions.h"
#endif
int main(void) {
#if FMI2
  fmi2CallbackFunctions callbacks = { NULL, calloc, free, NULL, NULL };
  fmi2Component m = fmi2Instantiate("m", fmi2CoSimulation, TOKEN, "", &callbacks, fmi2False, fmi2False);
  if (!m || fmi2SetupExperiment(m, fmi2False, 0, 0, fmi2False, 0) > fmi2Warning
      || fmi2EnterInitializationMode(m) > fmi2Warning || fmi2ExitInitializationMode(m) > fmi2Warning) return 2;
  const fmi2ValueReference outputs[2] = { FIRST, SECOND };
#else
  fmi3Instance m = fmi3InstantiateCoSimulation("m", TOKEN, "", fmi3False, fmi3False, fmi3False, fmi3False, NULL, 0, NULL, NULL, NULL);
  if (!m || fmi3EnterInitializationMode(m, fmi3False, 0, 0, fmi3False, 0) > fmi3Warning
      || fmi3ExitInitializationMode(m) > fmi3Warning) return 2;
  const fmi3ValueReference outputs[2] = { FIRST, SECOND };
#endif
  double t = 0;
  for (int k = 0; k < STEPS; ++k) {
    double to = ACCUMULATE ? t + (k == 0 ? FIRST_STOP : STEP) : FIRST_STOP + STEP * k, y[2];
#if FMI2
    if (fmi2DoStep(m, t, to - t, fmi2True) > fmi2Warning || fmi2GetReal(m, outputs, 2, y) > fmi2Warning) return 3;
#else
    fmi3Boolean event, terminate, early; fmi3Float64 last;
    if (fmi3DoStep(m, t, to - t, fmi3False, &event, &terminate, &early, &last) > fmi3Warning
        || fmi3GetFloat64(m, outputs, 2, y, 2) > fmi3Warning) return 3;
#endif
    t = to;
    for (int i = 0; i < 2; ++i) { uint64_t bits; memcpy(&bits, &y[i], 8); printf("%016llx\n", (unsigned long long)bits); }
  }
#if FMI2
  fmi2FreeInstance(m);
#else
  fmi3FreeInstance(m);
#endif
  return 0;
}
"#;

/// The FMI headers the driver for `target` (`fmi2` or `fmi3`) includes.
fn headers(target: &str) -> PathBuf {
    let manifest = PathBuf::from(env!("CARGO_MANIFEST_DIR"));
    if target == "fmi2" {
        manifest.join("tests/fixtures/fmi2-headers")
    } else {
        manifest.join("../rumoca-phase-codegen/src/templates/fmi-ls-wasm/fmi3-headers")
    }
}

/// The quoted value of `attribute` in the first element naming `name`, or in
/// the root element when `name` is empty.
fn attribute<'a>(description: &'a str, name: &str, attribute: &str) -> &'a str {
    let element = if name.is_empty() {
        description
    } else {
        let at = description
            .find(&format!("name=\"{name}\""))
            .unwrap_or_else(|| panic!("the model description declares {name}"));
        &description[at..]
    };
    let start = element
        .find(&format!("{attribute}=\""))
        .unwrap_or_else(|| panic!("{name} has {attribute}"))
        + attribute.len()
        + 2;
    let length = element[start..].find('"').expect("a closing quote");
    &element[start..start + length]
}

/// Communication points: `steps` stops, the first at `first`, then `step`
/// apart, either exact or accumulated by the importer.
struct Points {
    first: f64,
    step: f64,
    steps: usize,
    accumulate: bool,
}

impl Points {
    /// The communication times the driver reaches, computed as it does.
    fn times(&self) -> Vec<f64> {
        let mut times = Vec::with_capacity(self.steps);
        let mut t = 0.0;
        for k in 0..self.steps {
            let after = if k == 0 { self.first } else { self.step };
            t = if self.accumulate {
                t + after
            } else {
                self.first + self.step * k as f64
            };
            times.push(t);
        }
        times
    }
}

/// Render `model` to `target` (`fmi2` or `fmi3`) C, build the driver against
/// it and return the bits of outputs `first` and `second` at each of
/// `points`, and the rendered model source.
fn component_bits(
    compiled: &rumoca::CompilationResult,
    model: &str,
    target: &str,
    [first, second]: [&str; 2],
    points: &Points,
    work: &Path,
) -> (Vec<u64>, String) {
    let files = rumoca::render_target_files(compiled, model, target, None)
        .unwrap_or_else(|error| panic!("render {model} to {target}: {error}"));
    std::fs::create_dir_all(work.join("sources")).expect("create the sources directory");
    for file in &files {
        std::fs::write(work.join(&file.path), &file.content).expect("write a rendered file");
    }
    std::fs::write(work.join("driver.c"), DRIVER).expect("write the driver");
    let description = std::fs::read_to_string(work.join("modelDescription.xml"))
        .expect("the model description is rendered");
    let model = std::fs::read_to_string(work.join("sources/model.c")).expect("model.c is rendered");
    let units = std::fs::read_dir(work.join("sources"))
        .expect("read the rendered sources")
        .map(|entry| entry.expect("a source entry").path())
        .filter(|path| path.extension().is_some_and(|extension| extension == "c"));
    let binary = work.join("driver");
    let output = Command::new("cc")
        .args(["-std=c11", "-O2", "-w", "-DFMI3_OVERRIDE_FUNCTION_PREFIX=1"])
        .args(fmi2_defines(target, &description))
        .arg(format!(
            "-DTOKEN=\"{}\"",
            attribute(
                &description,
                "",
                if target == "fmi2" {
                    "guid"
                } else {
                    "instantiationToken"
                }
            )
        ))
        .arg(format!(
            "-DFIRST={}",
            attribute(&description, first, "valueReference")
        ))
        .arg(format!(
            "-DSECOND={}",
            attribute(&description, second, "valueReference")
        ))
        .arg(format!("-DSTEPS={}", points.steps))
        .arg(format!("-DFIRST_STOP={:?}", points.first))
        .arg(format!("-DSTEP={:?}", points.step))
        .arg(format!("-DACCUMULATE={}", u8::from(points.accumulate)))
        .arg(format!("-I{}", work.join("sources").display()))
        .arg(format!("-I{}", headers(target).display()))
        .args(units)
        .arg(work.join("driver.c"))
        .arg("-lm")
        .arg("-o")
        .arg(&binary)
        .output()
        .expect("start the C compiler");
    assert!(
        output.status.success(),
        "the component did not build:\n{}",
        String::from_utf8_lossy(&output.stderr)
    );
    let run = Command::new(&binary).output().expect("run the driver");
    assert!(run.status.success(), "the driver failed: {:?}", run.status);
    let bits = String::from_utf8(run.stdout)
        .expect("hexadecimal bits")
        .lines()
        .map(|line| u64::from_str_radix(line, 16).expect("a hexadecimal word"))
        .collect();
    (bits, model)
}

/// An FMI 2 driver selects its API and calls the component's prefixed entry
/// points, which its `model.h` names after the model identifier.
fn fmi2_defines(target: &str, description: &str) -> Vec<String> {
    if target != "fmi2" {
        return Vec::new();
    }
    vec![
        "-DFMI2=1".to_string(),
        format!(
            "-DFMI2_FUNCTION_PREFIX={}_",
            attribute(description, "", "modelIdentifier")
        ),
    ]
}

/// The Rust runtime's bits of `first` and `second` at each of `times`.
fn runtime_bits(
    compiled: &rumoca::CompilationResult,
    [first, second]: [&str; 2],
    times: &[f64],
) -> Vec<u64> {
    let mut session = rumoca_sim::SimulationSession::new(
        &compiled.dae,
        rumoca_sim::SimOptions {
            t_end: times.last().copied().expect("at least one time"),
            dt: Some(0.05),
            ..Default::default()
        },
    )
    .expect("start the Rust runtime");
    let mut bits = Vec::new();
    for &time in times {
        session.advance_to(time).expect("advance the Rust runtime");
        let values = session.state().expect("read the Rust runtime").values;
        bits.extend([values[first].to_bits(), values[second].to_bits()]);
    }
    bits
}

#[test]
fn a_consumer_listed_before_its_producer_reads_this_ticks_value() {
    let compiled = rumoca::Compiler::new()
        .model("SameTickOrder")
        .compile_str(SOURCE, "SameTickOrder.mo")
        .expect("compile SameTickOrder");
    let work = tempfile::tempdir().expect("a work directory");
    let points = Points {
        first: 0.15,
        step: 0.1,
        steps: 3,
        accumulate: false,
    };
    let outputs = ["first", "second"];
    let (bits, model) = component_bits(
        &compiled,
        "SameTickOrder",
        "fmi3",
        outputs,
        &points,
        work.path(),
    );
    assert!(
        model.contains("execute_clock_partition_steps (SOLVE-C57)"),
        "the component runs its clocked owners in the issued order"
    );

    // lead = {0.5,0.5}, {1,1.5}, {1.5,3.5}; follow = step(lead, 1) on the same tick.
    let expected = [1.5, 2.0, 2.0, 4.0, 2.5, 8.0];
    let component: Vec<f64> = bits.iter().map(|&bits| f64::from_bits(bits)).collect();
    assert_eq!(component, expected);

    assert_eq!(
        bits,
        runtime_bits(&compiled, outputs, &points.times()),
        "the component and the Rust runtime agree bit for bit"
    );
}

#[test]
fn a_tick_reads_what_an_unclocked_equation_set_at_its_instant() {
    let compiled = rumoca::Compiler::new()
        .model("TickAtInstant")
        .compile_str(TICK_AT_INSTANT, "TickAtInstant.mo")
        .expect("compile TickAtInstant");
    let outputs = ["b", "r"];
    // Both FMI C targets render the same event iteration.
    for (target, accumulate) in [
        ("fmi3", false),
        ("fmi3", true),
        ("fmi2", false),
        ("fmi2", true),
    ] {
        let points = Points {
            first: 0.05,
            step: 0.05,
            steps: 16,
            accumulate,
        };
        let work = tempfile::tempdir().expect("a work directory");
        let (bits, _) = component_bits(
            &compiled,
            "TickAtInstant",
            target,
            outputs,
            &points,
            work.path(),
        );
        let times = points.times();
        // `b` changes only at an instant that is also a tick of `r = b`, so the
        // tick reads the new `b` (MLS 8.5) and the two never differ.
        for (time, pair) in times.iter().zip(bits.chunks(2)) {
            assert_eq!(
                pair[0],
                pair[1],
                "{target}: r = b at t = {time} (accumulate: {accumulate}): b = {}, r = {}",
                f64::from_bits(pair[0]),
                f64::from_bits(pair[1])
            );
        }
        assert!(
            bits.chunks(2).any(|pair| f64::from_bits(pair[0]) == 5.0),
            "{target}: b steps to 5 within the run (accumulate: {accumulate})"
        );
        // With exact points the component also equals the Rust runtime. Over
        // accumulated points its step ends just short of 0.4 and the instant is
        // found at the next tick, a separate gap this test leaves out.
        if !accumulate {
            assert_eq!(
                bits,
                runtime_bits(&compiled, outputs, &times),
                "{target}: the component and the Rust runtime agree bit for bit"
            );
        }
    }
}
