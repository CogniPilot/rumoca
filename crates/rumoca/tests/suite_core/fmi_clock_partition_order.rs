//! SOLVE-C57 in the FMI 3 C component: clock-owned producers run once per
//! tick in the issued same-tick order, so a consumer listed before its
//! producer still reads this tick's value, bit for bit as the Rust runtime.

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

const DRIVER: &str = r#"
#include <stdio.h>
#include <string.h>
#include <stdint.h>
#include "fmi3Functions.h"
int main(void) {
  fmi3Instance m = fmi3InstantiateCoSimulation("m", TOKEN, "", fmi3False, fmi3False, fmi3False, fmi3False, NULL, 0, NULL, NULL, NULL);
  if (!m || fmi3EnterInitializationMode(m, fmi3False, 0, 0, fmi3False, 0) > fmi3Warning
      || fmi3ExitInitializationMode(m) > fmi3Warning) return 2;
  const fmi3ValueReference outputs[2] = { FIRST, SECOND };
  double t = 0;
  for (int k = 0; k < 3; ++k) {
    double to = 0.15 + 0.1 * k, y[2];
    fmi3Boolean event, terminate, early; fmi3Float64 last;
    if (fmi3DoStep(m, t, to - t, fmi3False, &event, &terminate, &early, &last) > fmi3Warning
        || fmi3GetFloat64(m, outputs, 2, y, 2) > fmi3Warning) return 3;
    t = to;
    for (int i = 0; i < 2; ++i) { uint64_t bits; memcpy(&bits, &y[i], 8); printf("%016llx\n", (unsigned long long)bits); }
  }
  fmi3FreeInstance(m);
  return 0;
}
"#;

fn headers() -> PathBuf {
    PathBuf::from(env!("CARGO_MANIFEST_DIR"))
        .join("../rumoca-phase-codegen/src/templates/fmi-ls-wasm/fmi3-headers")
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

/// Render the model to FMI 3 C, build the driver against it and return the
/// output bits at t = 0.15, 0.25 and 0.35, and the rendered model source.
fn component_bits(compiled: &rumoca::CompilationResult, work: &Path) -> (Vec<u64>, String) {
    let files = rumoca::render_target_files(compiled, "SameTickOrder", "fmi3", None)
        .expect("render SameTickOrder to FMI 3");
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
        .arg(format!(
            "-DTOKEN=\"{}\"",
            attribute(&description, "", "instantiationToken")
        ))
        .arg(format!(
            "-DFIRST={}",
            attribute(&description, "first", "valueReference")
        ))
        .arg(format!(
            "-DSECOND={}",
            attribute(&description, "second", "valueReference")
        ))
        .arg(format!("-I{}", work.join("sources").display()))
        .arg(format!("-I{}", headers().display()))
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

#[test]
fn a_consumer_listed_before_its_producer_reads_this_ticks_value() {
    let compiled = rumoca::Compiler::new()
        .model("SameTickOrder")
        .compile_str(SOURCE, "SameTickOrder.mo")
        .expect("compile SameTickOrder");
    let work = tempfile::tempdir().expect("a work directory");
    let (bits, model) = component_bits(&compiled, work.path());
    assert!(
        model.contains("execute_clock_partition_steps (SOLVE-C57)"),
        "the component runs its clocked owners in the issued order"
    );

    // lead = {0.5,0.5}, {1,1.5}, {1.5,3.5}; follow = step(lead, 1) on the same tick.
    let expected = [1.5, 2.0, 2.0, 4.0, 2.5, 8.0];
    let component: Vec<f64> = bits.iter().map(|&bits| f64::from_bits(bits)).collect();
    assert_eq!(component, expected);

    let mut session = rumoca_sim::SimulationSession::new(
        &compiled.dae,
        rumoca_sim::SimOptions {
            t_end: 0.35,
            dt: Some(0.05),
            ..Default::default()
        },
    )
    .expect("start the Rust runtime");
    let mut runtime = Vec::new();
    for time in [0.15, 0.25, 0.35] {
        session.advance_to(time).expect("advance the Rust runtime");
        let values = session.state().expect("read the Rust runtime").values;
        runtime.extend([values["first"].to_bits(), values["second"].to_bits()]);
    }
    assert_eq!(
        bits, runtime,
        "the component and the Rust runtime agree bit for bit"
    );
}
