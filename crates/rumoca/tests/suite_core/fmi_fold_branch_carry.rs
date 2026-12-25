//! A function loop whose body chooses its write with an `if … elseif … end
//! if` keeps both carried arrays in their own storage in the FMI 3 C: no arm
//! of the chain and no pass of the loop copies a whole carry, and the unit
//! returns exactly the values computed independently here. Every value is a
//! multiple of one half and small, so each sum is exact in any order.
//!
//! The control keeps `before`, the carry as it was at the start of a pass,
//! and reads it after the conditional at an index computed from the updated
//! carry. That read of the old value after the update cannot move before it,
//! so the carry must be staged and copied each pass; it adds `0 * x` for a
//! finite `x`, so it returns the same bits.

use std::path::{Path, PathBuf};
use std::process::Command;

const SOURCE: &str = r#"
model BranchCarry
  function shift "Shift each row's history by one age; an elseif chooses the write"
    input Real previous[4, 6, 3];
    input Real previousStrength[4, 6];
    input Integer rows;
    output Real next[4, 6, 3];
    output Real strength[4, 6];
  algorithm
    next := previous;
    strength := previousStrength;
    for s in 1:4 loop
      for age in 1:6 loop
        if age == 1 and age <= rows then
          next[s, age, :] := {1, 2, 3};
        elseif age > 1 and age <= rows then
          for v in 1:3 loop
            next[s, age, v] := previous[s, age - 1, v] + 1;
          end for;
          strength[s, age] := previousStrength[s, age - 1];
        end if;
      end for;
    end for;
  end shift;

  function summary
    input Real u;
    output Real total;
    output Real first;
    output Real last;
  protected
    Real previous[4, 6, 3];
    Real previousStrength[4, 6];
    Real next[4, 6, 3];
    Real strength[4, 6];
  algorithm
    for s in 1:4 loop
      for age in 1:6 loop
        previousStrength[s, age] := u * s - age;
        for v in 1:3 loop
          previous[s, age, v] := u * (s + 2 * age) - v;
        end for;
      end for;
    end for;
    (next, strength) := shift(previous, previousStrength, 4);
    total := sum(next) + sum(strength);
    first := next[2, 3, 1] + strength[2, 3];
    last := next[4, 6, 3] + strength[4, 4];
  end summary;

  input Real u = 1;
  Real total;
  Real first;
  Real last;
equation
  (total, first, last) = summary(u);
end BranchCarry;
"#;

const DRIVER: &str = r#"
#include <stdio.h>
#include <string.h>
#include <stdint.h>
#include "fmi3Functions.h"
int main(void) {
  fmi3Instance m = fmi3InstantiateModelExchange("m", TOKEN, "", fmi3False, fmi3False, NULL, NULL);
  if (!m || fmi3EnterInitializationMode(m, fmi3False, 0, 0, fmi3False, 0) > fmi3Warning
      || fmi3ExitInitializationMode(m) > fmi3Warning) return 2;
  const fmi3ValueReference input = INPUT, outputs[3] = { TOTAL, FIRST, LAST };
  for (int call = 0; call < 3; ++call) {
    const double inputs[3] = { 1.0, -2.5, 3.0 };
    double u = inputs[call], y[3];
    fmi3Status status = fmi3SetFloat64(m, &input, 1, &u, 1);
    if (status <= fmi3Warning) status = fmi3GetFloat64(m, outputs, 3, y, 3);
    printf("status %d\n", (int)status);
    if (status > fmi3Warning) continue;
    for (int k = 0; k < 3; ++k) { uint64_t bits; memcpy(&bits, &y[k], 8); printf("%016llx\n", (unsigned long long)bits); }
  }
  fmi3FreeInstance(m);
  return 0;
}
"#;

fn headers() -> PathBuf {
    PathBuf::from(env!("CARGO_MANIFEST_DIR"))
        .join("../rumoca-phase-codegen/src/templates/fmi-ls-wasm/fmi3-headers")
}

/// The quoted value of `attribute` in the first element named `name`, or in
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

/// Render `source` to FMI 3 in `dir`, build it with [`DRIVER`] and return
/// the pure functions and the driver's output.
fn render_and_run(source: &str, dir: &Path) -> (String, String) {
    let compiled = rumoca::Compiler::new()
        .model("BranchCarry")
        .numerics(true)
        .compile_str(source, "BranchCarry.mo")
        .unwrap_or_else(|error| panic!("compile BranchCarry: {error:#}"));
    let files = rumoca::render_target_files(&compiled, "BranchCarry", "fmi3", None)
        .unwrap_or_else(|error| panic!("render BranchCarry: {error:#}"));
    let sources = dir.join("sources");
    std::fs::create_dir_all(&sources).expect("create the sources directory");
    for file in &files {
        std::fs::write(dir.join(&file.path), &file.content).expect("write a rendered file");
    }
    std::fs::write(dir.join("driver.c"), DRIVER).expect("write the driver");
    let description = std::fs::read_to_string(dir.join("modelDescription.xml"))
        .expect("the model description is rendered");
    let units = std::fs::read_dir(&sources)
        .expect("read the rendered sources")
        .map(|entry| entry.expect("a source entry").path())
        .filter(|path| path.extension().is_some_and(|extension| extension == "c"));
    let binary = dir.join("unit");
    let mut cc = Command::new("cc");
    cc.args(["-std=c11", "-O2", "-w", "-DFMI3_OVERRIDE_FUNCTION_PREFIX=1"])
        .arg(format!(
            "-DTOKEN=\"{}\"",
            attribute(&description, "", "instantiationToken")
        ));
    for (name, macro_name) in [
        ("u", "INPUT"),
        ("total", "TOTAL"),
        ("first", "FIRST"),
        ("last", "LAST"),
    ] {
        cc.arg(format!(
            "-D{macro_name}={}",
            attribute(&description, name, "valueReference")
        ));
    }
    let output = cc
        .arg(format!("-I{}", sources.display()))
        .arg(format!("-I{}", headers().display()))
        .args(units)
        .arg(dir.join("driver.c"))
        .arg("-lm")
        .arg("-o")
        .arg(&binary)
        .output()
        .expect("start the C compiler");
    assert!(
        output.status.success(),
        "the unit did not build:\n{}",
        String::from_utf8_lossy(&output.stderr)
    );
    let run = Command::new(&binary).output().expect("run the unit");
    assert!(run.status.success(), "the unit failed: {:?}", run.status);
    let functions =
        std::fs::read_to_string(sources.join("rmc_functions.c")).expect("the pure functions");
    // Windows writes stdout in text mode, so a line ends in CRLF there.
    let bits = String::from_utf8(run.stdout)
        .expect("hexadecimal bits")
        .replace("\r\n", "\n");
    (functions, bits)
}

/// The `memcpy` calls of a whole carry, `next` (72 values) or `strength`
/// (24), inside the regions of a loop: the functions whose names hold
/// `_fold`, which run once per pass. A copy names its extent either as
/// `72*sizeof` / `24*sizeof` or as `sizeof` of a local of that extent.
fn whole_carry_copies_per_pass(functions: &str) -> usize {
    let mut in_pass = false;
    let mut whole: Vec<String> = Vec::new();
    let mut copies = 0;
    for line in functions.lines() {
        if line.starts_with("static ") && line.contains(" int rumoca_pure_") {
            in_pass = line
                .split(" int rumoca_pure_")
                .nth(1)
                .and_then(|rest| rest.split('(').next())
                .is_some_and(|name| name.contains("_fold"));
            whole.clear();
        }
        if !in_pass {
            continue;
        }
        if let Some(name) = line
            .strip_prefix("double ")
            .and_then(|rest| rest.split_once('['))
            .filter(|(_, extent)| extent.starts_with("72];") || extent.starts_with("24];"))
            .map(|(name, _)| name)
        {
            whole.push(format!("sizeof({name})"));
        }
        if line.contains("memcpy(")
            && (line.contains("72*sizeof")
                || line.contains("24*sizeof")
                || whole.iter().any(|size| line.contains(size.as_str())))
        {
            copies += 1;
        }
    }
    copies
}

/// [`SOURCE`] with the control's read of the old carry after the update.
fn control() -> String {
    let edit = |source: String, from: &str, to: &str| {
        assert!(source.contains(from), "{from}");
        source.replacen(from, to, 1)
    };
    let source = edit(
        SOURCE.to_string(),
        "    output Real strength[4, 6];\n  algorithm",
        "    output Real strength[4, 6];\n  protected\n    Real before[4, 6, 3];\n  algorithm",
    );
    let source = edit(
        source,
        "        if age == 1 and age <= rows then",
        "        before := next;\n        if age == 1 and age <= rows then",
    );
    edit(
        source,
        "        end if;\n      end for;\n    end for;\n  end shift;",
        "        end if;\n        strength[s, age] := strength[s, age]\n          + 0 * before[s, min(6, max(1, integer(abs(next[s, age, 1])))), 1];\n      end for;\n    end for;\n  end shift;",
    )
}

/// `summary(u)` of [`SOURCE`], computed directly.
fn summary(u: f64) -> [f64; 3] {
    let one = |index: usize| index as f64 + 1.0;
    let previous: [[[f64; 3]; 6]; 4] = std::array::from_fn(|s| {
        std::array::from_fn(|age| std::array::from_fn(|v| u * (one(s) + 2.0 * one(age)) - one(v)))
    });
    let strength0: [[f64; 6]; 4] =
        std::array::from_fn(|s| std::array::from_fn(|age| u * one(s) - one(age)));
    let (mut next, mut strength) = (previous, strength0);
    for s in 0..4 {
        next[s][0] = [1.0, 2.0, 3.0];
        for age in 1..4 {
            next[s][age] = previous[s][age - 1].map(|value| value + 1.0);
            strength[s][age] = strength0[s][age - 1];
        }
    }
    let total: f64 =
        next.iter().flatten().flatten().sum::<f64>() + strength.iter().flatten().sum::<f64>();
    [
        total,
        next[1][2][0] + strength[1][2],
        next[3][5][2] + strength[3][3],
    ]
}

#[test]
fn an_elseif_chain_in_a_loop_keeps_its_carries_in_place_with_exact_values() {
    let work = tempfile::tempdir().expect("a work directory");
    let (functions, bits) = render_and_run(SOURCE, &work.path().join("in_place"));
    let (copying, copying_bits) = render_and_run(&control(), &work.path().join("control"));
    let expected: String = [1.0, -2.5, 3.0]
        .into_iter()
        .map(|u| {
            let values: String = summary(u)
                .iter()
                .map(|value| format!("{:016x}\n", value.to_bits()))
                .collect();
            format!("status 0\n{values}")
        })
        .collect();
    assert_eq!(bits, expected, "the in-place unit returns the exact values");
    assert_eq!(copying_bits, bits, "the control returns the same bits");
    assert!(
        whole_carry_copies_per_pass(&copying) > 0,
        "the control stages and copies the carry each pass:\n{copying}"
    );
    assert_eq!(
        whole_carry_copies_per_pass(&functions),
        0,
        "no arm and no pass copies a whole carry:\n{functions}"
    );
}
