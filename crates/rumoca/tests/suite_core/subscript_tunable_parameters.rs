//! A subscript that reads a tunable parameter selects its element at run time
//! (MLS 3.7 §8.6, §10.5): `y = x[n]` with a settable `n` reads the element the
//! current value of `n` names, not the one its declared binding names. Solve
//! lowering resolves a subscript at translation only when every parameter it
//! reads is non-tunable; otherwise the selection is computed from the runtime
//! parameter vector, so an FMU setter for `n` takes effect.

use rumoca::Compiler;

const SOURCE: &str = r#"
model SubscriptRetune
  parameter Integer n = 2;
  parameter Integer idx[2] = {1, 3};
  Real x[3](each fixed = true, start = {1, 2, 4});
  Real y;
  Real z;
equation
  der(x) = {-1, -2, -3} .* x;
  y = x[n];
  z = x[idx[2]];
end SubscriptRetune;
"#;

/// A new `n` and `idx` set in initialization mode select new elements; an
/// instance left at the declared values reads the declared elements.
#[test]
fn a_retuned_subscript_parameter_selects_its_new_element() {
    let compiled = Compiler::new()
        .model("SubscriptRetune")
        .compile_str(SOURCE, "SubscriptRetune.mo")
        .expect("SubscriptRetune compiles");
    let files = rumoca::render_target_files(&compiled, "SubscriptRetune", "fmi3", None)
        .unwrap_or_else(|error| panic!("fmi3: {error:#}"));
    let description = &files
        .iter()
        .find(|file| file.path == "modelDescription.xml")
        .expect("metadata")
        .content;
    let element = |name: &str| {
        description
            .split('<')
            .find(|element| element.contains(&format!("name=\"{name}\"")))
            .unwrap_or_else(|| panic!("{name} is exported"))
            .to_string()
    };
    for name in ["n", "idx"] {
        assert!(
            element(name).contains("variability=\"tunable\""),
            "{name} stays settable: {}",
            element(name)
        );
    }
    let attribute = |text: &str, key: &str| -> String {
        text.split(&format!("{key}=\""))
            .nth(1)
            .and_then(|rest| rest.split('"').next())
            .unwrap_or_else(|| panic!("{key} in {text}"))
            .to_string()
    };
    let work = tempfile::tempdir().expect("work directory");
    let mut units = Vec::new();
    for file in &files {
        let path = work.path().join(&file.path);
        std::fs::create_dir_all(path.parent().expect("rendered file directory")).unwrap();
        std::fs::write(&path, &file.content).unwrap();
        if file.path.ends_with(".c") {
            units.push(path);
        }
    }
    let driver = RETUNE
        .replace("@TOKEN@", &attribute(description, "instantiationToken"))
        .replace("@N@", &attribute(&element("n"), "valueReference"))
        .replace("@IDX@", &attribute(&element("idx"), "valueReference"))
        .replace("@Y@", &attribute(&element("y"), "valueReference"))
        .replace("@Z@", &attribute(&element("z"), "valueReference"));
    let sources = units
        .iter()
        .find(|path| path.ends_with("model.c"))
        .and_then(|path| path.parent())
        .expect("rendered model.c")
        .to_path_buf();
    let headers = std::path::Path::new(env!("CARGO_MANIFEST_DIR"))
        .join("../rumoca-phase-codegen/src/templates/fmi-ls-wasm/fmi3-headers");
    let input = work.path().join("retune.c");
    let binary = work.path().join("retune");
    std::fs::write(&input, driver).unwrap();
    let compilation = std::process::Command::new("cc")
        .args([
            "-std=c11",
            "-ffp-contract=off",
            "-Wall",
            "-Wextra",
            "-Werror",
        ])
        .arg(format!("-I{}", sources.display()))
        .arg(format!("-I{}", headers.display()))
        .arg(&input)
        .args(&units)
        .args(["-lm", "-o"])
        .arg(&binary)
        .output()
        .expect("run cc");
    assert!(
        compilation.status.success(),
        "{}",
        String::from_utf8_lossy(&compilation.stderr)
    );
    let run = std::process::Command::new(&binary)
        .output()
        .expect("run the driver");
    assert!(run.status.success(), "{run:?}");
    // Windows writes stdout in text mode, so a line ends in CRLF there.
    assert_eq!(
        String::from_utf8_lossy(&run.stdout).replace("\r\n", "\n"),
        "declared: y 2 z 4\nretuned: accepted y 4 z 2\n"
    );
}

/// Reads y and z at x = start {1, 2, 4}, once at the declared parameters and
/// once after setting n = 3 and idx = {1, 2} in initialization mode.
const RETUNE: &str = r#"
#include <stdio.h>
#include "model.h"
#include "fmi3Functions.h"
static int read(int retune) {
    fmi3Instance m = fmi3InstantiateModelExchange("retune", "@TOKEN@", NULL, fmi3False, fmi3False, NULL, NULL);
    if (!m || fmi3EnterInitializationMode(m, fmi3False, 0, 0, fmi3False, 0) != fmi3OK) return 2;
    const fmi3ValueReference n = @N@, idx = @IDX@, outputs[2] = {@Y@, @Z@};
    const fmi3Int64 n_value = 3, idx_value[2] = {1, 2};
    if (retune) {
        int accepted = fmi3SetInt64(m, &n, 1, &n_value, 1) == fmi3OK
            && fmi3SetInt64(m, &idx, 1, idx_value, 2) == fmi3OK;
        printf("retuned: %s ", accepted ? "accepted" : "refused");
    } else {
        printf("declared: ");
    }
    if (fmi3ExitInitializationMode(m) != fmi3OK) return 3;
    double values[2];
    if (fmi3GetFloat64(m, outputs, 2, values, 2) != fmi3OK) return 4;
    printf("y %g z %g\n", values[0], values[1]);
    fmi3FreeInstance(m);
    return 0;
}
int main(void) {
    int status = read(0);
    return status ? status : read(1);
}
"#;

const SLICE_BOUNDS: &str = r#"
model SliceBounds
  parameter Integer n = 2;
  parameter Integer r = 1;
  parameter Integer k = 1;
  Real x[5](each fixed = true, start = {1, 2, 3, 4, 5});
  Real s;
  Real t;
  Real y;
equation
  der(x) = -x;
  s = sum(x[3-r:3+r]);
  t = sum(x[k:k+1]);
  y = x[n];
end SliceBounds;
"#;

/// A parameter a slice's bounds read is structural: the slice keeps the extent
/// translation gave it, so retuning the parameter would read a shifted window
/// of that extent, not the retuned model. `r` (which sets the extent) and `k`
/// (which only shifts it) are both exported as fixed; the single index `n`
/// stays tunable and keeps its run-time selection.
#[test]
fn a_parameter_in_a_slice_bound_is_structural_and_a_single_index_stays_tunable() {
    let compiled = Compiler::new()
        .model("SliceBounds")
        .compile_str(SLICE_BOUNDS, "SliceBounds.mo")
        .expect("SliceBounds compiles");
    let files = rumoca::render_target_files(&compiled, "SliceBounds", "fmi3", None)
        .unwrap_or_else(|error| panic!("fmi3: {error:#}"));
    let description = &files
        .iter()
        .find(|file| file.path == "modelDescription.xml")
        .expect("metadata")
        .content;
    let element = |name: &str| {
        description
            .split('<')
            .find(|element| element.contains(&format!("name=\"{name}\"")))
            .unwrap_or_else(|| panic!("{name} is exported"))
            .to_string()
    };
    assert!(
        element("n").contains("variability=\"tunable\""),
        "the single index stays settable: {}",
        element("n")
    );
    for name in ["r", "k"] {
        assert!(
            !element(name).contains("variability=\"tunable\""),
            "{name} bounds a slice, so it is not settable: {}",
            element(name)
        );
    }
}
