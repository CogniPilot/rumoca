//! The gate end to end, through [`run`](super::super::run), with only the
//! subprocess boundary replaced.
//!
//! The compiler and the four ARM tools are stand-in executables that print fixed
//! listings, so these tests need neither the flight models nor a cross
//! compiler. Everything between them is the gate's own code: manifest loading,
//! row selection, both entry roots, the root and fixture refusals, the
//! measurement, the comparison, the summary, and the binary32 parity pin, which
//! builds and runs its driver with the real host compiler.

use std::fs;
use std::os::unix::fs::PermissionsExt;
use std::path::{Path, PathBuf};

use super::super::manifest::{
    Budget, BudgetEntry, BudgetManifest, Comparison, EntryRoot, MANIFEST_SCHEMA_VERSION, Measured,
    Parity, ReferenceGate, ReferenceGenerator,
};
use super::super::parity::hex;
use super::super::{SUMMARY_PATH, VerifyEmbeddedArgs, run};

const FIXTURE: &str = "fixtures/demo/Demo/package.mo";
const FLIGHT: &str = "Vehicles/package.mo";
const DRIVER: &str = "fixtures/demo/parity.c";
/// What the stand-in `size` reports for every object, and the reference
/// generator's recorded size above it.
const TEXT_BYTES: u64 = 96;
const REFERENCE_TEXT_BYTES: u64 = 400;

const HEADER: &str = "#ifndef DEMO_H\n#define DEMO_H\ntypedef struct {\n    float x;\n} DemoState;\nfloat demo_step(float u);\n#endif\n";
const SOURCE: &str = "#include \"Demo.h\"\nfloat demo_step(float u) { return u * 2.0f + 0.5f; }\n";
const DRIVER_SOURCE: &str = "#include <stdio.h>\n#include \"Demo.h\"\nint main(void) {\n    float y = demo_step(1.25f);\n    return fwrite(&y, sizeof y, 1, stdout) == 1 ? 0 : 1;\n}\n";

/// SHA-256 of what the driver writes: `fwrite` of `1.25 * 2 + 0.5 = 3.0` as
/// binary32 in host byte order, `00 00 40 40` little-endian or `40 40 00 00`
/// big-endian. Fixed here rather than computed by the test.
#[cfg(target_endian = "little")]
const OUTPUT_SHA256: &str = "ea2845900b5856c9bf354b1aa9761b5aa6888e5ed61738fe9579ca42bc0f6054";
#[cfg(target_endian = "big")]
const OUTPUT_SHA256: &str = "638354a0b185ec05318029e52610c8de48d33523e2b4854e71154187583d1037";
/// SHA-256 of the same four bytes with the lowest mantissa bit flipped
/// (`01 00 40 40`, or `40 40 00 01` big-endian): one bit away from the driver.
#[cfg(target_endian = "little")]
const OTHER_OUTPUT_SHA256: &str =
    "8ec1c64375bfe96b720a5e4988fc4e38d20e97b1d6e2ede8c2ab18163aca293f";
#[cfg(target_endian = "big")]
const OTHER_OUTPUT_SHA256: &str =
    "d6e43d8b8e77116bd5f952e904ce690b5929ddf0cfd613097e7907264ab1ed00";

/// A temporary repository, models root and tool root for one gate run.
struct Tree {
    _dir: tempfile::TempDir,
    repository: PathBuf,
    models: PathBuf,
    toolchain: PathBuf,
    rumoca: PathBuf,
    /// One line per compiler invocation: the entry file and source root.
    calls: PathBuf,
}

fn executable(path: &Path, script: &str) {
    fs::write(path, script).unwrap();
    fs::set_permissions(path, fs::Permissions::from_mode(0o755)).unwrap();
}

fn write(path: &Path, text: &str) {
    fs::create_dir_all(path.parent().unwrap()).unwrap();
    fs::write(path, text).unwrap();
}

fn tree(output_sha256: &str) -> Tree {
    let dir = tempfile::tempdir().unwrap();
    let repository = dir.path().join("repository");
    let models = dir.path().join("models");
    let toolchain = dir.path().join("toolchain");
    let emitted = dir.path().join("emitted");
    write(&repository.join(FIXTURE), "package Demo end Demo;\n");
    write(&repository.join(DRIVER), DRIVER_SOURCE);
    write(&models.join(FLIGHT), "package Vehicles end Vehicles;\n");
    write(&emitted.join("Demo.h"), HEADER);
    write(&emitted.join("Demo.c"), SOURCE);

    // The compiler stand-in accepts only the two rows' root contracts: a
    // flight row compiles against the models root, a repository fixture
    // against its own package directory. Anything else is a refusal.
    let rumoca = dir.path().join("rumoca");
    let calls = dir.path().join("calls");
    let flight = format!("{} {}", models.join(FLIGHT).display(), models.display());
    let fixture = format!(
        "{} {}",
        repository.join(FIXTURE).display(),
        repository.join("fixtures/demo").display()
    );
    executable(
        &rumoca,
        &format!(
            "#!/bin/sh\nentry=$2\nwhile [ $# -gt 1 ]; do case $1 in --source-root) root=$2;; -o) out=$2;; esac; shift; done\necho \"$entry $root\" >> '{calls}'\ncase \"$entry $root\" in '{flight}'|'{fixture}') ;; *) echo \"unexpected row $entry $root\" >&2; exit 1;; esac\nmkdir -p \"$out/Demo\" && cp '{emitted}'/Demo.c '{emitted}'/Demo.h \"$out/Demo/\"\n",
            calls = calls.display(),
            emitted = emitted.display(),
        ),
    );
    let bin = toolchain.join("bin");
    fs::create_dir_all(&bin).unwrap();
    // Compiles into the working directory, one object per source, silently.
    executable(
        &bin.join("arm-none-eabi-gcc"),
        "#!/bin/sh\nfor a; do case $a in *.c) b=${a##*/}; : > \"${b%.c}.o\";; esac; done\n",
    );
    executable(
        &bin.join("arm-none-eabi-size"),
        &format!(
            "#!/bin/sh\nprintf '   text\\t   data\\t    bss\\t    dec\\t    hex\\tfilename\\n%8d\\t      0\\t      0\\t%8d\\t     60\\t%s\\n' {TEXT_BYTES} {TEXT_BYTES} \"$1\"\n"
        ),
    );
    executable(
        &bin.join("arm-none-eabi-nm"),
        "#!/bin/sh\n[ \"$1\" = --print-size ] && echo '00000000 00000004 B rumoca_embedded_budget_state_probe'\nexit 0\n",
    );
    executable(
        &bin.join("arm-none-eabi-objdump"),
        "#!/bin/sh\nprintf '00000000 <demo_step>:\\n   0:\\tee30 0a20 \\tvadd.f32\\ts0, s0, s1\\n   4:\\tee20 0a20 \\tvmul.f32\\ts0, s0, s1\\n'\n",
    );

    let manifest = BudgetManifest {
        schema_version: MANIFEST_SCHEMA_VERSION,
        ceiling_policy: "fall-only".to_string(),
        fp_ops_policy: "counts arithmetic, fall-only".to_string(),
        entries: vec![
            row("flight", FLIGHT, EntryRoot::Models, None, None),
            row(
                "fixture",
                FIXTURE,
                EntryRoot::Repository,
                Some(Parity {
                    driver: DRIVER.to_string(),
                    driver_sha256: hex(DRIVER_SOURCE.as_bytes()),
                    output_sha256: output_sha256.to_string(),
                    reference: "the arithmetic by hand".to_string(),
                }),
                Some(Comparison {
                    fixture_sha256: hex(b"package Demo end Demo;\n"),
                    arithmetic: "binary32".to_string(),
                    measure: "Berkeley object text".to_string(),
                    references: vec![ReferenceGenerator {
                        generator: "other".to_string(),
                        version: "1".to_string(),
                        artifact_sha256: vec![("other.c".to_string(), hex(b"other"))],
                        profile: "gcc -Os".to_string(),
                        text_bytes: REFERENCE_TEXT_BYTES,
                        code_bytes: REFERENCE_TEXT_BYTES,
                        gate: ReferenceGate::Bound,
                    }],
                }),
            ),
        ],
    };
    write(
        &repository.join("embedded-budget.json"),
        &serde_json::to_string_pretty(&manifest).unwrap(),
    );
    Tree {
        _dir: dir,
        repository,
        models,
        toolchain,
        rumoca,
        calls,
    }
}

fn row(
    id: &str,
    entry_point: &str,
    entry_root: EntryRoot,
    parity: Option<Parity>,
    comparison: Option<Comparison>,
) -> BudgetEntry {
    BudgetEntry {
        id: id.to_string(),
        model: "Demo".to_string(),
        entry_point: entry_point.to_string(),
        target: "embedded-c-galec".to_string(),
        why: "end-to-end coverage".to_string(),
        entry_root,
        budget: Budget {
            text_bytes: 200,
            state_bytes: 16,
            fp_ops: 8,
            measured: Measured {
                text_bytes: TEXT_BYTES,
                state_bytes: 4,
                fp_ops: 2,
                comment: "stand-in tools".to_string(),
            },
        },
        parity,
        comparison,
    }
}

fn args(tree: &Tree, models_root: bool) -> VerifyEmbeddedArgs {
    VerifyEmbeddedArgs {
        models_root: models_root.then(|| tree.models.clone()),
        arm_toolchain: tree.toolchain.clone(),
        manifest: Some(tree.repository.join("embedded-budget.json")),
        rumoca_binary: Some(tree.rumoca.clone()),
        only: Vec::new(),
        host_cc: "cc".to_string(),
    }
}

fn summary(tree: &Tree) -> serde_json::Value {
    serde_json::from_str(&fs::read_to_string(tree.repository.join(SUMMARY_PATH)).unwrap()).unwrap()
}

/// Both rows measure through the real path, and the summary records what the
/// tools reported, the held bound, and no finding.
#[test]
fn a_run_measures_both_roots_and_writes_the_summary() {
    let tree = tree(OUTPUT_SHA256);
    run(&tree.repository, &args(&tree, true)).unwrap();
    assert_eq!(
        fs::read_to_string(&tree.calls).unwrap(),
        format!(
            "{} {}\n{} {}\n",
            tree.models.join(FLIGHT).display(),
            tree.models.display(),
            tree.repository.join(FIXTURE).display(),
            tree.repository.join("fixtures/demo").display()
        )
    );
    let summary = summary(&tree);
    assert_eq!(summary["rows"], 2);
    assert_eq!(summary["failed"], 0);
    for entry in summary["entries"].as_array().unwrap() {
        assert_eq!(entry["passed"], true, "{entry}");
        assert_eq!(entry["text_bytes"], TEXT_BYTES);
        assert_eq!(entry["state_bytes"], 4);
        assert_eq!(entry["fp_ops"], 2);
        assert_eq!(entry["findings"], serde_json::json!([]));
    }
    let fixture = &summary["entries"][1];
    assert_eq!(fixture["id"], "fixture");
    assert!(
        fixture["notes"][0]
            .as_str()
            .unwrap()
            .starts_with("below other 1"),
        "{fixture}"
    );
    assert!(
        fixture["command"]
            .as_str()
            .unwrap()
            .contains("parity-driver"),
        "{fixture}"
    );
}

/// A driver that computes different bits fails its row through the same
/// entry point, and the run is red.
#[test]
fn different_binary32_results_fail_the_run() {
    let tree = tree(OTHER_OUTPUT_SHA256);
    let error = run(&tree.repository, &args(&tree, true))
        .unwrap_err()
        .to_string();
    assert!(error.contains("\n  fixture\n"), "{error}");
    assert!(
        error.contains("binary32 results differ from the pin"),
        "{error}"
    );
    let summary = summary(&tree);
    assert_eq!(summary["failed"], 1);
    let flight = &summary["entries"][0];
    assert_eq!(flight["passed"], true, "{flight}");
    assert_eq!(flight["findings"], serde_json::json!([]));
    let fixture = &summary["entries"][1];
    assert_eq!(fixture["passed"], false, "{fixture}");
    let findings = fixture["findings"].as_array().unwrap();
    assert_eq!(findings.len(), 1, "{fixture}");
    assert!(
        findings[0].as_str().unwrap().contains(&format!(
            "hash to {OUTPUT_SHA256}, not {OTHER_OUTPUT_SHA256}"
        )),
        "{fixture}"
    );
}

/// A flight row without a models root is refused before the compiler runs.
#[test]
fn a_flight_row_without_a_models_root_measures_nothing() {
    let tree = tree(OUTPUT_SHA256);
    let error = run(&tree.repository, &args(&tree, false))
        .unwrap_err()
        .to_string();
    assert!(error.contains("needs --models-root"), "{error}");
    assert!(!tree.calls.exists(), "the compiler ran");
    assert!(!tree.repository.join(SUMMARY_PATH).exists());
}
