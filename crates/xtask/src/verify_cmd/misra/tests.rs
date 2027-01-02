// Exercise the compiler subprocess and its two output layouts without
// requiring an installed Rumoca. cc is the real host
// compiler. No process-wide PATH or working-directory changes.
#[cfg(unix)]
fn compiler_fixture(root: &std::path::Path) -> super::VerifyGeneratedCArgs {
    use std::{fs, os::unix::fs::PermissionsExt};
    let models = root.join("examples/models");
    fs::create_dir_all(&models).unwrap();
    fs::write(
        models.join("GalecCounter.mo"),
        "model GalecCounter end GalecCounter;",
    )
    .unwrap();
    let binary = root.join("rumoca");
    let script = r#"#!/bin/sh
set -eu
test "$1" = compile
test "$3" = --model
test "$4" = GalecCounter
test "$5" = --target
test "$7" = --source-root
test "$8/GalecCounter.mo" = "$2"
test "$9" = --cache-dir
test "${11}" = -o
test -z "${MODELICAPATH+x}"
printf '%s %s\n' "$6" "${10}" >> "$2.calls"
case "$6" in
    galec-production) dir="${12}/GalecCounter/ProductionCode" ;;
    embedded-c-galec) dir="${12}" ;;
    *) exit 10 ;;
esac
mkdir -p "$dir"
printf 'typedef struct { int x;\n} GalecCounterState;\nvoid step(GalecCounterState *s);\n' > "$dir/model.h"
mode="$(cat "$2")"
if test "$mode" != no_model; then
    printf '#include "model.h"\nvoid step(GalecCounterState *s) { s->x = 1; }\n' > "$dir/model.c"
fi
if test "$mode" != no_runtime && test "$mode" != no_header; then
    echo 'int value(void);' > "$dir/rumoca_galec_kernels.h"
fi
if test "$mode" != no_runtime && test "$mode" != no_source; then
    printf '#include "rumoca_galec_kernels.h"\nint value(void) { return 1; }\n' > "$dir/rumoca_galec_kernels.c"
fi
echo '<manifest/>' > "$dir/manifest.xml"
case "$mode" in
    reject) echo "test compiler refused model" >&2; exit 11 ;;
    unstable) echo "/* ${10} */" >> "$dir/model.h" ;;
    orphan) echo 'int detached(void);' > "$dir/detached.h" ;;
    promote) echo 'double promote(float x); double promote(float x) { return x + 1.0; }' >> "$dir/model.c" ;;
    drift.c|drift.h)
        echo "/* $6 */" >> "$dir/rumoca_galec_kernels.${mode#drift.}" ;;
    duplicate)
        echo 'int value(void); int value(void) { return 2; }' >> "$dir/model.c" ;;
    unresolved)
        echo 'int absent(void); int use(void); int use(void) { return absent(); }' >> "$dir/rumoca_galec_kernels.c" ;;
    uninitialized)
        echo 'int f(void); int f(void) { int stale; return stale; }' >> "$dir/model.c" ;;
    implicit)
        echo 'int f(void); int f(void) { return missing_call(); }' >> "$dir/model.c" ;;
    fallthrough)
        echo 'int f(int n); int f(int n) { if (n > 0) return 0; }' >> "$dir/rumoca_galec_kernels.c" ;;
    vla)
        echo 'int f(int n); int f(int n) { int a[n]; a[0] = n; return a[0]; }' >> "$dir/model.c" ;;
esac
for file in "$dir"/*.c "$dir"/*.h; do
    edition=2025
    if test "$mode" = stale && test "$file" = "$dir/rumoca_galec_kernels.h"; then edition=2023; fi
    printf '/* MISRA C:%s assurance profile. MISRA compliance and DO-178C compliance are not claimed. */\n' "$edition" > "$dir/with-banner"
    cat "$file" >> "$dir/with-banner"
    mv "$dir/with-banner" "$file"
done
"#;
    fs::write(&binary, script).unwrap();
    fs::set_permissions(&binary, fs::Permissions::from_mode(0o700)).unwrap();
    super::VerifyGeneratedCArgs {
        rumoca_binary: Some(binary),
        ..Default::default()
    }
}

#[test]
fn legacy_assessment_cannot_silently_succeed_as_a_c_build() {
    use clap::Parser;
    assert!(crate::Cli::try_parse_from(["xtask", "verify", "generated-c"]).is_ok());
    assert!(crate::Cli::try_parse_from(["xtask", "verify", "misra"]).is_err());
    assert!(crate::Cli::try_parse_from(["xtask", "verify", "misra", "--preflight-only"]).is_err());
}

#[cfg(unix)]
#[test]
fn preflight_records_both_products_and_uses_isolated_cache_directories() {
    use std::{collections::BTreeSet, fs};
    let dir = tempfile::tempdir().unwrap();
    let root = dir.path();
    let args = compiler_fixture(root);
    super::run(root, &args).unwrap();

    let calls = fs::read_to_string(root.join("examples/models/GalecCounter.mo.calls")).unwrap();
    let invocations = calls
        .lines()
        .map(|line| line.split_once(' ').unwrap())
        .collect::<Vec<_>>();
    assert_eq!(
        invocations
            .iter()
            .map(|(name, _)| *name)
            .collect::<Vec<_>>(),
        [
            "galec-production",
            "galec-production",
            "embedded-c-galec",
            "embedded-c-galec"
        ]
    );
    assert_eq!(
        invocations
            .iter()
            .map(|(_, cache)| cache)
            .collect::<BTreeSet<_>>()
            .len(),
        4
    );

    let reports = fs::read_dir(root.join("target/verification/misra"))
        .unwrap()
        .map(|e| e.unwrap().path())
        .collect::<Vec<_>>();
    assert_eq!(reports.len(), 1);
    let evidence = &reports[0];
    let report: serde_json::Value =
        serde_json::from_slice(&fs::read(evidence.join("preflight.json")).unwrap()).unwrap();
    assert_eq!(report["preflight_only"], true);
    assert_eq!(report["misra_assessed"], false);
    assert_eq!(report["release_authorized"], false);
    assert_eq!(report["shared_runtime"], serde_json::json!(super::RUNTIME));
    assert_eq!(report["host_link"]["executed"], false);
    assert_eq!(report["host_link"]["probe"], super::LINK_PROBE);
    assert_eq!(report["design_profile"], "MISRA C:2025");
    assert_eq!(report["evidence_kind"], "c99-build-inventory");
    assert_eq!(report["model"], "GalecCounter");
    assert_eq!(
        report["rumoca_sha256"],
        super::sha256(args.rumoca_binary.as_ref().unwrap()).unwrap()
    );
    for target in super::TARGETS {
        let product = evidence.join(target);
        assert_eq!(
            report["translation_units"][target],
            serde_json::json!(["model.c", "rumoca_galec_kernels.c"])
        );
        let files = &report["files_sha256"][target];
        assert_eq!(files.as_object().unwrap().len(), 4);
        assert_eq!(fs::read_dir(&product).unwrap().count(), 4);
        for file in [
            "model.c",
            "model.h",
            "rumoca_galec_kernels.c",
            "rumoca_galec_kernels.h",
        ] {
            assert_eq!(files[file], super::sha256(&product.join(file)).unwrap());
        }
    }
}

#[cfg(unix)]
#[test]
fn failed_or_unstable_generation_and_detached_headers_never_publish_evidence() {
    use std::fs;
    let dir = tempfile::tempdir().unwrap();
    let root = dir.path();
    let args = compiler_fixture(root);
    for (mode, reason) in [
        ("reject", "test compiler refused model"),
        ("unstable", "C/H re-render differs for galec-production"),
        ("promote", "-Wdouble-promotion"),
        (
            "stale",
            "missing MISRA C:2025 design profile or disclaimer in rumoca_galec_kernels.h",
        ),
        (
            "orphan",
            "header outside compiled translation units: detached.h",
        ),
    ] {
        fs::write(root.join("examples/models/GalecCounter.mo"), mode).unwrap();
        let error = super::run(root, &args).unwrap_err();
        assert!(error.to_string().contains(reason), "{mode}: {error:#}");
    }
    let reports = fs::read_dir(root.join("target/verification/misra"))
        .unwrap()
        .map(|e| e.unwrap().path())
        .collect::<Vec<_>>();
    assert_eq!(reports.len(), 5);
    for evidence in reports {
        assert!(!evidence.join("preflight.json").exists());
    }
}

#[cfg(unix)]
#[test]
fn preflight_requires_both_runtime_files_and_links_every_object() {
    use std::fs;
    for (mode, reason) in [
        ("no_model", "missing distinct model translation unit"),
        (
            "no_runtime",
            "missing shared runtime file: rumoca_galec_kernels.c",
        ),
        (
            "no_source",
            "missing shared runtime file: rumoca_galec_kernels.c",
        ),
        (
            "no_header",
            "missing shared runtime file: rumoca_galec_kernels.h",
        ),
        (
            "drift.c",
            "shared runtime differs between targets: rumoca_galec_kernels.c",
        ),
        (
            "drift.h",
            "shared runtime differs between targets: rumoca_galec_kernels.h",
        ),
        ("duplicate", "host link of generated objects failed"),
        ("unresolved", "host link of generated objects failed"),
    ] {
        let dir = tempfile::tempdir().unwrap();
        let root = dir.path();
        let args = compiler_fixture(root);
        fs::write(root.join("examples/models/GalecCounter.mo"), mode).unwrap();
        let error = super::run(root, &args).unwrap_err();
        assert!(error.to_string().contains(reason), "{mode}: {error:#}");
        for entry in fs::read_dir(root.join("target/verification/misra")).unwrap() {
            let evidence = entry.unwrap().path();
            assert!(!evidence.join("preflight.json").exists());
        }
    }
}

// Simple counterexamples only. Diagnostics depend on the host compiler,
// configuration and control flow. These controls establish no rule verdict.
#[cfg(unix)]
#[test]
fn host_diagnostics_reject_selected_model_and_kernel_defects() {
    for (mode, diagnostic) in [
        ("uninitialized", "uninitialized"), // R9.1
        ("implicit", "missing_call"),       // R17.3
        ("fallthrough", "return-type"),     // R17.4
        ("vla", "vla"),                     // R18.8
    ] {
        let dir = tempfile::tempdir().unwrap();
        let root = dir.path();
        let args = compiler_fixture(root);
        std::fs::write(root.join("examples/models/GalecCounter.mo"), mode).unwrap();
        let error = super::run(root, &args).unwrap_err();
        let report = error.to_string();
        let stderr = report
            .split_once("stderr:\n")
            .expect("compiler diagnostic")
            .1;
        assert!(stderr.contains(diagnostic), "{mode}: {error:#}");
    }
}
