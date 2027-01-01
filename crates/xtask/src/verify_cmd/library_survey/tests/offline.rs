//! Exercise the local driver, the CI stage and the published report with
//! a frozen one-model upstream and two executable process fixtures.

use super::*;
use std::os::unix::fs::PermissionsExt;

fn checkout(root: &Path) -> String {
    let git = |args: &[&str]| {
        let result = xtask::git_at(root)
            .args([
                "-c",
                "user.name=Fixture",
                "-c",
                "user.email=fixture@example.invalid",
            ])
            .args(args)
            .output()
            .unwrap();
        assert!(result.status.success(), "{result:?}");
        String::from_utf8(result.stdout).unwrap().trim().to_owned()
    };
    git(&["init", "-q"]);
    git(&[
        "commit",
        "-q",
        "--allow-empty",
        "--no-gpg-sign",
        "-m",
        "fixture",
    ]);
    git(&["rev-parse", "HEAD"])
}

fn download(url: &str) -> Result<Vec<u8>> {
    if url == CONFIG {
        return Ok(CONFIG_BYTES.to_vec());
    }
    if url == INDEX {
        let pkg = json!({"sha": COMMIT});
        return Ok(serde_json::to_vec(&json!({"libs": {
            "Example":{"versions":{(VERSION):pkg}},
            "ModelicaServices":{"versions":{
                "4.1.0+maint.om":pkg,
                "4.1.0+default.modelica.association":pkg
            }}
        }}))?);
    }
    assert_eq!(url, example().url());
    Ok(html().into_bytes())
}

fn executable(dir: &Path, name: &str, script: &str) -> PathBuf {
    let path = dir.join(name);
    fs::write(&path, format!("#!/bin/sh\nset -eu\n{script}\n")).unwrap();
    fs::set_permissions(&path, fs::Permissions::from_mode(0o755)).unwrap();
    path
}

fn tools(root: &Path, head: &str) -> SurveyTools {
    fixture(root, true);
    for entry in fs::read_dir(root.join("library-results-0")).unwrap() {
        let path = entry.unwrap().path();
        let payload = fs::read_to_string(&path).unwrap().replace(COMMIT, head);
        fs::write(path, payload).unwrap();
    }
    let omc = executable(
        root,
        "install",
        &r#"
test "$1" = install.mos
test -f "$OPENMODELICALIBRARY/index.json"
install_fixture() {
    dir="$OPENMODELICALIBRARY/$1 $2"
    mkdir -p "$dir"
    echo "package $1 end $1;" > "$dir/package.mo"
    printf '{"version":"%s","sha":"SHA"}\n' "$2" > "$dir/openmodelica.metadata.json"
}
if grep -q 'installPackage(Example,' install.mos; then
    install_fixture Example 1.2.0
    install_fixture ModelicaServices 4.1.0+maint.om
else
    grep -q 'installPackage(ModelicaServices,' install.mos
    install_fixture ModelicaServices 4.1.0+default.modelica.association
fi"#
        .replace("SHA", COMMIT),
    );
    let harness = executable(
        root,
        "compare",
        r#"
test "$1 $2" = "verify msl-parity"
test -f "$OPENMODELICALIBRARY/ModelicaServices 4.1.0+maint.om/package.mo"
while test $# -gt 0; do
    case "$1" in
        --library-root) source_dir="$2";;
        --sim-targets-file) targets="$2";;
        --results-dir) results="$2";;
    esac
    shift
done
test -f "$source_dir/Example 1.2.0/package.mo"
test -f "$source_dir/ModelicaServices 4.1.0+default.modelica.association/package.mo"
grep -q 'Example.Validation.Pulse' "$targets"
mkdir -p "$results"
cp "$(dirname "$0")"/library-results-0/*.json "$results/"
"#,
    );
    SurveyTools {
        fetch: download,
        omc,
        harness,
    }
}

fn local_command(resume: bool) -> Survey {
    let mut arguments = vec![
        "xtask",
        "verify",
        "library-survey",
        "run",
        "--only",
        "Example_latest",
        "--out",
        "job",
    ];
    if resume {
        arguments.push("--resume");
    }
    let crate::Commands::Verify(super::super::super::VerifyArgs {
        command: super::super::super::VerifyCommand::LibrarySurvey(cmd),
    }) = crate::Cli::try_parse_from(arguments).unwrap().command
    else {
        panic!("expected a library run")
    };
    cmd
}

#[test]
fn jobs_share_frozen_inputs_and_reuse_only_verified_evidence() {
    let tmp = tempfile::tempdir().unwrap();
    let root = tmp.path();
    let head = checkout(root);
    let tools = tools(root, &head);
    let job = root.join("job");
    run_with(root, local_command(false), &tools).unwrap();
    let report = public(&job.join("report"));
    let row = &report["libraries"][0]["results"];
    assert_eq!(row["cohort"]["high"], 1);
    assert_eq!(
        row["packages"]["ModelicaServices for Rumoca"]["version"],
        "4.1.0+default.modelica.association"
    );
    assert!(run_with(root, local_command(false), &tools).is_err());
    let plan = job.join("plan");
    let staged = root.join("ci");
    run_with(
        root,
        Survey::Stage {
            plan: plan.clone(),
            task: 0,
            out: staged.clone(),
        },
        &tools,
    )
    .unwrap();
    let batch = job.join("artifacts/library-results-0");
    assert_eq!(
        read(&batch.join("inputs.json")).unwrap(),
        read(&staged.join("inputs.json")).unwrap()
    );
    let out = root.join("public");
    run(
        root,
        Survey::Report {
            plan: plan.clone(),
            artifacts: job.join("artifacts"),
            out: out.clone(),
            commit: head,
            run: 1,
        },
    )
    .unwrap();
    assert_eq!(public(&out)["libraries"], report["libraries"]);

    // A missing trace table means a retry, even if the other rows look complete.
    fs::remove_file(batch.join("msl_band_table.json")).unwrap();
    run_with(root, local_command(true), &tools).unwrap();
    assert!(batch.join("msl_band_table.json").is_file());
    fs::remove_file(&tools.omc).unwrap();
    fs::remove_file(&tools.harness).unwrap();
    run_with(root, local_command(true), &tools).unwrap();
    fs::write(plan.join("index.json"), "{}").unwrap();
    let error = run_with(root, local_command(true), &tools).unwrap_err();
    assert!(error.to_string().contains("package index changed"));
}
