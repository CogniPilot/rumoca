//! Regenerate the independent references separately from the frozen embedded gate.

use anyhow::{Context, Result, ensure};
use std::fs;
use std::path::{Path, PathBuf};
use std::process::Command;

#[derive(Debug, clap::Args, Clone, PartialEq, Eq)]
pub(crate) struct Args {
    /// Arm GNU Toolchain 15.2.Rel1 root (contains bin/arm-none-eabi-gcc).
    #[arg(long)]
    arm_toolchain: PathBuf,
    /// Benchmark matched primal, Jacobian, JVP and VJP results on a bounded polynomial.
    #[arg(long, requires = "output", conflicts_with_all = ["battery", "limits"])]
    ad: bool,
    /// Require the checked inline-all shared-call schedule for the AD fixture.
    #[arg(long, requires = "ad")]
    share_calls: bool,
    /// Benchmark a standalone battery equation instead of covariance.
    #[arg(long, value_parser = ["current", "voltage"])]
    battery: Option<String>,
    /// Select feasible kernels using the specified TOML resource limits.
    #[arg(long)]
    limits: Option<PathBuf>,
    /// Run only Rumoca and independent C, without third-party Python packages.
    #[arg(long)]
    smoke: bool,
    /// Interpreter with the fixture's hash-locked requirements installed.
    #[arg(long, default_value = "python3")]
    python: PathBuf,
    /// New report directory. Default: a fresh directory under target/verification.
    #[arg(long)]
    output: Option<PathBuf>,
    /// Public CLI. By default build the workspace compiler.
    #[arg(long)]
    rumoca_binary: Option<PathBuf>,
}

pub(super) fn run(root: &Path, args: &Args) -> Result<()> {
    let output = report_directory(root, args.output.as_deref())?;
    let compiler =
        super::embedded::resolve_compiler(root, args.rumoca_binary.as_deref())?.canonicalize()?;
    let digest = super::misra::sha256(&compiler)?;
    let mut cmd = Command::new(&args.python);
    cmd.current_dir(root)
        .env("PYTHONHASHSEED", "0")
        .env("OPENBLAS_NUM_THREADS", "1")
        .arg(if args.ad {
            "infra/verification/fixtures/generator-comparison/ad/compare_ad.py"
        } else {
            "infra/verification/fixtures/generator-comparison/compare.py"
        })
        .arg("--arm-toolchain")
        .arg(&args.arm_toolchain)
        .arg(if args.ad {
            "--rumoca-binary"
        } else {
            "--rumoca"
        })
        .arg(&compiler)
        .arg("--output")
        .arg(&output);
    if args.share_calls {
        cmd.arg("--share-calls");
    }
    if let Some(kernel) = &args.battery {
        cmd.arg("--battery").arg(kernel);
    }
    if let Some(path) = &args.limits {
        cmd.arg("--limits").arg(path);
    }
    if args.smoke {
        cmd.arg("--smoke");
    }
    crate::run_status(cmd)?;
    verify_report(args, &output.join("report.json"), &compiler, &digest)
}

fn report_directory(root: &Path, output: Option<&Path>) -> Result<PathBuf> {
    if let Some(path) = output {
        let path = root.join(path);
        ensure!(
            !path.try_exists()?,
            "generator-comparison requires a new output directory: {}",
            path.display()
        );
        return Ok(path);
    }
    // Reserve a unique parent. The driver creates its own new directory.
    let parent = root.join("target/verification/generator-comparison");
    fs::create_dir_all(&parent)?;
    Ok(tempfile::tempdir_in(parent)?.keep().join("comparison"))
}

fn verify_report(args: &Args, path: &Path, compiler: &Path, digest: &str) -> Result<()> {
    let contents = fs::read(path).with_context(|| format!("missing {}", path.display()))?;
    let report: serde_json::Value =
        serde_json::from_slice(&contents).with_context(|| format!("invalid {}", path.display()))?;
    ensure!(
        report["passed"].as_bool() == Some(true),
        "generator comparison failed: {}",
        path.display()
    );
    let actual = if args.ad {
        let name = compiler
            .file_name()
            .and_then(|n| n.to_str())
            .context("invalid compiler name")?;
        &report["sha256"][name]
    } else {
        &report["rumoca_sha256"]
    };
    ensure!(
        actual.as_str() == Some(digest),
        "compiler digest mismatch in {}",
        path.display()
    );
    let mut expected = vec!["rumoca", if args.ad { "analytic" } else { "loop" }];
    if !args.smoke {
        expected.extend(["casadi-mx", "casadi-sx", "symforce"]);
        if args.battery.is_some() {
            expected.push("sympy");
        }
    }
    ensure!(
        report["unmeasured"] == serde_json::json!([])
            && (!args.share_calls
                || report["representatives"]
                    == serde_json::json!([0, 1, 2, 3, 4, 5, 6, 7, 2, 3, 4]))
            && report["kernel"].as_str() == args.battery.as_deref()
            && (args.limits.is_none() || report["resource_check"]["verified"].is_object())
            && report["results"].as_object().is_some_and(|rows| {
                rows.len() == expected.len()
                    && expected
                        .iter()
                        .all(|&key| rows.get(key).is_some_and(serde_json::Value::is_object))
            }),
        "incomplete or wrong comparison profile: {}",
        path.display()
    );
    Ok(())
}

#[cfg(all(test, unix))]
mod tests {
    use super::*;
    use serde_json::json;

    fn arguments(root: &Path) -> Args {
        let compiler = root.join("compiler binary");
        fs::write(&compiler, "compiler").unwrap();
        Args {
            arm_toolchain: PathBuf::from("arm root"),
            rumoca_binary: Some(compiler),
            python: PathBuf::from("/bin/sh"),
            smoke: true,
            ad: false,
            share_calls: false,
            battery: None,
            limits: None,
            output: Some(PathBuf::from("output path")),
        }
    }

    #[test]
    fn forwards_the_requested_profile_and_propagates_failure() {
        let temp = tempfile::tempdir().unwrap();
        let root = temp.path();
        let mut args = arguments(root);
        let fixture = root.join("infra/verification/fixtures/generator-comparison");
        fs::create_dir_all(fixture.join("ad")).unwrap();
        let driver = fixture.join("compare.py");
        let digest =
            crate::verify_cmd::misra::sha256(args.rumoca_binary.as_ref().unwrap()).unwrap();
        let report = json!({"passed":true, "rumoca_sha256":digest, "unmeasured":[],
            "excluded_by_smoke":["casadi-mx"], "results":{"rumoca":{}, "loop":{}}});
        // Shell fixtures exercise the subprocess and evidence boundary without Python or Arm.
        fs::write(
            &driver,
            format!(
                r#"set -eu
test "$PYTHONHASHSEED" = 0
test "$OPENBLAS_NUM_THREADS" = 1
test "$1" = --arm-toolchain
test "$2" = "arm root"
test "$3" = --rumoca
test -f "$4"
test "$5" = --output
test "$7" = --smoke
test "$#" = 7
mkdir "$6"
echo '{report}' > "$6/report.json"
"#
            ),
        )
        .unwrap();
        run(root, &args).unwrap();
        assert!(root.join("output path/report.json").is_file());
        assert!(
            run(root, &args)
                .unwrap_err()
                .to_string()
                .contains("new output directory")
        );
        let ad = json!({"passed":true, "sha256":{"compiler binary":digest}, "unmeasured":[],
            "excluded_by_smoke":[], "results":{"rumoca":{}, "analytic":{},
                "casadi-mx":{}, "casadi-sx":{}, "symforce":{}}});
        fs::write(
            fixture.join("ad/compare_ad.py"),
            format!(
                r#"set -eu
test "$3" = --rumoca-binary
test "$#" = 6
mkdir "$6"
echo '{ad}' > "$6/report.json"
"#
            ),
        )
        .unwrap();
        args.ad = true;
        args.smoke = false;
        args.output = Some(PathBuf::from("ad output"));
        run(root, &args).unwrap();
        args.ad = false;
        args.output = None;
        fs::write(&driver, "test \"$#\" = 6 || exit 0\nexit 31\n").unwrap();
        let error = run(root, &args).unwrap_err().to_string();
        assert!(
            error.contains("command failed") && error.contains("31"),
            "{error}"
        );
    }

    #[test]
    fn full_battery_comparison_requires_matching_kernel_and_all_references() {
        let root = tempfile::tempdir().unwrap();
        let mut args = arguments(root.path());
        args.battery = Some("current".into());
        args.smoke = false;
        let compiler = args.rumoca_binary.as_ref().unwrap();
        let path = root.path().join("report.json");
        let mut report = json!({"passed":true, "kernel":"current", "rumoca_sha256":"hash",
            "unmeasured":[], "results":{"rumoca":{}, "loop":{}, "casadi-mx":{},
                "casadi-sx":{}, "symforce":{}}});
        fs::write(&path, report.to_string()).unwrap();
        assert!(verify_report(&args, &path, compiler, "hash").is_err());
        report["results"]["sympy"] = json!({});
        fs::write(&path, report.to_string()).unwrap();
        verify_report(&args, &path, compiler, "hash").unwrap();
        args.battery = Some("voltage".into());
        assert!(verify_report(&args, &path, compiler, "hash").is_err());
        args.battery = Some("current".into());
        args.limits = Some("small.toml".into());
        assert!(verify_report(&args, &path, compiler, "hash").is_err());
    }

    #[test]
    fn exit_zero_requires_fresh_passing_evidence_from_this_compiler() {
        let temp = tempfile::tempdir().unwrap();
        let root = temp.path();
        let mut args = arguments(root);
        args.output = None;
        let fixture = root.join("infra/verification/fixtures/generator-comparison");
        fs::create_dir_all(&fixture).unwrap();
        let digest =
            crate::verify_cmd::misra::sha256(args.rumoca_binary.as_ref().unwrap()).unwrap();
        let wrong_profile = json!({"passed":true, "rumoca_sha256":digest, "unmeasured":[],
            "excluded_by_smoke":[], "results":{"rumoca":{}, "analytic":{}}})
        .to_string();
        for (report, expected) in [
            ("", "missing"),
            ("invalid", "invalid"),
            (r#"{"passed":false}"#, "comparison failed"),
            (r#"{"passed":"true"}"#, "comparison failed"),
            (
                r#"{"passed":true,"rumoca_sha256":"stale"}"#,
                "digest mismatch",
            ),
            (&wrong_profile, "wrong comparison profile"),
        ] {
            let command = if report.is_empty() {
                "exit 0".to_owned()
            } else {
                format!(r#"mkdir "$6" && echo '{report}' > "$6/report.json""#)
            };
            fs::write(fixture.join("compare.py"), command).unwrap();
            let error = run(root, &args).unwrap_err().to_string();
            assert!(error.contains(expected), "{error}");
        }
    }
}
