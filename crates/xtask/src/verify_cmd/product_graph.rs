//! Exercise the public compiler and replay its measured schedule decisions.

use anyhow::{Context, Result, ensure};
use std::path::{Path, PathBuf};
use std::process::Command;

#[derive(Debug, clap::Args, Clone, PartialEq, Eq)]
pub(crate) struct Args {
    /// New output directory, or an existing evidence directory with --replay.
    #[arg(long)]
    output: PathBuf,
    /// Check an existing host evidence index without running the saved binaries.
    #[arg(long, requires = "rumoca_binary")]
    replay: bool,
    /// Built Rumoca CLI. By default build the workspace compiler.
    #[arg(long)]
    rumoca_binary: Option<PathBuf>,
    /// Python 3.11+ interpreter. The Linux host also needs GCC and GNU binutils.
    #[arg(long, default_value = "python3")]
    python: PathBuf,
}

pub(super) fn run(root: &Path, args: &Args) -> Result<()> {
    let root = std::path::absolute(root)?;
    let output = root.join(&args.output);
    ensure!(
        args.replay || !output.try_exists()?,
        "product-graph requires a new output directory: {}",
        output.display()
    );
    let binary = args.rumoca_binary.as_ref().map(|path| root.join(path));
    let compiler = super::embedded::resolve_compiler(&root, binary.as_deref())?;
    if !args.replay {
        generate(&root, args, &compiler, &output)?;
    }
    let mut replay = Command::new(&args.python);
    replay
        .current_dir(root)
        .env("PYTHONDONTWRITEBYTECODE", "1")
        .arg("infra/verification/fixtures/generator-comparison/assurance_replay.py")
        .arg(if args.replay { "--check" } else { "--record" })
        .arg(output)
        .arg(compiler);
    crate::run_status(replay)
}

fn generate(root: &Path, args: &Args, compiler: &Path, output: &Path) -> Result<()> {
    let mut cmd = Command::new(&args.python);
    cmd.current_dir(root)
        .env_remove("MODELICAPATH")
        .env("PYTHONHASHSEED", "0")
        .arg("infra/verification/fixtures/generator-comparison/product_graph.py")
        .arg("--rumoca-binary")
        .arg(compiler)
        .arg("--output")
        .arg(output);
    crate::run_status(cmd)?;
    let path = output.join("report.json");
    let report: serde_json::Value = serde_json::from_slice(
        &std::fs::read(&path).with_context(|| format!("missing {}", path.display()))?,
    )
    .with_context(|| format!("invalid {}", path.display()))?;
    ensure!(
        report["passed"].as_bool() == Some(true),
        "product-graph verification failed: {}",
        path.display()
    );
    Ok(())
}

#[cfg(all(test, unix))]
mod tests {
    use clap::Parser;
    use std::fs;

    #[test]
    fn routes_public_arguments_and_requires_a_fresh_passing_report() {
        let temp = tempfile::tempdir().unwrap();
        let root = temp.path().canonicalize().unwrap();
        let fixture = root.join("infra/verification/fixtures/generator-comparison");
        fs::create_dir_all(&fixture).unwrap();
        fs::write(root.join("compiler binary"), "").unwrap();
        let script = fixture.join("product_graph.py");
        let invoke = |output: &str, replay: bool| {
            let cli = crate::Cli::try_parse_from(
                [
                    "xtask",
                    "verify",
                    "product-graph",
                    "--python",
                    "/bin/sh",
                    "--rumoca-binary",
                    "compiler binary",
                    "--output",
                    output,
                ]
                .into_iter()
                .chain(replay.then_some("--replay")),
            )
            .unwrap();
            let crate::Commands::Verify(args) = cli.command else {
                panic!("expected a verification command");
            };
            super::super::run(args, &root)
        };
        // Stand in for the Python process without needing a compiler or Python.
        fs::write(
            &script,
            r#"set -eu
test "$#" = 4
test "$1" = --rumoca-binary
test "$2" = "$PWD/compiler binary"
test "$3" = --output
test "$4" = "$PWD/output path"
test "$PYTHONHASHSEED" = 0
test -z "${MODELICAPATH+x}"
mkdir "$4"
echo '{"passed":true}' > "$4/report.json"
"#,
        )
        .unwrap();
        let checker = fixture.join("assurance_replay.py");
        fs::write(
            &checker,
            r#"set -eu
test "$2" = "$PWD/output path"
test "$3" = "$PWD/compiler binary"
case "$1" in
--record) test -f "$2/report.json" && touch "$2/assurance.json";;
--check) test -f "$2/assurance.json";;
*) exit 1;;
esac
"#,
        )
        .unwrap();
        invoke("output path", false).unwrap();
        invoke("output path", true).unwrap();
        fs::write(checker, "exit 12").unwrap();
        assert!(invoke("output path", true).is_err());
        let stale = invoke("output path", false).unwrap_err();
        assert!(stale.to_string().contains("new output directory"));
        for (output, body, message) in [
            ("failed", "exit 31", "31"),
            ("missing", "exit 0", "missing"),
            (
                "invalid",
                "mkdir \"$4\"; echo ! > \"$4/report.json\"",
                "invalid",
            ),
            (
                "negative",
                r#"mkdir "$4"; echo '{"passed":false}' > "$4/report.json""#,
                "verification failed",
            ),
        ] {
            fs::write(&script, body).unwrap();
            let error = invoke(output, false).unwrap_err();
            assert!(error.to_string().contains(message), "{error}");
        }
    }
}
