use std::io::Write;
use std::process::{Command, Output, Stdio};
use std::time::Duration;

use anyhow::{Context, Result, bail};
use tempfile::tempfile;
use wait_timeout::ChildExt;

/// Use files for benchmark pipes so a verbose child cannot block timing or shutdown.
pub fn run(command: &mut Command, input: &[u8], timeout: Duration) -> Result<Output> {
    use std::io::{Read, Seek};

    let mut stdin = tempfile()?;
    stdin.write_all(input)?;
    stdin.rewind()?;
    let mut stdout = tempfile()?;
    let mut stderr = tempfile()?;
    let invocation = format!("{command:?}");
    let mut child = command
        .stdin(Stdio::from(stdin))
        .stdout(Stdio::from(stdout.try_clone()?))
        .stderr(Stdio::from(stderr.try_clone()?))
        .spawn()
        .with_context(|| format!("start {invocation}"))?;
    let Some(status) = child.wait_timeout(timeout)? else {
        let _ = child.kill();
        child.wait()?;
        bail!("{invocation} exceeded {timeout:?}");
    };
    stdout.rewind()?;
    stderr.rewind()?;
    let mut output = Output {
        status,
        stdout: Vec::new(),
        stderr: Vec::new(),
    };
    stdout.read_to_end(&mut output.stdout)?;
    stderr.read_to_end(&mut output.stderr)?;
    if !status.success() {
        bail!(
            "{invocation} exited {status}\n{}\n{}",
            String::from_utf8_lossy(&output.stdout),
            String::from_utf8_lossy(&output.stderr)
        );
    }
    Ok(output)
}
