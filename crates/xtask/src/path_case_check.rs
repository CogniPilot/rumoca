//! Tracked paths must stay distinct on a case-insensitive file system.
//!
//! macOS and Windows checkouts fold case, so two tracked paths that differ only
//! in case become one file there, and one of them is lost (#1062).

use anyhow::{Context, Result, bail, ensure};
use std::collections::BTreeMap;
use std::path::Path;
use std::process::Command;

pub(crate) fn run(root: &Path) -> Result<()> {
    let output = Command::new("git")
        .args(["ls-files", "-z"])
        .current_dir(root)
        .output()
        .context("failed to list tracked files")?;
    ensure!(
        output.status.success(),
        "git ls-files failed: {}",
        String::from_utf8_lossy(&output.stderr)
    );
    let paths = String::from_utf8(output.stdout).context("a tracked path is not UTF-8")?;
    let collisions = case_collisions(paths.split('\0').filter(|path| !path.is_empty()));
    if collisions.is_empty() {
        return Ok(());
    }
    let groups = collisions
        .iter()
        .map(|group| format!("  {}", group.join(" vs ")))
        .collect::<Vec<_>>()
        .join("\n");
    bail!(
        "tracked paths differ only in case, so a case-insensitive checkout (macOS, Windows) \
         keeps one of each group; rename one:\n{groups}"
    )
}

/// Every group of two or more paths that are equal when case is ignored, each
/// group sorted, in order of the folded path. A directory clash shows up
/// through every file below it.
fn case_collisions<'a>(paths: impl IntoIterator<Item = &'a str>) -> Vec<Vec<&'a str>> {
    let mut by_folded: BTreeMap<String, Vec<&'a str>> = BTreeMap::new();
    for path in paths {
        by_folded.entry(path.to_lowercase()).or_default().push(path);
    }
    by_folded
        .into_values()
        .filter(|group| group.len() > 1)
        .map(|mut group| {
            group.sort_unstable();
            group
        })
        .collect()
}

#[cfg(test)]
mod tests {
    use super::case_collisions;

    #[test]
    fn paths_differing_only_in_case_are_reported_together() {
        let paths = [
            "modelica/Dubins/Candidate.mo",
            "modelica/Dubins/candidate.mo",
            "modelica/Dubins/plan.mo",
            "docs/README.md",
        ];
        assert_eq!(
            case_collisions(paths),
            vec![vec![
                "modelica/Dubins/Candidate.mo",
                "modelica/Dubins/candidate.mo"
            ]]
        );
    }

    #[test]
    fn directories_differing_only_in_case_are_reported() {
        let paths = ["src/Body/a.mo", "src/body/a.mo", "src/body/b.mo"];
        assert_eq!(
            case_collisions(paths),
            vec![vec!["src/Body/a.mo", "src/body/a.mo"]]
        );
    }

    #[test]
    fn distinct_paths_pass() {
        assert!(case_collisions(["a/vectorField.mo", "a/StateDerivative.mo"]).is_empty());
    }
}
