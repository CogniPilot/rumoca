//! SPEC_0021 allows existing ceilings to shrink. The workspace source tests
//! check today's counts, while review compares the two committed policies.

use super::ReviewFinding;
use anyhow::{Context, Result, ensure};
use std::collections::BTreeMap;
use std::path::Path;
use std::process::Command;

const LEDGER: &str = "crates/rumoca/tests/fixtures/file_size_ceilings.tsv";
type Ceilings = BTreeMap<String, usize>;

pub(super) struct Budget {
    previous: Ceilings,
    proposed: Ceilings,
}

impl Budget {
    pub(super) fn for_review(root: &Path, base: &str, head: &str) -> Result<Self> {
        // Use the same comparison point as git diff base...head, even when
        // main has advanced since the branch was cut.
        let ancestor = git(root, &["merge-base", base, head])?;
        Ok(Self {
            previous: read_revision(root, ancestor.trim())?,
            proposed: read_revision(root, head)?,
        })
    }

    pub(super) fn ceiling(&self, path: &str) -> Option<usize> {
        let previous = self.previous.get(path)?;
        let proposed = self.proposed.get(path)?;
        (proposed <= previous).then_some(*proposed)
    }

    pub(super) fn changes(&self) -> Vec<ReviewFinding> {
        let mut findings = Vec::new();
        for (path, proposed) in &self.proposed {
            let issue = match self.previous.get(path) {
                Some(old) if old >= proposed => continue,
                Some(old) => format!("ceiling raised from {old} to {proposed}"),
                None => format!("new ceiling of {proposed} lines"),
            };
            findings.push(ReviewFinding {
                severity: "high",
                rule: "file-size-ceiling-growth",
                path: path.clone(),
                line: 1,
                excerpt: format!("{LEDGER}: {issue}"),
            });
        }
        findings
    }
}

fn git(root: &Path, args: &[&str]) -> Result<String> {
    let output = Command::new("git")
        .current_dir(root)
        .args(args)
        .output()
        .context("read file-size policy from Git")?;
    ensure!(
        output.status.success(),
        "git {args:?}: {}",
        String::from_utf8_lossy(&output.stderr)
    );
    Ok(String::from_utf8(output.stdout)?)
}

fn read_revision(root: &Path, revision: &str) -> Result<Ceilings> {
    // History before the ledger has no inherited allowances. A Git failure
    // must remain distinguishable from an absent file.
    if git(root, &["ls-tree", "--name-only", revision, "--", LEDGER])?.is_empty() {
        return Ok(Ceilings::new());
    }
    let source = git(root, &["show", &format!("{revision}:{LEDGER}")])?;
    parse(&source).with_context(|| format!("invalid {revision}:{LEDGER}"))
}

fn parse(source: &str) -> Result<Ceilings> {
    let mut rows = Ceilings::new();
    for line in source
        .lines()
        .filter(|s| !s.trim().is_empty() && !s.starts_with('#'))
    {
        let (limit, path) = line.split_once('\t').context("expected lines<TAB>path")?;
        let limit = limit
            .parse()
            .with_context(|| format!("invalid ceiling for {path}"))?;
        ensure!(
            !path.is_empty() && !path.contains('\t'),
            "invalid path in {line:?}"
        );
        ensure!(
            rows.insert(path.into(), limit).is_none(),
            "duplicate ceiling for {path}"
        );
    }
    Ok(rows)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn ratchet_checks_the_ledger_even_when_no_rust_file_changed() {
        let budget = Budget {
            previous: parse("2300\ta\n2400\tb\n2100\tc\n2600\td\n").unwrap(),
            proposed: parse("# lines\n2300\ta\n2350\tb\n2200\tc\n3000\te\n").unwrap(),
        };
        assert_eq!(budget.ceiling("a"), Some(2300));
        assert_eq!(budget.ceiling("b"), Some(2350));
        for path in ["c", "d", "e"] {
            assert_eq!(budget.ceiling(path), None);
        }
        let changes = budget.changes();
        assert_eq!(
            changes.iter().map(|f| f.path.as_str()).collect::<Vec<_>>(),
            ["c", "e"]
        );
        assert_eq!(super::super::forbidden_finding_count(&changes), 2);
    }

    #[test]
    fn malformed_or_duplicate_ceilings_are_not_ambiguous() {
        for text in [
            "2200 x",
            "x\tfile",
            "2100\t",
            "2100\tx\ty",
            "2100\tx\n2400\tx",
        ] {
            assert!(parse(text).is_err(), "{text}");
        }
    }
}
