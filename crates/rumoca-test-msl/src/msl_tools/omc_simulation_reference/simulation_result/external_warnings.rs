//! Some OMC versions report both error and warning assertions as LOG_ASSERT
//! info records. In an installed survey, require the source at the reported
//! location to prove the warning level. Never infer it from the message.

use rumoca_compile::parsing::{ast, parse_source_to_ast};
use std::collections::BTreeMap;
use std::path::Path;

pub(super) struct SourceWarnings<'a> {
    root: Option<&'a Path>,
    checked: BTreeMap<String, bool>,
}

impl<'a> SourceWarnings<'a> {
    pub(super) fn new(root: Option<&'a Path>) -> Self {
        Self {
            root,
            checked: BTreeMap::new(),
        }
    }

    pub(super) fn proves_warning(&mut self, entry: &[&str]) -> bool {
        let (Some(root), Some(location)) = (self.root, assertion_location(entry)) else {
            return false;
        };
        *self.checked.entry(location.to_owned()).or_insert_with(|| {
            source_statement(root, location).is_some_and(|statement| warning_level(&statement))
        })
    }
}

fn continuation(line: &str) -> Option<&str> {
    let mut fields = line.splitn(5, '|').map(str::trim);
    (0..4)
        .all(|_| fields.next() == Some(""))
        .then(|| fields.next())
        .flatten()
}

fn assertion_location<'a>(entry: &[&'a str]) -> Option<&'a str> {
    let [header, violation, message] = entry else {
        return None;
    };
    let mut fields = header.splitn(3, '|').map(str::trim);
    if fields.next() != Some("LOG_ASSERT") || fields.next() != Some("info") {
        return None;
    }
    let stamp = continuation(violation)?
        .strip_prefix("The following assertion has been violated at time ")?
        .parse::<f64>()
        .ok()?;
    let (condition, text) = continuation(message)?.split_once(" --> ")?;
    if !stamp.is_finite()
        || condition.is_empty()
        || !text.starts_with('"')
        || !text.ends_with('"')
        || text.contains("-->")
    {
        return None;
    }
    fields.next()?.strip_prefix('[')?.strip_suffix(']')
}

fn source_statement(root: &Path, location: &str) -> Option<String> {
    let (span, "readonly" | "writable") = location.rsplit_once(':')? else {
        return None;
    };
    let (start, end) = span.rsplit_once('-')?;
    let (path_line, column) = start.rsplit_once(':')?;
    let (file, line) = path_line.rsplit_once(':')?;
    let path = Path::new(file);
    if !path.is_absolute() || !path.starts_with(root) || path.extension()? != "mo" {
        return None;
    }
    let path = path.canonicalize().ok()?;
    if !path.starts_with(root) || !path.is_file() || path.extension()? != "mo" {
        return None;
    }
    let source = std::fs::read_to_string(path).ok()?;
    let (last, stop) = end.split_once(':')?;
    let start = offset(&source, line, column.parse::<usize>().ok()?.checked_sub(1)?)?;
    let stop = offset(&source, last, stop.parse().ok()?)?;
    let statement = source.get(start..stop)?;
    (statement.starts_with("assert") && statement.ends_with(';')).then(|| statement.to_owned())
}

fn offset(source: &str, line: &str, column: usize) -> Option<usize> {
    let mut offset = 0;
    let mut lines = source.split_inclusive('\n');
    for _ in 1..=line.parse::<usize>().ok()?.checked_sub(1)? {
        offset += lines.next()?.len();
    }
    let line = lines.next()?.trim_end_matches(['\r', '\n']);
    line.get(..column)?;
    Some(offset + column)
}

fn warning_level(statement: &str) -> bool {
    let source = format!("model Site equation {statement} end Site;");
    let Ok(parsed) = parse_source_to_ast(&source, "<assertion>") else {
        return false;
    };
    let Some(site) = parsed.classes.get("Site") else {
        return false;
    };
    let [ast::Equation::FunctionCall { comp, args, span }] = site.equations.as_slice() else {
        return false;
    };
    let [_, _, ast::Expression::ComponentReference(level)] = args.as_slice() else {
        return false;
    };
    if source.get(span.start.0..span.end.0) != statement.strip_suffix(';')
        || !matches!(&comp.parts[..], [ident] if ident.ident.text.as_ref() == "assert" && ident.subs.is_none())
    {
        return false;
    };
    matches!(&level.parts[..], [name, literal]
        if name.ident.text.as_ref() == "AssertionLevel"
        && literal.ident.text.as_ref() == "warning"
        && name.subs.is_none()
        && literal.subs.is_none())
}

#[cfg(test)]
mod tests {
    use super::super::simulation_assertion_failures;
    use super::*;

    fn evidence(path: &Path, statement: &str) -> String {
        std::fs::write(
            path,
            format!("model Example\nequation\n  {statement}\nend Example;\n"),
        )
        .unwrap();
        format!(
            "LOG_SUCCESS | info | The initialization finished successfully without homotopy method.\n\
                 LOG_ASSERT | info | [{}:3:3-3:{}:readonly]\n\
                 |                 | |       | The following assertion has been violated at time 954.545457\n\
                 |                 | |       | ((signal.y)) --> \"Warning: supply too low.\"\n\
                 LOG_SUCCESS | info | The simulation finished successfully.\n",
            path.display(),
            statement.len() + 2
        )
    }

    #[test]
    fn only_finished_external_runs_with_an_explicit_warning_are_admitted() {
        let folder = tempfile::tempdir().unwrap();
        let root = folder.path().canonicalize().unwrap();
        let path = root.join("A 1.0.mo");
        let text = evidence(&path, "assert(u, message, AssertionLevel.warning);");
        let failures = |log: &str| simulation_assertion_failures("", log, Some(&root));
        assert!(failures(&text).is_empty());
        assert!(!simulation_assertion_failures("", &text, None).is_empty());
        assert!(!simulation_assertion_failures("", &text, Some(&root.join("B"))).is_empty());
        assert!(!failures(&text.replace("3:3-", "3:4-")).is_empty());
        assert!(!failures(&text.replace("finished successfully", "failed")).is_empty());
        assert!(!failures(&text.replace("ASSERT | info", "ASSERT | error")).is_empty());
        assert!(!failures(&text.replace("954.545457", "NaN")).is_empty());
        assert!(
            !failures(&text.replace(
                "((signal.y))",
                "((signal.y)) --> \"another\"\n| | | | ((signal.y))"
            ))
            .is_empty()
        );
        for statement in [
            "assert(u, message, AssertionLevel.error);",
            "assert(u, \"AssertionLevel.warning\");",
            "assert(u, message, level);",
            "assert(u, message, Other.warning);",
        ] {
            let text = evidence(&path, statement);
            assert!(!failures(&text).is_empty(), "{statement}");
        }
    }
}
