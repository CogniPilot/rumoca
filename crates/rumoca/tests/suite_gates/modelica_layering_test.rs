//! The layering rules of `docs/modelica/CONTRIBUTING.md`: what `modelica/` holds, and
//! which library may name which. Class references are read from code only:
//! comments and string literals (documentation, `modelica://` links) are
//! blanked first.

use std::fs;
use std::path::{Path, PathBuf};

fn modelica_root() -> PathBuf {
    Path::new(env!("CARGO_MANIFEST_DIR"))
        .parent()
        .and_then(Path::parent)
        .expect("workspace root")
        .join("modelica")
}

fn modelica_files(dir: &Path, out: &mut Vec<PathBuf>) {
    for entry in fs::read_dir(dir).expect("readable modelica directory") {
        let path = entry.expect("directory entry").path();
        if path.is_dir() {
            modelica_files(&path, out);
        } else if path.extension().is_some_and(|ext| ext == "mo") {
            out.push(path);
        }
    }
}

/// `text` with every character but a newline replaced by a space.
fn blanked(text: &str) -> String {
    text.chars()
        .map(|c| if c == '\n' { '\n' } else { ' ' })
        .collect()
}

/// The byte just past the string literal that opens at `start`.
fn string_end(bytes: &[u8], start: usize) -> usize {
    let mut at = start + 1;
    while at < bytes.len() && bytes[at] != b'"' {
        at += if bytes[at] == b'\\' { 2 } else { 1 };
    }
    (at + 1).min(bytes.len())
}

/// The source with comments and string literals replaced by spaces, so that
/// only code is searched.
fn code_only(source: &str) -> String {
    let bytes = source.as_bytes();
    let mut out = String::with_capacity(source.len());
    let mut i = 0;
    while i < bytes.len() {
        let rest = &source[i..];
        let end = if rest.starts_with("//") {
            rest.find('\n').map_or(source.len(), |n| i + n)
        } else if rest.starts_with("/*") {
            rest.find("*/").map_or(source.len(), |n| i + n + 2)
        } else if bytes[i] == b'"' {
            string_end(bytes, i)
        } else {
            let c = rest.chars().next().expect("non-empty rest");
            out.push(c);
            i += c.len_utf8();
            continue;
        };
        out.push_str(&blanked(&source[i..end]));
        i = end;
    }
    out
}

/// The Robotics packages, from the directory: one per subdirectory.
fn robotics_packages() -> Vec<String> {
    let mut names = fs::read_dir(modelica_root().join("Robotics"))
        .expect("modelica/Robotics exists")
        .map(|entry| entry.expect("directory entry").path())
        .filter(|path| path.is_dir())
        .map(|path| {
            path.file_name()
                .expect("named")
                .to_string_lossy()
                .into_owned()
        })
        .collect::<Vec<_>>();
    names.sort();
    names
}

/// The identifiers of a qualified name, in order.
fn identifiers(name: &str) -> Vec<&str> {
    let mut out = Vec::new();
    let mut start = 0;
    for (at, c) in name.char_indices() {
        if c == '.' {
            out.push(&name[start..at]);
            start = at + 1;
        }
    }
    out.push(&name[start..]);
    out
}

/// Each Robotics package `code` names, written `Robotics.P...` or, as normal
/// lookup inside Robotics allows, `P...` alone.
fn robotics_packages_named(code: &str) -> Vec<String> {
    let packages = robotics_packages();
    let mut named = Vec::new();
    let mut words = code.char_indices().peekable();
    while let Some((start, c)) = words.next() {
        if !(c.is_alphabetic() || c == '_') {
            continue;
        }
        let mut end = start + c.len_utf8();
        while let Some(&(at, next)) = words.peek() {
            if !(next.is_alphanumeric() || next == '_' || next == '.') {
                break;
            }
            end = at + next.len_utf8();
            words.next();
        }
        let parts = identifiers(&code[start..end]);
        if code[..start].ends_with('.') || parts.len() < 2 {
            continue;
        }
        let package = if parts[0] == "Robotics" {
            parts[1]
        } else {
            parts[0]
        };
        if packages.iter().any(|name| name == package) {
            named.push(package.to_string());
        }
    }
    named
}

fn relative(path: &Path) -> String {
    path.strip_prefix(modelica_root())
        .expect("under modelica/")
        .to_string_lossy()
        .replace('\\', "/")
}

#[test]
fn modelica_holds_only_its_two_libraries() {
    let mut entries = fs::read_dir(modelica_root())
        .expect("modelica/ exists")
        .map(|entry| {
            entry
                .expect("directory entry")
                .file_name()
                .to_string_lossy()
                .into_owned()
        })
        .collect::<Vec<_>>();
    entries.sort();
    assert_eq!(
        entries,
        ["LICENSE", "NOTICE", "Numerics", "README.md", "Robotics"],
        "modelica/ holds libraries only (docs/modelica/CONTRIBUTING.md)"
    );
}

#[test]
fn numerics_names_nothing_outside_itself() {
    let mut files = Vec::new();
    modelica_files(&modelica_root().join("Numerics"), &mut files);
    let offenders = files
        .iter()
        .filter(|path| {
            let code = code_only(&fs::read_to_string(path).expect("readable source"));
            !robotics_packages_named(&code).is_empty()
        })
        .map(|path| relative(path))
        .collect::<Vec<_>>();
    assert!(
        offenders.is_empty(),
        "Numerics names Robotics in {offenders:?}"
    );
}

#[test]
fn robotics_geometry_names_only_numerics_and_itself() {
    for package in ["Geodesy", "LieGroups"] {
        let mut files = Vec::new();
        modelica_files(&modelica_root().join("Robotics").join(package), &mut files);
        for path in &files {
            let code = code_only(&fs::read_to_string(path).expect("readable source"));
            let foreign = robotics_packages_named(&code)
                .into_iter()
                .filter(|named| named != package)
                .collect::<Vec<_>>();
            assert!(
                foreign.is_empty(),
                "{} names {foreign:?}; the geometry layer may name only Numerics and itself",
                relative(path)
            );
        }
    }
}

#[test]
fn library_code_never_names_the_tests() {
    let mut files = Vec::new();
    modelica_files(&modelica_root().join("Robotics"), &mut files);
    let offenders = files
        .iter()
        .filter(|path| !relative(path).starts_with("Robotics/Tests/"))
        .filter(|path| {
            let code = code_only(&fs::read_to_string(path).expect("readable source"));
            robotics_packages_named(&code)
                .iter()
                .any(|named| named == "Tests")
        })
        .map(|path| relative(path))
        .collect::<Vec<_>>();
    assert!(
        offenders.is_empty(),
        "library code names Robotics.Tests in {offenders:?}"
    );
}

#[test]
fn code_only_blanks_comments_and_strings() {
    let code = code_only("a // Robotics.Tests\n\"Robotics.Tests\" /* Robotics.X */ Robotics.Y.z");
    assert_eq!(robotics_packages_named(&code), Vec::<String>::new());
    let code = code_only("Estimation.f(x) + Robotics.Vision.g(y) + a.Tests.z");
    assert_eq!(robotics_packages_named(&code), ["Estimation", "Vision"]);
}

/// The imports between Robotics packages form no cycle.
/// Tests may name every package; no package names Tests (checked above).
#[test]
fn robotics_imports_form_no_cycle() {
    let packages = robotics_packages();
    let edges = packages
        .iter()
        .filter(|package| package.as_str() != "Tests")
        .map(|package| {
            let mut files = Vec::new();
            modelica_files(&modelica_root().join("Robotics").join(package), &mut files);
            let mut named = files
                .iter()
                .flat_map(|path| {
                    robotics_packages_named(&code_only(
                        &fs::read_to_string(path).expect("readable source"),
                    ))
                })
                .filter(|named| named != package && named != "Tests")
                .collect::<Vec<_>>();
            named.sort();
            named.dedup();
            (package.clone(), named)
        })
        .collect::<std::collections::BTreeMap<_, _>>();

    // Depth-first search; a package met again while still on the path closes a cycle.
    fn visit(
        package: &str,
        edges: &std::collections::BTreeMap<String, Vec<String>>,
        path: &mut Vec<String>,
        done: &mut std::collections::BTreeSet<String>,
    ) -> Option<Vec<String>> {
        if let Some(at) = path.iter().position(|seen| seen == package) {
            let mut cycle = path[at..].to_vec();
            cycle.push(package.to_string());
            return Some(cycle);
        }
        if done.contains(package) {
            return None;
        }
        path.push(package.to_string());
        for next in edges.get(package).into_iter().flatten() {
            if let Some(cycle) = visit(next, edges, path, done) {
                return Some(cycle);
            }
        }
        path.pop();
        done.insert(package.to_string());
        None
    }

    let mut done = std::collections::BTreeSet::new();
    for package in edges.keys() {
        let cycle = visit(package, &edges, &mut Vec::new(), &mut done);
        assert!(cycle.is_none(), "Robotics imports form a cycle: {cycle:?}");
    }
}
