//! The layering rules of `docs/modelica/CONTRIBUTING.md`: what `modelica/` holds, and
//! which package may name which. Class references are read from code only:
//! comments and string literals (documentation, `modelica://` links) are
//! blanked first.

use std::fs;
use std::path::{Path, PathBuf};

fn modelica_root() -> PathBuf {
    Path::new(env!("CARGO_MANIFEST_DIR"))
        .parent()
        .and_then(Path::parent)
        .expect("workspace root")
        .join("modelica/Rumoca")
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

/// The packages of the numerics set: the run-time numerical methods. The
/// compiler embeds the packages of this list.
const NUMERICS: &str = include_str!("../../../rumoca-compile/numerics/packages.txt");

fn is_numerics(package: &str) -> bool {
    NUMERICS.lines().any(|name| name == package)
}

/// The packages of `modelica/`, from the directory: one per subdirectory.
fn packages() -> Vec<String> {
    let mut names = fs::read_dir(modelica_root())
        .expect("modelica/ exists")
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

/// The first identifier of a qualified name, when it has more than one.
fn qualifier(name: &str) -> Option<&str> {
    let name = name.strip_prefix("Rumoca.").unwrap_or(name);
    name.find('.').map(|end| &name[..end])
}

/// Each package of `modelica/` that `code` names as `P...`.
fn packages_named(code: &str) -> Vec<String> {
    let packages = packages();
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
        if code[..start].ends_with('.') {
            continue;
        }
        if let Some(package) = qualifier(&code[start..end])
            && packages.iter().any(|name| name == package)
        {
            named.push(package.to_string());
        }
    }
    named
}

/// The packages, other than itself, that the code of `package` names, sorted.
fn foreign_packages(package: &str) -> Vec<String> {
    let mut files = Vec::new();
    modelica_files(&modelica_root().join(package), &mut files);
    let mut named = files
        .iter()
        .flat_map(|path| {
            packages_named(&code_only(
                &fs::read_to_string(path).expect("readable source"),
            ))
        })
        .filter(|named| named != package)
        .collect::<Vec<_>>();
    named.sort();
    named.dedup();
    named
}

/// The description string of `package`, from its `package.mo`.
fn description(package: &str) -> String {
    let path = modelica_root().join(package).join("package.mo");
    let source = fs::read_to_string(&path).expect("a package.mo");
    let declaration = format!("package {package}");
    let after = source
        .find(&declaration)
        .map(|at| source[at + declaration.len()..].trim_start())
        .expect("package.mo declares its package");
    assert!(
        after.starts_with('"'),
        "{package} has no description string"
    );
    after[1..string_end(after.as_bytes(), 0) - 1].to_string()
}

#[test]
fn modelica_holds_only_packages_and_their_notices() {
    let library = modelica_root();
    let roots: Vec<_> = fs::read_dir(library.parent().unwrap())
        .unwrap()
        .map(|entry| entry.unwrap().file_name())
        .collect();
    assert_eq!(roots, ["Rumoca"]);
    let order = fs::read_to_string(library.join("package.order")).unwrap();
    let mut children: Vec<_> = order.lines().collect();
    children.sort_unstable();
    assert_eq!(children, packages());
    let mut files = fs::read_dir(modelica_root())
        .expect("modelica/ exists")
        .map(|entry| entry.expect("directory entry").path())
        .filter(|path| path.is_file())
        .map(|path| {
            path.file_name()
                .expect("named")
                .to_string_lossy()
                .into_owned()
        })
        .collect::<Vec<_>>();
    files.sort();
    assert_eq!(
        files,
        [
            "LICENSE",
            "NOTICE",
            "README.md",
            "package.mo",
            "package.order"
        ],
        "modelica/ holds packages only (docs/modelica/CONTRIBUTING.md)"
    );
    for package in packages() {
        assert!(
            modelica_root().join(&package).join("package.mo").is_file(),
            "modelica/{package} is not a Modelica package"
        );
    }
}

/// The README has one row per package, in its words, and no other.
#[test]
fn the_readme_describes_every_package() {
    let readme = fs::read_to_string(modelica_root().join("README.md")).expect("a README");
    let mut rows = readme
        .lines()
        .filter(|line| line.starts_with("| `"))
        .map(str::to_string)
        .collect::<Vec<_>>();
    rows.sort();
    let mut expected = packages()
        .iter()
        .map(|package| format!("| `{package}` | {} |", description(package)))
        .collect::<Vec<_>>();
    expected.sort();
    assert_eq!(rows, expected, "modelica/README.md");
}

#[test]
fn the_numerics_set_names_nothing_outside_itself() {
    for package in NUMERICS.lines() {
        let foreign = foreign_packages(package)
            .into_iter()
            .filter(|named| !is_numerics(named))
            .collect::<Vec<_>>();
        assert!(foreign.is_empty(), "{package} names {foreign:?}");
    }
}

#[test]
fn the_geometry_packages_name_only_numerics_and_themselves() {
    for package in ["Geodesy", "LieGroups"] {
        let foreign = foreign_packages(package)
            .into_iter()
            .filter(|named| !is_numerics(named))
            .collect::<Vec<_>>();
        assert!(foreign.is_empty(), "{package} names {foreign:?}");
    }
}

#[test]
fn library_code_never_names_the_tests() {
    let offenders = packages()
        .into_iter()
        .filter(|package| package != "Tests")
        .filter(|package| {
            foreign_packages(package)
                .iter()
                .any(|named| named == "Tests")
        })
        .collect::<Vec<_>>();
    assert!(offenders.is_empty(), "{offenders:?} name Tests");
}

#[test]
fn code_only_blanks_comments_and_strings() {
    let code = code_only("a // Tests.x\n\"Tests.x\" /* Tests.X */ Other.Y.z");
    assert_eq!(packages_named(&code), Vec::<String>::new());
    let code = code_only("Estimation.f(x) + Vision.g(y) + a.Tests.z + Vision");
    assert_eq!(packages_named(&code), ["Estimation", "Vision"]);
}

/// The imports between packages form no cycle.
/// Tests may name every package; no package names Tests (checked above).
#[test]
fn package_imports_form_no_cycle() {
    let edges = packages()
        .into_iter()
        .filter(|package| package != "Tests")
        .map(|package| {
            let named = foreign_packages(&package);
            (package, named)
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
        assert!(cycle.is_none(), "package imports form a cycle: {cycle:?}");
    }
}
