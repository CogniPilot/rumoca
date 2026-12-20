//! Every test file is compiled by a test target.
//!
//! A crate with `autotests = false` builds only the `[[test]]` targets its
//! manifest declares, so a `.rs` file under its `tests/` that no target's
//! module tree reaches compiles to nothing and its tests silently never run.
//! This walks each declared target's `mod name;` tree, as rustc resolves it
//! (`#[path]` is banned by `repository_hygiene`), and rejects any file under
//! `tests/` that it does not reach. Files inside a nested Cargo package (a
//! fixture project with its own `Cargo.toml`) belong to that package and are
//! left out.

use super::*;
use std::path::PathBuf;

/// The root file of each `[[test]]` target a manifest declares, if the crate
/// opts out of test auto-discovery; `None` for a crate that does not.
fn declared_test_roots(crate_dir: &Path) -> Option<Vec<PathBuf>> {
    let manifest = fs::read_to_string(crate_dir.join("Cargo.toml")).expect("read Cargo.toml");
    let table = toml::from_str::<toml::Table>(&manifest).expect("Cargo.toml parses as TOML");
    let autotests = table
        .get("package")
        .and_then(|package| package.get("autotests"))
        .and_then(toml::Value::as_bool);
    if autotests != Some(false) {
        return None;
    }
    let targets = table.get("test").and_then(toml::Value::as_array);
    let roots = targets
        .into_iter()
        .flatten()
        .map(|target| {
            let path = target.get("path").and_then(toml::Value::as_str);
            let name = target.get("name").and_then(toml::Value::as_str);
            match (path, name) {
                (Some(path), _) => crate_dir.join(path),
                (None, Some(name)) => crate_dir.join("tests").join(format!("{name}.rs")),
                (None, None) => panic!("{}: a [[test]] without name or path", crate_dir.display()),
            }
        })
        .collect();
    Some(roots)
}

/// The modules a source file declares out of line: `mod name;`, with any
/// visibility or attributes before it on the line.
fn declared_modules(source: &str) -> Vec<&str> {
    source
        .lines()
        .filter_map(|line| {
            let mut rest = line.trim();
            while let Some(attribute) = rest.strip_prefix("#[") {
                rest = attribute.split_once(']')?.1.trim_start();
            }
            if let Some(visible) = rest.strip_prefix("pub") {
                rest = match visible.trim_start().strip_prefix('(') {
                    Some(scope) => scope.split_once(')')?.1,
                    None => visible,
                }
                .trim_start();
            }
            let name = rest.strip_prefix("mod ")?.trim().strip_suffix(';')?.trim();
            name.chars()
                .all(|c| c.is_ascii_alphanumeric() || c == '_')
                .then_some(name)
        })
        .collect()
}

/// Every file the module trees rooted at `roots` reach. A root or `mod.rs`
/// declares its children beside it; any other file declares them in the
/// directory named after it.
fn reachable_files(roots: &[PathBuf]) -> BTreeSet<PathBuf> {
    let mut reached = BTreeSet::new();
    let mut pending: Vec<(PathBuf, bool)> = roots.iter().map(|root| (root.clone(), true)).collect();
    while let Some((file, is_root)) = pending.pop() {
        let Ok(source) = fs::read_to_string(&file) else {
            continue;
        };
        if !reached.insert(file.clone()) {
            continue;
        }
        let parent = file.parent().expect("a source file has a directory");
        let children = if is_root || file.file_name().is_some_and(|name| name == "mod.rs") {
            parent.to_path_buf()
        } else {
            parent.join(file.file_stem().expect("a source file has a stem"))
        };
        for module in declared_modules(&source) {
            let flat = children.join(format!("{module}.rs"));
            let nested = children.join(module).join("mod.rs");
            pending.extend([flat, nested].into_iter().map(|path| (path, false)));
        }
    }
    reached
}

/// The `.rs` files under `dir`, skipping nested Cargo packages.
fn test_sources(dir: &Path, found: &mut Vec<PathBuf>) {
    if dir.join("Cargo.toml").is_file() {
        return;
    }
    let Ok(entries) = fs::read_dir(dir) else {
        return;
    };
    for entry in entries {
        let path = entry.expect("read a tests/ entry").path();
        if path.is_dir() {
            test_sources(&path, found);
        } else if path.extension().is_some_and(|extension| extension == "rs") {
            found.push(path);
        }
    }
}

#[test]
fn test_every_test_file_is_compiled_by_a_declared_test_target() {
    let mut unreached = Vec::new();
    let mut crates = 0;
    for entry in fs::read_dir(workspace_root().join("crates")).expect("read crates/") {
        let crate_dir = entry.expect("read a crates/ entry").path();
        if !crate_dir.join("Cargo.toml").is_file() {
            continue;
        }
        let Some(roots) = declared_test_roots(&crate_dir) else {
            continue;
        };
        crates += 1;
        let reached = reachable_files(&roots);
        let mut sources = Vec::new();
        test_sources(&crate_dir.join("tests"), &mut sources);
        unreached.extend(sources.into_iter().filter(|file| !reached.contains(file)));
    }
    assert!(crates > 0, "no crate opts out of test auto-discovery");
    unreached.sort();
    assert!(
        unreached.is_empty(),
        "these test files are reached by no declared [[test]] target, so their tests never run; \
         declare each as a module of a target, or remove it:\n{}",
        unreached
            .iter()
            .map(|file| {
                let shown = file.strip_prefix(workspace_root()).unwrap_or(file);
                format!("  {}", shown.display())
            })
            .collect::<Vec<_>>()
            .join("\n")
    );
}

#[test]
fn test_module_declarations_are_read_as_rustc_resolves_them() {
    let source = "mod a;\npub mod b;\npub(crate) mod c;\n#[cfg(test)] mod d;\n\
                  mod inline {\n// mod commented;\nlet module = 1; mod e { }\n";
    assert_eq!(declared_modules(source), ["a", "b", "c", "d"]);
}
