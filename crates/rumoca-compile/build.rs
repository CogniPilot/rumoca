//! Embeds the source of the run-time numerics packages.
//!
//! `numerics/packages.txt` names them. Their source is read from `modelica/`
//! at the repository root, and from the copy beside that list in a package
//! built without the repository: the links in `numerics/` exist so that such a
//! package (the Python source distribution) carries the files.

use std::error::Error;
use std::fmt::Write as _;
use std::path::{Path, PathBuf};
use std::{env, fs};

fn main() -> Result<(), Box<dyn Error>> {
    let manifest_dir = PathBuf::from(env::var("CARGO_MANIFEST_DIR")?);
    let packaged = manifest_dir.join("numerics");
    let repository = manifest_dir.join("../../modelica/Rumoca");
    let list = packaged.join("packages.txt");
    println!("cargo:rerun-if-changed={}", list.display());

    let mut generated =
        String::from("pub(crate) static EMBEDDED_PACKAGES: &[EmbeddedPackage] = &[\n");
    let root_package = packaged.join("package.mo").canonicalize()?;
    println!("cargo:rerun-if-changed={}", root_package.display());
    writeln!(
        generated,
        "    EmbeddedPackage {{ name: \"Rumoca\", files: &[(\"Rumoca/package.mo\", include_str!({root_package:?}))] }},"
    )?;
    for name in fs::read_to_string(&list)?.lines() {
        if name.trim().is_empty() {
            return Err(format!("{}: blank line", list.display()).into());
        }
        let in_repository = repository.join(name);
        let root = if in_repository.is_dir() {
            in_repository
        } else {
            packaged.join(name)
        };
        println!("cargo:rerun-if-changed={}", root.display());
        let mut files = Vec::new();
        modelica_files(&root, &mut files)?;
        writeln!(
            generated,
            "    EmbeddedPackage {{ name: {name:?}, files: &["
        )?;
        for file in files {
            let relative = file.strip_prefix(&root)?.to_str().ok_or("non-UTF-8 path")?;
            let uri = format!("Rumoca/{name}/{}", relative.replace('\\', "/"));
            let path = file.canonicalize()?;
            writeln!(generated, "        ({uri:?}, include_str!({path:?})),")?;
        }
        generated.push_str("    ] },\n");
    }
    generated.push_str("];\n");
    fs::write(
        PathBuf::from(env::var("OUT_DIR")?).join("embedded_packages.rs"),
        generated,
    )?;
    ast_fingerprint(&manifest_dir)?;
    Ok(())
}

/// A digest of the syntax tree's types and the parser that builds it, so a
/// source-root snapshot carrying parsed trees is read only by a compiler that
/// would have built and encoded the same trees (rule 7: refuse, never decode
/// wrong). It covers the sources and manifest of rumoca-ir-ast and
/// rumoca-phase-parse and of every in-workspace crate they depend on, found
/// from their manifests, so a new dependency can't be left out. A package
/// built without the repository keys on its version alone.
fn ast_fingerprint(manifest_dir: &Path) -> Result<(), Box<dyn Error>> {
    let crates = manifest_dir.join("..");
    let mut closure = std::collections::BTreeSet::new();
    let mut pending = vec!["rumoca-ir-ast".to_owned(), "rumoca-phase-parse".to_owned()];
    while let Some(name) = pending.pop() {
        let manifest = crates.join(&name).join("Cargo.toml");
        if !manifest.is_file() || !closure.insert(name) {
            continue;
        }
        pending.extend(workspace_dependencies(&fs::read_to_string(&manifest)?));
    }
    let mut files = Vec::new();
    for name in &closure {
        let manifest = crates.join(name).join("Cargo.toml");
        let source = crates.join(name).join("src");
        println!("cargo:rerun-if-changed={}", manifest.display());
        println!("cargo:rerun-if-changed={}", source.display());
        files.push(manifest);
        rust_files(&source, &mut files)?;
    }
    let fingerprint = if files.is_empty() {
        "packaged".to_owned()
    } else {
        // FNV-1a over each file's path below crates/ and its bytes.
        let mut hash: u64 = 0xcbf2_9ce4_8422_2325;
        for file in &files {
            let relative = file.strip_prefix(&crates).unwrap_or(file);
            for byte in relative.to_string_lossy().bytes().chain(fs::read(file)?) {
                hash = (hash ^ u64::from(byte)).wrapping_mul(0x0100_0000_01b3);
            }
        }
        format!("{hash:016x}")
    };
    // A generated constant, not an environment variable (the repository allows
    // no RUMOCA_* variables).
    let key = format!(
        "rumoca-compile/{}/ast:{fingerprint}",
        env::var("CARGO_PKG_VERSION")?
    );
    fs::write(
        PathBuf::from(env::var("OUT_DIR")?).join("snapshot_tree_key.rs"),
        format!("pub(crate) const SNAPSHOT_TREE_KEY: &str = {key:?};\n"),
    )?;
    Ok(())
}

/// The rumoca crates a manifest's `[dependencies]` table names.
fn workspace_dependencies(manifest: &str) -> Vec<String> {
    let mut in_dependencies = false;
    let mut names = Vec::new();
    for line in manifest.lines().map(str::trim) {
        if line.starts_with('[') {
            in_dependencies = line == "[dependencies]";
        } else if in_dependencies {
            let name = line.split(['=', ' ', '.']).next().unwrap_or_default();
            if name.starts_with("rumoca-") {
                names.push(name.to_owned());
            }
        }
    }
    names
}

/// The `.rs` files under `directory`, in path order.
fn rust_files(directory: &Path, files: &mut Vec<PathBuf>) -> Result<(), Box<dyn Error>> {
    let mut paths = fs::read_dir(directory)?
        .map(|entry| entry.map(|entry| entry.path()))
        .collect::<Result<Vec<_>, _>>()?;
    paths.sort();
    for path in paths {
        if path.is_dir() {
            rust_files(&path, files)?;
        } else if path.extension().is_some_and(|extension| extension == "rs") {
            files.push(path);
        }
    }
    Ok(())
}

/// The `.mo` files under `directory`, in path order.
fn modelica_files(directory: &Path, files: &mut Vec<PathBuf>) -> Result<(), Box<dyn Error>> {
    let entries = fs::read_dir(directory)
        .map_err(|error| format!("read {}: {error}", directory.display()))?;
    let mut paths = entries
        .map(|entry| entry.map(|entry| entry.path()))
        .collect::<Result<Vec<_>, _>>()?;
    paths.sort();
    for path in paths {
        if path.is_dir() {
            modelica_files(&path, files)?;
        } else if path.extension().is_some_and(|extension| extension == "mo") {
            files.push(path);
        }
    }
    Ok(())
}
