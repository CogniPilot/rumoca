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
    let mut embedded_files = vec![list.clone(), root_package];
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
            embedded_files.push(path.clone());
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
    compiler_fingerprint(&manifest_dir, embedded_files)?;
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
    let fingerprint = closure_fingerprint(manifest_dir, &["rumoca-ir-ast", "rumoca-phase-parse"])?;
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

/// A digest of the compiler this build makes: the sources and manifest of
/// rumoca-compile and of every in-workspace crate it depends on, plus the
/// lockfile. The parsed-artifact and semantic-summary caches key on it, so an
/// entry is read only by a binary built from the same sources. It is fixed when
/// the binary is built: a binary run after the tree has moved on keys on the
/// sources it was built from, not on the files now on disk (#995). Crates
/// outside the closure can't change what rumoca-compile writes to the cache,
/// and editing one doesn't rebuild it.
fn compiler_fingerprint(
    manifest_dir: &Path,
    embedded_files: Vec<PathBuf>,
) -> Result<(), Box<dyn Error>> {
    let mut fingerprint = closure_fingerprint(manifest_dir, &["rumoca-compile"])?;
    let lockfile = manifest_dir.join("../../Cargo.lock");
    if fingerprint != "packaged" && lockfile.is_file() {
        println!("cargo:rerun-if-changed={}", lockfile.display());
        let mut hash = u64::from_str_radix(&fingerprint, 16)?;
        for path in std::iter::once(lockfile).chain(embedded_files) {
            for byte in fs::read(path)? {
                hash = (hash ^ u64::from(byte)).wrapping_mul(0x0100_0000_01b3);
            }
        }
        fingerprint = format!("{hash:016x}");
    }
    fs::write(
        PathBuf::from(env::var("OUT_DIR")?).join("compiler_build_key.rs"),
        format!("pub(crate) const COMPILER_BUILD_FINGERPRINT: &str = {fingerprint:?};\n"),
    )?;
    Ok(())
}

/// FNV-1a over `roots` and every in-workspace crate they depend on (found
/// from their manifests, so a new dependency can't be left out): each crate's
/// manifest, its root-level `.rs` files (build script and its modules), and
/// every file under `src/` whatever its extension (a parser grammar, embedded
/// templates), each file's path below crates/ then its bytes. Hashing a file
/// that can't change compiler output only costs a cache miss; leaving out one
/// that can would serve stale entries.
/// "packaged" for a build without the repository.
fn closure_fingerprint(manifest_dir: &Path, roots: &[&str]) -> Result<String, Box<dyn Error>> {
    let crates = manifest_dir.join("..");
    let mut closure = std::collections::BTreeSet::new();
    let mut pending: Vec<String> = roots.iter().map(|root| (*root).to_owned()).collect();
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
        for path in sorted_entries(&crates.join(name))? {
            if path.extension().is_some_and(|extension| extension == "rs") {
                println!("cargo:rerun-if-changed={}", path.display());
                files.push(path);
            }
        }
        all_files(&source, &mut files)?;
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
    Ok(fingerprint)
}

/// The rumoca crates a manifest's `[dependencies]` table names.
fn workspace_dependencies(manifest: &str) -> Vec<String> {
    let mut in_dependencies = false;
    let mut names = Vec::new();
    for line in manifest.lines().map(str::trim) {
        if line.starts_with('[') {
            in_dependencies = line == "[dependencies]";
        } else if in_dependencies {
            let Some(name) = line.split(['=', ' ', '.']).next() else {
                continue;
            };
            if name.starts_with("rumoca-") {
                names.push(name.to_owned());
            }
        }
    }
    names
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

/// The entries of `directory` (files and folders), in path order.
fn sorted_entries(directory: &Path) -> Result<Vec<PathBuf>, Box<dyn Error>> {
    let mut paths = fs::read_dir(directory)?
        .map(|entry| entry.map(|entry| entry.path()))
        .collect::<Result<Vec<_>, _>>()?;
    paths.sort();
    Ok(paths)
}

/// Every file under `directory`, in path order.
fn all_files(directory: &Path, files: &mut Vec<PathBuf>) -> Result<(), Box<dyn Error>> {
    for path in sorted_entries(directory)? {
        if path.is_dir() {
            all_files(&path, files)?;
        } else {
            files.push(path);
        }
    }
    Ok(())
}
