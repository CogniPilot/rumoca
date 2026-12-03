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
