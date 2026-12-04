//! Resolves the Rumoca executable (`RUMOCA`, else `rumoca` on `PATH`) once and
//! bakes its path and identity into the macro, so a new executable rebuilds the
//! macro and every crate that expands it.

use std::env;
use std::fs;
use std::path::PathBuf;
use std::time::UNIX_EPOCH;

fn main() {
    println!("cargo:rerun-if-env-changed=RUMOCA");
    let binary = match env::var_os("RUMOCA") {
        Some(path) => Some(PathBuf::from(path)),
        None => {
            println!("cargo:rerun-if-env-changed=PATH");
            env::var_os("PATH").and_then(|paths| {
                env::split_paths(&paths)
                    .map(|dir| dir.join("rumoca"))
                    .find(|path| path.is_file())
            })
        }
    };
    let (path, identity) = match binary.and_then(|path| path.canonicalize().ok()) {
        Some(path) => {
            println!("cargo:rerun-if-changed={}", path.display());
            let meta = path.metadata().unwrap();
            let modified = meta
                .modified()
                .ok()
                .and_then(|time| time.duration_since(UNIX_EPOCH).ok())
                .map_or(0, |time| time.as_nanos());
            (
                path.display().to_string(),
                format!("{}-{modified}", meta.len()),
            )
        }
        None => (String::new(), String::new()),
    };
    let out_dir = PathBuf::from(env::var_os("OUT_DIR").expect("OUT_DIR set by Cargo"));
    let constants =
        format!("const BINARY: &str = {path:?};\nconst BINARY_ID: &str = {identity:?};\n");
    fs::write(out_dir.join("binary.rs"), constants).expect("write baked-in binary identity");
}
