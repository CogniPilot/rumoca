//! OMC must use the same files that the compiler received. For the regular
//! MSL gate it must use the repository-pinned ModelicaServices implementation.
use super::{Args, MslPaths, msl_load_lines, omc_services_package};
use anyhow::{Context, Result, ensure};
use std::path::{Path, PathBuf};

pub(super) struct Sources {
    pub(super) library_root: Option<PathBuf>,
    pub(super) commands: Vec<String>,
    pub(super) expected: Vec<(String, PathBuf)>,
}

impl Sources {
    pub(super) fn new(args: &Args, paths: &MslPaths) -> Result<Self> {
        if let Some(root) = &args.library_root {
            return Self::installed(root);
        }
        Ok(Self {
            library_root: None,
            commands: msl_load_lines(paths)?,
            expected: vec![("ModelicaServices".into(), omc_services_package(paths))],
        })
    }

    fn installed(root: &Path) -> Result<Self> {
        let root = root.canonicalize()?;
        let mut expected = Vec::new();
        for entry in std::fs::read_dir(&root)? {
            let path = entry?.path();
            if !path.is_dir() {
                continue;
            }
            let folder = path
                .file_name()
                .and_then(|f| f.to_str())
                .context("invalid library directory")?;
            let name = folder.split_once(' ').map_or(folder, |(name, _)| name);
            let file = path.join("package.mo");
            ensure!(
                rumoca_core::is_plain_identifier(name) && file.is_file(),
                "invalid installed package {folder}"
            );
            expected.push((name.to_owned(), file));
        }
        expected.sort();
        ensure!(
            !expected.is_empty() && expected.windows(2).all(|pair| pair[0].0 != pair[1].0),
            "expected a single installed version of each library"
        );
        // The package manager has already resolved the closure. Loading
        // uses-annotations again could pick up a different host library.
        let mut commands = vec![format!(
            "setModelicaPath({});",
            serde_json::to_string(&root)?
        )];
        for (_, file) in &expected {
            commands.push(format!(
                "loadFile({}, uses=false);",
                serde_json::to_string(file)?
            ));
        }
        Ok(Self {
            library_root: Some(root),
            commands,
            expected,
        })
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    #[test]
    fn installed_sources_are_explicit_and_do_not_follow_host_dependencies() {
        let dir = tempfile::tempdir().unwrap();
        for name in ["Widgets 1.0", "Base 2.0"] {
            let package = dir.path().join(name);
            std::fs::create_dir(&package).unwrap();
            std::fs::write(package.join("package.mo"), "").unwrap();
        }
        let sources = Sources::installed(dir.path()).unwrap();
        assert_eq!(sources.expected[0].0, "Base");
        assert_eq!(sources.expected[1].0, "Widgets");
        assert_eq!(sources.commands.len(), 3);
        assert!(sources.commands[1].ends_with("package.mo\", uses=false);"));
        std::fs::create_dir(dir.path().join("Widgets 2.0")).unwrap();
        std::fs::write(dir.path().join("Widgets 2.0/package.mo"), "").unwrap();
        assert!(Sources::installed(dir.path()).is_err());
    }
}
