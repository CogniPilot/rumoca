// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Cache only the generated files consumed by the next xtask build stage.
//! These private, one-use output directories are never compiler workspaces.
//! Do not replay .rumoca-products: those receipts belong to the original paths.

use anyhow::{Context, Result, ensure};
use blake3::{Hash, Hasher};
use std::{
    ffi::OsStr,
    fs,
    io::{ErrorKind, Write},
    path::{Path, PathBuf},
    process::Command,
};
use tempfile::NamedTempFile;

fn field(hash: &mut Hasher, data: &[u8]) {
    hash.update(&(data.len() as u64).to_le_bytes());
    hash.update(data);
}

fn hash_tree(hash: &mut Hasher, stage: &Path, root: &Path) -> Result<bool> {
    for file in walkdir::WalkDir::new(root)
        .follow_root_links(false)
        .sort_by_file_name()
    {
        let file = file?;
        if file.file_type().is_dir() {
            continue;
        }
        if !file.file_type().is_file() {
            return Ok(false);
        }
        field(
            hash,
            file.path()
                .strip_prefix(stage)?
                .as_os_str()
                .as_encoded_bytes(),
        );
        field(hash, &fs::read(file.path())?);
    }
    Ok(true)
}

// Only plain local templates and flat outputs. The cache never supplies a path.
pub(in crate::benchmark_cmd) fn products(target: &Path, model: &str) -> Option<Vec<String>> {
    let manifest: toml::Table =
        toml::from_str(&fs::read_to_string(target.join("target.toml")).ok()?).ok()?;
    let mut names = Vec::new();
    for key in ["files", "partials"] {
        let Some(entries) = manifest.get(key) else {
            continue;
        };
        for entry in entries.as_array()? {
            let template = entry.get("template")?.as_str()?;
            if !basename(template) || !target.join(template).is_file() {
                return None;
            }
            if key != "files" {
                continue;
            }
            let name = entry
                .get("path")?
                .as_str()?
                .replace("{{ model_name }}", model);
            if !basename(&name) || names.contains(&name) {
                return None;
            }
            names.push(name);
        }
    }
    (!names.is_empty()).then_some(names)
}

fn basename(name: &str) -> bool {
    !name.is_empty()
        && !name.starts_with('.')
        && name
            .bytes()
            .all(|c| c.is_ascii_alphanumeric() || b"._-".contains(&c))
}

// Cache only invocations known to exclude ambient Modelica sources.
// Treat inherited and overridden paths alike, even if our own path is empty.
fn isolated_environment(command: &Command) -> bool {
    let mut isolated = false;
    for (name, value) in command.get_envs() {
        if name == "MODELICAPATH" && value.is_none() {
            isolated = true;
        } else if name != "RAYON_NUM_THREADS"
            && !(cfg!(target_os = "linux")
                && name == super::ALLOW_THP
                && value == Some(OsStr::new("0")))
        {
            return false;
        }
    }
    isolated
}

struct Entry {
    model: String,
    stage: PathBuf,
    key: Hash,
    files: Vec<String>,
}

impl Entry {
    fn for_command(command: &Command) -> Result<Option<Self>> {
        let Some(args) = command
            .get_args()
            .map(OsStr::to_str)
            .collect::<Option<Vec<_>>>()
        else {
            return Ok(None);
        };
        let [
            "--cache-dir",
            cache,
            "compile",
            source,
            "--model",
            model,
            roots @ ..,
            "--target",
            target,
            "-o",
            output,
        ] = args.as_slice()
        else {
            return Ok(None);
        };
        if !basename(model)
            || !roots.len().is_multiple_of(2)
            || command.get_current_dir().is_some()
            || !isolated_environment(command)
        {
            return Ok(None);
        }
        let Some(stage) = Path::new(output).parent() else {
            return Ok(None);
        };
        if !stage.is_absolute()
            || !Path::new(command.get_program()).is_absolute()
            || stage.join("generated") != Path::new(output)
            || stage.join("cache") != Path::new(cache)
            || Path::new(cache).try_exists()?
            || stage.join("local").join(format!("{model}.mo")) != Path::new(source)
            || !Path::new(source).is_file()
            || stage.join("target") != Path::new(target)
            || stage.canonicalize()? != stage
            || stage
                .ancestors()
                .any(|p| p.join("rumoca-workspace.toml").exists())
        {
            return Ok(None);
        }
        let mut hash = Hasher::new_derive_key("rumoca xtask staged CUDA Modelica v1");
        let compiler = Path::new(command.get_program()).canonicalize()?;
        hash.update(super::fingerprint(&compiler)?.as_bytes());
        field(&mut hash, model.as_bytes());
        hash.update(&(roots.len() as u64).to_le_bytes());
        for pair in roots.as_chunks::<2>().0 {
            let path = Path::new(pair[1]);
            if pair[0] != "--source-root"
                || path.parent() != Some(stage.join("sources").as_path())
                || !path
                    .file_name()
                    .and_then(|s| s.to_str())
                    .is_some_and(basename)
                || !path.join("package.mo").is_file()
            {
                return Ok(None);
            }
            field(
                &mut hash,
                path.strip_prefix(stage)?.as_os_str().as_encoded_bytes(),
            );
        }
        for root in ["target", "local", "sources"] {
            if root == "sources" && roots.is_empty() {
                continue;
            }
            if !hash_tree(&mut hash, stage, &stage.join(root))? {
                return Ok(None);
            }
        }
        let Some(files) = products(Path::new(target), model) else {
            return Ok(None);
        };
        ensure!(
            !Path::new(output).try_exists()?,
            "expected fresh CUDA stage output"
        );
        Ok(Some(Self {
            model: (*model).into(),
            stage: stage.to_owned(),
            key: hash.finalize(),
            files,
        }))
    }

    fn unpack<'a>(&self, bytes: &'a [u8]) -> Option<Vec<&'a [u8]>> {
        let (digest, mut payload) = bytes.split_at_checked(32)?;
        if digest != blake3::keyed_hash(self.key.as_bytes(), payload).as_bytes() {
            return None;
        }
        let mut files = Vec::new();
        for _ in &self.files {
            let (size, rest) = payload.split_at_checked(8)?;
            let len = usize::try_from(u64::from_le_bytes(size.try_into().ok()?)).ok()?;
            let (file, tail) = rest.split_at_checked(len)?;
            files.push(file);
            payload = tail;
        }
        payload.is_empty().then_some(files)
    }

    fn restore(&self, cache: &Path) -> Result<bool> {
        let bytes = match fs::read(cache) {
            Ok(bytes) => bytes,
            Err(e) if e.kind() == ErrorKind::NotFound => return Ok(false),
            Err(e) => return Err(e.into()),
        };
        let Some(files) = self.unpack(&bytes) else {
            return Ok(false);
        };
        let stage = tempfile::tempdir_in(&self.stage)?;
        for (name, file) in self.files.iter().zip(files) {
            fs::write(stage.path().join(name), file)?;
        }
        fs::rename(stage.path(), self.stage.join("generated"))?;
        Ok(true)
    }

    fn publish(&self, cache: &Path) -> Result<()> {
        let Some(prefix) = self.stage.to_str() else {
            return Ok(());
        };
        let generated = self.stage.join("generated");
        // Decline unfamiliar layouts. The next step must see every product
        // from the original compiler invocation, including auxiliary headers.
        for entry in fs::read_dir(&generated)? {
            let entry = entry?;
            let name = entry.file_name();
            if name != ".rumoca-products"
                && (!entry.file_type()?.is_file()
                    || !self.files.iter().any(|file| name == file.as_str()))
            {
                return Ok(());
            }
        }
        let mut payload = Vec::new();
        for name in &self.files {
            let text = fs::read_to_string(generated.join(name))?;
            if text.contains(prefix) {
                return Ok(());
            }
            payload.extend_from_slice(&(text.len() as u64).to_le_bytes());
            payload.extend_from_slice(text.as_bytes());
        }
        let dir = cache.parent().context("Modelica cache directory")?;
        fs::create_dir_all(dir)?;
        let mut temp = NamedTempFile::new_in(dir)?;
        temp.write_all(blake3::keyed_hash(self.key.as_bytes(), &payload).as_bytes())?;
        temp.write_all(&payload)?;
        temp.persist(cache)?;
        Ok(())
    }
}

pub(super) fn compile(command: &mut Command) -> Result<bool> {
    let Some(dir) = super::cache_dir() else {
        return Ok(false);
    };
    let Some(entry) = Entry::for_command(command)? else {
        return Ok(false);
    };
    let cache = dir.join("modelica").join(entry.key.to_hex().as_str());
    if entry.restore(&cache)? {
        println!("Modelica cache hit {}", entry.model);
        return Ok(true);
    }
    println!("Modelica cache miss {}", entry.model);
    let status = command
        .status()
        .with_context(|| format!("start {command:?}"))?;
    ensure!(status.success(), "{command:?} exited with {status}");
    entry.publish(&cache)?;
    Ok(true)
}

#[cfg(test)]
mod tests {
    use super::*;

    fn stage(root: &Path) -> Result<Command> {
        for path in ["local", "target", "sources/Library"] {
            fs::create_dir_all(root.join(path))?;
        }
        fs::write(root.join("compiler"), "compiler")?;
        fs::write(root.join("local/Robot.mo"), "model Robot end Robot;")?;
        fs::write(
            root.join("sources/Library/package.mo"),
            "package Library end Library;",
        )?;
        fs::write(root.join("target/model.jinja"), "kernel")?;
        fs::write(
            root.join("target/target.toml"),
            r#"[[files]]
path = "{{ model_name }}_ode.cu"
template = "model.jinja"
"#,
        )?;
        let mut command = super::super::stage_compiler(&root.join("compiler"));
        command
            .arg("--cache-dir")
            .arg(root.join("cache"))
            .arg("compile")
            .arg(root.join("local/Robot.mo"))
            .args(["--model", "Robot", "--source-root"])
            .arg(root.join("sources/Library"))
            .arg("--target")
            .arg(root.join("target"))
            .arg("-o")
            .arg(root.join("generated"));
        Ok(command)
    }

    #[test]
    fn cache_accepts_only_the_compiler_page_default() -> Result<()> {
        let tmp = tempfile::tempdir()?;
        let mut isolated = stage(&tmp.path().canonicalize()?)?;
        isolated.env(super::super::ALLOW_THP, "0");
        assert_eq!(
            Entry::for_command(&isolated)?.is_some(),
            cfg!(target_os = "linux")
        );
        isolated.env(super::super::ALLOW_THP, "1");
        assert!(Entry::for_command(&isolated)?.is_none());
        Ok(())
    }

    #[test]
    fn cache_requires_declared_modelica_roots_only() -> Result<()> {
        let tmp = tempfile::tempdir()?;
        let mut isolated = stage(&tmp.path().canonicalize()?)?;
        assert!(Entry::for_command(&isolated)?.is_some());
        let mut inherit = Command::new(isolated.get_program());
        inherit.args(isolated.get_args());
        assert!(Entry::for_command(&inherit)?.is_none());
        isolated.env("MODELICAPATH", "extra");
        assert!(Entry::for_command(&isolated)?.is_none());
        isolated.env_remove("MODELICAPATH").env("EXTRA", "1");
        assert!(Entry::for_command(&isolated)?.is_none());
        Ok(())
    }

    #[test]
    fn relocate_only_products_and_reject_corruption_and_swaps() -> Result<()> {
        let tmp = tempfile::tempdir()?;
        let base = tmp.path().canonicalize()?;
        let cold = Entry::for_command(&stage(&base.join("cold"))?)?.unwrap();
        let warm = Entry::for_command(&stage(&base.join("warm"))?)?.unwrap();
        let generated = cold.stage.join("generated");
        fs::create_dir_all(generated.join(".rumoca-products"))?;
        fs::write(generated.join("Robot_ode.cu"), "kernel")?;
        let cache = base.join("cached");
        cold.publish(&cache)?;
        let mut bytes = fs::read(&cache)?;
        let mut other = Entry::for_command(&stage(&base.join("other"))?)?.unwrap();
        other.key = blake3::hash(b"another stage");
        assert!(!other.restore(&cache)?);
        bytes[32] ^= 1;
        fs::write(&cache, bytes)?;
        assert!(!warm.restore(&cache)?);
        assert!(!warm.stage.join("generated").exists());
        cold.publish(&cache)?;
        assert!(warm.restore(&cache)?);
        let output = warm.stage.join("generated");
        assert_eq!(fs::read(output.join("Robot_ode.cu"))?, b"kernel");
        assert!(!output.join(".rumoca-products").exists());
        Ok(())
    }

    #[test]
    fn key_covers_siblings_library_and_templates_and_rejects_unknown_flags() -> Result<()> {
        let tmp = tempfile::tempdir()?;
        let dir = tmp.path().canonicalize()?;
        let mut command = stage(&dir)?;
        let mut key = Entry::for_command(&command)?.unwrap().key;
        for path in [
            "compiler",
            "local/Another.mo",
            "sources/Library/package.mo",
            "target/model.jinja",
        ] {
            fs::write(dir.join(path), "changed")?;
            let changed = Entry::for_command(&command)?.unwrap().key;
            assert_ne!(key, changed);
            key = changed;
        }
        assert!(Entry::for_command(command.arg("--another-option"))?.is_none());
        Ok(())
    }

    #[test]
    fn header_products_relocate_but_changed_call_precision_misses() -> Result<()> {
        let tmp = tempfile::tempdir()?;
        let root = tmp.path().canonicalize()?;
        let compile = |name: &str, bits: u32| -> Result<Entry> {
            let dir = root.join(name);
            let command = stage(&dir)?;
            fs::write(
                dir.join("target/target.toml"),
                format!(
                    "call_precision = \"f{bits}\"\n[[files]]\npath = \"op.cuh\"\ntemplate = \"model.jinja\"\n"
                ),
            )?;
            Ok(Entry::for_command(&command)?.unwrap())
        };
        let first = compile("first", 32)?;
        let cache = root.join("cache");
        fs::create_dir(first.stage.join("generated"))?;
        fs::write(first.stage.join("generated/op.cuh"), "operator")?;
        first.publish(&cache)?;
        let other = compile("other", 64)?;
        assert!(!other.restore(&cache)?);
        let same = compile("same", 32)?;
        assert!(same.restore(&cache)?);
        assert_eq!(fs::read(same.stage.join("generated/op.cuh"))?, b"operator");
        Ok(())
    }

    #[test]
    fn no_cache_for_external_roots_or_volatile_paths() -> Result<()> {
        let tmp = tempfile::tempdir()?;
        let dir = tmp.path().canonicalize()?;
        let command = stage(&dir)?;
        let mut external = super::super::stage_compiler(Path::new(command.get_program()));
        for arg in command.get_args() {
            external.arg(if Path::new(arg) == dir.join("sources/Library") {
                dir.as_os_str()
            } else {
                arg
            });
        }
        assert!(Entry::for_command(&external)?.is_none());
        let entry = Entry::for_command(&command)?.unwrap();
        fs::create_dir(dir.join("generated"))?;
        fs::write(dir.join("generated/Robot_ode.cu"), dir.to_str().unwrap())?;
        let cache = dir.join("cached");
        entry.publish(&cache)?;
        assert!(!cache.exists());
        assert!(Entry::for_command(&command).is_err());
        Ok(())
    }
}
