// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Opt-in local cache for single-source nvcc --cubin jobs. The device
//! preprocessor resolves headers and macros for the selected architecture.

use anyhow::{Context, Result, ensure};
use blake3::{Hash, Hasher};
use std::{
    collections::BTreeMap,
    env,
    ffi::OsStr,
    fs,
    io::{ErrorKind, Write},
    path::{Path, PathBuf},
    process::Command,
    sync::Mutex,
};
use tempfile::NamedTempFile;

pub(super) struct Entry {
    path: PathBuf,
    output: PathBuf,
    key: Hash,
}

fn field(hash: &mut Hasher, bytes: &[u8]) {
    hash.update(&(bytes.len() as u64).to_le_bytes());
    hash.update(bytes);
}

// A benchmark invokes one or two pinned toolkits many times. Fingerprint the
// device compiler, assembler and libdevice once per toolkit per invocation.
pub(super) fn toolkit(program: &Path) -> Result<Hash> {
    static HASHES: Mutex<BTreeMap<PathBuf, Hash>> = Mutex::new(BTreeMap::new());
    let mut hashes = HASHES.lock().expect("toolkit fingerprints");
    if let Some(hash) = hashes.get(program) {
        return Ok(*hash);
    }
    let root = program
        .parent()
        .and_then(Path::parent)
        .context("nvcc root")?;
    let mut hash = Hasher::new();
    field(&mut hash, program.as_os_str().as_encoded_bytes());
    for name in [
        "bin/nvcc",
        "bin/.nvcc-wrapped",
        "bin/nvcc.profile",
        "bin/ptxas",
        "nvvm/bin/cicc",
        "nvvm/libdevice/libdevice.10.bc",
    ] {
        let file = root.join(name);
        if name == "bin/.nvcc-wrapped" && !file.try_exists()? {
            continue;
        }
        field(&mut hash, name.as_bytes());
        hash.update_reader(fs::File::open(&file).with_context(|| file.display().to_string())?)?;
    }
    let digest = hash.finalize();
    hashes.insert(program.to_owned(), digest);
    Ok(digest)
}

fn preprocessed(hash: &mut Hasher, text: &[u8], dir: &Path) {
    // Only relocate line markers. Keep all expanded program text, including
    // any absolute filenames used as string literals or via __FILE__.
    let prefix = dir.as_os_str().as_encoded_bytes();
    for line in text.split_inclusive(|&b| b == b'\n') {
        if line.starts_with(b"# ")
            && let Some(quote) = line.iter().position(|&b| b == b'"')
            && let Some(local) = line[quote + 1..].strip_prefix(prefix)
            && local.starts_with(b"/")
        {
            hash.update(&line[..=quote]);
            hash.update(b"<generated>");
            hash.update(local);
        } else {
            hash.update(line);
        }
    }
}

fn key(tool: Hash, flags: &[&OsStr], source: &Path, text: &[u8]) -> Result<Hash> {
    let dir = source.parent().context("CUDA source directory")?;
    let mut hash = Hasher::new_derive_key("rumoca xtask nvcc cubin v1");
    hash.update(tool.as_bytes());
    for &arg in flags {
        field(
            &mut hash,
            if arg == dir {
                b"<generated>"
            } else {
                arg.as_encoded_bytes()
            },
        );
    }
    field(
        &mut hash,
        source
            .file_name()
            .context("CUDA source name")?
            .as_encoded_bytes(),
    );
    preprocessed(&mut hash, text, dir);
    Ok(hash.finalize())
}

impl Entry {
    pub(super) fn for_command(command: &Command) -> Result<Option<Self>> {
        let Some(cache) = super::cache_dir() else {
            return Ok(None);
        };
        let args = command.get_args().collect::<Vec<_>>();
        let [flags @ .., source, option, output] = args.as_slice() else {
            return Ok(None);
        };
        let program = Path::new(command.get_program());
        if program.file_name() != Some(OsStr::new("nvcc"))
            || !program.is_absolute()
            || !flags.contains(&OsStr::new("--cubin"))
            || *option != "-o"
            || Path::new(source).extension() != Some(OsStr::new("cu"))
            || command.get_current_dir().is_some()
            || command.get_envs().next().is_some()
            || env::var_os("NVCC_PREPEND_FLAGS").is_some()
            || env::var_os("NVCC_APPEND_FLAGS").is_some()
        {
            return Ok(None);
        }
        let result = Command::new(program)
            .args(flags.iter().copied().filter(|arg| *arg != "--cubin"))
            .arg("-E")
            .arg(source)
            .output()?;
        ensure!(
            result.status.success(),
            "CUDA preprocessing failed: {}",
            String::from_utf8_lossy(&result.stderr)
        );
        let digest = key(toolkit(program)?, flags, Path::new(source), &result.stdout)?;
        let path = cache.join("nvcc").join(digest.to_hex().as_str());
        Ok(Some(Self {
            path,
            output: PathBuf::from(output),
            key: digest,
        }))
    }

    pub(super) fn restore(&self) -> Result<bool> {
        let bytes = match fs::read(&self.path) {
            Ok(data) => data,
            Err(error) if error.kind() == ErrorKind::NotFound => return Ok(false),
            Err(error) => return Err(error.into()),
        };
        let Some((digest, cubin)) = bytes.split_at_checked(32) else {
            return Ok(false);
        };
        if !cubin.starts_with(b"\x7fELF")
            || blake3::keyed_hash(self.key.as_bytes(), cubin).as_bytes() != digest
        {
            return Ok(false);
        }
        fs::write(&self.output, cubin)?;
        println!("CUDA cache hit {}", self.output.display());
        Ok(true)
    }

    pub(super) fn publish(self) -> Result<()> {
        let dir = self.path.parent().context("CUDA cache directory")?;
        fs::create_dir_all(dir)?;
        let bytes = fs::read(&self.output)?;
        ensure!(bytes.starts_with(b"\x7fELF"), "expected a cubin");
        let mut temp = NamedTempFile::new_in(dir)?;
        temp.write_all(blake3::keyed_hash(self.key.as_bytes(), &bytes).as_bytes())?;
        temp.write_all(&bytes)?;
        temp.persist(&self.path)?;
        println!("CUDA cache miss {}", self.output.display());
        Ok(())
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn only_generated_line_markers_are_relocated() -> Result<()> {
        let fingerprint = |dir: &str, arch: &str, body: &str, tool: &[u8]| {
            let input = format!("# 1 \"{dir}/kernels.cuh\"\n{body}\n");
            key(
                blake3::hash(tool),
                &[OsStr::new(arch), OsStr::new(dir)],
                &Path::new(dir).join("step.cu"),
                input.as_bytes(),
            )
        };
        let a = fingerprint("/old", "sm_86", "int x = 1;", b"v1")?;
        assert_eq!(a, fingerprint("/new", "sm_86", "int x = 1;", b"v1")?);
        assert_ne!(a, fingerprint("/new", "sm_86", "int x = 2;", b"v1")?);
        assert_ne!(a, fingerprint("/new", "sm_89", "int x = 1;", b"v1")?);
        assert_ne!(a, fingerprint("/new", "sm_86", "int x = 1;", b"v2")?);
        assert_ne!(
            fingerprint("/old", "sm_86", "\"/old/a\"", b"v1")?,
            fingerprint("/new", "sm_86", "\"/new/a\"", b"v1")?
        );
        Ok(())
    }

    #[test]
    fn incomplete_corrupt_or_swapped_cubins_are_misses() -> Result<()> {
        let dir = tempfile::tempdir()?;
        let item = |name: &str| Entry {
            path: dir.path().join(name),
            output: dir.path().join(format!("{name}.cubin")),
            key: blake3::hash(name.as_bytes()),
        };
        let a = item("a");
        let b = item("b");
        fs::write(&a.output, b"\x7fELF-test")?;
        item("a").publish()?;
        fs::remove_file(&a.output)?;
        assert!(a.restore()?);
        assert_eq!(fs::read(&a.output)?, b"\x7fELF-test");
        fs::copy(&a.path, &b.path)?;
        assert!(!b.restore()?);
        fs::write(&b.path, [0; 4])?;
        assert!(!b.restore()?);
        fs::write(&b.path, [0; 44])?;
        assert!(!b.restore()?);
        assert!(!b.output.exists());
        Ok(())
    }
}
