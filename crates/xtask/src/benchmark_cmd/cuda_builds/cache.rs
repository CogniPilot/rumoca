// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Opt-in local cache for single-source nvcc --cubin jobs. The device
//! preprocessor resolves headers and macros for the selected architecture.

use anyhow::{Context, Result, ensure};
use blake3::{Hash, Hasher};
use std::{
    env,
    ffi::OsStr,
    fs,
    io::{ErrorKind, Write},
    path::{Path, PathBuf},
    process::Command,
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
        hash.update(super::fingerprint(&file)?.as_bytes());
    }
    Ok(hash.finalize())
}

fn preprocessed(hash: &mut Hasher, text: &[u8], dir: &Path) {
    // Only relocate line markers. Keep all expanded program text, including
    // any absolute filenames used as string literals or via __FILE__.
    let prefix = dir.as_os_str().as_encoded_bytes();
    for line in text.split_inclusive(|&b| b == b'\n') {
        if let Some(marker) = line.strip_prefix(b"# ")
            && let Some(space) = marker.iter().position(|&b| b == b' ')
            && space != 0
            && marker[..space].iter().all(u8::is_ascii_digit)
            && let Some(path) = marker[space..].strip_prefix(b" \"")
            && let Some(local) = path.strip_prefix(prefix)
            && local.starts_with(b"/")
        {
            hash.update(&line[..line.len() - path.len()]);
            hash.update(b"<generated>");
            hash.update(local);
        } else {
            hash.update(line);
        }
    }
}

fn key(tool: Hash, flags: &[&OsStr], source: &Path, text: &[u8]) -> Result<Hash> {
    let dir = source.parent().context("CUDA source directory")?;
    let mut hash = Hasher::new_derive_key("rumoca xtask nvcc cubin v2");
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

// A generated header is a translation unit only when NVCC is explicitly
// told to parse it as CUDA. Decline ambiguous or repeated language flags.
fn translation_unit(source: &Path, flags: &[&OsStr]) -> bool {
    let mut modes = flags.iter().enumerate().filter(|(_, flag)| {
        let flag = flag.as_encoded_bytes();
        flag == b"-x" || flag == b"--x" || flag.starts_with(b"-x=") || flag.starts_with(b"--x=")
    });
    let Some((i, &mode)) = modes.next() else {
        return source.extension() == Some(OsStr::new("cu"));
    };
    matches!(
        source.extension().and_then(OsStr::to_str),
        Some("cu" | "cuh")
    ) && modes.next().is_none()
        && (mode == "-x" || mode == "--x")
        && flags.get(i + 1) == Some(&OsStr::new("cu"))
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
            || !translation_unit(Path::new(source), flags)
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
    fn cuda_headers_require_one_explicit_cuda_input_mode() {
        let source = Path::new("generated/physics.cuh");
        let accepts = |flags: &[&str]| {
            let args = flags.iter().map(OsStr::new).collect::<Vec<_>>();
            translation_unit(source, &args)
        };
        assert!(translation_unit(Path::new("model.cu"), &[]));
        assert!(accepts(&["--split-compile=3", "-x", "cu", "--cubin"]));
        assert!(!accepts(&["--cubin"]));
        assert!(!accepts(&["-x", "ptx"]));
        assert!(!accepts(&["-x", "cu", "--x=ptx"]));
        assert!(!accepts(&["-x", "cu", "-x", "ptx"]));
        assert!(!translation_unit(
            Path::new("kernel.ptx"),
            &[OsStr::new("-x"), OsStr::new("cu")]
        ));
    }

    #[test]
    fn header_key_keeps_precision_defines_and_optimization_choices() -> Result<()> {
        let fingerprint = |dir: &str, extra: &str| {
            let input = format!("# 1 \"{dir}/math.cuh\"\n__global__ void k() {{}}\n");
            key(
                blake3::hash(b"cuda"),
                &["-x", "cu", "--cubin", extra].map(OsStr::new),
                &Path::new(dir).join("physics.cuh"),
                input.as_bytes(),
            )
        };
        let key = fingerprint("/first", "--fmad=false")?;
        assert_eq!(key, fingerprint("/another", "--fmad=false")?);
        for flag in [
            "--fmad=true",
            "--use_fast_math",
            "--split-compile=3",
            "-DDEPTH=4",
        ] {
            assert_ne!(key, fingerprint("/first", flag)?);
        }
        Ok(())
    }

    #[test]
    fn replacing_compiler_or_assembler_invalidates_the_next_build() -> Result<()> {
        use super::super::{BuildOptions, Builds, CacheOptions};

        let root = tempfile::tempdir()?;
        let nvcc = root.path().join("bin/nvcc");
        let tools = [
            "bin/nvcc",
            "bin/nvcc.profile",
            "bin/ptxas",
            "nvvm/bin/cicc",
            "nvvm/libdevice/libdevice.10.bc",
        ];
        for tool in tools {
            let path = root.path().join(tool);
            fs::create_dir_all(path.parent().unwrap())?;
            fs::write(path, b"tool-a")?;
        }
        let options = BuildOptions {
            cache: CacheOptions {
                build_cache: Some(root.path().join("cache")),
            },
            ..Default::default()
        };
        let signature = || {
            let mut queue = Builds::default();
            queue.prefetch_toolkit(&options, &nvcc);
            let digest = queue.submit(|| toolkit(&nvcc));
            queue.run(&options, false);
            digest.finish()
        };
        let mut previous = signature()?;
        assert_eq!(previous, signature()?);
        for tool in tools {
            fs::write(root.path().join(tool), b"tool-b")?;
            let next = signature()?;
            assert_ne!(next, previous, "{tool}");
            previous = next;
        }
        Ok(())
    }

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
        assert_ne!(
            fingerprint("/old", "sm_86", "# pragma message \"/old/a\"", b"v1")?,
            fingerprint("/new", "sm_86", "# pragma message \"/new/a\"", b"v1")?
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
