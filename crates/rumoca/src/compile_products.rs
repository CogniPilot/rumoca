//! The prior product inventory of a file-backed compiler invocation.
//!
//! Selection is keyed before parsing, and the publisher records the actual paths.
//! A filename alone never establishes ownership of a loose output file.

use std::fs::{self, File};
#[cfg(feature = "scheduled-sim")]
use std::io::Write;
use std::io::{self, Read};
#[cfg(feature = "scheduled-sim")]
use std::path::Component;
use std::path::{Path, PathBuf};

use anyhow::{Context, Result, bail};
use serde::{Deserialize, Serialize};
use sha1::{Digest, Sha1};
#[cfg(feature = "scheduled-sim")]
use tempfile::NamedTempFile;

#[derive(Clone, Copy, Debug, Serialize, Deserialize)]
enum ProductKind {
    File,
    #[cfg(feature = "fmu-packaging")]
    Package,
}

#[derive(Debug, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub(crate) struct Product {
    pub(crate) path: PathBuf,
    kind: ProductKind,
    digest: [u8; 20],
}

impl Product {
    fn present(&self) -> Result<bool> {
        if let Ok(resolved) = self.path.canonicalize()
            && resolved != self.path
        {
            return foreign(&self.path);
        }
        let actual = match self.kind {
            ProductKind::File => file_digest(&self.path)?,
            #[cfg(feature = "fmu-packaging")]
            ProductKind::Package => package_digest(&self.path)?,
        };
        match actual {
            Some(actual) if actual == self.digest => Ok(true),
            Some(_) => foreign(&self.path),
            None => Ok(false),
        }
    }

    fn remove(&self) -> Result<()> {
        let result = match self.kind {
            ProductKind::File => fs::remove_file(&self.path),
            #[cfg(feature = "fmu-packaging")]
            ProductKind::Package => fs::remove_dir_all(&self.path),
        };
        match result {
            Ok(()) => Ok(()),
            Err(error) if error.kind() == io::ErrorKind::NotFound => Ok(()),
            Err(error) => Err(error)
                .with_context(|| format!("Invalidate compiler output '{}'", self.path.display())),
        }
    }
}

#[cfg(feature = "scheduled-sim")]
pub(crate) struct OutputRecord {
    scope: PathBuf,
    named_file: Option<PathBuf>,
    receipt: PathBuf,
    _lease: File,
}

#[cfg(feature = "scheduled-sim")]
impl OutputRecord {
    pub(crate) fn file(path: &Path) -> Result<Self> {
        let path = absolute(path)?;
        let scope = parent(&path)?.to_owned();
        let state = scope.join(".rumoca-products");
        let key = key([b"file", path.as_os_str().as_encoded_bytes()]);
        Self::open(scope, Some(path), state, &key, &key)
    }

    pub(crate) fn target(
        source: &Path,
        target: &str,
        model: Option<&str>,
        output: Option<&Path>,
    ) -> Result<Self> {
        let source = absolute(source)?;
        let scope = absolute(output.unwrap_or_else(|| Path::new(".")))?;
        // Explicit target invocations put bookkeeping beside the output, so a
        // failed compile need not create the output directory itself.
        let anchor = if output.is_some() {
            scope.parent().unwrap_or(&scope)
        } else {
            &scope
        };
        let state = anchor.join(".rumoca-products");
        let scope_bytes = scope.as_os_str().as_encoded_bytes();
        let lock = key([b"target", scope_bytes]);
        let (selection, name): (&[u8], &[u8]) = match model {
            Some(name) => (b"explicit-model", name.as_bytes()),
            None => (b"inferred-model", b""),
        };
        let key = key([
            b"target",
            scope_bytes,
            source.as_os_str().as_encoded_bytes(),
            target.as_bytes(),
            selection,
            name,
        ]);
        Self::open(scope, None, state, &key, &lock)
    }

    fn open(
        scope: PathBuf,
        named_file: Option<PathBuf>,
        state: PathBuf,
        key: &str,
        lock: &str,
    ) -> Result<Self> {
        fs::create_dir_all(&state)
            .with_context(|| format!("Create compiler product records in '{}'", state.display()))?;
        if !fs::symlink_metadata(&state)?.is_dir() {
            bail!(
                "Compiler product record path '{}' is not a directory",
                state.display()
            );
        }
        // Different model inputs can publish to the same explicit target
        // directory. Serialize those attempts as well as repeats.
        let lock_path = state.join(format!("{lock}.lock"));
        check_regular_file(&lock_path)?;
        let lease = File::options()
            .read(true)
            .write(true)
            .create(true)
            .truncate(false)
            .open(lock_path)?;
        lease.lock().context("Lock compiler product record")?;
        Ok(Self {
            scope,
            named_file,
            receipt: state.join(format!("{key}.json")),
            _lease: lease,
        })
    }

    pub(crate) fn invalidate(&self) -> Result<()> {
        check_regular_file(&self.receipt)?;
        let products = match fs::read(&self.receipt) {
            Ok(bytes) => serde_json::from_slice::<Vec<Product>>(&bytes).with_context(|| {
                format!("Read compiler product record '{}'", self.receipt.display())
            })?,
            Err(error) if error.kind() == io::ErrorKind::NotFound => Vec::new(),
            Err(error) => return Err(error.into()),
        };
        self.remove_products(&products)?;
        if let Some(path) = &self.named_file {
            require_absent(path)?;
        }
        Ok(())
    }

    fn record(&self, products: &[Product]) -> Result<()> {
        for product in products {
            self.validate_scope(&product.path)?;
            if !product.present()? {
                bail!(
                    "Published compiler product '{}' is missing",
                    product.path.display()
                );
            }
        }
        let mut staged = NamedTempFile::new_in(parent(&self.receipt)?)?;
        serde_json::to_writer(&mut staged, products)?;
        staged
            .persist(&self.receipt)
            .context("Publish compiler product record")?;
        Ok(())
    }

    pub(crate) fn finish(&self, products: Vec<Product>) -> Result<()> {
        if let Err(error) = self.record(&products) {
            self.remove_products(&products)?;
            return Err(error);
        }
        Ok(())
    }

    pub(crate) fn publish_named(&self, bytes: &[u8]) -> Result<()> {
        let path = self
            .named_file
            .as_deref()
            .context("Missing single-file destination")?;
        self.finish(vec![publish_file(path, bytes)?])
    }

    fn remove_products(&self, products: &[Product]) -> Result<()> {
        for product in products {
            self.validate_scope(&product.path)?;
        }
        discard_products(products)
    }

    fn validate_scope(&self, path: &Path) -> Result<()> {
        let in_scope = match &self.named_file {
            Some(named) => path == named,
            None => path != self.scope && path.starts_with(&self.scope),
        };
        if !in_scope || path.components().any(|part| part == Component::ParentDir) {
            bail!(
                "Compiler product '{}' is outside its output scope",
                path.display()
            );
        }
        Ok(())
    }
}

#[cfg(feature = "fmu-packaging")]
pub(crate) fn record_package_archive(contents: &Path, destination: &Path) -> Result<Product> {
    Ok(Product {
        path: absolute(destination)?,
        kind: ProductKind::File,
        digest: file_digest(contents)?.context("Staged archive is missing")?,
    })
}

#[cfg(feature = "fmu-packaging")]
pub(crate) fn record_package_root(contents: &Path, destination: &Path) -> Result<Product> {
    Ok(Product {
        path: absolute(destination)?,
        kind: ProductKind::Package,
        digest: package_digest(contents)?.context("Package to record is missing")?,
    })
}

#[cfg(feature = "fmu-packaging")]
fn package_digest(root: &Path) -> Result<Option<[u8; 20]>> {
    match fs::symlink_metadata(root) {
        Ok(metadata) if metadata.is_dir() => {}
        Ok(_) => return foreign(root),
        Err(error) if error.kind() == io::ErrorKind::NotFound => return Ok(None),
        Err(error) => return Err(error.into()),
    }
    let mut digest = Sha1::new();
    for entry in walkdir::WalkDir::new(root).min_depth(1).sort_by_file_name() {
        let entry = entry?;
        let path = entry.path();
        let relative = path.strip_prefix(root)?;
        update_key(&mut digest, relative.as_os_str().as_encoded_bytes());
        if entry.file_type().is_dir() {
            update_key(&mut digest, b"dir");
        } else {
            let bytes = file_digest(path)?.context("Package changed while being read")?;
            update_key(&mut digest, &bytes);
        }
    }
    Ok(Some(digest.finalize().into()))
}

#[cfg(feature = "scheduled-sim")]
pub(crate) fn publish_file(path: &Path, bytes: &[u8]) -> Result<Product> {
    let path = absolute(path)?;
    require_absent(&path)?;
    let builder = tempfile::Builder::new();
    #[cfg(unix)]
    let builder = {
        use std::os::unix::fs::PermissionsExt;
        let mut builder = builder;
        builder.permissions(fs::Permissions::from_mode(0o666));
        builder
    };
    let mut staged = builder.tempfile_in(parent(&path)?)?;
    staged.write_all(bytes)?;
    staged
        .persist_noclobber(&path)
        .with_context(|| format!("Publish compiler output '{}'", path.display()))?;
    Ok(Product {
        path,
        kind: ProductKind::File,
        digest: Sha1::digest(bytes).into(),
    })
}

pub(crate) fn require_absent(path: &Path) -> Result<()> {
    match fs::symlink_metadata(path) {
        Ok(_) => foreign(path),
        Err(error) if error.kind() == io::ErrorKind::NotFound => Ok(()),
        Err(error) => Err(error).with_context(|| format!("Inspect output '{}'", path.display())),
    }
}

pub(crate) fn require_target_destination_absent(scope: &Path, path: &Path) -> Result<()> {
    let scope = absolute(scope)?;
    let resolved = absolute(path)?;
    if resolved == scope || !resolved.starts_with(&scope) {
        bail!(
            "Compiler product '{}' is outside its output scope",
            path.display()
        );
    }
    require_absent(&resolved)
}

pub(crate) fn discard_products(products: &[Product]) -> Result<()> {
    // Keep invalidating unchanged products when another product has been edited.
    let mut result = Ok(());
    for product in products {
        let cleanup = product
            .present()
            .and_then(|present| if present { product.remove() } else { Ok(()) });
        result = result.and(cleanup);
    }
    result
}

fn check_regular_file(path: &Path) -> Result<bool> {
    match fs::symlink_metadata(path) {
        Ok(metadata) if metadata.is_file() => Ok(true),
        Ok(_) => foreign(path),
        Err(error) if error.kind() == io::ErrorKind::NotFound => Ok(false),
        Err(error) => Err(error.into()),
    }
}

fn file_digest(path: &Path) -> Result<Option<[u8; 20]>> {
    if !check_regular_file(path)? {
        return Ok(None);
    }
    let mut file = File::open(path)?;
    let mut digest = Sha1::new();
    let mut buffer = [0; 8192];
    loop {
        let read = file.read(&mut buffer)?;
        if read == 0 {
            return Ok(Some(digest.finalize().into()));
        }
        digest.update(&buffer[..read]);
    }
}

pub(crate) fn absolute(path: &Path) -> Result<PathBuf> {
    let path = std::path::absolute(path)?;
    match path.canonicalize() {
        Ok(resolved) if !fs::symlink_metadata(&path)?.is_symlink() => Ok(resolved),
        Ok(_) => Ok(path),
        Err(error) if error.kind() == io::ErrorKind::NotFound => {
            let name = path
                .file_name()
                .with_context(|| format!("Resolve output '{}'", path.display()))?;
            let parent = parent(&path)?;
            Ok(absolute(parent)?.join(name))
        }
        Err(error) => Err(error).with_context(|| format!("Resolve path '{}'", path.display())),
    }
}

fn parent(path: &Path) -> Result<&Path> {
    path.parent()
        .with_context(|| format!("Compiler output '{}' needs a parent", path.display()))
}

#[cfg(feature = "scheduled-sim")]
fn key<const N: usize>(fields: [&[u8]; N]) -> String {
    let mut digest = Sha1::new();
    for bytes in fields {
        update_key(&mut digest, bytes);
    }
    format!("{:x}", digest.finalize())
}

fn update_key(digest: &mut Sha1, bytes: &[u8]) {
    digest.update((bytes.len() as u64).to_le_bytes());
    digest.update(bytes);
}

fn foreign<T>(path: &Path) -> Result<T> {
    bail!(
        "Output '{}' is not a recognized compiler product; refusing to remove it.",
        path.display()
    );
}
