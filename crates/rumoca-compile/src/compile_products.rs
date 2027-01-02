//! The prior product inventory of a compiler invocation.
//!
//! Selection is keyed before parsing, and the publisher records the actual paths.
//! A filename alone never establishes ownership of a loose output file.

#[cfg(test)]
mod tests;

use std::fs::{self, File};

use std::io::Write;
use std::io::{self, Read};

use std::path::Component;
use std::path::{Path, PathBuf};

use anyhow::{Context, Result, bail};
use serde::{Deserialize, Serialize};
use sha1::{Digest, Sha1};

use tempfile::NamedTempFile;

const RECORD_DIRECTORY: &str = ".rumoca-products";

#[derive(Clone, Copy, Debug, Serialize, Deserialize)]
enum ProductKind {
    File,

    Package,
}

#[derive(Debug, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct Product {
    pub path: PathBuf,
    kind: ProductKind,
    digest: [u8; 20],
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct ProductInventory {
    products: Vec<Product>,
}

#[derive(Serialize)]
struct ProductInventoryRef<'a> {
    products: &'a [Product],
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

            ProductKind::Package => fs::remove_dir_all(&self.path),
        };
        match result {
            Ok(()) => Ok(()),
            Err(error) if error.kind() == io::ErrorKind::NotFound => Ok(()),
            Err(error) => Err(error).with_context(|| {
                format!(
                    "Invalidate compiler output '{}'",
                    display_product_path(&self.path)
                )
            }),
        }
    }
}

pub struct OutputRecord {
    scope: PathBuf,
    named_file: Option<PathBuf>,
    receipt: PathBuf,
    lock: PathBuf,
    lease: Option<File>,
}

impl OutputRecord {
    pub fn file(path: &Path) -> Result<Self> {
        let path = absolute(path)?;
        let scope = parent(&path)?.to_owned();
        let state = scope.join(RECORD_DIRECTORY);
        let key = key([b"file", path.as_os_str().as_encoded_bytes()]);
        Self::open(scope, Some(path), state, &key, &key)
    }

    pub fn target(
        source: &Path,
        target: &str,
        model: Option<&str>,
        output: Option<&Path>,
    ) -> Result<Self> {
        let source = absolute(source)?;
        let (selection, name): (&[u8], &[u8]) = match model {
            Some(name) => (b"explicit-model", name.as_bytes()),
            None => (b"inferred-model", b""),
        };
        Self::target_scope(
            output,
            &[
                source.as_os_str().as_encoded_bytes(),
                target.as_bytes(),
                selection,
                name,
            ],
        )
    }

    /// A previously compiled, source-bound in-memory rendering. Keep this
    /// identity separate from the file-backed admission keys.
    pub fn rendered(output: &Path, origin: &str, target: &str, model: &str) -> Result<Self> {
        Self::target_scope(
            Some(output),
            &[
                b"rendered-api",
                origin.as_bytes(),
                target.as_bytes(),
                model.as_bytes(),
            ],
        )
    }

    pub fn package(output: &Path, target: &str, model: &str) -> Result<Self> {
        Self::target_scope(
            Some(output),
            &[b"package-api", target.as_bytes(), model.as_bytes()],
        )
    }

    fn target_scope(output: Option<&Path>, identity: &[&[u8]]) -> Result<Self> {
        let scope = absolute(output.unwrap_or_else(|| Path::new(".")))?;
        let state = scope.join(RECORD_DIRECTORY);
        let scope_bytes = scope.as_os_str().as_encoded_bytes();
        let prefix: [&[u8]; 2] = [b"target", scope_bytes];
        let lock = key(prefix);
        let key = key(prefix.into_iter().chain(identity.iter().copied()));
        Self::open(scope, None, state, &key, &lock)
    }

    fn open(
        scope: PathBuf,
        named_file: Option<PathBuf>,
        state: PathBuf,
        key: &str,
        lock: &str,
    ) -> Result<Self> {
        let lock = state.join(format!("{lock}.lock"));
        let lease =
            if named_file.is_some() || (directory_exists(&scope)? && directory_exists(&state)?) {
                Some(lock_record(&lock)?)
            } else {
                None
            };
        Ok(Self {
            scope,
            named_file,
            receipt: state.join(format!("{key}.toml")),
            lock,
            lease,
        })
    }

    pub fn invalidate(&self) -> Result<()> {
        // A target with no ledger at admission cannot invalidate a receipt
        // another publisher creates in the meantime.
        if self.lease.is_none() {
            return Ok(());
        }
        let legacy = self.receipt.with_extension("json");
        let mut old_receipt = false;
        let products = if check_regular_file(&self.receipt)? {
            let text = fs::read_to_string(&self.receipt)?;
            toml::from_str::<ProductInventory>(&text)
                .with_context(|| {
                    format!(
                        "Read compiler product record '{}'",
                        display_product_path(&self.receipt)
                    )
                })?
                .products
        } else if check_regular_file(&legacy)? {
            old_receipt = true;
            serde_json::from_slice(&fs::read(&legacy)?).with_context(|| {
                format!(
                    "Read compiler product record '{}'",
                    display_product_path(&legacy)
                )
            })?
        } else {
            Vec::new()
        };
        self.remove_products(&products)?;
        if old_receipt {
            fs::remove_file(legacy)?;
        }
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
                    display_product_path(&product.path)
                );
            }
        }
        write_record(&self.receipt, products)
    }

    pub fn finish(&self, products: &[Product]) -> Result<()> {
        if let Err(error) = self.record(products) {
            self.remove_products(products)?;
            return Err(error);
        }
        Ok(())
    }

    pub fn publish_target(
        &self,
        output: &Path,
        publish: impl FnOnce(&Path) -> Result<Vec<Product>>,
    ) -> Result<Vec<Product>> {
        let _lease = if self.lease.is_some() {
            None
        } else if directory_exists(&self.scope)? {
            let lease = lock_record(&self.lock)?;
            if check_regular_file(&self.receipt)?
                || check_regular_file(&self.receipt.with_extension("json"))?
            {
                bail!(
                    "Compiler product record '{}' appeared while compiling",
                    display_product_path(&self.receipt)
                );
            }
            Some(lease)
        } else {
            return self.publish_new_scope(output, publish);
        };
        let products = publish(output)?;
        self.finish(&products)?;
        Ok(products)
    }

    fn publish_new_scope(
        &self,
        output: &Path,
        publish: impl FnOnce(&Path) -> Result<Vec<Product>>,
    ) -> Result<Vec<Product>> {
        let output = absolute(output)?;
        if output != self.scope {
            bail!("A fresh compiler output requires its own product record scope");
        }
        let output_parent = parent(&output)?;
        let mut staging_parent = output_parent;
        while !directory_exists(staging_parent)? {
            staging_parent = parent(staging_parent)?;
        }
        let stage = tempfile::Builder::new()
            .prefix(".rumoca-target-")
            .tempdir_in(staging_parent)
            .context("Stage fresh compiler output on the destination filesystem")?;
        let staged_output = stage.path().join("output");
        let staged_receipt = staged_output.join(self.receipt.strip_prefix(&self.scope)?);
        // The private stage publishes its products and receipt in one rename.
        fs::create_dir_all(parent(&staged_receipt)?)?;
        let mut products = publish(&staged_output)?;
        for product in &mut products {
            if !product.present()? {
                bail!(
                    "Staged compiler product '{}' is missing",
                    display_product_path(&product.path)
                );
            }
            product.path = output.join(product.path.strip_prefix(&staged_output)?);
            self.validate_scope(&product.path)?;
        }
        write_record(&staged_receipt, &products)?;
        fs::create_dir_all(output_parent)?;
        install_staged_path(&staged_output, &output)?;
        Ok(products)
    }

    pub fn publish_named(&self, bytes: &[u8]) -> Result<()> {
        let path = self
            .named_file
            .as_deref()
            .context("Missing single-file destination")?;
        self.finish(&[publish_file(path, bytes)?])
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
                display_product_path(path)
            );
        }
        check_record_boundary(&self.scope, path)
    }
}

fn directory_exists(path: &Path) -> Result<bool> {
    match fs::symlink_metadata(path) {
        Ok(metadata) if metadata.is_dir() => Ok(true),
        Ok(_) => bail!(
            "Compiler product scope '{}' is not a directory",
            display_product_path(path)
        ),
        Err(error) if error.kind() == io::ErrorKind::NotFound => Ok(false),
        Err(error) => Err(error.into()),
    }
}

fn lock_record(lock: &Path) -> Result<File> {
    let state = parent(lock)?;
    fs::create_dir_all(state).with_context(|| {
        format!(
            "Create compiler product records in '{}'",
            display_product_path(state)
        )
    })?;
    directory_exists(state)?;
    check_regular_file(lock)?;
    let lease = File::options()
        .read(true)
        .write(true)
        .create(true)
        .truncate(false)
        .open(lock)?;
    lease.lock().context("Lock compiler product record")?;
    Ok(lease)
}

fn write_record(receipt: &Path, products: &[Product]) -> Result<()> {
    let mut staged = NamedTempFile::new_in(parent(receipt)?)?;
    let contents = toml::to_string(&ProductInventoryRef { products })?;
    std::io::Write::write_all(&mut staged, contents.as_bytes())?;
    staged
        .persist(receipt)
        .context("Publish compiler product record")?;
    Ok(())
}

pub fn record_package_archive(contents: &Path, destination: &Path) -> Result<Product> {
    Ok(Product {
        path: absolute(destination)?,
        kind: ProductKind::File,
        digest: file_digest(contents)?.context("Staged archive is missing")?,
    })
}

pub fn record_package_root(contents: &Path, destination: &Path) -> Result<Product> {
    Ok(Product {
        path: absolute(destination)?,
        kind: ProductKind::Package,
        digest: package_digest(contents)?.context("Package to record is missing")?,
    })
}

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

pub fn publish_file(path: &Path, bytes: &[u8]) -> Result<Product> {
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
        .with_context(|| format!("Publish compiler output '{}'", display_product_path(&path)))?;
    Ok(Product {
        path,
        kind: ProductKind::File,
        digest: Sha1::digest(bytes).into(),
    })
}

/// Materialize the renderer's returned relative files atomically per file,
/// refusing collisions before writing and rolling back every published product
/// if any later write fails. The caller owns the pre-compile ledger admission.
pub fn publish_rendered_files(
    record: &OutputRecord,
    output: &Path,
    files: impl IntoIterator<Item = (String, String)>,
) -> Result<Vec<String>> {
    let files: Vec<_> = files.into_iter().collect();
    if files.is_empty() {
        bail!("target rendered no output files");
    }
    let products = record.publish_target(output, |destination| {
        let mut seen = std::collections::BTreeSet::new();
        let mut paths = Vec::new();
        for (relative, content) in &files {
            let path = crate::codegen_target::safe_target_join(destination, relative)?;
            let key = absolute(&path)?;
            if !seen.insert(key) {
                bail!("duplicate target output path: {}", path.display());
            }
            require_target_destination_absent(destination, &path)?;
            paths.push((path, content));
        }
        // Reject file/directory aliases in either renderer order before
        // creating even the first directory in an existing output scope.
        for key in &seen {
            if let Some(prefix) = key.ancestors().skip(1).find(|p| seen.contains(*p)) {
                bail!(
                    "target file is also an output directory: {}",
                    prefix.display()
                );
            }
        }
        let mut products = Vec::new();
        for (path, content) in paths {
            let publish = (|| {
                fs::create_dir_all(parent(&path)?)?;
                publish_file(&path, content.as_bytes())
            })();
            match publish {
                Ok(product) => products.push(product),
                Err(error) => {
                    discard_products(&products)?;
                    return Err(error);
                }
            }
        }
        Ok(products)
    })?;
    Ok(products
        .iter()
        .map(|product| display_product_path(&product.path))
        .collect())
}

pub fn require_absent(path: &Path) -> Result<()> {
    require_absent_with_requested_path(path, path)
}

fn require_absent_with_requested_path(path: &Path, requested: &Path) -> Result<()> {
    match fs::symlink_metadata(path) {
        Ok(_) => foreign(requested),
        Err(error) if error.kind() == io::ErrorKind::NotFound => Ok(()),
        Err(error) => Err(error)
            .with_context(|| format!("Inspect output '{}'", display_product_path(requested))),
    }
}

pub fn require_target_destination_absent(scope: &Path, path: &Path) -> Result<()> {
    let scope = absolute(scope)?;
    let resolved = absolute(path)?;
    if resolved == scope || !resolved.starts_with(&scope) {
        bail!(
            "Compiler product '{}' is outside its output scope",
            display_product_path(path)
        );
    }
    check_record_boundary(&scope, &resolved)?;
    require_absent_with_requested_path(&resolved, path)
}

fn check_record_boundary(scope: &Path, product: &Path) -> Result<()> {
    if product.starts_with(scope.join(RECORD_DIRECTORY)) {
        bail!(
            "Compiler product '{}' overlaps the product record directory",
            display_product_path(product)
        );
    }
    Ok(())
}

pub fn install_staged_path(source: &Path, target: &Path) -> Result<()> {
    let mut path = tempfile::TempPath::try_from_path(source)?;
    // The staging directory retains responsibility for cleanup on refusal.
    path.disable_cleanup(true);
    path.persist_noclobber(target)
        .map_err(|error| error.error)
        .with_context(|| {
            format!(
                "Install staged compiler product '{}'",
                display_product_path(target)
            )
        })
}

pub fn discard_products(products: &[Product]) -> Result<()> {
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

/// Present a product path without the Windows namespace used by
/// `canonicalize` for ordinary drive and network paths.
pub fn display_product_path(path: &Path) -> String {
    let display = path.to_string_lossy();
    if cfg!(windows) {
        display_windows_product_path(&display)
    } else {
        display.into_owned()
    }
}

fn display_windows_product_path(path: &str) -> String {
    if let Some(network) = path.strip_prefix(r"\\?\UNC\") {
        return format!(r"\\{network}");
    }
    if let Some(drive_path) = path.strip_prefix(r"\\?\")
        && matches!(drive_path.as_bytes(), [drive, b':', b'\\', ..] if drive.is_ascii_alphabetic())
    {
        return drive_path.to_owned();
    }
    path.to_owned()
}

pub fn absolute(path: &Path) -> Result<PathBuf> {
    let path = std::path::absolute(path)?;
    match path.canonicalize() {
        Ok(resolved) if !fs::symlink_metadata(&path)?.is_symlink() => Ok(resolved),
        Ok(_) => Ok(path),
        Err(error) if error.kind() == io::ErrorKind::NotFound => {
            let name = path
                .file_name()
                .with_context(|| format!("Resolve output '{}'", display_product_path(&path)))?;
            let parent = parent(&path)?;
            Ok(absolute(parent)?.join(name))
        }
        Err(error) => {
            Err(error).with_context(|| format!("Resolve path '{}'", display_product_path(&path)))
        }
    }
}

fn parent(path: &Path) -> Result<&Path> {
    path.parent().with_context(|| {
        format!(
            "Compiler output '{}' needs a parent",
            display_product_path(path)
        )
    })
}

fn key<'a>(fields: impl IntoIterator<Item = &'a [u8]>) -> String {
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
        display_product_path(path)
    );
}
