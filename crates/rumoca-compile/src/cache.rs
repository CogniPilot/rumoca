//! Shared on-disk cache inspection and pruning.

use anyhow::{Context, Result, bail};
use std::collections::{HashMap, HashSet};
use std::fs;
use std::io;
use std::path::{Path, PathBuf};
use std::time::{Duration, SystemTime};

use crate::cache_ledger::{self, LedgerMark, StoreLock};
use crate::cache_store::{self, STORE_DIR};
use crate::source_root_cache::resolve_cache_root_dir;

pub const DEFAULT_CACHE_MAX_BYTES: u64 = 10 * 1024 * 1024 * 1024;
const CACHE_ACCESS_METADATA_SUFFIX: &str = ".rumoca-access";
/// Disk space charged for an entry's access marker: one allocation block, the
/// least a non-empty file takes on common file systems.
const CACHE_ACCESS_MARKER_DISK_BYTES: u64 = 4096;
/// A cache hit rewrites its access marker only when the marker is at least
/// this old. LRU pruning orders by last use, and an hour is far finer than any
/// prune age, while a warm compile no longer writes one marker per hit (#152).
const CACHE_ACCESS_REFRESH: Duration = Duration::from_secs(60 * 60);

#[derive(Debug, Clone)]
pub struct CacheStatus {
    pub root: PathBuf,
    pub total_bytes: u64,
    pub file_count: usize,
    pub dir_count: usize,
    pub subcaches: Vec<CacheSubtreeStatus>,
}

#[derive(Debug, Clone)]
pub struct CacheSubtreeStatus {
    pub name: String,
    pub path: PathBuf,
    pub total_bytes: u64,
    pub file_count: usize,
    pub dir_count: usize,
}

#[derive(Debug, Clone)]
pub struct CachePruneReport {
    pub before: CacheStatus,
    pub after: CacheStatus,
    pub max_bytes: u64,
    pub removed_files: usize,
    pub removed_bytes: u64,
    pub dry_run: bool,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct CacheFamilyBudget {
    pub family: String,
    pub max_bytes: u64,
}

#[derive(Debug, Clone)]
pub struct CachePruneOptions {
    pub max_bytes: u64,
    pub max_age: Option<Duration>,
    pub family_budgets: Vec<CacheFamilyBudget>,
}

#[derive(Debug, Clone)]
struct CacheFileEntry {
    path: PathBuf,
    family: String,
    bytes: u64,
    last_used: SystemTime,
}

pub fn cache_root_dir() -> PathBuf {
    resolve_cache_root_dir()
}

pub fn cache_status(root: Option<&Path>) -> Result<CacheStatus> {
    let root = root.map(Path::to_path_buf).unwrap_or_else(cache_root_dir);
    let (status, _) =
        walk_cache(&root).with_context(|| format!("scan cache root {}", root.display()))?;
    Ok(status)
}

pub(crate) fn record_cache_file_access(path: &Path) {
    if cache_access_is_current(path) {
        return;
    }
    if let Err(err) = write_cache_file_access(path, SystemTime::now()) {
        eprintln!(
            "failed to record cache access for {}: {err}",
            path.display()
        );
    }
}

/// The marker was written less than [`CACHE_ACCESS_REFRESH`] ago. A missing
/// marker, an unreadable mtime or one in the future counts as not current.
fn cache_access_is_current(path: &Path) -> bool {
    fs::metadata(cache_access_metadata_path(path))
        .and_then(|metadata| metadata.modified())
        .ok()
        .and_then(|modified| modified.elapsed().ok())
        .is_some_and(|age| age < CACHE_ACCESS_REFRESH)
}

fn write_cache_file_access(path: &Path, accessed: SystemTime) -> std::io::Result<()> {
    let accessed_secs = system_time_secs_since_unix_epoch(accessed)?;
    fs::write(cache_access_metadata_path(path), accessed_secs.to_string())
}

fn system_time_secs_since_unix_epoch(time: SystemTime) -> std::io::Result<u64> {
    time.duration_since(SystemTime::UNIX_EPOCH)
        .map(|duration| duration.as_secs())
        .map_err(|error| {
            io::Error::new(
                io::ErrorKind::InvalidInput,
                format!(
                    "cache timestamp precedes Unix epoch by {:?}",
                    error.duration()
                ),
            )
        })
}

/// The disk space an entry and its access marker take: allocated blocks, not
/// the file length, since entries are small and blocks are what fill the disk.
pub(crate) fn entry_disk_bytes(metadata: &fs::Metadata) -> u64 {
    file_disk_bytes(metadata).saturating_add(CACHE_ACCESS_MARKER_DISK_BYTES)
}

#[cfg(unix)]
fn file_disk_bytes(metadata: &fs::Metadata) -> u64 {
    use std::os::unix::fs::MetadataExt;
    metadata.len().max(metadata.blocks().saturating_mul(512))
}

#[cfg(not(unix))]
fn file_disk_bytes(metadata: &fs::Metadata) -> u64 {
    metadata
        .len()
        .next_multiple_of(CACHE_ACCESS_MARKER_DISK_BYTES)
}

pub fn parse_byte_size(raw: &str) -> Result<u64> {
    let trimmed = raw.trim();
    if trimmed.is_empty() {
        bail!("empty byte-size value");
    }
    let split_at = trimmed
        .find(|ch: char| !ch.is_ascii_digit())
        .unwrap_or(trimmed.len());
    let (digits, suffix) = trimmed.split_at(split_at);
    if digits.is_empty() {
        bail!("byte-size value '{raw}' does not start with a number");
    }
    let value = digits
        .parse::<u64>()
        .with_context(|| format!("parse byte-size value '{raw}'"))?;
    let multiplier = match suffix.trim().to_ascii_lowercase().as_str() {
        "" | "b" => 1,
        "k" | "kb" | "kib" => 1024,
        "m" | "mb" | "mib" => 1024 * 1024,
        "g" | "gb" | "gib" => 1024 * 1024 * 1024,
        "t" | "tb" | "tib" => 1024_u64.pow(4),
        other => bail!("unsupported byte-size suffix '{other}' in '{raw}'"),
    };
    value
        .checked_mul(multiplier)
        .with_context(|| format!("byte-size value '{raw}' overflows u64"))
}

pub fn parse_max_age_days(raw: &str) -> Result<Duration> {
    let days = raw
        .trim()
        .parse::<u64>()
        .with_context(|| format!("parse max-age days '{raw}'"))?;
    if days == 0 {
        bail!("max-age days must be greater than zero");
    }
    Ok(Duration::from_secs(days.saturating_mul(24 * 60 * 60)))
}

pub fn parse_family_budget(raw: &str) -> Result<CacheFamilyBudget> {
    let Some((family, max_bytes)) = raw.split_once('=') else {
        bail!("family budget '{raw}' must be formatted as FAMILY=SIZE");
    };
    let family = family.trim();
    if family.is_empty() {
        bail!("family budget '{raw}' has an empty family name");
    }
    Ok(CacheFamilyBudget {
        family: family.to_string(),
        max_bytes: parse_byte_size(max_bytes.trim())?,
    })
}

pub fn prune_cache(root: Option<&Path>, max_bytes: u64, dry_run: bool) -> Result<CachePruneReport> {
    prune_cache_with_options(
        root,
        &CachePruneOptions {
            max_bytes,
            max_age: None,
            family_budgets: Vec::new(),
        },
        dry_run,
    )
}

pub fn prune_cache_with_options(
    root: Option<&Path>,
    options: &CachePruneOptions,
    dry_run: bool,
) -> Result<CachePruneReport> {
    let root = root.map(Path::to_path_buf).unwrap_or_else(cache_root_dir);
    let store = root.join(STORE_DIR);
    let marks = if dry_run || !store.is_dir() {
        None
    } else {
        let lock = StoreLock::acquire(&store)
            .with_context(|| format!("lock cache store {}", store.display()))?;
        let marks = cache_store::shard_dirs(&store)
            .filter(|shard| shard.is_dir())
            .map(|shard| LedgerMark::read(&shard, &lock).map(|mark| (shard, mark)))
            .collect::<std::io::Result<Vec<_>>>()
            .with_context(|| format!("read ledgers under {}", store.display()))?;
        Some((lock, marks))
    };
    let WalkedPrune {
        report,
        removed_by_dir: removed,
        dir_bytes: shard_bytes,
    } = prune_walked(&root, options, dry_run)?;
    if let Some((lock, marks)) = marks {
        for (shard, mark) in marks {
            let total = shard_bytes
                .get(&shard)
                .copied()
                .unwrap_or(0)
                .saturating_sub(removed.get(&shard).copied().unwrap_or(0));
            cache_ledger::write_checkpoint(&shard, total, &mark, &lock)
                .with_context(|| format!("write ledger in {}", shard.display()))?;
        }
    }
    Ok(report)
}

struct WalkedPrune {
    report: CachePruneReport,
    /// Bytes removed from each directory.
    removed_by_dir: HashMap<PathBuf, u64>,
    /// Bytes each directory held in the walk.
    dir_bytes: HashMap<PathBuf, u64>,
}

/// Walk the cache once and remove by `options`. Returns the report with the
/// bytes each directory held in the walk and the bytes removed from it, so the
/// caller can checkpoint shard ledgers it marked before the walk without a
/// second walk.
fn prune_walked(root: &Path, options: &CachePruneOptions, dry_run: bool) -> Result<WalkedPrune> {
    let (before, mut files) =
        walk_cache(root).with_context(|| format!("scan cache root {}", root.display()))?;
    let mut dir_bytes = HashMap::<PathBuf, u64>::new();
    for entry in &files {
        if let Some(dir) = entry.path.parent() {
            *dir_bytes.entry(dir.to_path_buf()).or_default() += entry.bytes;
        }
    }
    if should_scan_for_prune(&before, options) {
        for entry in &mut files {
            if let Some(accessed) = read_cache_file_access(&entry.path) {
                entry.last_used = accessed;
            }
        }
        files.sort_by(|left, right| {
            cache_file_prune_priority(root, &left.path)
                .cmp(&cache_file_prune_priority(root, &right.path))
                .then_with(|| left.last_used.cmp(&right.last_used))
                .then_with(|| left.path.cmp(&right.path))
        });
    } else {
        files.clear();
    }

    let CacheRemoval {
        projected_bytes,
        projected_family_bytes,
        removed_paths,
        removed_files,
        removed_bytes,
    } = remove_by_policy(&before, &files, options, options.max_bytes, dry_run);
    let mut removed_by_dir = HashMap::<PathBuf, u64>::new();
    for entry in files
        .iter()
        .filter(|entry| removed_paths.contains(&entry.path))
    {
        if let Some(dir) = entry.path.parent() {
            *removed_by_dir.entry(dir.to_path_buf()).or_default() += entry.bytes;
        }
    }
    if !dry_run {
        remove_emptied_cache_dirs(root, &removed_paths);
    }

    let after = CacheStatus {
        total_bytes: projected_bytes,
        file_count: before.file_count.saturating_sub(removed_files),
        dir_count: before.dir_count,
        subcaches: before
            .subcaches
            .iter()
            .map(|subcache| CacheSubtreeStatus {
                total_bytes: projected_family_bytes
                    .get(&subcache.name)
                    .copied()
                    .unwrap_or(subcache.total_bytes),
                ..subcache.clone()
            })
            .collect(),
        root: root.to_path_buf(),
    };
    let report = CachePruneReport {
        before,
        after,
        max_bytes: options.max_bytes,
        removed_files,
        removed_bytes,
        dry_run,
    };
    Ok(WalkedPrune {
        report,
        removed_by_dir,
        dir_bytes,
    })
}

struct CacheRemoval {
    projected_bytes: u64,
    projected_family_bytes: HashMap<String, u64>,
    removed_paths: HashSet<PathBuf>,
    removed_files: usize,
    removed_bytes: u64,
}

/// Remove entries past `options.max_age`, then over a family budget, then, when
/// the cache holds more than `options.max_bytes`, the least recently used until
/// it holds `target_bytes`.
fn remove_by_policy(
    before: &CacheStatus,
    files: &[CacheFileEntry],
    options: &CachePruneOptions,
    target_bytes: u64,
    dry_run: bool,
) -> CacheRemoval {
    let mut projected_bytes = before.total_bytes;
    let mut projected_family_bytes = family_size_map(before);
    let mut removed_paths = HashSet::new();
    let mut removed_files = 0;
    let mut removed_bytes = 0;

    if let Some(max_age) = options.max_age {
        let now = SystemTime::now();
        for entry in files {
            if cache_file_exceeds_max_age(entry.last_used, now, max_age) {
                remove_projected_cache_entry(
                    entry,
                    dry_run,
                    &mut removed_paths,
                    &mut projected_bytes,
                    &mut projected_family_bytes,
                    &mut removed_files,
                    &mut removed_bytes,
                );
            }
        }
    }

    for budget in &options.family_budgets {
        for entry in files.iter().filter(|entry| entry.family == budget.family) {
            let family_bytes = projected_family_bytes_or_zero(&projected_family_bytes, budget);
            if family_bytes <= budget.max_bytes {
                break;
            }
            remove_projected_cache_entry(
                entry,
                dry_run,
                &mut removed_paths,
                &mut projected_bytes,
                &mut projected_family_bytes,
                &mut removed_files,
                &mut removed_bytes,
            );
        }
    }

    if before.total_bytes > options.max_bytes {
        for entry in files {
            if projected_bytes <= target_bytes {
                break;
            }
            remove_projected_cache_entry(
                entry,
                dry_run,
                &mut removed_paths,
                &mut projected_bytes,
                &mut projected_family_bytes,
                &mut removed_files,
                &mut removed_bytes,
            );
        }
    }

    CacheRemoval {
        projected_bytes,
        projected_family_bytes,
        removed_paths,
        removed_files,
        removed_bytes,
    }
}

fn should_scan_for_prune(status: &CacheStatus, options: &CachePruneOptions) -> bool {
    status.total_bytes > options.max_bytes
        || options.max_age.is_some()
        || !options.family_budgets.is_empty()
}

fn family_size_map(status: &CacheStatus) -> HashMap<String, u64> {
    status
        .subcaches
        .iter()
        .map(|subcache| (subcache.name.clone(), subcache.total_bytes))
        .collect()
}

fn projected_family_bytes_or_zero(
    projected_family_bytes: &HashMap<String, u64>,
    budget: &CacheFamilyBudget,
) -> u64 {
    match projected_family_bytes.get(&budget.family) {
        Some(bytes) => *bytes,
        None => 0,
    }
}

fn cache_file_exceeds_max_age(modified: SystemTime, now: SystemTime, max_age: Duration) -> bool {
    now.duration_since(modified)
        .map(|age| age > max_age)
        .unwrap_or(false)
}

fn remove_projected_cache_entry(
    entry: &CacheFileEntry,
    dry_run: bool,
    removed_paths: &mut HashSet<PathBuf>,
    projected_bytes: &mut u64,
    projected_family_bytes: &mut HashMap<String, u64>,
    removed_files: &mut usize,
    removed_bytes: &mut u64,
) {
    if !removed_paths.insert(entry.path.clone()) {
        return;
    }
    // A file that could not be removed still counts toward the cache, so the
    // checkpoint never undercounts.
    if !dry_run && remove_cache_file_and_metadata(&entry.path).is_err() {
        return;
    }
    *projected_bytes = projected_bytes.saturating_sub(entry.bytes);
    if let Some(bytes) = projected_family_bytes.get_mut(&entry.family) {
        *bytes = bytes.saturating_sub(entry.bytes);
    }
    *removed_files += 1;
    *removed_bytes = removed_bytes.saturating_add(entry.bytes);
}

fn cache_file_prune_priority(root: &Path, path: &Path) -> u8 {
    let Ok(relative) = path.strip_prefix(root) else {
        return 0;
    };
    if relative
        .components()
        .next()
        .and_then(|component| match component {
            std::path::Component::Normal(name) => name.to_str(),
            _ => None,
        })
        == Some(STORE_DIR)
    {
        1
    } else {
        0
    }
}

#[cfg(test)]
pub(crate) fn prune_cache_after_write(
    root: Option<&Path>,
    max_bytes: u64,
) -> Result<Option<CachePruneReport>> {
    let report = prune_cache(root, max_bytes, false)?;
    if report.removed_files == 0 {
        Ok(None)
    } else {
        Ok(Some(report))
    }
}

/// One walk of the cache: its totals, one subtree per top-level entry, and
/// every entry with its size and mtime as its last use until markers are read.
fn walk_cache(root: &Path) -> std::io::Result<(CacheStatus, Vec<CacheFileEntry>)> {
    let mut status = CacheStatus {
        root: root.to_path_buf(),
        total_bytes: 0,
        file_count: 0,
        dir_count: 0,
        subcaches: Vec::new(),
    };
    let mut files = Vec::new();
    let Some(metadata) = present(fs::symlink_metadata(root))? else {
        return Ok((status, files));
    };
    if !metadata.is_dir() {
        return Ok((status, files));
    }
    status.dir_count += 1;
    let Some(entries) = present(fs::read_dir(root))? else {
        return Ok((status, files));
    };
    let mut top_level = entries
        .map(|entry| entry.map(|entry| entry.path()))
        .collect::<std::io::Result<Vec<_>>>()?;
    top_level.sort();
    for path in top_level {
        if is_cache_bookkeeping_file(&path) {
            continue;
        }
        let name = path
            .file_name()
            .map(|name| name.to_string_lossy().to_string())
            .unwrap_or_default();
        let mut subtree = CacheSubtreeStatus {
            name,
            path: path.clone(),
            total_bytes: 0,
            file_count: 0,
            dir_count: 0,
        };
        walk_cache_subtree(&path, &mut subtree, &mut files)?;
        status.total_bytes += subtree.total_bytes;
        status.file_count += subtree.file_count;
        status.dir_count += subtree.dir_count;
        status.subcaches.push(subtree);
    }
    Ok((status, files))
}

fn walk_cache_subtree(
    path: &Path,
    subtree: &mut CacheSubtreeStatus,
    files: &mut Vec<CacheFileEntry>,
) -> std::io::Result<()> {
    let Some(metadata) = present(fs::symlink_metadata(path))? else {
        return Ok(());
    };
    if metadata.is_dir() {
        subtree.dir_count += 1;
        let Some(entries) = present(fs::read_dir(path))? else {
            return Ok(());
        };
        for entry in entries {
            walk_cache_subtree(&entry?.path(), subtree, files)?;
        }
    } else if metadata.is_file() && !is_cache_bookkeeping_file(path) {
        let bytes = entry_disk_bytes(&metadata);
        subtree.file_count += 1;
        subtree.total_bytes += bytes;
        files.push(CacheFileEntry {
            path: path.to_path_buf(),
            family: subtree.name.clone(),
            bytes,
            last_used: metadata.modified()?,
        });
    }
    Ok(())
}

/// Writers stage and rename entries while a walk runs, so an entry listed a
/// moment ago may be gone: that is not an error, it is simply not counted.
pub(crate) fn present<T>(result: std::io::Result<T>) -> std::io::Result<Option<T>> {
    match result {
        Ok(value) => Ok(Some(value)),
        Err(error) if error.kind() == io::ErrorKind::NotFound => Ok(None),
        Err(error) => Err(error),
    }
}

fn cache_access_metadata_path(path: &Path) -> PathBuf {
    let Some(file_name) = path.file_name().and_then(|name| name.to_str()) else {
        return path.with_extension(CACHE_ACCESS_METADATA_SUFFIX.trim_start_matches('.'));
    };
    path.with_file_name(format!("{file_name}{CACHE_ACCESS_METADATA_SUFFIX}"))
}

/// When the entry was last used, if its marker says so. A marker is only an
/// ordering hint: a missing, empty or torn one (a writer killed between
/// truncate and write) falls back to the entry's mtime and never fails a prune.
pub(crate) fn read_cache_file_access(path: &Path) -> Option<SystemTime> {
    let raw = fs::read_to_string(cache_access_metadata_path(path)).ok()?;
    let accessed_secs = raw.trim().parse::<u64>().ok()?;
    Some(SystemTime::UNIX_EPOCH + Duration::from_secs(accessed_secs))
}

/// Files that describe the cache rather than hold an entry, and staging files
/// of writes in progress: never counted and never pruned here. Removing a
/// ledger lock while another process holds it would let a second owner lock a
/// new file, and staging files are left to shard upkeep, which removes them
/// once they are abandoned.
pub(crate) fn is_cache_bookkeeping_file(path: &Path) -> bool {
    is_cache_access_metadata_file(path)
        || cache_ledger::is_ledger_file(path)
        || cache_store::is_staging_file(path)
}

/// The entry an access marker belongs to, or `None` for any other file.
pub(crate) fn access_marker_entry(marker: &Path) -> Option<PathBuf> {
    let name = marker.file_name()?.to_str()?;
    let entry = name.strip_suffix(CACHE_ACCESS_METADATA_SUFFIX)?;
    Some(marker.with_file_name(entry))
}

fn is_cache_access_metadata_file(path: &Path) -> bool {
    path.file_name()
        .and_then(|name| name.to_str())
        .is_some_and(|name| name.ends_with(CACHE_ACCESS_METADATA_SUFFIX))
}

pub(crate) fn remove_cache_file_and_metadata(path: &Path) -> std::io::Result<()> {
    let remove_result = fs::remove_file(path);
    let _ = fs::remove_file(cache_access_metadata_path(path));
    remove_result
}

/// Remove the directories a prune emptied, deepest first, up to `root`. Only
/// the parents of removed entries are looked at, and `remove_dir` refuses a
/// directory that is not empty, such as one a writer has just used again.
fn remove_emptied_cache_dirs(root: &Path, removed: &HashSet<PathBuf>) {
    let mut dirs = removed
        .iter()
        .filter_map(|path| path.parent())
        .collect::<HashSet<_>>()
        .into_iter()
        .collect::<Vec<_>>();
    dirs.sort_by_key(|dir| std::cmp::Reverse(dir.components().count()));
    for dir in dirs {
        let mut dir = Some(dir);
        while let Some(current) = dir.filter(|dir| *dir != root && dir.starts_with(root)) {
            if fs::remove_dir(current).is_err() {
                break;
            }
            dir = current.parent();
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::io::Write;

    #[test]
    fn parse_byte_size_accepts_binary_suffixes() {
        assert_eq!(parse_byte_size("42").unwrap(), 42);
        assert_eq!(parse_byte_size("2K").unwrap(), 2 * 1024);
        assert_eq!(parse_byte_size("3MiB").unwrap(), 3 * 1024 * 1024);
        assert_eq!(parse_byte_size("4gb").unwrap(), 4 * 1024 * 1024 * 1024);
    }

    #[test]
    fn cache_file_age_check_uses_modified_time() {
        let now = SystemTime::UNIX_EPOCH + Duration::from_secs(10 * 24 * 60 * 60);
        let old = SystemTime::UNIX_EPOCH + Duration::from_secs(2 * 24 * 60 * 60);
        let recent = SystemTime::UNIX_EPOCH + Duration::from_secs(9 * 24 * 60 * 60);

        assert!(cache_file_exceeds_max_age(
            old,
            now,
            Duration::from_secs(7 * 24 * 60 * 60)
        ));
        assert!(!cache_file_exceeds_max_age(
            recent,
            now,
            Duration::from_secs(7 * 24 * 60 * 60)
        ));
    }

    #[test]
    fn prune_cache_removes_oldest_files_until_under_budget() {
        let temp = tempfile::tempdir().expect("tempdir");
        let root = temp.path();
        write_file(&root.join("a-old.bin"), 5);
        write_file(&root.join("b-new.bin"), 7);

        let (old, new) = (cost(&root.join("a-old.bin")), cost(&root.join("b-new.bin")));

        let report = prune_cache(Some(root), new, false).expect("prune");

        assert_eq!(report.before.total_bytes, old + new);
        assert_eq!(report.after.total_bytes, new);
        assert_eq!(report.removed_files, 1);
        assert_eq!(report.removed_bytes, old);
        assert!(!root.join("a-old.bin").exists());
        assert!(root.join("b-new.bin").exists());
    }

    /// A cache hit does not rewrite an access marker that is still current
    /// (#152: a warm MSL compile rewrote 2,554 markers per run); one older
    /// than the refresh interval is rewritten, so LRU pruning still sees use.
    #[test]
    fn a_cache_hit_rewrites_its_access_marker_only_when_stale() {
        let temp = tempfile::tempdir().expect("tempdir");
        let artifact = temp.path().join("artifact.bin");
        write_file(&artifact, 3);
        let marker = cache_access_metadata_path(&artifact);
        let modified = |path: &Path| {
            fs::metadata(path)
                .and_then(|m| m.modified())
                .expect("mtime")
        };

        record_cache_file_access(&artifact);
        let first = modified(&marker);
        std::thread::sleep(Duration::from_millis(20));
        record_cache_file_access(&artifact);
        assert_eq!(
            modified(&marker),
            first,
            "a current marker is not rewritten"
        );

        let stale = SystemTime::now() - Duration::from_secs(2 * 60 * 60);
        fs::File::options()
            .write(true)
            .open(&marker)
            .and_then(|file| file.set_modified(stale))
            .expect("age the marker");
        record_cache_file_access(&artifact);
        assert!(modified(&marker) > stale, "a stale marker is rewritten");
    }

    #[test]
    fn prune_cache_uses_access_metadata_for_lru_order() {
        let temp = tempfile::tempdir().expect("tempdir");
        let root = temp.path();
        let recent = root.join("a-recent.bin");
        let old = root.join("b-old.bin");
        write_file(&recent, 5);
        write_file(&old, 7);
        write_cache_file_access(&recent, SystemTime::UNIX_EPOCH + Duration::from_secs(20))
            .expect("write recent access metadata");
        write_cache_file_access(&old, SystemTime::UNIX_EPOCH + Duration::from_secs(10))
            .expect("write old access metadata");

        let report = prune_cache(Some(root), cost(&recent), false).expect("prune");

        assert_eq!(report.removed_files, 1);
        assert_eq!(report.removed_bytes, cost_of_len(7));
        assert!(recent.exists());
        assert!(!old.exists());
        assert!(!cache_access_metadata_path(&old).exists());
        assert!(cache_access_metadata_path(&recent).exists());
    }

    #[test]
    fn cache_status_ignores_access_metadata_files() {
        let temp = tempfile::tempdir().expect("tempdir");
        let root = temp.path();
        let artifact = root.join("artifact.bin");
        write_file(&artifact, 5);
        write_cache_file_access(&artifact, SystemTime::UNIX_EPOCH + Duration::from_secs(10))
            .expect("write access metadata");

        let status = cache_status(Some(root)).expect("status");

        assert_eq!(status.total_bytes, cost(&artifact));
        assert_eq!(status.file_count, 1);
    }

    /// On main one empty or torn marker failed every prune, and the failed
    /// check was never stamped, so each later write walked the cache again.
    #[test]
    fn a_torn_access_marker_falls_back_to_mtime_and_never_fails_a_prune() {
        let temp = tempfile::tempdir().expect("tempdir");
        let root = temp.path();
        let torn = root.join("a-torn.bin");
        let used = root.join("b-used.bin");
        write_file(&torn, 5);
        write_file(&used, 5);
        fs::write(cache_access_metadata_path(&torn), "").expect("torn marker");
        write_cache_file_access(&used, SystemTime::now() + Duration::from_secs(60))
            .expect("marker");

        let report = prune_cache(Some(root), cost(&used), false).expect("prune");

        assert_eq!(report.removed_files, 1);
        assert!(!torn.exists());
        assert!(used.exists());
    }

    #[test]
    fn an_entry_that_vanishes_during_a_walk_is_not_an_error() {
        let temp = tempfile::tempdir().expect("tempdir");
        let gone = temp.path().join("renamed-away.tmp");
        assert!(
            present(fs::symlink_metadata(&gone))
                .expect("vanished")
                .is_none()
        );
        assert!(present(fs::read_dir(&gone)).expect("vanished").is_none());
        let mut subtree = CacheSubtreeStatus {
            name: "gone".to_string(),
            path: gone.clone(),
            total_bytes: 0,
            file_count: 0,
            dir_count: 0,
        };
        let mut files = Vec::new();
        walk_cache_subtree(&gone, &mut subtree, &mut files).expect("vanished entry");
        assert_eq!((subtree.file_count, files.len()), (0, 0));
    }

    #[test]
    fn entries_cost_their_disk_blocks_and_one_marker_block() {
        let temp = tempfile::tempdir().expect("tempdir");
        let path = temp.path().join("small.bin");
        write_file(&path, 5);
        let metadata = fs::metadata(&path).expect("metadata");
        assert!(entry_disk_bytes(&metadata) >= 5 + CACHE_ACCESS_MARKER_DISK_BYTES);
        assert_eq!(
            entry_disk_bytes(&metadata),
            file_disk_bytes(&metadata) + CACHE_ACCESS_MARKER_DISK_BYTES
        );
    }

    #[test]
    fn cache_access_metadata_rejects_pre_epoch_time() {
        let temp = tempfile::tempdir().expect("tempdir");
        let artifact = temp.path().join("artifact.bin");

        let error =
            write_cache_file_access(&artifact, SystemTime::UNIX_EPOCH - Duration::from_secs(1))
                .expect_err("pre-epoch cache access should fail");
        assert_eq!(error.kind(), io::ErrorKind::InvalidInput);
    }

    #[test]
    fn prune_cache_after_write_reports_only_when_it_removes_files() {
        let temp = tempfile::tempdir().expect("tempdir");
        let root = temp.path();
        write_file(&root.join("a-old.bin"), 5);
        write_file(&root.join("b-new.bin"), 7);
        let budget = cost(&root.join("b-new.bin"));

        let first = prune_cache_after_write(Some(root), budget)
            .expect("first prune")
            .expect("first prune should remove files");
        assert_eq!(first.removed_files, 1);

        let second = prune_cache_after_write(Some(root), budget).expect("second prune");
        assert!(second.is_none());
    }

    #[test]
    fn prune_cache_prefers_non_source_root_families() {
        let temp = tempfile::tempdir().expect("tempdir");
        let root = temp.path();
        fs::create_dir_all(root.join("source-roots-v2/parsed-files")).expect("mkdir store");
        fs::create_dir_all(root.join("results/rumoca_dae")).expect("mkdir results");
        write_file(&root.join("source-roots-v2/parsed-files/a.bin"), 5);
        write_file(&root.join("results/rumoca_dae/b.json"), 7);
        let budget = cost(&root.join("source-roots-v2/parsed-files/a.bin"));

        let report = prune_cache(Some(root), budget, false).expect("prune");

        assert_eq!(report.removed_files, 1);
        assert_eq!(report.removed_bytes, cost_of_len(7));
        assert!(root.join("source-roots-v2/parsed-files/a.bin").exists());
        assert!(!root.join("results/rumoca_dae/b.json").exists());
    }

    #[test]
    fn prune_cache_enforces_family_budget_without_total_pressure() {
        let temp = tempfile::tempdir().expect("tempdir");
        let root = temp.path();
        fs::create_dir_all(root.join("source-roots-v2/parsed-files")).expect("mkdir store");
        fs::create_dir_all(root.join("results/rumoca_dae")).expect("mkdir results");
        write_file(&root.join("source-roots-v2/parsed-files/a.bin"), 5);
        write_file(&root.join("results/rumoca_dae/b.json"), 7);
        write_file(&root.join("results/rumoca_dae/c.json"), 6);

        let report = prune_cache_with_options(
            Some(root),
            &CachePruneOptions {
                max_bytes: u64::MAX,
                max_age: None,
                family_budgets: vec![CacheFamilyBudget {
                    family: "results".to_string(),
                    max_bytes: 0,
                }],
            },
            false,
        )
        .expect("prune");

        assert_eq!(report.removed_files, 2);
        assert_eq!(report.removed_bytes, cost_of_len(7) + cost_of_len(6));
        assert!(root.join("source-roots-v2/parsed-files/a.bin").exists());
        assert!(!root.join("results/rumoca_dae/b.json").exists());
        assert!(!root.join("results/rumoca_dae/c.json").exists());
    }

    #[test]
    fn cache_status_reports_top_level_subcaches() {
        let temp = tempfile::tempdir().expect("tempdir");
        let root = temp.path();
        fs::create_dir_all(root.join("source-roots-v2/parsed-files")).expect("mkdir store");
        fs::create_dir_all(root.join("results/rumoca_dae")).expect("mkdir results");
        write_file(&root.join("source-roots-v2/parsed-files/a.bin"), 5);
        write_file(&root.join("results/rumoca_dae/b.json"), 7);

        let status = cache_status(Some(root)).expect("status");

        assert_eq!(status.total_bytes, cost_of_len(7) + cost_of_len(5));
        assert_eq!(status.subcaches.len(), 2);
        assert_eq!(status.subcaches[0].name, "results");
        assert_eq!(status.subcaches[0].total_bytes, cost_of_len(7));
        assert_eq!(status.subcaches[1].name, "source-roots-v2");
        assert_eq!(status.subcaches[1].total_bytes, cost_of_len(5));
    }

    #[test]
    fn a_prune_removes_only_the_directories_it_emptied() {
        let temp = tempfile::tempdir().expect("tempdir");
        let root = temp.path();
        fs::create_dir_all(root.join("results/a/deep")).expect("mkdir");
        fs::create_dir_all(root.join("results/b")).expect("mkdir");
        fs::create_dir_all(root.join("unrelated-empty")).expect("mkdir");
        write_file(&root.join("results/a/deep/old.bin"), 5);
        write_file(&root.join("results/b/old.bin"), 5);
        write_file(&root.join("results/b/new.bin"), 5);
        write_cache_file_access(
            &root.join("results/b/new.bin"),
            SystemTime::now() + Duration::from_secs(60),
        )
        .expect("marker");
        let keep = cost(&root.join("results/b/new.bin"));

        let report = prune_cache(Some(root), keep, false).expect("prune");

        assert_eq!(report.removed_files, 2);
        assert!(!root.join("results/a").exists());
        assert!(root.join("results/b/new.bin").exists());
        assert!(root.join("unrelated-empty").exists());
    }

    fn cost(path: &Path) -> u64 {
        entry_disk_bytes(&fs::metadata(path).expect("metadata"))
    }

    /// The cost of a fresh file of `len` bytes on the test file system.
    fn cost_of_len(len: usize) -> u64 {
        let temp = tempfile::tempdir().expect("tempdir");
        let path = temp.path().join("probe.bin");
        write_file(&path, len);
        cost(&path)
    }

    fn write_file(path: &Path, bytes: usize) {
        let mut file = fs::File::create(path).expect("create file");
        file.write_all(&vec![b'x'; bytes]).expect("write file");
    }
}
