//! The on-disk layout of the compiler cache and the only way to write an entry.
//!
//! Entries live in `<store>/<family>/<shard>/<key>.bin`, with 256 shards per
//! family chosen by the first byte of `blake3(key)`. Each shard keeps its own
//! size ledger (see [`cache_ledger`]), started at zero when the shard is born;
//! the store's size is the sum of them.
//!
//! [`publish_cache_entry`] writes an entry, counts it and then does at most one
//! bounded unit of upkeep, so no compile ever walks the whole cache:
//! - while a trim is running, trim the next shard to its share of the target;
//! - else remove a bounded number of entries left in the old flat layout;
//! - else, at most every [`CHECK_INTERVAL`], add up the shard ledgers,
//!   rebuild a few lost ones, and start a trim when the store is over its limit.

use std::fs::{self, File, OpenOptions};
use std::io::{self, BufWriter, Write};
use std::path::{Path, PathBuf};
use std::sync::atomic::{AtomicUsize, Ordering};
use std::time::{Duration, SystemTime};

use anyhow::{Context, Result};

use crate::cache::{
    DEFAULT_CACHE_MAX_BYTES, access_marker_entry, entry_disk_bytes, is_cache_bookkeeping_file,
    present, read_cache_file_access, record_cache_file_access, remove_cache_file_and_metadata,
};
use crate::cache_ledger::{self, LedgerMark, StoreLock};

/// The store directory under the cache root. It replaced the flat
/// `source-roots` layout, which upkeep removes a little at a time.
pub(crate) const STORE_DIR: &str = "source-roots-v2";
const LEGACY_STORE_DIR: &str = "source-roots";
const SHARDS_PER_FAMILY: usize = 256;
/// A trim removes down to this size once the store holds more than
/// [`DEFAULT_CACHE_MAX_BYTES`], so the next trim waits for about 2 GiB.
const TRIM_TARGET_BYTES: u64 = DEFAULT_CACHE_MAX_BYTES / 5 * 4;
const CHECK_INTERVAL: Duration = Duration::from_secs(10 * 60);
const LEGACY_REMOVALS_PER_PUBLISH: usize = 256;
const LEDGER_REBUILDS_PER_PUBLISH: usize = 4;
/// A staging file this old belongs to a writer that died before publishing.
const ABANDONED_STAGING_AGE: Duration = Duration::from_secs(60 * 60);
const STAGING_SUFFIX: &str = ".tmp";
const CHECK_STAMP: &str = ".rumoca-size-ledger.checked";
const LEGACY_RETRY_STAMP: &str = ".rumoca-size-ledger.legacy-retry";
const TRIM_STATE: &str = ".rumoca-size-ledger.trim";
const PARTS_PER_MILLION: u64 = 1_000_000;

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum CacheFamily {
    ParsedFiles,
    StrictSourceClosures,
    SemanticSummaries,
}

impl CacheFamily {
    const ALL: [Self; 3] = [
        Self::ParsedFiles,
        Self::StrictSourceClosures,
        Self::SemanticSummaries,
    ];

    fn dir_name(self) -> &'static str {
        match self {
            Self::ParsedFiles => "parsed-files",
            Self::StrictSourceClosures => "strict-source-closures",
            Self::SemanticSummaries => "semantic-summaries",
        }
    }

    pub(crate) fn dir(self, store: &Path) -> FamilyDir {
        FamilyDir {
            store: store.to_path_buf(),
            path: store.join(self.dir_name()),
            limits: StoreLimits::DEFAULT,
        }
    }
}

/// When a store is trimmed, and down to what.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
struct StoreLimits {
    max_bytes: u64,
    target_bytes: u64,
}

impl StoreLimits {
    const DEFAULT: Self = Self {
        max_bytes: DEFAULT_CACHE_MAX_BYTES,
        target_bytes: TRIM_TARGET_BYTES,
    };
}

/// One family's directory in a store: the only way to name an entry path.
#[derive(Debug, Clone, PartialEq, Eq)]
pub(crate) struct FamilyDir {
    store: PathBuf,
    path: PathBuf,
    limits: StoreLimits,
}

impl FamilyDir {
    pub(crate) fn path(&self) -> &Path {
        &self.path
    }

    pub(crate) fn entry_path(&self, key: &str) -> PathBuf {
        self.shard_dir(key).join(format!("{key}.bin"))
    }

    fn shard_dir(&self, key: &str) -> PathBuf {
        let shard = blake3::hash(key.as_bytes()).as_bytes()[0];
        self.path.join(format!("{shard:02x}"))
    }
}

/// Write the entry for `key` with `write`, count it in its shard's ledger,
/// move it into place, mark it used and run one unit of upkeep. A failed write
/// is skipped, not repaired: its staging file is removed and the next compile
/// misses the entry.
///
/// A key names its content, so an entry that is already there is kept as it
/// is: nothing is written or counted, whether it is found here or by
/// [`cache_ledger::record_and_rename`] after another writer got in first. A
/// reader that rejects an entry removes it (see [`discard_cache_entry`]), which
/// is what lets the next publish replace it.
pub(crate) fn publish_cache_entry(
    dir: &FamilyDir,
    key: &str,
    write: impl FnOnce(&mut BufWriter<File>) -> Result<()>,
) -> Result<PathBuf> {
    let shard = dir.shard_dir(key);
    ensure_shard(&dir.path, &shard).with_context(|| format!("create {}", shard.display()))?;
    let path = shard.join(format!("{key}.bin"));
    if path.is_file() {
        record_cache_file_access(&path);
        return Ok(path);
    }
    let staging = staging_path(&path);
    let bytes = stage(&staging, write).inspect_err(|_| {
        let _ = fs::remove_file(&staging);
    })?;
    cache_ledger::record_and_rename(&shard, bytes, &staging, &path)
        .with_context(|| format!("publish {}", path.display()))?;
    record_cache_file_access(&path);
    upkeep(&dir.store, dir.limits);
    Ok(path)
}

/// Remove an entry its reader could not use, with its access marker, so the
/// next publish of its key writes a good one instead of keeping this one. Its
/// bytes stay in the ledger until its shard is next measured.
pub(crate) fn discard_cache_entry(path: &Path) {
    let _ = remove_cache_file_and_metadata(path);
}

/// Create `shard` with its ledger already started at zero: the directory is
/// built under a staging name and moved into place in one rename, so no shard
/// is ever seen without a ledger. When another writer's shard wins the rename,
/// that one is used.
fn ensure_shard(family: &Path, shard: &Path) -> io::Result<()> {
    if shard.is_dir() {
        return Ok(());
    }
    fs::create_dir_all(family)?;
    let staging = staging_path(shard);
    fs::create_dir(&staging)?;
    let born = cache_ledger::start_ledger(&staging).and_then(|()| fs::rename(&staging, shard));
    if born.is_err() {
        let _ = fs::remove_dir_all(&staging);
        if shard.is_dir() {
            return Ok(());
        }
    }
    born
}

fn stage(staging: &Path, write: impl FnOnce(&mut BufWriter<File>) -> Result<()>) -> Result<u64> {
    let file = OpenOptions::new()
        .write(true)
        .create_new(true)
        .open(staging)
        .with_context(|| format!("create {}", staging.display()))?;
    let mut writer = BufWriter::new(file);
    write(&mut writer)?;
    writer
        .flush()
        .with_context(|| format!("flush {}", staging.display()))?;
    let metadata = fs::metadata(staging).with_context(|| format!("stat {}", staging.display()))?;
    Ok(entry_disk_bytes(&metadata))
}

fn staging_path(path: &Path) -> PathBuf {
    static SEQUENCE: AtomicUsize = AtomicUsize::new(0);
    let sequence = SEQUENCE.fetch_add(1, Ordering::Relaxed);
    let mut name = path.as_os_str().to_os_string();
    name.push(format!(
        ".{}.{sequence}{STAGING_SUFFIX}",
        std::process::id()
    ));
    PathBuf::from(name)
}

pub(crate) fn is_staging_file(path: &Path) -> bool {
    path.file_name()
        .and_then(|name| name.to_str())
        .is_some_and(|name| name.ends_with(STAGING_SUFFIX))
}

/// One bounded unit of upkeep for `store`, by whichever writer gets its lock;
/// the others skip. Failures are printed every time and never fail the write.
fn upkeep(store: &Path, limits: StoreLimits) {
    if UpkeepUnit::due(store).is_none() {
        return;
    }
    let lock = match StoreLock::try_acquire(store) {
        Ok(Some(lock)) => lock,
        Ok(None) => return,
        Err(error) => {
            eprintln!("Rumoca cache: cannot lock {}: {error}", store.display());
            return;
        }
    };
    // What is due is decided again under the lock: the unit seen before it
    // may have been done by the process that held the lock until now.
    let unit = match UpkeepUnit::due(store) {
        None => Ok(()),
        Some(UpkeepUnit::Trim) => trim_next_shard(store, &lock),
        Some(UpkeepUnit::Legacy(legacy)) => {
            remove_legacy_entries(&legacy, LEGACY_REMOVALS_PER_PUBLISH).inspect_err(|_| {
                stamp(&store.join(LEGACY_RETRY_STAMP));
            })
        }
        Some(UpkeepUnit::Check) => check_store(store, limits, &lock).inspect_err(|_| {
            // A store that cannot be checked costs one attempt per interval,
            // not one per write.
            stamp(&store.join(CHECK_STAMP));
        }),
    };
    if let Err(error) = unit {
        eprintln!(
            "Rumoca cache upkeep under {} failed: {error:#}",
            store.display()
        );
    }
}

/// The one unit of upkeep a store needs next, read from its state files.
enum UpkeepUnit {
    Trim,
    Legacy(PathBuf),
    Check,
}

impl UpkeepUnit {
    fn due(store: &Path) -> Option<Self> {
        if store.join(TRIM_STATE).exists() {
            return Some(Self::Trim);
        }
        let legacy = legacy_store(store).filter(|legacy| {
            legacy.exists() && !stamped_within(&store.join(LEGACY_RETRY_STAMP), CHECK_INTERVAL)
        });
        if let Some(legacy) = legacy {
            return Some(Self::Legacy(legacy));
        }
        (!stamped_within(&store.join(CHECK_STAMP), CHECK_INTERVAL)).then_some(Self::Check)
    }
}

fn legacy_store(store: &Path) -> Option<PathBuf> {
    if store.file_name().and_then(|name| name.to_str()) != Some(STORE_DIR) {
        return None;
    }
    store.parent().map(|root| root.join(LEGACY_STORE_DIR))
}

pub(crate) fn shard_dirs(store: &Path) -> impl Iterator<Item = PathBuf> + '_ {
    CacheFamily::ALL.into_iter().flat_map(move |family| {
        let dir = family.dir(store).path;
        (0..SHARDS_PER_FAMILY).map(move |shard| dir.join(format!("{shard:02x}")))
    })
}

/// Add up the shard ledgers, rebuilding a few lost ones, and start a trim when
/// the store is over `max_bytes`. While lost ledgers remain the check is not
/// stamped, so the next publish rebuilds a few more.
fn check_store(store: &Path, limits: StoreLimits, lock: &StoreLock) -> Result<()> {
    let StoreLimits {
        max_bytes,
        target_bytes,
    } = limits;
    for family in CacheFamily::ALL {
        remove_abandoned_shard_staging(family.dir(store).path())?;
    }
    let mut total = 0u64;
    let mut lost = Vec::new();
    for shard in shard_dirs(store).filter(|shard| shard.is_dir()) {
        let mark = LedgerMark::read(&shard, lock)
            .with_context(|| format!("read ledger in {}", shard.display()))?;
        match mark.total {
            Some(bytes) => total = total.saturating_add(bytes),
            None => lost.push((shard, mark)),
        }
    }
    let remaining = lost.len().saturating_sub(LEDGER_REBUILDS_PER_PUBLISH);
    for (shard, mark) in lost.into_iter().take(LEDGER_REBUILDS_PER_PUBLISH) {
        total = total.saturating_add(rework_shard(&shard, &mark, None, lock)?);
    }
    if total > max_bytes {
        let keep_ppm = u64::try_from(
            u128::from(target_bytes) * u128::from(PARTS_PER_MILLION) / u128::from(total),
        )
        .unwrap_or(PARTS_PER_MILLION);
        write_trim_state(store, &TrimState { next: 0, keep_ppm })?;
        eprintln!(
            "Rumoca cache: {total} bytes under {} is over its {max_bytes}-byte limit; \
             trimming each shard to {keep_ppm} ppm",
            store.display()
        );
    }
    if remaining == 0 || total > max_bytes {
        stamp(&store.join(CHECK_STAMP));
    }
    Ok(())
}

/// A shard being born lives under a staging name in its family directory for
/// a moment; one left by a writer that died is removed once it is old.
fn remove_abandoned_shard_staging(family: &Path) -> io::Result<()> {
    let Some(listing) = present(fs::read_dir(family))? else {
        return Ok(());
    };
    let now = SystemTime::now();
    for entry in listing {
        let path = entry?.path();
        if !is_staging_file(&path) {
            continue;
        }
        let Some(metadata) = present(fs::symlink_metadata(&path))? else {
            continue;
        };
        let abandoned = now
            .duration_since(metadata.modified()?)
            .is_ok_and(|age| age > ABANDONED_STAGING_AGE);
        if abandoned && metadata.is_dir() {
            present(fs::remove_dir_all(&path))?;
        } else if abandoned {
            present(fs::remove_file(&path))?;
        }
    }
    Ok(())
}

struct TrimState {
    next: usize,
    keep_ppm: u64,
}

fn read_trim_state(store: &Path) -> Option<TrimState> {
    let raw = fs::read_to_string(store.join(TRIM_STATE)).ok()?;
    let (next, keep_ppm) = raw.trim().split_once(' ')?;
    Some(TrimState {
        next: next.parse().ok()?,
        keep_ppm: keep_ppm.parse().ok()?,
    })
}

fn write_trim_state(store: &Path, state: &TrimState) -> io::Result<()> {
    let temp = store.join(format!(
        "{TRIM_STATE}.{}{STAGING_SUFFIX}",
        std::process::id()
    ));
    let written = fs::write(&temp, format!("{} {}\n", state.next, state.keep_ppm))
        .and_then(|()| fs::rename(&temp, store.join(TRIM_STATE)));
    if written.is_err() {
        let _ = fs::remove_file(&temp);
    }
    written
}

/// Trim the shard the running trim has reached, then move on. A shard that
/// fails is reported and skipped, so one bad shard cannot stall the trim.
/// After the last shard the trim ends and the next publish checks again.
fn trim_next_shard(store: &Path, lock: &StoreLock) -> Result<()> {
    let Some(state) = read_trim_state(store) else {
        // A damaged state file: end this trim, and let the next check decide.
        present(fs::remove_file(store.join(TRIM_STATE)))?;
        return Ok(());
    };
    let shard = shard_dirs(store).nth(state.next);
    let trimmed = match shard.as_deref().filter(|shard| shard.is_dir()) {
        Some(shard) => LedgerMark::read(shard, lock)
            .map_err(anyhow::Error::from)
            .and_then(|mark| rework_shard(shard, &mark, Some(state.keep_ppm), lock))
            .with_context(|| format!("trim {}", shard.display()))
            .map(|_| ()),
        None => Ok(()),
    };
    let next = state.next + 1;
    if next >= CacheFamily::ALL.len() * SHARDS_PER_FAMILY {
        present(fs::remove_file(store.join(TRIM_STATE)))?;
        let _ = fs::remove_file(store.join(CHECK_STAMP));
    } else {
        write_trim_state(store, &TrimState { next, ..state })?;
    }
    trimmed
}

/// Measure one shard, delete abandoned staging files and access markers whose
/// entry is gone, and with `keep_ppm` remove its least recently used entries
/// until it holds that share of what it held. The result becomes the shard's
/// checkpoint, which keeps everything published since `mark`.
fn rework_shard(
    shard: &Path,
    mark: &LedgerMark,
    keep_ppm: Option<u64>,
    lock: &StoreLock,
) -> Result<u64> {
    let now = SystemTime::now();
    let mut entries = Vec::new();
    let mut markers = Vec::new();
    let mut total = 0u64;
    let listing = fs::read_dir(shard).with_context(|| format!("list {}", shard.display()))?;
    for entry in listing {
        let path = entry?.path();
        let Some(metadata) = present(fs::symlink_metadata(&path))? else {
            continue;
        };
        if !metadata.is_file() {
            continue;
        }
        if is_staging_file(&path) {
            let abandoned = now
                .duration_since(metadata.modified()?)
                .is_ok_and(|age| age > ABANDONED_STAGING_AGE);
            if abandoned {
                present(fs::remove_file(&path))?;
            }
            continue;
        }
        if let Some(entry) = access_marker_entry(&path) {
            markers.push((path, entry));
            continue;
        }
        if is_cache_bookkeeping_file(&path) {
            continue;
        }
        let bytes = entry_disk_bytes(&metadata);
        total = total.saturating_add(bytes);
        entries.push((path, bytes, metadata.modified()?));
    }
    // A reader that used an entry just as a trim removed it leaves a marker
    // behind. A marker removed here by mistake, because its entry was
    // published while the shard was being listed, only costs the entry its
    // last-used time until it is next read.
    for (marker, entry) in markers {
        if !entry.is_file() {
            present(fs::remove_file(&marker))?;
        }
    }
    if let Some(keep_ppm) = keep_ppm {
        let keep =
            u64::try_from(u128::from(total) * u128::from(keep_ppm) / u128::from(PARTS_PER_MILLION))
                .unwrap_or(total);
        for entry in &mut entries {
            if let Some(accessed) = read_cache_file_access(&entry.0) {
                entry.2 = accessed;
            }
        }
        entries.sort_by(|left, right| left.2.cmp(&right.2).then_with(|| left.0.cmp(&right.0)));
        for (path, bytes, _) in &entries {
            if total <= keep {
                break;
            }
            // An entry that cannot be removed still counts.
            if remove_cache_file_and_metadata(path).is_ok() {
                total -= bytes;
            }
        }
    }
    cache_ledger::write_checkpoint(shard, total, mark, lock)
        .with_context(|| format!("write ledger in {}", shard.display()))?;
    Ok(total)
}

/// Remove up to `budget` files of the old flat layout, reading each directory
/// as a stream so a huge one is never listed whole, and the layout's
/// directories once they are empty.
fn remove_legacy_entries(legacy: &Path, budget: usize) -> Result<()> {
    let mut budget = budget;
    if remove_some(legacy, &mut budget)? {
        present(fs::remove_dir(legacy))?;
    }
    Ok(())
}

/// `true` when `dir` was emptied.
fn remove_some(dir: &Path, budget: &mut usize) -> io::Result<bool> {
    let Some(listing) = present(fs::read_dir(dir))? else {
        return Ok(true);
    };
    for entry in listing {
        if *budget == 0 {
            return Ok(false);
        }
        let entry = entry?;
        let path = entry.path();
        if entry.file_type()?.is_dir() {
            if !remove_some(&path, budget)? {
                return Ok(false);
            }
            present(fs::remove_dir(&path))?;
        } else {
            present(fs::remove_file(&path))?;
            *budget -= 1;
        }
    }
    Ok(true)
}

fn stamped_within(stamp: &Path, interval: Duration) -> bool {
    fs::metadata(stamp)
        .and_then(|metadata| metadata.modified())
        .ok()
        .and_then(|modified| modified.elapsed().ok())
        .is_some_and(|age| age < interval)
}

fn stamp(path: &Path) {
    if let Err(error) = fs::write(path, []) {
        eprintln!("Rumoca cache: cannot write {}: {error}", path.display());
    }
}

/// The store's size as its shard ledgers count it, or `None` while a shard's
/// ledger is lost.
#[cfg(test)]
pub(crate) fn store_total(store: &Path) -> Option<u64> {
    let lock = StoreLock::acquire(store).expect("store lock");
    shard_dirs(store)
        .filter(|shard| shard.is_dir())
        .map(|shard| LedgerMark::read(&shard, &lock).expect("ledger").total)
        .sum()
}

#[cfg(test)]
#[path = "cache_store_tests.rs"]
mod tests;
