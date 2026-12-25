//! A running byte total for one cache shard, so the size check reads one small
//! file per shard instead of walking every cache entry.
//!
//! Every entry is published through [`record_and_rename`], which adds the
//! entry's size to its shard's ledger before the entry appears, both under the
//! ledger's lock. An entry that is already there is left alone and not counted
//! again, so processes that miss the same file at once count it once. Upkeep,
//! one process at a time under the store's [`StoreLock`], marks a shard's
//! ledger, measures or trims the shard without blocking writers, and then
//! replaces the ledger with its result plus every record appended since the
//! mark. Each lock on a ledger itself is held only to read or rewrite that one
//! file, or to publish one entry.
//!
//! Nothing can be missed: a file published before the mark was renamed before
//! the mark was read, so the walk sees it, and one published after the mark is
//! carried as a record. A file can be counted twice, and a process killed
//! between the two steps of a publish leaves a record without a file, so the
//! ledger can only overcount, which brings the next prune forward.
//!
//! That holds for a killed process, not for a machine that loses power:
//! nothing here is synced, so an entry's rename can survive while its record
//! does not, and the ledger then misses that entry until the next trim or
//! `cache prune` measures its shard.

use std::fs::{self, File, OpenOptions, TryLockError};
use std::io::{self, Write};
use std::path::Path;

const LEDGER_FILE: &str = ".rumoca-size-ledger";
const LEDGER_LOCK_FILE: &str = ".rumoca-size-ledger.lock";
const STORE_LOCK_FILE: &str = ".rumoca-size-ledger.store-lock";
const CHECKPOINT_PREFIX: &str = "total ";
const RECORD_PREFIX: &str = "+";

/// An operating-system file lock, released when dropped or when the process
/// exits, so a crashed owner never leaves it held.
struct FileLock(File);

impl FileLock {
    fn open(root: &Path, name: &str) -> io::Result<File> {
        fs::create_dir_all(root)?;
        OpenOptions::new()
            .create(true)
            .write(true)
            .truncate(false)
            .open(root.join(name))
    }

    fn exclusive(root: &Path, name: &str) -> io::Result<Self> {
        let file = Self::open(root, name)?;
        file.lock()?;
        Ok(Self(file))
    }
}

impl Drop for FileLock {
    fn drop(&mut self) {
        let _ = self.0.unlock();
    }
}

/// The right to rewrite a store's ledgers: only one process does upkeep or an
/// explicit prune at a time, so a shard's ledger is replaced by nobody else
/// between a [`LedgerMark`] and its [`write_checkpoint`].
pub(crate) struct StoreLock {
    _held: FileLock,
}

impl StoreLock {
    /// Wait for any running upkeep, as an explicit `cache prune` does.
    pub(crate) fn acquire(store: &Path) -> io::Result<Self> {
        FileLock::exclusive(store, STORE_LOCK_FILE).map(|held| Self { _held: held })
    }

    /// `None` while another process holds it: upkeep is left to that process
    /// instead of waiting for it.
    pub(crate) fn try_acquire(store: &Path) -> io::Result<Option<Self>> {
        let file = FileLock::open(store, STORE_LOCK_FILE)?;
        match file.try_lock() {
            Ok(()) => Ok(Some(Self {
                _held: FileLock(file),
            })),
            Err(TryLockError::WouldBlock) => Ok(None),
            Err(TryLockError::Error(error)) => Err(error),
        }
    }
}

/// The ledger as a prune found it before walking the cache.
pub(crate) struct LedgerMark {
    /// The ledger's total, or `None` when it is missing or damaged and the
    /// prune's walk has to rebuild it.
    pub(crate) total: Option<u64>,
    len: usize,
    prefix: blake3::Hash,
}

impl LedgerMark {
    pub(crate) fn read(root: &Path, _lock: &StoreLock) -> io::Result<Self> {
        let _lock = FileLock::exclusive(root, LEDGER_LOCK_FILE)?;
        let raw = read_ledger(root)?;
        Ok(Self {
            total: parse_ledger(&raw),
            len: raw.len(),
            prefix: blake3::hash(&raw),
        })
    }
}

/// Start the ledger of a shard that holds nothing yet: `dir` is the shard's
/// directory before it is moved into place, so no entry can be in it.
pub(crate) fn start_ledger(dir: &Path) -> io::Result<()> {
    OpenOptions::new()
        .write(true)
        .create_new(true)
        .open(dir.join(LEDGER_FILE))?
        .write_all(format!("{CHECKPOINT_PREFIX}0\n").as_bytes())
}

/// Count `bytes` for the finished `temp` file in `shard`'s ledger and move it
/// to `path`, unless an entry is already there: that one stays, `temp` is
/// removed and nothing is counted. A failed publish is skipped, not repaired:
/// the temporary file is removed and the next compile misses this entry.
pub(crate) fn record_and_rename(
    shard: &Path,
    bytes: u64,
    temp: &Path,
    path: &Path,
) -> io::Result<()> {
    let published = append_and_rename(shard, bytes, temp, path);
    if !matches!(published, Ok(true)) {
        let _ = fs::remove_file(temp);
    }
    published.map(|_| ())
}

/// `false` when `path` already held an entry. The lock is exclusive, so of
/// several writers of one entry exactly one finds it missing.
fn append_and_rename(shard: &Path, bytes: u64, temp: &Path, path: &Path) -> io::Result<bool> {
    let _lock = FileLock::exclusive(shard, LEDGER_LOCK_FILE)?;
    if path.is_file() {
        return Ok(false);
    }
    OpenOptions::new()
        .create(true)
        .append(true)
        .open(shard.join(LEDGER_FILE))?
        .write_all(format!("{RECORD_PREFIX}{bytes}\n").as_bytes())?;
    fs::rename(temp, path)?;
    Ok(true)
}

/// Replace the ledger with the `total` a prune measured after `mark`, keeping
/// every record appended since. A ledger that no longer starts with what was
/// marked was replaced outside a prune; it is removed, so the next check
/// rebuilds it instead of trusting a total that could miss entries.
pub(crate) fn write_checkpoint(
    root: &Path,
    total: u64,
    mark: &LedgerMark,
    _lock: &StoreLock,
) -> io::Result<()> {
    let _lock = FileLock::exclusive(root, LEDGER_LOCK_FILE)?;
    let raw = read_ledger(root)?;
    let since_mark = raw
        .get(..mark.len)
        .filter(|prefix| blake3::hash(prefix) == mark.prefix)
        .and_then(|_| raw.get(mark.len..));
    let Some(since_mark) = since_mark else {
        return match fs::remove_file(root.join(LEDGER_FILE)) {
            Err(error) if error.kind() != io::ErrorKind::NotFound => Err(error),
            _ => Ok(()),
        };
    };
    let temp = root.join(format!("{LEDGER_FILE}.{}.tmp", std::process::id()));
    let mut ledger = format!("{CHECKPOINT_PREFIX}{total}\n").into_bytes();
    ledger.extend_from_slice(since_mark);
    let written = fs::write(&temp, ledger).and_then(|()| fs::rename(&temp, root.join(LEDGER_FILE)));
    if written.is_err() {
        let _ = fs::remove_file(&temp);
    }
    written
}

/// The ledger's bytes, kept as bytes so a mark's length and prefix stay exact
/// even when the file is damaged.
fn read_ledger(root: &Path) -> io::Result<Vec<u8>> {
    match fs::read(root.join(LEDGER_FILE)) {
        Err(error) if error.kind() == io::ErrorKind::NotFound => Ok(Vec::new()),
        read => read,
    }
}

/// A ledger is one checkpoint line followed by one line per published file.
fn parse_ledger(raw: &[u8]) -> Option<u64> {
    let raw = std::str::from_utf8(raw).ok()?;
    if !raw.ends_with('\n') {
        return None;
    }
    let mut lines = raw.lines();
    let checkpoint = lines
        .next()?
        .strip_prefix(CHECKPOINT_PREFIX)?
        .parse::<u64>()
        .ok()?;
    lines.try_fold(checkpoint, |total, line| {
        total.checked_add(line.strip_prefix(RECORD_PREFIX)?.parse::<u64>().ok()?)
    })
}

/// The ledger's own files, which are not cache entries.
pub(crate) fn is_ledger_file(path: &Path) -> bool {
    path.file_name()
        .and_then(|name| name.to_str())
        .is_some_and(|name| name.starts_with(LEDGER_FILE))
}

#[cfg(test)]
pub(crate) fn ledger_total(shard: &Path) -> Option<u64> {
    let lock = StoreLock::acquire(shard).expect("store lock");
    LedgerMark::read(shard, &lock).expect("read ledger").total
}

#[cfg(test)]
mod tests {
    use super::*;

    fn publish(root: &Path, name: &str, bytes: u64) -> io::Result<()> {
        let temp = root.join(format!("{name}.tmp"));
        fs::write(&temp, b"x")?;
        record_and_rename(root, bytes, &temp, &root.join(name))
    }

    fn checkpoint(root: &Path, total: u64) {
        let lock = StoreLock::acquire(root).expect("store lock");
        let mark = LedgerMark::read(root, &lock).expect("mark");
        write_checkpoint(root, total, &mark, &lock).expect("checkpoint");
    }

    #[test]
    fn a_missing_or_damaged_ledger_reads_as_unknown() {
        let temp = tempfile::tempdir().expect("tempdir");
        let root = temp.path();
        assert_eq!(ledger_total(root), None);

        // Records without a checkpoint, as on a cache written before the
        // ledger existed and then published to once.
        publish(root, "a.bin", 5).expect("publish");
        assert_eq!(ledger_total(root), None);

        for damaged in [
            "",
            "total 5",
            "total x\n",
            "total 5\n+3\n+\n",
            "total 5\n7\n",
        ] {
            assert_eq!(parse_ledger(damaged.as_bytes()), None, "{damaged:?}");
        }
        fs::write(root.join(LEDGER_FILE), [0xff, b'\n']).expect("binary ledger");
        assert_eq!(ledger_total(root), None);

        // A damaged ledger is still marked exactly: a checkpoint keeps what was
        // published after the mark.
        let lock = StoreLock::acquire(root).expect("store lock");
        let mark = LedgerMark::read(root, &lock).expect("mark");
        publish(root, "b.bin", 7).expect("publish");
        write_checkpoint(root, 30, &mark, &lock).expect("checkpoint");
        drop(lock);
        assert_eq!(ledger_total(root), Some(37));
    }

    #[test]
    fn publishes_add_to_the_last_checkpoint() {
        let temp = tempfile::tempdir().expect("tempdir");
        let root = temp.path();
        checkpoint(root, 100);

        publish(root, "a.bin", 5).expect("publish a");
        publish(root, "b.bin", 7).expect("publish b");

        assert_eq!(ledger_total(root), Some(112));
        assert!(root.join("a.bin").exists());
        checkpoint(root, 12);
        assert_eq!(ledger_total(root), Some(12));
    }

    #[test]
    fn a_checkpoint_keeps_the_records_published_since_its_mark() {
        let temp = tempfile::tempdir().expect("tempdir");
        let root = temp.path();
        checkpoint(root, 100);
        let lock = StoreLock::acquire(root).expect("store lock");
        let mark = LedgerMark::read(root, &lock).expect("mark");

        // Published while the prune walks the cache, holding only its own lock.
        publish(root, "late.bin", 9).expect("publish during the prune");
        write_checkpoint(root, 40, &mark, &lock).expect("checkpoint");
        drop(lock);

        assert_eq!(ledger_total(root), Some(49));
    }

    #[test]
    fn a_ledger_replaced_outside_a_prune_is_rebuilt_not_trusted() {
        let temp = tempfile::tempdir().expect("tempdir");
        let root = temp.path();
        checkpoint(root, 100);
        let lock = StoreLock::acquire(root).expect("store lock");
        let mark = LedgerMark::read(root, &lock).expect("mark");

        fs::remove_file(root.join(LEDGER_FILE)).expect("deleted by hand");
        for name in ["a.bin", "b.bin", "c.bin"] {
            publish(root, name, 1).expect("publish");
        }
        write_checkpoint(root, 40, &mark, &lock).expect("checkpoint");
        drop(lock);

        assert!(!root.join(LEDGER_FILE).exists());
        assert_eq!(ledger_total(root), None);
    }

    #[test]
    fn a_started_ledger_counts_from_zero_and_cannot_be_started_twice() {
        let temp = tempfile::tempdir().expect("tempdir");
        let root = temp.path();
        start_ledger(root).expect("start");
        assert_eq!(ledger_total(root), Some(0));
        publish(root, "a.bin", 5).expect("publish");
        assert!(start_ledger(root).is_err());
        assert_eq!(ledger_total(root), Some(5));
    }

    fn publish_many(root: &Path, thread: u64) {
        for file in 0..50 {
            publish(root, &format!("{thread}-{file}.bin"), thread + 1).expect("publish");
        }
    }

    #[test]
    fn concurrent_publishes_are_all_counted() {
        let temp = tempfile::tempdir().expect("tempdir");
        let root = temp.path();
        checkpoint(root, 0);

        std::thread::scope(|scope| {
            for thread in 0..8u64 {
                scope.spawn(move || publish_many(root, thread));
            }
        });

        let expected = (1..=8u64).map(|bytes| bytes * 50).sum::<u64>();
        assert_eq!(ledger_total(root), Some(expected));
    }

    #[test]
    fn an_entry_that_is_already_there_is_kept_and_not_counted_again() {
        let temp = tempfile::tempdir().expect("tempdir");
        let root = temp.path();
        checkpoint(root, 0);
        publish(root, "a.bin", 5).expect("first publish");

        let staged = root.join("a.bin.tmp");
        fs::write(&staged, b"second").expect("stage");
        record_and_rename(root, 9, &staged, &root.join("a.bin")).expect("second publish");

        assert_eq!(ledger_total(root), Some(5));
        assert_eq!(fs::read(root.join("a.bin")).expect("entry"), b"x");
        assert!(!staged.exists());
    }

    #[test]
    fn a_failed_rename_skips_the_write_and_removes_its_temporary_file() {
        let temp = tempfile::tempdir().expect("tempdir");
        let root = temp.path();
        let staged = root.join("a.bin.tmp");
        fs::write(&staged, b"xyz").expect("stage");
        let missing_dir = root.join("missing").join("a.bin");

        assert!(record_and_rename(root, 3, &staged, &missing_dir).is_err());
        assert!(!staged.exists());
        assert!(!missing_dir.exists());
    }

    #[test]
    fn one_upkeep_at_a_time_and_publishers_never_wait_for_it() {
        let temp = tempfile::tempdir().expect("tempdir");
        let root = temp.path();
        let lock = StoreLock::try_acquire(root).expect("lock").expect("free");
        assert!(StoreLock::try_acquire(root).expect("lock").is_none());
        publish(root, "a.bin", 1).expect("a publish does not wait for upkeep");
        drop(lock);
        assert!(StoreLock::try_acquire(root).expect("lock").is_some());
    }

    #[test]
    fn ledger_files_are_recognised_as_bookkeeping() {
        let root = Path::new("/cache");
        assert!(is_ledger_file(&root.join(LEDGER_FILE)));
        assert!(is_ledger_file(&root.join(LEDGER_LOCK_FILE)));
        assert!(is_ledger_file(&root.join(STORE_LOCK_FILE)));
        assert!(is_ledger_file(&root.join(format!("{LEDGER_FILE}.42.tmp"))));
        assert!(!is_ledger_file(&root.join("source-roots")));
    }
}
