use super::*;

fn publish(dir: &FamilyDir, key: &str, bytes: usize) -> PathBuf {
    publish_cache_entry(dir, key, |writer| {
        writer.write_all(&vec![b'x'; bytes])?;
        Ok(())
    })
    .expect("publish")
}

fn walked_total(store: &Path) -> u64 {
    crate::cache::cache_status(Some(store))
        .expect("status")
        .total_bytes
}

/// Run upkeep with test limits until no trim is running, as writers would
/// one publish at a time. Returns the number of units it took.
fn upkeep_until_settled(store: &Path, max_bytes: u64, target_bytes: u64) -> usize {
    let _ = fs::remove_file(store.join(CHECK_STAMP));
    let limits = StoreLimits {
        max_bytes,
        target_bytes,
    };
    let mut units = 0;
    loop {
        upkeep(store, limits);
        units += 1;
        if !store.join(TRIM_STATE).exists() {
            return units;
        }
    }
}

#[test]
fn a_published_entry_lands_in_its_shard_and_is_counted_without_a_scan() {
    let temp = tempfile::tempdir().expect("tempdir");
    let store = temp.path();
    let dir = CacheFamily::ParsedFiles.dir(store);

    let path = publish(&dir, "abc", 10);

    assert_eq!(path, dir.entry_path("abc"));
    assert_eq!(path.parent().map(Path::parent), Some(Some(dir.path())));
    assert!(cache_access_marker(&path).exists());
    let shard = path.parent().expect("shard");
    // The shard was born with its ledger at zero.
    assert_eq!(cache_ledger::ledger_total(shard), Some(walked_total(store)));
    assert_eq!(store_total(store), Some(walked_total(store)));
}

/// Writers racing to create the same shards never leave one without a ledger,
/// so no shard needs a scan after it is born.
#[test]
fn shards_born_under_concurrent_writers_all_have_exact_ledgers() {
    let temp = tempfile::tempdir().expect("tempdir");
    let store = temp.path();
    let dir = CacheFamily::ParsedFiles.dir(store);

    std::thread::scope(|scope| {
        for writer in 0..8 {
            let dir = &dir;
            scope.spawn(move || publish_many(dir, writer, 100));
        }
    });

    assert_eq!(store_total(store), Some(walked_total(store)));
    let strays = fs::read_dir(dir.path())
        .expect("family")
        .map(|entry| entry.expect("entry").path())
        .filter(|path| is_staging_file(path))
        .count();
    assert_eq!(strays, 0);
}

#[test]
fn a_failed_write_is_skipped_and_leaves_nothing_behind() {
    let temp = tempfile::tempdir().expect("tempdir");
    let store = temp.path();
    let dir = CacheFamily::ParsedFiles.dir(store);

    let failed = publish_cache_entry(&dir, "abc", |_| anyhow::bail!("serializer failed"));

    assert!(failed.is_err());
    let shard = dir.entry_path("abc");
    let shard = shard.parent().expect("shard");
    let left = fs::read_dir(shard)
        .expect("shard")
        .map(|entry| entry.expect("entry").path())
        .filter(|path| !is_cache_bookkeeping_file(path))
        .collect::<Vec<_>>();
    assert!(left.is_empty(), "{left:?}");
}

#[test]
fn a_lost_shard_ledger_costs_one_shard_scan() {
    let temp = tempfile::tempdir().expect("tempdir");
    let store = temp.path();
    let dir = CacheFamily::ParsedFiles.dir(store);
    let first = publish(&dir, "first", 10);
    let first_shard = first.parent().expect("shard").to_path_buf();
    let other = (0..64)
        .map(|index| format!("other-{index}"))
        .find(|key| dir.entry_path(key).parent() != Some(first_shard.as_path()))
        .expect("a key in another shard");
    publish(&dir, &other, 20);
    let total = walked_total(store);

    fs::remove_file(first_shard.join(".rumoca-size-ledger")).expect("lose a ledger");
    assert_eq!(store_total(store), None);

    upkeep_until_settled(store, u64::MAX, u64::MAX);

    assert_eq!(store_total(store), Some(total));
    assert!(first.exists());
}

#[test]
fn a_store_over_its_limit_is_trimmed_one_shard_at_a_time_to_its_target() {
    let temp = tempfile::tempdir().expect("tempdir");
    let store = temp.path();
    let dir = CacheFamily::ParsedFiles.dir(store);
    for index in 0..400 {
        publish(&dir, &format!("entry-{index}"), 10);
    }
    let total = walked_total(store);
    let unit = total / 400;
    let (max, target) = (total - 1, total / 2);

    let units = upkeep_until_settled(store, max, target);

    // One check, then one unit per shard of every family.
    assert_eq!(units, 1 + CacheFamily::ALL.len() * SHARDS_PER_FAMILY);
    let after = walked_total(store);
    assert_eq!(store_total(store), Some(after));
    // Each shard keeps its share; rounding keeps at most one extra entry each.
    assert!(
        after <= target + SHARDS_PER_FAMILY as u64 * unit,
        "{after} > {target}"
    );
    assert!(after >= target / 2, "{after} trimmed far below {target}");
}

#[test]
fn a_trim_removes_abandoned_staging_files_and_keeps_fresh_ones() {
    let temp = tempfile::tempdir().expect("tempdir");
    let store = temp.path();
    let dir = CacheFamily::ParsedFiles.dir(store);
    let entry = publish(&dir, "abc", 10);
    let shard = entry.parent().expect("shard");
    let abandoned = shard.join("abc.bin.1.0.tmp");
    let fresh = shard.join("abc.bin.2.0.tmp");
    fs::write(&abandoned, b"half").expect("abandoned");
    fs::write(&fresh, b"half").expect("fresh");
    File::options()
        .write(true)
        .open(&abandoned)
        .and_then(|file| file.set_modified(SystemTime::now() - Duration::from_secs(2 * 60 * 60)))
        .expect("age");

    let lock = StoreLock::acquire(store).expect("lock");
    let mark = LedgerMark::read(shard, &lock).expect("mark");
    let total = rework_shard(shard, &mark, None, &lock).expect("rework");

    assert!(!abandoned.exists());
    assert!(fresh.exists());
    // Staging files are never counted: only the published entry is.
    assert_eq!(
        total,
        crate::cache::entry_disk_bytes(&fs::metadata(&entry).expect("entry"))
    );
}

#[test]
fn old_flat_entries_are_removed_a_bounded_number_per_publish() {
    let temp = tempfile::tempdir().expect("tempdir");
    let store = temp.path().join(STORE_DIR);
    let legacy = temp.path().join(LEGACY_STORE_DIR).join("parsed-files");
    fs::create_dir_all(&legacy).expect("legacy");
    for index in 0..600 {
        fs::write(legacy.join(format!("{index}.bin")), b"x").expect("legacy entry");
    }
    let dir = CacheFamily::ParsedFiles.dir(&store);

    publish(&dir, "new", 10);
    let left = fs::read_dir(&legacy).expect("legacy").count();
    assert_eq!(left, 600 - LEGACY_REMOVALS_PER_PUBLISH);

    publish(&dir, "newer", 10);
    publish(&dir, "newest", 10);
    assert!(!temp.path().join(LEGACY_STORE_DIR).exists());
    assert!(dir.entry_path("new").exists());
}

#[test]
fn a_store_not_named_as_the_cache_store_never_touches_its_neighbours() {
    let temp = tempfile::tempdir().expect("tempdir");
    let store = temp.path().join("custom");
    let neighbour = temp.path().join(LEGACY_STORE_DIR);
    fs::create_dir_all(&neighbour).expect("neighbour");
    fs::write(neighbour.join("keep.bin"), b"x").expect("neighbour entry");

    publish(&CacheFamily::ParsedFiles.dir(&store), "abc", 10);

    assert!(neighbour.join("keep.bin").exists());
}

/// Eight writers publish into a store already over its limit. Their own
/// publishes run the upkeep, one bounded unit each, so the store shrinks while
/// they write and is under the limit once their upkeep settles. Writes during
/// a trim can overshoot by about shards × writers × entry size, which these
/// tiny limits feel and the real 2 GiB headroom does not. The ledgers never
/// count less than the disk holds.
#[test]
fn many_writers_bring_a_store_over_its_limit_back_under_it() {
    let temp = tempfile::tempdir().expect("tempdir");
    let store = temp.path();
    let seed = CacheFamily::ParsedFiles.dir(store);
    for index in 0..800 {
        publish(&seed, &format!("seed-{index}"), 10);
    }
    let total = walked_total(store);
    let limits = StoreLimits {
        max_bytes: total / 2,
        target_bytes: total * 2 / 5,
    };
    let dir = FamilyDir { limits, ..seed };
    let _ = fs::remove_file(store.join(CHECK_STAMP));

    std::thread::scope(|scope| {
        for writer in 0..8 {
            let dir = &dir;
            scope.spawn(move || publish_many(dir, writer, 200));
        }
    });
    let after_writes = walked_total(store);
    settle(store, limits);

    let after = walked_total(store);
    assert!(
        after < after_writes,
        "no trim while writing: {after_writes}"
    );
    assert!(
        after <= limits.max_bytes,
        "{after} still over {}",
        limits.max_bytes
    );
    let counted = store_total(store).expect("all ledgers known");
    assert!(counted >= after, "ledgers undercount: {counted} < {after}");
}

/// Processes that miss the same files at once, as parallel tests on a cold
/// cache do, each publish them. The disk holds every entry once, so the
/// ledgers must count it once: counted per writer, a store far under its limit
/// would look over it and a trim would delete good entries.
#[test]
fn writers_of_the_same_entries_count_each_once_and_start_no_trim() {
    let temp = tempfile::tempdir().expect("tempdir");
    let store = temp.path();
    let dir = CacheFamily::ParsedFiles.dir(store);

    std::thread::scope(|scope| {
        for _ in 0..8 {
            scope.spawn(|| publish_shared(&dir, 200));
        }
    });

    let on_disk = walked_total(store);
    assert_eq!(store_total(store), Some(on_disk));
    // The store holds half its limit; eight times that would be over it.
    let units = upkeep_until_settled(store, on_disk * 2, on_disk);
    assert_eq!(units, 1, "a trim ran on a store under its limit");
    assert_eq!(walked_total(store), on_disk);
}

/// An entry that is already there is kept, so a reader that cannot use one
/// removes it, and the next publish of that key writes it anew.
#[test]
fn a_discarded_entry_is_replaced_by_the_next_publish_and_a_kept_one_is_not() {
    let temp = tempfile::tempdir().expect("tempdir");
    let dir = CacheFamily::ParsedFiles.dir(temp.path());
    let path = publish(&dir, "entry", 10);
    assert!(cache_access_marker(&path).exists());

    assert_eq!(publish(&dir, "entry", 30), path);
    assert_eq!(fs::read(&path).expect("kept").len(), 10);

    discard_cache_entry(&path);
    assert!(!path.exists());
    assert!(!cache_access_marker(&path).exists());
    publish(&dir, "entry", 30);
    assert_eq!(fs::read(&path).expect("replaced").len(), 30);
}

/// A reader that used an entry just as a trim removed it leaves the entry's
/// access marker behind; measuring the shard removes it and keeps the others.
#[test]
fn measuring_a_shard_removes_access_markers_without_an_entry() {
    let temp = tempfile::tempdir().expect("tempdir");
    let store = temp.path();
    let dir = CacheFamily::ParsedFiles.dir(store);
    let kept = publish(&dir, "kept", 10);
    let shard = kept.parent().expect("shard");
    let orphan = cache_access_marker(&shard.join("gone.bin"));
    fs::write(&orphan, "1").expect("orphan marker");

    let lock = StoreLock::acquire(store).expect("store lock");
    let mark = LedgerMark::read(shard, &lock).expect("mark");
    rework_shard(shard, &mark, None, &lock).expect("measure");

    assert!(!orphan.exists());
    assert!(cache_access_marker(&kept).exists());
    assert!(kept.exists());
}

/// A writer that saw a trim running takes the lock only after another process
/// finished it. That is not a failure: there is nothing left to do.
#[test]
fn a_trim_that_another_process_finished_is_not_an_error() {
    let temp = tempfile::tempdir().expect("tempdir");
    let store = temp.path();
    publish(&CacheFamily::ParsedFiles.dir(store), "entry", 10);
    let lock = StoreLock::acquire(store).expect("store lock");

    assert!(!store.join(TRIM_STATE).exists());
    trim_next_shard(store, &lock).expect("no trim state");
}

/// What the next writers' upkeep does once writes stop: finish the running
/// trim, check again, and trim again while the store is over its limit.
fn settle(store: &Path, limits: StoreLimits) {
    loop {
        if !store.join(TRIM_STATE).exists() {
            let _ = fs::remove_file(store.join(CHECK_STAMP));
            upkeep(store, limits);
            if !store.join(TRIM_STATE).exists() {
                return;
            }
        }
        upkeep(store, limits);
    }
}

/// The same entries whichever writer publishes them.
fn publish_shared(dir: &FamilyDir, count: usize) {
    for index in 0..count {
        publish(dir, &format!("shared-{index}"), 10);
    }
}

fn publish_many(dir: &FamilyDir, writer: usize, count: usize) {
    for index in 0..count {
        publish(dir, &format!("w{writer}-{index}"), 10);
    }
}

fn cache_access_marker(path: &Path) -> PathBuf {
    let mut name = path.as_os_str().to_os_string();
    name.push(".rumoca-access");
    PathBuf::from(name)
}
