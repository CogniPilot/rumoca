use super::*;
use crate::msl_tools::common::write_pretty_json;
use rumoca_sim::sim_trace_compare::{
    TraceRandomOpKind, TraceTermination, compare_model_traces, load_trace_json,
};
use std::path::PathBuf;

/// Limits with blocks of `block_bytes` and no disk reserve.
fn limits(block_bytes: usize) -> Limits {
    Limits {
        block_bytes,
        disk_reserve: 0,
    }
}

fn json<T: Serialize>(value: &T) -> String {
    serde_json::to_string(value).expect("serializes")
}

fn meta(name: &str, variability: &str) -> SimTraceVariableMeta {
    serde_json::from_value(serde_json::json!({ "name": name, "variability": variability }))
        .expect("metadata")
}

/// A small trace with a missing sample, metadata for a channel it has and
/// for one it has not, and optionally a certification profile and (with it)
/// the experiment it ran under, the model's own end of the run and its
/// required channels, so a round trip
/// covers every optional field present and absent.
fn small_trace(profile: Option<TraceCertificationProfile>) -> SimTrace {
    SimTrace {
        required_channels: profile
            .as_ref()
            .map(|_| vec!["x".to_string(), "y[1]".to_string()])
            .unwrap_or_default(),
        experiment: profile
            .as_ref()
            .map(|_| rumoca_sim::sim_trace_compare::TraceExperiment {
                start_time: 0.0,
                stop_time: 1.5,
            }),
        model_name: Some("Small".to_string()),
        times: vec![0.0, 0.5, 1.0, 1.5],
        names: vec!["x".to_string(), "y[1]".to_string(), "y[2]".to_string()],
        data: vec![
            vec![Some(1.0), Some(-2.5e-310), None, Some(4.0)],
            vec![Some(0.1), Some(0.2), Some(0.3), Some(1e300)],
            vec![None, None, Some(0.0), Some(-0.0)],
        ],
        variable_meta: Some(vec![meta("y[2]", "discrete"), meta("gone", "continuous")]),
        termination: profile.as_ref().map(|_| TraceTermination {
            time: 1.5,
            message: "End condition reached".to_string(),
        }),
        certification_profile: profile,
    }
}

fn spill(dir: &Path) -> PathBuf {
    dir.join("trace_spill")
}

/// The entries of a directory, which a spill never adds to.
fn entries(dir: &Path) -> usize {
    names(dir).len()
}

fn names(dir: &Path) -> Vec<String> {
    std::fs::read_dir(dir).map_or_else(
        |_| Vec::new(),
        |entries| {
            entries
                .map(|entry| {
                    entry
                        .expect("spill entry")
                        .file_name()
                        .to_string_lossy()
                        .into_owned()
                })
                .collect()
        },
    )
}

#[test]
fn a_cached_pretty_trace_round_trips_as_exact_compact_json() {
    let profiles = [
        None,
        Some(TraceCertificationProfile::stochastic(vec![
            TraceRandomOpKind::RandomResult,
        ])),
    ];
    for profile in profiles {
        let temp = tempfile::tempdir().expect("tempdir");
        let trace = small_trace(profile);
        let original = temp.path().join("original.json");
        write_pretty_json(&original, &trace).expect("write trace");

        let store = TraceStore::from_trace_json(&original, &spill(temp.path())).expect("store");
        let rewritten = temp.path().join("rewritten.json");
        std::fs::hard_link(&original, &rewritten).expect("materialize a cached trace");
        store.write_trace_json(&rewritten).expect("write store");

        let original_bytes = std::fs::read(&original).expect("original");
        let rewritten_bytes = std::fs::read(&rewritten).expect("rewritten");
        assert_eq!(original_bytes, serde_json::to_vec_pretty(&trace).unwrap());
        assert_eq!(rewritten_bytes, serde_json::to_vec(&trace).unwrap());
        assert!(rewritten_bytes.len() < original_bytes.len());
        let compact = TraceStore::from_trace_json(&rewritten, &spill(temp.path())).expect("reload");
        assert_eq!(json(&compact), json(&store));
        // A projection carries the metadata of its own channels only, and of
        // the required channels only those its trace does not record (here
        // none).
        let projected = store.project(&store.names).expect("project");
        let expected = SimTrace {
            variable_meta: Some(vec![meta("y[2]", "discrete")]),
            required_channels: Vec::new(),
            ..trace
        };
        assert_eq!(json(&projected), json(&expected));
    }
}

#[test]
fn a_projection_keeps_its_channels_metadata_in_the_trace_order() {
    let temp = tempfile::tempdir().expect("tempdir");
    let path = temp.path().join("trace.json");
    write_pretty_json(&path, &small_trace(None)).expect("write trace");
    let store = TraceStore::from_trace_json(&path, &spill(temp.path())).expect("store");

    let projected = store
        .project(&["y[2]".to_string(), "x".to_string()])
        .expect("project");

    assert_eq!(projected.names, ["y[2]", "x"]);
    assert_eq!(projected.data[0], vec![None, None, Some(0.0), Some(-0.0)]);
    assert_eq!(
        json(&projected.variable_meta),
        json(&Some(vec![meta("y[2]", "discrete")]))
    );
    assert!(store.project(&["missing".to_string()]).is_err());
}

const CSV: &str = "\"time\",x,\"y[1]\",y[2]\n\
                   0,1,2,3\n\
                   not-a-time,9,9,9\n\
                   0.1,1.5,nan,\n\
                   0.2,2,2.5,3.5\n\
                   0.3,,4,5\n\
                   0.4,1e300,-2.5e-310,0\n";

#[test]
fn a_csv_reads_the_same_across_every_block_boundary() {
    let temp = tempfile::tempdir().expect("tempdir");
    let csv = temp.path().join("result.csv");
    std::fs::write(&csv, CSV).expect("write CSV");
    let expected = SimTrace {
        required_channels: Vec::new(),
        experiment: None,
        model_name: Some("M".to_string()),
        times: vec![0.0, 0.1, 0.2, 0.3, 0.4],
        names: vec!["x".to_string(), "y[1]".to_string(), "y[2]".to_string()],
        data: vec![
            vec![Some(1.0), Some(1.5), Some(2.0), None, Some(1e300)],
            vec![Some(2.0), None, Some(2.5), Some(4.0), Some(-2.5e-310)],
            vec![Some(3.0), None, Some(3.5), Some(5.0), Some(0.0)],
        ],
        variable_meta: None,
        certification_profile: None,
        termination: None,
    };
    // Blocks of one, two and three rows, and one block for everything.
    for block_bytes in [1, 96, 144, 1 << 20] {
        let store =
            TraceStore::from_omc_csv_with("M", &csv, &spill(temp.path()), limits(block_bytes))
                .expect("store");
        assert_eq!(
            json(&store.project(&store.names).expect("project")),
            json(&expected),
            "blocks of {block_bytes} bytes"
        );
    }
}

/// SPEC_0050's row rule holds wherever the block boundaries fall, for a CSV
/// read as it streams and for a cached trace normalized from its store.
#[test]
fn the_settled_row_rule_holds_across_block_boundaries() {
    let temp = tempfile::tempdir().expect("tempdir");
    let csv = temp.path().join("settled.csv");
    std::fs::write(
        &csv,
        "time,y\n0.298,1\n0.3,1\n0.3,0\n0.2999999999999999,0\n0.304,0\n",
    )
    .expect("write CSV");
    let cached = temp.path().join("cached.json");
    write_pretty_json(
        &cached,
        &SimTrace {
            required_channels: Vec::new(),
            experiment: None,
            model_name: Some("Clocked".to_string()),
            times: vec![0.298, 0.3, 0.3, 0.299_999_999_999_999_9, 0.304],
            names: vec!["y".to_string()],
            data: vec![vec![Some(1.0), Some(1.0), Some(0.0), Some(0.0), Some(0.0)]],
            variable_meta: None,
            certification_profile: None,
            termination: None,
        },
    )
    .expect("write cached trace");
    let kept = vec![Some(1.0), Some(1.0), Some(0.0), Some(0.0)];
    for block_bytes in [1, 32, 48, 1 << 20] {
        let read = TraceStore::from_omc_csv_with(
            "Clocked",
            &csv,
            &spill(temp.path()),
            limits(block_bytes),
        )
        .expect("read CSV");
        assert_eq!(read.times, vec![0.298, 0.3, 0.3, 0.304]);
        assert_eq!(
            read.project(&read.names).expect("project").data,
            vec![kept.clone()]
        );

        let store = TraceStore::from_trace_json(&cached, &spill(temp.path())).expect("store");
        let normalized = store
            .normalized_with(&spill(temp.path()), limits(block_bytes))
            .expect("normalize")
            .expect("a row is dropped");
        assert_eq!(normalized.times, vec![0.298, 0.3, 0.3, 0.304]);
        assert_eq!(
            normalized.project(&normalized.names).expect("project").data,
            vec![kept.clone()]
        );
        assert!(
            read.normalized(&spill(temp.path()))
                .expect("normalize")
                .is_none()
        );
    }
}

#[test]
fn a_spill_is_never_visible_and_leaves_nothing_behind() {
    let temp = tempfile::tempdir().expect("tempdir");
    let csv = temp.path().join("result.csv");
    std::fs::write(&csv, CSV).expect("write CSV");
    let regressed = temp.path().join("regressed.csv");
    std::fs::write(&regressed, "time,y\n0.3,1\n0.2999999999999999,1\n").expect("write CSV");

    let store = TraceStore::from_omc_csv("M", &csv, &spill(temp.path())).expect("store");
    let live = names(&spill(temp.path()));
    // Unix unlinks the spill as soon as it is created. Windows deletes it when
    // its one handle closes, and lists it until then.
    #[cfg(unix)]
    assert!(
        live.is_empty(),
        "a live store's spill is already unlinked: {live:?}"
    );
    #[cfg(not(unix))]
    assert!(
        matches!(live.as_slice(), [name] if name.starts_with(".tmp")),
        "a live store holds exactly its one delete-on-close spill: {live:?}"
    );
    drop(store);
    assert_eq!(
        entries(&spill(temp.path())),
        0,
        "a dropped store leaves nothing"
    );
    let error = TraceStore::from_omc_csv("M", &regressed, &spill(temp.path()))
        .err()
        .expect("regression");
    assert!(
        format!("{error:#}").contains("without a proven settled same-instant row"),
        "{error:#}"
    );
    assert_eq!(
        entries(&spill(temp.path())),
        0,
        "a failed build leaves nothing"
    );
}

#[cfg(unix)]
#[test]
fn a_trace_too_large_for_the_disk_fails_with_that_reason() {
    let temp = tempfile::tempdir().expect("tempdir");
    let csv = temp.path().join("result.csv");
    std::fs::write(&csv, CSV).expect("write CSV");
    let no_room = Limits {
        block_bytes: 1 << 20,
        disk_reserve: u64::MAX / 4,
    };

    let error = TraceStore::from_omc_csv_with("M", &csv, &spill(temp.path()), no_room)
        .err()
        .expect("no disk to spare");

    let message = format!("{error:#}");
    assert!(
        message.contains("trace too large for this runner's disk"),
        "{message}"
    );
    assert_eq!(entries(&spill(temp.path())), 0);
}

/// Reference and candidate traces exercising the comparator's cross-channel
/// rules: an array whose information-free element takes its siblings' floor,
/// a discrete channel, and a channel only one trace has.
fn comparison_pair() -> (SimTrace, SimTrace) {
    let times = (0..41).map(|i| f64::from(i) * 0.025).collect::<Vec<_>>();
    let wave = |scale: f64, shift: f64| -> Vec<Option<f64>> {
        times
            .iter()
            .map(|t| Some(scale * (6.0 * t).sin() + shift))
            .collect()
    };
    let flat = |value: f64| times.iter().map(|_| Some(value)).collect::<Vec<_>>();
    let names = ["a[1]", "a[2]", "a[3]", "d", "s", "only_here"]
        .map(String::from)
        .to_vec();
    let omc = SimTrace {
        required_channels: Vec::new(),
        experiment: None,
        model_name: Some("Pair".to_string()),
        times: times.clone(),
        names: names[..5].to_vec(),
        data: vec![
            wave(2.0, 0.0),
            wave(1.0, 3.0),
            flat(0.0),
            flat(1.0),
            wave(0.5, 0.2),
        ],
        variable_meta: Some(vec![meta("d", "discrete")]),
        certification_profile: None,
        termination: None,
    };
    let rumoca = SimTrace {
        required_channels: Vec::new(),
        experiment: None,
        model_name: Some("Pair".to_string()),
        times: times.clone(),
        names,
        data: vec![
            wave(2.01, 0.0),
            wave(1.0, 3.05),
            flat(1e-4),
            flat(1.0),
            wave(0.45, 0.2),
            flat(7.0),
        ],
        variable_meta: Some(vec![meta("d", "discrete")]),
        certification_profile: None,
        termination: None,
    };
    (rumoca, omc)
}

#[test]
fn a_stored_comparison_is_the_whole_comparison_at_every_batch_size() {
    let temp = tempfile::tempdir().expect("tempdir");
    let (rumoca, omc) = comparison_pair();
    let (rumoca_path, omc_path) = (
        temp.path().join("rumoca.json"),
        temp.path().join("omc.json"),
    );
    write_pretty_json(&rumoca_path, &rumoca).expect("write rumoca");
    write_pretty_json(&omc_path, &omc).expect("write omc");
    let whole = compare_model_traces(
        "Pair",
        &load_trace_json(&rumoca_path).expect("load rumoca"),
        &load_trace_json(&omc_path).expect("load omc"),
        None,
    )
    .expect("whole comparison");
    let rumoca = TraceStore::from_trace_json(&rumoca_path, &spill(temp.path())).expect("store");
    let omc = TraceStore::from_trace_json(&omc_path, &spill(temp.path())).expect("store");

    // One closure per batch, a few per batch, and one batch for everything.
    for budget in [0, 2_000, BATCH_BYTES] {
        let stored = compare_stored_traces("Pair", &rumoca, &omc, None, budget)
            .expect("spills read")
            .expect("stored comparison");
        assert_eq!(json(&stored), json(&whole), "budget {budget}");
    }
}

#[cfg(target_os = "linux")]
/// The test the memory bound is measured in, run in a child process of its
/// own so no other test's allocations count.
const PEAK_TEST: &str = "msl_tools::omc_simulation_reference::trace_store::tests::a_large_trace_is_compared_in_bounded_memory";
#[cfg(target_os = "linux")]
/// The child is told where the trace is by an extra argument, a directory
/// with this name; to libtest it is one more test-name filter, matching none.
const PEAK_DIR_NAME: &str = "trace-store-peak";
#[cfg(target_os = "linux")]
/// Channels and rows of the large trace: 8M samples, which a whole trace
/// holds in 128 MB and a whole comparison in twice that.
const PEAK_CHANNELS: usize = 400;
#[cfg(target_os = "linux")]
const PEAK_ROWS: usize = 20_000;
#[cfg(target_os = "linux")]
/// The most the comparison may grow the child's resident memory by.
const PEAK_GROWTH_LIMIT_MB: u64 = 64;

/// A large OpenModelica CSV is read, written as its trace JSON, read back
/// as both sides and compared, growing the process by no more than a few
/// batches: never by the trace. Linux only: it reads the kernel's peak
/// resident counter.
#[cfg(target_os = "linux")]
#[test]
fn a_large_trace_is_compared_in_bounded_memory() {
    let child_dir = std::env::args()
        .skip(1)
        .map(PathBuf::from)
        .find(|arg| arg.file_name().is_some_and(|name| name == PEAK_DIR_NAME) && arg.is_dir());
    if let Some(dir) = child_dir {
        let growth = peak_growth_comparing(&dir);
        println!("PEAK_GROWTH_MB={growth}");
        return;
    }
    let temp = tempfile::tempdir().expect("tempdir");
    let dir = temp.path().join(PEAK_DIR_NAME);
    std::fs::create_dir(&dir).expect("create the child's directory");
    write_large_csv(&dir.join("large.csv"));
    let output = std::process::Command::new(std::env::current_exe().expect("test binary"))
        .args(["--exact", PEAK_TEST, "--nocapture", "--test-threads=1"])
        .arg(&dir)
        .output()
        .expect("run the measuring child");
    let stdout = String::from_utf8_lossy(&output.stdout);
    assert!(
        output.status.success(),
        "child failed:\n{stdout}\n{}",
        String::from_utf8_lossy(&output.stderr)
    );
    let growth = stdout
        .lines()
        .find_map(|line| line.split("PEAK_GROWTH_MB=").nth(1))
        .and_then(|value| value.trim().parse::<u64>().ok())
        .unwrap_or_else(|| panic!("child reported no peak:\n{stdout}"));
    assert!(
        growth < PEAK_GROWTH_LIMIT_MB,
        "comparing grew the process by {growth} MB, over {PEAK_GROWTH_LIMIT_MB} MB"
    );
}

#[cfg(target_os = "linux")]
fn write_large_csv(path: &Path) {
    let mut out = BufWriter::new(File::create(path).expect("create CSV"));
    write!(out, "time").expect("write");
    for channel in 0..PEAK_CHANNELS {
        write!(out, ",c[{channel}]").expect("write");
    }
    writeln!(out).expect("write");
    for row in 0..PEAK_ROWS {
        let t = row as f64 * 1e-4;
        write!(out, "{t}").expect("write");
        for channel in 0..PEAK_CHANNELS {
            write!(out, ",{}", ((channel + 1) as f64 * t).sin()).expect("write");
        }
        writeln!(out).expect("write");
    }
    out.flush().expect("flush");
}

#[cfg(target_os = "linux")]
/// Resident-memory growth, in MB, of reading, writing and comparing the
/// large trace, from the kernel's peak counter reset just before.
fn peak_growth_comparing(dir: &Path) -> u64 {
    std::fs::write("/proc/self/clear_refs", "5").expect("reset the peak resident counter");
    let start = status_kb("VmRSS");
    let spill_dir = spill(dir);
    let small_blocks = limits(4 << 20);
    let omc =
        TraceStore::from_omc_csv_with("Large", &dir.join("large.csv"), &spill_dir, small_blocks)
            .expect("read CSV");
    let trace = dir.join("large.json");
    omc.write_trace_json(&trace).expect("write trace JSON");
    drop(omc);
    let rumoca = TraceStore::from_trace_json(&trace, &spill_dir).expect("read rumoca side");
    let omc = TraceStore::from_trace_json(&trace, &spill_dir).expect("read omc side");
    compare_stored_traces("Large", &rumoca, &omc, None, 8 << 20)
        .expect("spills read")
        .expect("comparison");
    (status_kb("VmHWM").saturating_sub(start)) >> 10
}

#[cfg(target_os = "linux")]
fn status_kb(field: &str) -> u64 {
    std::fs::read_to_string("/proc/self/status")
        .expect("process status")
        .lines()
        .find_map(|line| line.strip_prefix(&format!("{field}:")))
        .and_then(|value| value.trim().trim_end_matches("kB").trim().parse().ok())
        .unwrap_or_else(|| panic!("no {field} in /proc/self/status"))
}

/// A trace JSON of the wrong shape is refused with what was expected, at the
/// trace, at its data and at a column.
#[test]
fn a_malformed_trace_json_names_what_it_expected() {
    let temp = tempfile::tempdir().expect("tempdir");
    let cases = [
        ("[]", "struct SimTrace"),
        (
            r#"{"times": [0.0], "names": ["x"], "data": 5}"#,
            "a sequence of data columns",
        ),
        (
            r#"{"times": [0.0], "names": ["x"], "data": [5]}"#,
            "a data column",
        ),
    ];
    for (text, expected) in cases {
        let path = temp.path().join("malformed.json");
        std::fs::write(&path, text).expect("write JSON");
        let error = TraceStore::from_trace_json(&path, &spill(temp.path()))
            .err()
            .expect("a malformed trace is refused");
        assert!(format!("{error:#}").contains(expected), "{text}: {error:#}");
    }
}

#[test]
fn termination_round_trips_separately_from_the_requested_experiment() {
    let temp = tempfile::tempdir().expect("tempdir");
    let path = temp.path().join("terminated.json");
    let mut trace = small_trace(None);
    trace.experiment = Some(TraceExperiment {
        start_time: 0.0,
        stop_time: 2.0,
    });
    let mut saved = serde_json::json!(trace);
    saved["termination"] = serde_json::json!({"time": 1.5, "message": "end"});
    write_pretty_json(&path, &saved).expect("write trace");
    let store = TraceStore::from_trace_json(&path, &spill(temp.path())).expect("store");
    assert_eq!(serde_json::json!(store), saved);
}
