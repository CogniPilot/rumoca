//! SPEC_0040 SOLVE-C57 and MLS §8.6: the generated component refreshes a
//! clock-partition intermediate in the issued order before the owner that
//! reads it, on the reader's clock only, and never commits it.
//!
//! Each case steps the fmi3 Co-Simulation component every 0.05 s for 1.0 s
//! and compares three variables at those points, bit for bit, with expected
//! values each case writes as a formula: a producer, a reader `r`, and the
//! intermediate `k` it reads at the same tick. Each formula was checked
//! against the `rumoca sim` trace of its model when the case was written; the
//! cases do not run the simulation. A stale read lags one tick. The clocked
//! pass runs once per tick, as the runtime solves a clock partition once per
//! tick: the driver counts the walks the component performs.

use super::*;

/// The expected `(a, r, k)` at t = 0.05 i, i = 0..=20.
type Trace = [(f64, f64, i64); 21];

fn assert_component_trace(
    source: &str,
    model: &str,
    names: [&str; 3],
    expected: &Trace,
    walks: usize,
    refreshes: usize,
) {
    let work = tempdir().unwrap();
    let compiled = rumoca::Compiler::new()
        .model(model)
        .compile_str(source, &format!("{model}.mo"))
        .unwrap();
    let out = work.path().join("out");
    rumoca::compile_packaged_target(&compiled, model, "fmi3", out.clone()).unwrap();
    let root = out.join(model);
    count_walks(&root.join("sources/model.c"));
    let xml = fs::read_to_string(root.join("modelDescription.xml")).unwrap();
    let reference = |name: &str| {
        lifecycle::attribute(
            xml.split_once(&format!("name=\"{name}\"")).unwrap().1,
            "valueReference",
        )
    };
    let rows = expected
        .iter()
        .map(|(a, r, k)| format!("{{{a:?}, {r:?}, {k}}}"))
        .collect::<Vec<_>>()
        .join(", ");
    let driver = work.path().join("driver.c");
    fs::write(
        &driver,
        DRIVER
            .replace(
                "@IDENTIFIER@",
                lifecycle::attribute(&xml, "modelIdentifier"),
            )
            .replace("@TOKEN@", lifecycle::attribute(&xml, "instantiationToken"))
            .replace("@A@", reference(names[0]))
            .replace("@R@", reference(names[1]))
            .replace("@K@", reference(names[2]))
            .replace("@EXPECTED@", &rows)
            .replace("@WALKS@", &walks.to_string())
            .replace("@REFRESHES@", &refreshes.to_string()),
    )
    .unwrap();
    let binary = work.path().join("test-clock-intermediates");
    let headers =
        workspace_root().join("crates/rumoca-phase-codegen/src/templates/fmi-ls-wasm/fmi3-headers");
    checked_output(
        Command::new("cc")
            .args(["-std=c11", "-Wall", "-Wextra", "-Werror"])
            .arg(format!("-I{}", headers.display()))
            .args(lifecycle::source_units(&root))
            .arg(driver)
            .args(["-lm", "-o"])
            .arg(&binary),
        "build clock intermediate fixture",
    );
    checked_output(&mut Command::new(binary), &format!("check {model}"));
}

/// Count each clocked walk, and each intermediate refresh within one, in
/// globals the driver reads.
fn count_walks(implementation: &std::path::Path) {
    let source = fs::read_to_string(implementation).unwrap();
    let walk = "    memcpy(m->rmc_walk_y, m->y, sizeof m->y);";
    // Declared ahead of the walk, the first function that counts.
    let walk_function = "static RMC_EVENT_FRAME fmi3Status rmc_clock_walk(";
    assert_eq!(
        source.matches(walk).count(),
        1,
        "one walk in {}",
        implementation.display()
    );
    assert_eq!(source.matches(walk_function).count(), 1);
    let refresh = "        double ivalues[";
    let counted = source
        .replace(walk, &format!("    ++rmc_walks;\n{walk}"))
        .replace(refresh, &format!("        ++rmc_refreshes;\n{refresh}"))
        .replace(
            walk_function,
            &format!("unsigned long rmc_walks = 0, rmc_refreshes = 0;\n{walk_function}"),
        );
    fs::write(implementation, counted).unwrap();
}

/// `k` is defined for all time from `a`, which a 0.1 s clock advances, and
/// `r` reads it on a 0.2 s clock at the same tick: 2, 4, 6, ...
#[test]
fn generated_fmi_refreshes_clock_intermediates_before_their_readers() {
    let expected: Trace = std::array::from_fn(|i| {
        let a = (i / 2 + 1) as f64;
        let r = (2 * (i / 4) + 2) as f64;
        (a, r, a as i64 + 1)
    });
    assert_component_trace(
        TICK_REFRESH,
        "TickRefresh",
        ["a", "r", "k"],
        &expected,
        11,
        6,
    );
}

/// Thirty-three links `k_i = integer(r_{i-1}) + 1`, each read by its own
/// owner on one clock: one more link than the event iteration's round cap.
/// Walked in the issued order the tick settles once, exactly; a component
/// that left the chain to its rounds would advance one link per round and
/// stop at the cap instead.
#[test]
fn generated_fmi_walks_a_chain_deeper_than_the_round_cap() {
    let expected: Trace = std::array::from_fn(|i| {
        let r0 = (i / 2 + 1) as f64;
        (r0, r0 + 33.0, r0 as i64 + 33)
    });
    assert_component_trace(
        &deep_chain(33),
        "DeepChain",
        ["r0", "r33", "k33"],
        &expected,
        11,
        33 * 11,
    );
}

/// An intermediate that reads time, `k = integer(10 time + 0.25)`, read by a
/// sampled `r` on each tick and by `a` at a state event (x > 0.27) between
/// ticks. The walk runs on ticks only, so the state event reads `k` as the
/// event iteration settles it, and the clocked pass still counts one per
/// tick. `k` changes between output points, at t = 0.075 + 0.1 n.
#[test]
fn generated_fmi_walks_on_ticks_only_when_an_intermediate_reads_time() {
    let expected: Trace = std::array::from_fn(|i| {
        let a = if i >= 6 { 2.0 } else { 0.0 };
        (a, (i / 2) as f64, (i / 2) as i64)
    });
    assert_component_trace(TIME_READ, "TimeRead", ["a", "r", "k"], &expected, 11, 11);
}

const TIME_READ: &str = r#"
model TimeRead
  Real x(start = 0, fixed = true);
  discrete Real a(start = 0, fixed = true);
  discrete Real r(start = 0, fixed = true);
  Integer k;
equation
  der(x) = 1;
  k = integer(10 * time + 0.25);
  when sample(0, 0.1) then
    r = k;
  end when;
  when x > 0.27 then
    a = k;
  end when;
end TimeRead;
"#;

fn deep_chain(links: usize) -> String {
    let mut source =
        String::from("model DeepChain\n  discrete Real r0(start = 0, fixed = true);\n");
    for i in 1..=links {
        source.push_str(&format!(
            "  discrete Real r{i}(start = 0, fixed = true);\n  Integer k{i};\n"
        ));
    }
    source.push_str("equation\n  when sample(0, 0.1) then\n    r0 = pre(r0) + 1;\n  end when;\n");
    for i in 1..=links {
        source.push_str(&format!(
            "  k{i} = integer(r{}) + 1;\n  when sample(0, 0.1) then\n    r{i} = k{i};\n  end when;\n",
            i - 1
        ));
    }
    source.push_str("end DeepChain;\n");
    source
}

const TICK_REFRESH: &str = r#"
model TickRefresh
  discrete Real a(start = 0, fixed = true);
  discrete Real r(start = 0, fixed = true);
  Integer k;
equation
  when sample(0, 0.1) then
    a = pre(a) + 1;
  end when;
  k = integer(a) + 1;
  when sample(0, 0.2) then
    r = k;
  end when;
end TickRefresh;
"#;

const DRIVER: &str = r#"
#define FMI3_FUNCTION_PREFIX @IDENTIFIER@_
#include "fmi3Functions.h"
#include <stdio.h>
#include <stdlib.h>

#define CHECK(ok) do { if (!(ok)) { fprintf(stderr, "check failed at %d\n", __LINE__); exit(1); } } while (0)

extern unsigned long rmc_walks, rmc_refreshes;
static const struct { double a, r; long long k; } expected[21] = { @EXPECTED@ };

int main(void) {
    fmi3Instance m = fmi3InstantiateCoSimulation("cs", "@TOKEN@", NULL, false, false,
        false, false, NULL, 0, NULL, NULL, NULL);
    CHECK(m);
    CHECK(fmi3EnterInitializationMode(m, false, 0, 0, true, 1.0) == fmi3OK);
    CHECK(fmi3ExitInitializationMode(m) == fmi3OK);
    const fmi3ValueReference reals[] = {@A@, @R@};
    const fmi3ValueReference integers[] = {@K@};
    double time = 0;
    for (int i = 0; i <= 20; ++i) {
        double values[2];
        fmi3Int64 k[1];
        CHECK(fmi3GetFloat64(m, reals, 2, values, 2) == fmi3OK);
        CHECK(fmi3GetInt64(m, integers, 1, k, 1) == fmi3OK);
        if (values[0] != expected[i].a || values[1] != expected[i].r || k[0] != expected[i].k) {
            fprintf(stderr, "t=%.17g: a=%g r=%g k=%lld, expected a=%g r=%g k=%lld\n", time,
                values[0], values[1], (long long)k[0], expected[i].a, expected[i].r, expected[i].k);
            return 1;
        }
        if (i == 20) break;
        bool event, terminate, early;
        double last;
        CHECK(fmi3DoStep(m, time, 0.05, false, &event, &terminate, &early, &last) == fmi3OK);
        CHECK(!terminate);
        time = last;
    }
    /* One clocked walk per tick over [0, 1]. */
    if (rmc_walks != @WALKS@) {
        fprintf(stderr, "%lu clocked walks, expected @WALKS@\n", rmc_walks);
        return 1;
    }
    /* An intermediate refreshes only on a tick of a clock that reads it. */
    if (rmc_refreshes != @REFRESHES@) {
        fprintf(stderr, "%lu intermediate refreshes, expected @REFRESHES@\n", rmc_refreshes);
        return 1;
    }
    fmi3FreeInstance(m);
    return 0;
}
"#;

/// A walk step that faults returns at once. Its status reaches the caller
/// only after the coordinates are restored, so a fault never leaves the
/// work image in the instance. (A faulting step ends the FMI step in Error,
/// after which the interface exposes no state to observe, so the order is
/// pinned in the generated source.)
#[test]
fn generated_fmi_restores_the_coordinates_before_reporting_a_walk_status() {
    let compiled = rumoca::Compiler::new()
        .model("TickRefresh")
        .compile_str(TICK_REFRESH, "TickRefresh.mo")
        .unwrap();
    let files = rumoca::render_target_files(&compiled, "TickRefresh", "fmi3", None).unwrap();
    let implementation = &files
        .iter()
        .find(|file| file.path == "sources/model.c")
        .unwrap()
        .content;
    let call = "fmi3Status status = rmc_clock_walk(m, gvalues);";
    assert_eq!(implementation.matches(call).count(), 1);
    let (before, after) = implementation.split_once(call).unwrap();
    assert!(before.ends_with(
        "    for (size_t k = 0; k < m->rmc_override_count; ++k) {\n        long memory = rmc_root_memory[m->rmc_override_root[k]];\n        if (memory >= 0) m->p[memory] = m->rmc_override_value[k];\n    }\n    "
    ));
    assert!(before.contains(
        "    memcpy(m->rmc_walk_y, m->y, sizeof m->y);\n    memcpy(m->rmc_walk_p, m->p, sizeof m->p);\n"
    ));
    assert!(after.starts_with(
        "\n    memcpy(m->y, m->rmc_walk_y, sizeof m->y);\n    memcpy(m->p, m->rmc_walk_p, sizeof m->p);\n    if (status != fmi3OK) return status;\n"
    ));
}

/// An unclocked `when x >= 0` sets `b` at the state event t = 0.2, where the
/// 0.2 s clock ticks, and the tick reads `k = integer(b) + 1`. The two share
/// one event, and the simulation solves its equations together (the
/// suite_core row `time_event_at_a_clock_tick`), so that tick already reads
/// b = 5: r = 6 from 0.2 on. A walk that ran before the unclocked owners
/// settled would read b = 0 and hold r = 1 until the tick at 0.4.
#[test]
fn generated_fmi_tick_reads_an_unclocked_owner_of_the_same_instant() {
    let expected: Trace = std::array::from_fn(|i| match i {
        0..4 => (0.0, 1.0, 1),
        4..8 => (5.0, 6.0, 6),
        _ => (5.0, 11.0, 6),
    });
    assert_component_trace(
        STATE_AND_TICK,
        "StateAndTick",
        ["b", "r", "k"],
        &expected,
        6,
        6,
    );
}

const STATE_AND_TICK: &str = r#"
model StateAndTick
  Real x(start = -0.2, fixed = true);
  discrete Real b(start = 0, fixed = true);
  discrete Real r(start = 0, fixed = true);
  Integer k;
equation
  der(x) = 1;
  when x >= 0 then
    b = pre(b) + 5;
  end when;
  k = integer(b) + 1;
  when sample(0, 0.2) then
    r = k + pre(b);
  end when;
end StateAndTick;
"#;

/// The same reader where a time relation switches `b` at 0.4, on a tick. The
/// component observes a scheduled instant that coincides with a tick on its
/// pre-event side, so `b` would switch one tick late and the intermediate
/// would carry the late value into `r`. The profile refuses the model rather
/// than print that trace.
#[test]
fn generated_fmi_refuses_an_intermediate_read_on_a_tick_at_a_time_event() {
    let compiled = rumoca::Compiler::new()
        .model("EventAndTick")
        .compile_str(EVENT_AND_TICK, "EventAndTick.mo")
        .unwrap();
    let work = tempdir().unwrap();
    let error =
        rumoca::compile_packaged_target(&compiled, "EventAndTick", "fmi3", work.path().join("out"))
            .expect_err("the profile refuses the model");
    let message = format!("{error:#}");
    assert!(
        message.contains("coincides with a scheduled time event"),
        "{message}"
    );
}

const EVENT_AND_TICK: &str = r#"
model EventAndTick
  Real x(start = 0, fixed = true);
  discrete Real b(start = 0, fixed = true);
  discrete Real r(start = 0, fixed = true);
  Integer k;
equation
  der(x) = 1;
  when time >= 0.4 then
    b = pre(b) + 5;
  end when;
  k = integer(b) + 1;
  when sample(0, 0.2) then
    r = k;
  end when;
end EventAndTick;
"#;
