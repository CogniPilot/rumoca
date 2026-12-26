//! User instructions per compile phase, from one counted run of the model
//! worker.
//!
//! `perf stat -I` writes the instructions of each slice of the run (about
//! 10 ms each, and a last shorter one), and the worker's progress file says
//! when each phase started and ended. A phase's instructions are the slices
//! inside its window; a slice an edge cuts is shared by time. So a run's
//! total is exact, and a phase is good to one slice at each edge.
//!
//! The worker times its progress on two clocks: the library load on one that
//! starts with the run, everything after it on one that restarts when the
//! model's compile begins. The second is placed at the load's end here. What
//! lies between the two, and between the run's start and the first clock's,
//! is not in the file; [`RunCost::slack_secs`] bounds it.

use anyhow::{Context, Result, bail};
use serde::{Deserialize, Serialize};

/// The event `perf stat` is asked to count.
pub(crate) const PERF_EVENT: &str = "instructions:u";

/// The phase the worker loads the library in, timed on the first clock.
const LOAD_PHASE: &str = "SourceRootLoad";

/// The native build of the lowered model. A model that needs none has no
/// such phase, and it costs nothing.
const BUILD_PHASE: &str = "SimBuild";
/// The phase the worker's simulation-build clock starts with.
const SOLVE_PHASE: &str = "Solve";

/// The worker's own span for one model's compile: from the end of the library
/// load to the DAE, target resolution included.
pub(crate) const COMPILE_SPAN: &str = "Compile";

/// The phases two binaries are compared on, in the order they run.
pub(crate) const COMPARED_PHASES: [&str; 7] = [
    LOAD_PHASE,
    "Instantiate",
    "Typecheck",
    "Flatten",
    "ToDae",
    "Solve",
    BUILD_PHASE,
];

/// What perf writes in place of a count it did not take.
const NOT_COUNTED: &str = "<not counted>";
/// The share of the process's running time a counter ran for, as perf writes
/// it when the counter ran for all of it.
const COUNTED_THROUGHOUT: &str = "100.00";

/// One slice of `perf stat -I` output: the instructions counted up to `end`
/// seconds since the previous slice's end.
#[derive(Debug, Clone, Copy, PartialEq)]
pub(crate) struct Slice {
    pub(crate) end: f64,
    pub(crate) instructions: u64,
}

/// The slices of a `perf stat -I <ms> -x, -e instructions:u` output file.
pub(crate) fn parse_slices(csv: &str) -> Result<Vec<Slice>> {
    let mut slices: Vec<Slice> = Vec::new();
    for (index, line) in csv.lines().enumerate() {
        let line = line.trim();
        if line.is_empty() || line.starts_with('#') {
            continue;
        }
        let number = index + 1;
        let fields: Vec<&str> = line.split(',').collect();
        let [end, count, _unit, event, running, share, ..] = fields.as_slice() else {
            bail!("perf line {number} has fewer than six fields: {line}");
        };
        if *event != PERF_EVENT {
            bail!("perf line {number} counts {event}, not {PERF_EVENT}");
        }
        // The counter must have had the hardware for the whole slice. Where
        // another counter held it for a part, the count is perf's estimate;
        // where it held it throughout, perf writes what it writes for a
        // process that waited, with this share at 0.
        if *share != COUNTED_THROUGHOUT {
            bail!(
                "perf line {number}: the counter ran for {share}% of the time the process did, \
                 not {COUNTED_THROUGHOUT}%, so the slice has no exact count"
            );
        }
        let end: f64 = end
            .parse()
            .with_context(|| format!("perf line {number}: time {end}"))?;
        // `<not counted>` comes in the count's place for a slice in which
        // the counter never ran, which perf says with a running time of 0.
        // With the share above that means the process was waiting, so it
        // ran no instruction. Anything else there (`<not supported>`, or
        // uncounted with a running time) is no count at all.
        let idle = *count == NOT_COUNTED && *running == "0";
        let instructions: u64 = if idle {
            0
        } else {
            count
                .parse()
                .with_context(|| format!("perf line {number}: count {count}"))?
        };
        let previous = slices.last().map_or(0.0, |slice| slice.end);
        if !(end.is_finite() && end > previous) {
            bail!("perf line {number}: time {end} is not after {previous}");
        }
        slices.push(Slice { end, instructions });
    }
    if slices.is_empty() {
        bail!("perf wrote no {PERF_EVENT} slices");
    }
    Ok(slices)
}

/// The instructions between `start` and `end` seconds of the run.
pub(crate) fn instructions_between(slices: &[Slice], start: f64, end: f64) -> f64 {
    let mut previous = 0.0;
    let mut sum = 0.0;
    for slice in slices {
        let from = start.max(previous);
        let to = end.min(slice.end);
        if to > from {
            sum += slice.instructions as f64 * (to - from) / (slice.end - previous);
        }
        previous = slice.end;
    }
    sum
}

/// One line of the worker's `progress.jsonl`, as far as it is read here.
#[derive(Debug, Deserialize)]
struct ProgressEvent {
    phase: String,
    event: String,
    elapsed_secs: f64,
}

/// When one phase ran, in seconds since the run began.
#[derive(Debug, Clone, PartialEq)]
pub(crate) struct Window {
    pub(crate) phase: String,
    pub(crate) start: f64,
    pub(crate) end: f64,
}

/// What a run's progress file says of its phases.
#[derive(Debug, Clone, PartialEq)]
pub(crate) struct Progress {
    /// The phases that ran to their end, in the order they started.
    pub(crate) windows: Vec<Window>,
    /// The phases that started and did not end.
    pub(crate) unfinished: Vec<String>,
    /// When the file's last event was written.
    pub(crate) last_event: f64,
}

/// The phases of a run, from its progress file.
///
/// A phase the worker reports more than one start for (Solve, once per
/// stage) runs from its first start to its first end. A phase that failed or
/// was cut short has no window.
pub(crate) fn phase_windows(progress: &str) -> Result<Progress> {
    let mut events = Vec::new();
    for (index, line) in progress.lines().enumerate() {
        if line.trim().is_empty() {
            continue;
        }
        let event: ProgressEvent = serde_json::from_str(line)
            .with_context(|| format!("progress line {}: {line}", index + 1))?;
        if !(event.elapsed_secs.is_finite() && event.elapsed_secs >= 0.0) {
            bail!("progress line {}: time {}", index + 1, event.elapsed_secs);
        }
        events.push(event);
    }
    let loaded_at = events
        .iter()
        .position(|event| event.phase == LOAD_PHASE && event.event == "completed")
        .with_context(|| format!("the progress file has no completed {LOAD_PHASE}"))?;
    let load_end = events[loaded_at].elapsed_secs;
    if let Some(next) = events.get(loaded_at + 1)
        && next.elapsed_secs >= load_end
    {
        bail!(
            "the first event after {LOAD_PHASE} is at {} s, not before its end at {load_end} s: \
             the worker's progress clock no longer restarts for the model, and this reader \
             places it as if it did",
            next.elapsed_secs
        );
    }

    let mut windows: Vec<Window> = vec![Window {
        phase: LOAD_PHASE.to_string(),
        start: 0.0,
        end: load_end,
    }];
    let mut open: Vec<(String, f64)> = Vec::new();
    let mut last = load_end;
    for event in &events[loaded_at + 1..] {
        let at = load_end + event.elapsed_secs;
        last = last.max(at);
        match event.event.as_str() {
            "started" => {
                let opened = open.iter().any(|(phase, _)| *phase == event.phase);
                let closed = windows.iter().any(|window| window.phase == event.phase);
                if !opened && !closed {
                    open.push((event.phase.clone(), at));
                }
            }
            "completed" => {
                if let Some(index) = open.iter().position(|(phase, _)| *phase == event.phase) {
                    let (phase, start) = open.remove(index);
                    windows.push(Window {
                        phase,
                        start,
                        end: at,
                    });
                }
            }
            _ => {}
        }
    }
    windows.sort_by(|a, b| a.start.total_cmp(&b.start));
    Ok(Progress {
        windows,
        unfinished: open.into_iter().map(|(phase, _)| phase).collect(),
        last_event: last,
    })
}

/// What one compared phase of a run cost.
#[derive(Debug, Clone, Copy, Default, PartialEq, Serialize)]
pub(crate) struct PhaseCost {
    pub(crate) instructions: f64,
    /// How long the phase ran: what says how much its two edges can matter.
    pub(crate) seconds: f64,
}

/// What one counted run cost.
#[derive(Debug, Clone, PartialEq)]
pub(crate) struct RunCost {
    /// The instructions of what the compile-time line times: the worker's
    /// [`COMPILE_SPAN`], and then Solve to the end of the last compared
    /// phase. This is the cost two binaries are compared on. The library
    /// load before it is shared by the models of a worker, and what follows
    /// (the initialization, the simulation) is no compile cost and is not
    /// the same from one run to the next.
    pub(crate) line: u64,
    /// The instructions from the run's start to the end of its last compared
    /// phase.
    pub(crate) total: u64,
    /// Every instruction of the run.
    pub(crate) whole: u64,
    /// The worker's [`COMPILE_SPAN`].
    pub(crate) compile: PhaseCost,
    /// Each compared phase, in [`COMPARED_PHASES`]' order.
    pub(crate) phases: Vec<PhaseCost>,
    /// Seconds from the progress file's last event to the run's end: the
    /// most the phase windows can be early by.
    pub(crate) slack_secs: f64,
}

/// The cost of one run, from its `perf stat -I` output and progress file.
/// A run that did not finish every compared phase up to Solve has none; what
/// happens after the build (initialization, the simulation) does not matter
/// and is in neither the run's `line` nor its `total`.
pub(crate) fn run_cost(perf_csv: &str, progress: &str) -> Result<RunCost> {
    let slices = parse_slices(perf_csv)?;
    let Progress {
        windows,
        unfinished,
        last_event,
    } = phase_windows(progress)?;
    let run_end = slices.last().map_or(0.0, |slice| slice.end);
    let phases = COMPARED_PHASES
        .iter()
        .map(|phase| {
            let Some(window) = windows.iter().find(|window| window.phase == *phase) else {
                let started = unfinished.iter().any(|unfinished| unfinished == phase);
                if *phase == BUILD_PHASE && !started {
                    return Ok(PhaseCost::default());
                }
                bail!("the run did not finish {phase}");
            };
            Ok(PhaseCost {
                instructions: instructions_between(&slices, window.start, window.end),
                seconds: window.end - window.start,
            })
        })
        .collect::<Result<Vec<PhaseCost>>>()?;
    let Some(compile) = windows.iter().find(|window| window.phase == COMPILE_SPAN) else {
        bail!("the run did not finish {COMPILE_SPAN}");
    };
    let compile = PhaseCost {
        instructions: instructions_between(&slices, compile.start, compile.end),
        seconds: compile.end - compile.start,
    };
    let compared_end = windows
        .iter()
        .filter(|window| COMPARED_PHASES.contains(&window.phase.as_str()))
        .fold(0.0_f64, |end, window| end.max(window.end));
    let build_start = windows
        .iter()
        .find(|window| window.phase == SOLVE_PHASE)
        .map_or(compared_end, |window| window.start);
    let build = instructions_between(&slices, build_start, compared_end);
    Ok(RunCost {
        line: (compile.instructions + build).round() as u64,
        total: instructions_between(&slices, 0.0, compared_end).round() as u64,
        whole: slices.iter().map(|slice| slice.instructions).sum(),
        compile,
        phases,
        slack_secs: run_end - last_event,
    })
}

/// The index of the run with the median total, when every run's total is
/// within `tolerance` (a fraction) of the lowest. The totals are the runs'
/// costs of what the compile-time line times. Runs that disagree by more
/// give no result.
pub(crate) fn agreed_run(totals: &[u64], tolerance: f64) -> Option<usize> {
    let lowest = *totals.iter().min()?;
    let highest = *totals.iter().max()?;
    if lowest == 0 || (highest - lowest) as f64 > tolerance * lowest as f64 {
        return None;
    }
    let mut order: Vec<usize> = (0..totals.len()).collect();
    order.sort_by_key(|&index| (totals[index], index));
    Some(order[(order.len() - 1) / 2])
}

#[cfg(test)]
mod tests {
    use super::*;

    /// The output `perf stat -I 10 -x,` wrote for a short command here.
    const PERF: &str = "# started on Fri Dec 25 14:55:36 2026\n\
        \n\
        0.010996435,22455427,,instructions:u,6357922,100.00,,\n\
        0.021894389,65590079,,instructions:u,10894123,100.00,,\n\
        0.032057280,45413250,,instructions:u,8705603,100.00,,\n";

    fn slices(ends_and_counts: &[(f64, u64)]) -> Vec<Slice> {
        ends_and_counts
            .iter()
            .map(|&(end, instructions)| Slice { end, instructions })
            .collect()
    }

    fn event(phase: &str, event: &str, elapsed_secs: f64) -> String {
        format!(
            "{{\"model_name\":\"M\",\"phase\":\"{phase}\",\"event\":\"{event}\",\
             \"elapsed_secs\":{elapsed_secs}}}\n"
        )
    }

    /// A run that loads for 2 s, then on the restarted clock runs each
    /// compared phase for 1 s, one after the other, from 0.5 s. Its Compile
    /// span starts 2 ms after the load and ends with ToDae.
    fn full_progress() -> String {
        let mut progress = event(LOAD_PHASE, "started", 0.0) + &event(LOAD_PHASE, "completed", 2.0);
        progress += "{\"model_name\":\"M\",\"phase\":\"Memory\",\"event\":\"snapshot\",\
                     \"elapsed_secs\":0.001,\"memory\":{\"label\":\"before_model\"}}\n";
        progress += &event("Compile", "started", 0.002);
        for (index, phase) in COMPARED_PHASES[1..].iter().enumerate() {
            let start = 0.5 + index as f64;
            progress += &event(phase, "started", start);
            progress += &event(phase, "completed", start + 1.0);
            if *phase == "ToDae" {
                progress += &event(COMPILE_SPAN, "completed", start + 1.0);
            }
        }
        progress
    }

    #[test]
    fn perf_slices_are_read_with_their_end_times() {
        assert_eq!(
            parse_slices(PERF).unwrap(),
            slices(&[
                (0.010996435, 22455427),
                (0.021894389, 65590079),
                (0.032057280, 45413250),
            ])
        );
    }

    #[test]
    fn a_slice_the_process_waited_through_counts_nothing() {
        let csv = "0.491669037,3874319,,instructions:u,4863281,100.00,,\n\
                   0.502903248,<not counted>,,instructions:u,0,100.00,,\n\
                   0.524900058,1195878,,instructions:u,1991271,100.00,,\n";
        assert_eq!(
            parse_slices(csv).unwrap(),
            slices(&[
                (0.491669037, 3_874_319),
                (0.502903248, 0),
                (0.524900058, 1_195_878),
            ])
        );
    }

    #[test]
    fn a_slice_another_counter_held_the_hardware_in_is_an_error() {
        // What perf wrote here for a busy loop crowded out by 41 events, and
        // a slice it counted for part of the time and scaled up.
        for (count, share) in [("<not counted>", "0.00"), ("3874319", "48.00")] {
            let csv = format!("0.010,{count},,instructions:u,0,{share},,\n");
            let error = parse_slices(&csv).unwrap_err();
            let error = format!("{error:#}");
            assert!(error.contains(&format!("ran for {share}%")), "{error}");
        }
        let error = parse_slices("0.010,3874319,,instructions:u\n").unwrap_err();
        assert!(format!("{error:#}").contains("fewer than six fields"));
    }

    #[test]
    fn a_count_perf_could_not_take_while_the_process_ran_is_an_error() {
        for count in ["<not counted>", "<not supported>"] {
            let running = if count == NOT_COUNTED { "4863281" } else { "0" };
            let csv = format!("0.010,{count},,instructions:u,{running},100.00,,\n");
            let error = parse_slices(&csv).unwrap_err();
            assert!(format!("{error:#}").contains(count), "{error:#}");
        }
    }

    #[test]
    fn another_event_or_no_slices_is_an_error() {
        assert!(parse_slices("0.010,5,,cycles:u,1,100.00,,\n").is_err());
        assert!(parse_slices("# started\n\n").is_err());
        assert!(
            parse_slices("0.020,5,,instructions:u,1,100.00,,\n0.010,5,,instructions:u\n").is_err()
        );
    }

    #[test]
    fn a_window_takes_whole_slices_and_a_time_share_of_cut_ones() {
        let slices = slices(&[(1.0, 100), (2.0, 200), (4.0, 400)]);
        assert_eq!(instructions_between(&slices, 0.0, 4.0), 700.0);
        assert_eq!(instructions_between(&slices, 1.0, 2.0), 200.0);
        // Half of the first slice, the second, and a quarter of the third.
        assert_eq!(
            instructions_between(&slices, 0.5, 2.5),
            50.0 + 200.0 + 100.0
        );
        // Inside one slice, and past the run's end.
        assert_eq!(instructions_between(&slices, 2.5, 3.0), 100.0);
        assert_eq!(instructions_between(&slices, 3.0, 9.0), 200.0);
        assert_eq!(instructions_between(&slices, 5.0, 9.0), 0.0);
    }

    #[test]
    fn windows_that_share_an_edge_split_every_instruction_once() {
        let slices = slices(&[(0.3, 30), (0.7, 50), (1.1, 70)]);
        let parts = instructions_between(&slices, 0.0, 0.45)
            + instructions_between(&slices, 0.45, 0.9)
            + instructions_between(&slices, 0.9, 1.1);
        assert!((parts - 150.0).abs() < 1e-9, "{parts}");
    }

    #[test]
    fn phases_after_the_load_are_placed_on_the_restarted_clock() {
        let progress = phase_windows(&full_progress()).unwrap();
        let (windows, last) = (&progress.windows, progress.last_event);
        assert!(progress.unfinished.is_empty());
        let named: Vec<(&str, f64, f64)> = windows
            .iter()
            .map(|window| (window.phase.as_str(), window.start, window.end))
            .collect();
        assert_eq!(
            named,
            [
                (LOAD_PHASE, 0.0, 2.0),
                (COMPILE_SPAN, 2.002, 6.5),
                ("Instantiate", 2.5, 3.5),
                ("Typecheck", 3.5, 4.5),
                ("Flatten", 4.5, 5.5),
                ("ToDae", 5.5, 6.5),
                ("Solve", 6.5, 7.5),
                ("SimBuild", 7.5, 8.5),
            ]
        );
        assert_eq!(last, 8.5);
    }

    #[test]
    fn a_phase_started_once_per_stage_runs_from_its_first_start_to_its_first_end() {
        let progress = event(LOAD_PHASE, "started", 0.0)
            + &event(LOAD_PHASE, "completed", 2.0)
            + &event("Solve", "started", 1.0)
            + &event("Solve", "started", 1.5)
            + &event("Solve", "completed", 3.0)
            + &event("Solve", "started", 3.5)
            + &event("Solve", "completed", 4.0);
        let progress = phase_windows(&progress).unwrap();
        let (windows, last) = (&progress.windows, progress.last_event);
        assert!(progress.unfinished.is_empty());
        assert_eq!(
            windows[1],
            Window {
                phase: "Solve".to_string(),
                start: 3.0,
                end: 5.0,
            }
        );
        assert_eq!(windows.len(), 2);
        assert_eq!(last, 6.0);
    }

    #[test]
    fn a_failed_phase_has_no_window_and_a_missing_load_gives_none() {
        let failed = event(LOAD_PHASE, "started", 0.0)
            + &event(LOAD_PHASE, "completed", 2.0)
            + &event("Compile", "started", 0.0)
            + &event("Compile", "failed", 1.0);
        let progress = phase_windows(&failed).unwrap();
        let (windows, last) = (&progress.windows, progress.last_event);
        assert_eq!(progress.unfinished, ["Compile"]);
        assert_eq!(windows.len(), 1);
        assert_eq!(windows[0].phase, LOAD_PHASE);
        assert_eq!(last, 3.0);
        assert!(phase_windows(&event(LOAD_PHASE, "started", 0.0)).is_err());
    }

    #[test]
    fn a_run_whose_solve_failed_has_no_cost() {
        let progress = full_progress().replace(
            &event("Solve", "completed", 5.5),
            &event("Solve", "failed", 5.5),
        );
        let perf = "9.0,100,,instructions:u,1,100.00,,\n";
        let error = run_cost(perf, &progress).unwrap_err();
        assert!(
            format!("{error:#}").contains("did not finish Solve"),
            "{error:#}"
        );
    }

    #[test]
    fn a_failure_after_the_build_does_not_cost_the_run_its_result() {
        let progress =
            full_progress() + &event("IC", "started", 6.5) + &event("IC", "failed", 6.75);
        let perf = "9.0,900,,instructions:u,1,100.00,,\n";
        let cost = run_cost(perf, &progress).unwrap();
        // The build ends at 8.5 s of the 9 s the run took. The line times
        // the Compile span, 2.002 s to 6.5 s, and Solve's start to there.
        assert_eq!(cost.line, 650);
        assert_eq!(cost.total, 850);
        assert_eq!(cost.whole, 900);
        assert_eq!(cost.phases.len(), COMPARED_PHASES.len());
        assert!((cost.slack_secs - 0.25).abs() < 1e-9, "{}", cost.slack_secs);
    }

    #[test]
    fn a_model_that_needs_no_native_build_has_a_build_phase_that_costs_nothing() {
        let progress = full_progress()
            .replace(&event(BUILD_PHASE, "started", 5.5), "")
            .replace(&event(BUILD_PHASE, "completed", 6.5), "");
        let perf = "9.0,900,,instructions:u,1,100.00,,\n";
        let cost = run_cost(perf, &progress).unwrap();
        assert_eq!(cost.phases[6], PhaseCost::default());
        assert!((cost.phases[5].instructions - 100.0).abs() < 1e-9);
    }

    #[test]
    fn a_native_build_that_started_and_did_not_end_has_no_cost() {
        let progress = full_progress().replace(
            &event(BUILD_PHASE, "completed", 6.5),
            &event(BUILD_PHASE, "failed", 6.5),
        );
        let perf = "9.0,900,,instructions:u,1,100.00,,\n";
        let error = run_cost(perf, &progress).unwrap_err();
        assert!(
            format!("{error:#}").contains("did not finish SimBuild"),
            "{error:#}"
        );
    }

    #[test]
    fn a_progress_clock_that_does_not_restart_is_refused() {
        let one_clock = event(LOAD_PHASE, "started", 0.0)
            + &event(LOAD_PHASE, "completed", 2.0)
            + &event("Compile", "started", 2.001);
        let error = phase_windows(&one_clock).unwrap_err();
        assert!(
            format!("{error:#}").contains("no longer restarts"),
            "{error:#}"
        );
    }

    #[test]
    fn a_run_costs_its_total_and_each_compared_phase() {
        // 100 instructions in every 0.5 s, for 9 s.
        let perf: String = (1..=18)
            .map(|slice| format!("{:.1},100,,instructions:u,1,100.00,,\n", slice as f64 * 0.5))
            .collect();
        let cost = run_cost(&perf, &full_progress()).unwrap();
        // The build ends at 8.5 s; the Compile span is 2.002 s to 6.5 s.
        assert_eq!(cost.line, 1300);
        assert_eq!(cost.total, 1700);
        assert_eq!(cost.whole, 1800);
        assert!(
            (cost.compile.instructions - 899.6).abs() < 1e-6,
            "{:?}",
            cost.compile
        );
        assert!(
            (cost.compile.seconds - 4.498).abs() < 1e-9,
            "{:?}",
            cost.compile
        );
        // The load is 2 s and every later phase 1 s.
        let expected = [400.0, 200.0, 200.0, 200.0, 200.0, 200.0, 200.0];
        for (got, want) in cost.phases.iter().zip(expected) {
            assert!((got.instructions - want).abs() < 1e-6, "{:?}", cost.phases);
            assert!(
                (got.seconds - want / 200.0).abs() < 1e-9,
                "{:?}",
                cost.phases
            );
        }
        assert_eq!(cost.phases.len(), COMPARED_PHASES.len());
        assert!((cost.slack_secs - 0.5).abs() < 1e-9, "{}", cost.slack_secs);
    }

    #[test]
    fn a_run_whose_compile_span_did_not_end_has_no_cost() {
        let progress = full_progress().replace(&event(COMPILE_SPAN, "completed", 4.5), "");
        let error = run_cost("9.0,900,,instructions:u,1,100.00,,\n", &progress).unwrap_err();
        assert!(
            format!("{error:#}").contains("did not finish Compile"),
            "{error:#}"
        );
    }

    #[test]
    fn a_run_that_stopped_before_a_compared_phase_has_no_cost() {
        let progress = event(LOAD_PHASE, "started", 0.0)
            + &event(LOAD_PHASE, "completed", 2.0)
            + &event("Instantiate", "started", 0.5)
            + &event("Instantiate", "completed", 1.5);
        let error = run_cost("9.0,100,,instructions:u,1,100.00,,\n", &progress).unwrap_err();
        assert!(
            format!("{error:#}").contains("did not finish Typecheck"),
            "{error:#}"
        );
    }

    #[test]
    fn runs_within_the_tolerance_give_the_median_run() {
        assert_eq!(agreed_run(&[1000, 1009, 1004], 0.01), Some(2));
        assert_eq!(agreed_run(&[1000, 1010, 1004], 0.01), Some(2));
        assert_eq!(agreed_run(&[500, 500, 500], 0.01), Some(1));
        assert_eq!(agreed_run(&[7], 0.01), Some(0));
    }

    #[test]
    fn runs_that_disagree_or_counted_nothing_give_no_result() {
        assert_eq!(agreed_run(&[1000, 1011, 1004], 0.01), None);
        assert_eq!(agreed_run(&[0, 0, 0], 0.01), None);
        assert_eq!(agreed_run(&[], 0.01), None);
    }
}
