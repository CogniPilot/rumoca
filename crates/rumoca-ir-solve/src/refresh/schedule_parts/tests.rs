use super::ScheduleParts;
use crate::structural_pattern::execution_reads_tests::guarded_program;
use crate::{AssignmentProgram, LinearOp, SharedValueSegment, SharedValueSegments};

/// One segment storing `value` into `target`.
fn segment(value: f64, target: usize) -> SharedValueSegment {
    segment_of(
        &[
            LinearOp::Const { dst: 0, value },
            LinearOp::StoreOutput { src: 0 },
        ],
        target,
    )
}

/// The one segment of `ops`, which store into `target`.
fn segment_of(ops: &[LinearOp], target: usize) -> SharedValueSegment {
    let program = AssignmentProgram {
        ops,
        targets: &[target],
    };
    let segments = SharedValueSegments::derive(&[program]);
    let [segment] = segments.segments() else {
        panic!("one program is one segment");
    };
    segment.clone()
}

fn named(schedule: &str) -> Vec<SharedValueSegment> {
    schedule
        .bytes()
        .map(|name| segment(f64::from(name), usize::from(name)))
        .collect()
}

/// The names of each part and the parts of each schedule.
fn cut(schedules: &[&str]) -> (Vec<String>, Vec<Vec<usize>>) {
    let parts = ScheduleParts::cut(schedules.iter().map(|schedule| named(schedule)).collect());
    let names = parts
        .parts()
        .iter()
        .map(|part| {
            part.segments()
                .iter()
                .map(|segment| char::from(u8::try_from(segment.targets()[0]).unwrap()))
                .collect()
        })
        .collect::<Vec<String>>();
    for (schedule, issued) in schedules.iter().zip(parts.schedules()) {
        let joined = issued.iter().map(|&part| names[part].as_str());
        assert_eq!(joined.collect::<String>(), *schedule);
    }
    (names, parts.schedules().to_vec())
}

#[test]
fn schedules_are_cut_exactly_where_they_differ() {
    let (parts, schedules) = cut(&["abcdef", "xbcdy", "abcdef"]);
    assert_eq!(parts, ["a", "bcd", "ef", "x", "y"]);
    assert_eq!(schedules, [vec![0, 1, 2], vec![3, 1, 4], vec![0, 1, 2]]);
}

#[test]
fn a_schedule_ending_or_starting_inside_a_run_cuts_it() {
    let (parts, schedules) = cut(&["abcd", "ab", "cd"]);
    assert_eq!(parts, ["ab", "cd"]);
    assert_eq!(schedules, [vec![0, 1], vec![0], vec![1]]);
}

#[test]
fn a_lone_schedule_is_one_part_and_an_empty_one_has_none() {
    assert_eq!(cut(&["abcd"]), (vec!["abcd".to_string()], vec![vec![0]]));
    assert_eq!(
        cut(&["", "ab"]),
        (vec!["ab".to_string()], vec![vec![], vec![0]])
    );
}

#[test]
fn a_repeated_segment_is_issued_once_in_its_order() {
    let (parts, schedules) = cut(&["aab", "ba"]);
    assert_eq!(parts, ["a", "b"]);
    assert_eq!(schedules, [vec![0, 0, 1], vec![1, 0]]);
}

/// `0.0 == -0.0`, but they are different programs, as are equal operations
/// that store into different slots.
#[test]
fn segments_are_one_only_with_the_same_bits_and_the_same_targets() {
    let parts = ScheduleParts::cut(vec![
        vec![segment(0.0, 1)],
        vec![segment(-0.0, 1)],
        vec![segment(0.0, 2)],
        vec![segment(0.0, 1)],
    ]);
    assert_eq!(parts.parts().len(), 3);
    assert_eq!(parts.schedules(), [[0], [1], [2], [0]]);
}

/// A call index means something only in the table that issued it: equal bytes
/// that call through different tables are different programs.
#[test]
fn segments_calling_through_different_tables_stay_apart() {
    let first = guarded_program();
    let second = guarded_program();
    assert_eq!(
        bincode::serialize(&first).unwrap(),
        bincode::serialize(&second).unwrap()
    );
    let parts = ScheduleParts::cut(vec![
        vec![segment_of(&first, 1)],
        vec![segment_of(&second, 1)],
        vec![segment_of(&first, 1)],
    ]);
    assert_eq!(parts.parts().len(), 2);
    assert_eq!(parts.schedules(), [[0], [1], [0]]);
}
