use super::*;

/// `y[target] = y[source] + addend`.
fn add(source: usize, addend: f64) -> Vec<LinearOp> {
    vec![
        LinearOp::LoadY {
            dst: 0,
            index: source,
        },
        LinearOp::Const {
            dst: 1,
            value: addend,
        },
        LinearOp::Binary {
            dst: 2,
            op: BinaryOp::Add,
            lhs: 0,
            rhs: 1,
        },
        LinearOp::StoreOutput { src: 2 },
    ]
}

fn part(row: &[LinearOp], target: usize) -> AssignmentPart<'_> {
    AssignmentPart {
        rows: vec![row],
        targets: vec![target],
    }
}

/// Schedules holding the same part run one compiled body, each in its own
/// order, and need only the slots their own parts use.
#[test]
fn schedules_share_one_compiled_body_per_part() {
    let (first, second, third) = (add(0, 1.0), add(1, 2.0), add(2, 4.0));
    let parts = [part(&first, 1), part(&second, 2), part(&third, 3)];
    let before = lowered_program_bodies_on_this_thread();
    let compiled = compile_assignment_parts(
        &parts,
        &[vec![0, 1, 2], vec![1, 0], vec![2], vec![]],
        None,
        None,
    )
    .unwrap();
    assert_eq!(lowered_program_bodies_on_this_thread() - before, 3);
    assert_eq!(
        compiled
            .iter()
            .map(CompiledAssignmentSchedule::rows)
            .collect::<Vec<_>>(),
        [3, 2, 1, 0]
    );

    let run = |schedule: usize, len: usize| {
        let mut y = vec![10.0, 20.0, 30.0, 40.0];
        y.truncate(len);
        compiled[schedule].call(&mut y, &[], 0.0).map(|()| y)
    };
    assert_eq!(run(0, 4).unwrap(), [10.0, 11.0, 13.0, 17.0]);
    assert_eq!(run(1, 3).unwrap(), [10.0, 11.0, 22.0]);
    assert_eq!(run(2, 4).unwrap(), [10.0, 20.0, 30.0, 34.0]);
    assert_eq!(run(3, 0).unwrap(), [0.0; 0]);
    assert!(matches!(run(2, 3), Err(CompileError::Input(_))));
}

/// A compiled schedule keeps the module it shares after the others are gone.
#[test]
fn a_schedule_outlives_the_ones_it_was_compiled_with() {
    let (first, second) = (add(0, 1.0), add(1, 2.0));
    let parts = [part(&first, 1), part(&second, 2)];
    let mut compiled =
        compile_assignment_parts(&parts, &[vec![0, 1], vec![1]], None, None).unwrap();
    let last = compiled.pop().unwrap();
    drop(compiled);
    let mut y = [0.0, 5.0, 0.0];
    last.call(&mut y, &[], 0.0).unwrap();
    assert_eq!(y, [0.0, 5.0, 7.0]);
}
