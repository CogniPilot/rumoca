//! Register ranges that already lie end to end.

use rumoca_ir_solve as solve;

/// The start of the one register range that `ranges` form when each non-empty
/// `(start, count)` range begins where the previous one ends, so packing them
/// into one contiguous range needs no copy.
pub(super) fn contiguous_start(
    ranges: impl IntoIterator<Item = (solve::Reg, usize)>,
) -> Option<solve::Reg> {
    let mut non_empty = ranges.into_iter().filter(|&(_, count)| count != 0);
    let (first, first_count) = non_empty.next()?;
    let mut end = first.checked_add(solve::Reg::try_from(first_count).ok()?)?;
    for (start, count) in non_empty {
        if start != end {
            return None;
        }
        end = end.checked_add(solve::Reg::try_from(count).ok()?)?;
    }
    Some(first)
}

/// Recover one tensor read when a comprehension traverses adjacent storage in
/// register order. No operation is moved, and each lane keeps its register.
pub(super) fn compact_aggregate_loads(program: &mut Vec<solve::LinearOp>) {
    program.dedup_by(|next, previous| {
        let Some((input, input_start, dst_start, count)) = load_range(previous) else {
            return false;
        };
        let Some((kind, index, dst, width)) = load_range(next) else {
            return false;
        };
        if kind != input
            || input_start.checked_add(count) != Some(index)
            || usize::try_from(dst_start)
                .ok()
                .and_then(|r| r.checked_add(count))
                != Some(dst as usize)
        {
            return false;
        }
        *previous = solve::LinearOp::TensorLoad {
            input,
            input_start,
            dst_start,
            count: count + width,
            seed_start: None,
            lanes: 1,
        };
        true
    });
}

fn load_range(op: &solve::LinearOp) -> Option<(solve::TensorInputKind, usize, solve::Reg, usize)> {
    use solve::{LinearOp as Op, TensorInputKind as Kind};
    match *op {
        Op::LoadP { dst, index } => Some((Kind::P, index, dst, 1)),
        Op::LoadY { dst, index } => Some((Kind::Y, index, dst, 1)),
        Op::TensorLoad {
            input,
            input_start,
            dst_start,
            count,
            seed_start: None,
            lanes: 1,
        } => Some((input, input_start, dst_start, count)),
        _ => None,
    }
}

#[cfg(test)]
mod tests {
    use super::contiguous_start;

    #[test]
    fn aggregate_loads_preserve_registers_and_respect_storage_boundaries() {
        use super::solve::{LinearOp as Op, TensorInputKind as Kind};
        let p = |dst, index| Op::LoadP { dst, index };
        let y = |dst, index| Op::LoadY { dst, index };
        let tensor = |input, dst_start, input_start, count| Op::TensorLoad {
            input,
            dst_start,
            input_start,
            count,
            seed_start: None,
            lanes: 1,
        };
        let mut program = vec![
            p(1, 2),
            p(2, 3),
            p(3, 4),
            y(4, 5),
            y(5, 6),
            y(7, 7),
            y(8, 9),
            y(9, 9),
        ];
        super::compact_aggregate_loads(&mut program);
        assert_eq!(
            program,
            vec![
                tensor(Kind::P, 1, 2, 3),
                tensor(Kind::Y, 4, 5, 2),
                y(7, 7),
                y(8, 9),
                y(9, 9)
            ]
        );
    }

    #[test]
    fn seeded_reads_and_intervening_operations_are_untouched() {
        use super::solve::{LinearOp as Op, TensorInputKind as Kind};
        let mut program = vec![
            Op::LoadP { dst: 0, index: 1 },
            Op::TensorLoad {
                input: Kind::P,
                dst_start: 1,
                input_start: 2,
                count: 3,
                seed_start: Some(0),
                lanes: 2,
            },
            Op::LoadY { dst: 7, index: 8 },
            Op::StoreOutput { src: 7 },
            Op::LoadY { dst: 8, index: 9 },
        ];
        let original = program.clone();
        super::compact_aggregate_loads(&mut program);
        assert_eq!(program, original);
    }

    #[test]
    fn adjacent_ranges_form_one_range_starting_at_the_first() {
        assert_eq!(contiguous_start([(4, 2), (6, 1), (7, 3)]), Some(4));
    }

    #[test]
    fn empty_ranges_do_not_break_adjacency() {
        assert_eq!(contiguous_start([(4, 2), (99, 0), (6, 1)]), Some(4));
    }

    #[test]
    fn a_gap_or_an_overlap_keeps_the_ranges_separate() {
        assert_eq!(contiguous_start([(4, 2), (7, 1)]), None);
        assert_eq!(contiguous_start([(4, 2), (5, 1)]), None);
        assert_eq!(contiguous_start([(6, 1), (4, 2)]), None);
    }

    #[test]
    fn no_non_empty_range_has_no_start() {
        assert_eq!(contiguous_start([(3, 0)]), None);
        assert_eq!(contiguous_start([]), None);
    }
}
