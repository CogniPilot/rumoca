//! Removal of pure scalar arithmetic no later op reads.
//!
//! Liveness is read off the same source checks that prove a program's register
//! flow, so an op kind cannot read a register this pass misses: a literal
//! register stays pending until an op reads it. Each op's reads are taken at
//! once from those checks (`op_read_register_ranges`) before the op is
//! validated, so the pass costs one check per source and never retries.

use std::collections::BTreeMap;

use super::*;

/// Drop every `Const`, `Unary`, and `Binary` op of a top-level scalar program whose
/// register no later op reads before it is redefined. These are pure register
/// computations, so an unread one has no effect. Dropping an unread unary op can
/// leave its operand unread in turn (the inner negation of a folded `-(-x)`), so
/// pruning repeats until nothing changes. A program the register-flow checks
/// reject is returned unchanged.
#[must_use]
pub fn prune_dead_constants(mut program: Vec<LinearOp>) -> Vec<LinearOp> {
    loop {
        let Some(live) = live_pure_ops(&program) else {
            return program;
        };
        if live.iter().all(|&live| live) {
            return program;
        }
        program = program
            .into_iter()
            .zip(live)
            .filter_map(|(op, live)| live.then_some(op))
            .collect();
    }
}

/// A pure register computation this pass may drop when unread.
fn prunable(op: &LinearOp) -> bool {
    matches!(
        op,
        LinearOp::Const { .. } | LinearOp::Unary { .. } | LinearOp::Binary { .. }
    ) && op.fault_class().is_prunable()
}

/// Per op, whether it is kept: every op this pass cannot drop, and each
/// prunable op whose register a later op reads.
fn live_pure_ops(program: &[LinearOp]) -> Option<Vec<bool>> {
    let mut live = program.iter().map(|op| !prunable(op)).collect::<Vec<_>>();
    let mut initialized = DefinedRegisters::default();
    let mut pending: BTreeMap<Reg, usize> = BTreeMap::new();
    let mut validation = ScalarProgramValidationCache::default();
    for (op_index, op) in program.iter().enumerate() {
        for read in op_read_register_ranges(op)? {
            for (register, defining) in pending_reads(&pending, read) {
                live[defining] = true;
                pending.remove(&register);
                initialized.insert(register, 1);
            }
        }
        validate_op_sources(op, op_index, &initialized, None, None, &mut validation).ok()?;
        let Some(dst) = op.dst_register() else {
            continue;
        };
        for offset in 0..op.dst_register_count() {
            pending.remove(&(dst + offset as Reg));
        }
        if prunable(op) {
            // A pure operation that redefines a register hides its earlier value.
            initialized.remove(dst, op.dst_register_count());
            pending.insert(dst, op_index);
        } else {
            initialized.insert(dst, op.dst_register_count());
        }
    }
    Some(live)
}

/// The pending registers `read` covers, ascending, each with the op that
/// defines it. A register is never both pending and defined: a pure
/// definition clears it from the defined set, and any other clears it from
/// the pending one.
fn pending_reads(pending: &BTreeMap<Reg, usize>, read: RegisterReadRange) -> Vec<(Reg, usize)> {
    let Some(last_offset) = read.count.checked_sub(1) else {
        return Vec::new();
    };
    let stride = read.stride.max(1);
    let last = read.start as usize + last_offset * read.stride;
    pending
        .range(read.start..=last as Reg)
        .map(|(&register, &defining)| (register, defining))
        .filter(|&(register, _)| ((register - read.start) as usize).is_multiple_of(stride))
        .collect()
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn unread_binary_chains_drop_but_live_arithmetic_and_faulting_reads_remain() {
        let retained = vec![
            LinearOp::LoadTime { dst: 0 },
            LinearOp::Const { dst: 1, value: 2.0 },
            LinearOp::Binary {
                dst: 2,
                op: BinaryOp::Div,
                lhs: 0,
                rhs: 1,
            },
            LinearOp::LoadIndexedRegister {
                dst: 3,
                base: 0,
                stride: 1,
                dimensions: Box::new([1]),
                indices: Box::new([TensorIndex::Runtime(1)]),
            },
            LinearOp::StoreOutput { src: 2 },
        ];
        let mut program = retained[..4].to_vec();
        program.extend([
            LinearOp::Const { dst: 4, value: 3.0 },
            LinearOp::Binary {
                dst: 5,
                op: BinaryOp::Add,
                lhs: 0,
                rhs: 4,
            },
            LinearOp::Binary {
                dst: 6,
                op: BinaryOp::Mul,
                lhs: 5,
                rhs: 4,
            },
            retained[4].clone(),
        ]);
        assert!(ScalarProgramRegisterFlow::derive(&program).is_ok());
        assert_eq!(prune_dead_constants(program), retained);
    }

    #[test]
    fn an_unread_literal_is_dropped_and_a_read_one_kept() {
        let program = vec![
            LinearOp::Const { dst: 0, value: 1.0 },
            LinearOp::Const { dst: 1, value: 2.0 },
            LinearOp::LoadTime { dst: 2 },
            LinearOp::Binary {
                dst: 3,
                op: BinaryOp::Mul,
                lhs: 1,
                rhs: 2,
            },
            LinearOp::StoreOutput { src: 3 },
        ];
        let pruned = prune_dead_constants(program);
        assert_eq!(pruned.len(), 4);
        assert!(!pruned.contains(&LinearOp::Const { dst: 0, value: 1.0 }));
        assert!(ScalarProgramRegisterFlow::derive(&pruned).is_ok());
    }

    #[test]
    fn an_unread_negation_chain_is_dropped_with_its_operands() {
        // `-(-x)` folded to `x` leaves the inner negation and its literal unread.
        let program = vec![
            LinearOp::Const { dst: 0, value: 3.0 },
            LinearOp::Unary {
                dst: 1,
                op: UnaryOp::Neg,
                arg: 0,
            },
            LinearOp::LoadTime { dst: 2 },
            LinearOp::StoreOutput { src: 2 },
        ];
        let pruned = prune_dead_constants(program);
        assert_eq!(
            pruned,
            [
                LinearOp::LoadTime { dst: 2 },
                LinearOp::StoreOutput { src: 2 }
            ]
        );
        assert!(ScalarProgramRegisterFlow::derive(&pruned).is_ok());
    }

    #[test]
    fn a_read_negation_keeps_its_operand() {
        let program = vec![
            LinearOp::LoadTime { dst: 0 },
            LinearOp::Unary {
                dst: 1,
                op: UnaryOp::Neg,
                arg: 0,
            },
            LinearOp::StoreOutput { src: 1 },
        ];
        assert_eq!(prune_dead_constants(program.clone()), program);
    }

    #[test]
    fn a_literal_read_through_a_range_is_kept() {
        let program = vec![
            LinearOp::Const { dst: 0, value: 1.0 },
            LinearOp::Const { dst: 1, value: 0.0 },
            LinearOp::StoreOutputRange {
                start: 0,
                count: 2,
                stride: 1,
            },
        ];
        assert_eq!(prune_dead_constants(program.clone()), program);
    }

    /// Element `k` of a vector is a literal in its own register, packed by one
    /// concatenate of `k` single-register sources, as a matrix literal lowers.
    fn packed_literals(k: u32) -> Vec<LinearOp> {
        let mut program = (0..k)
            .map(|dst| LinearOp::Const {
                dst,
                value: f64::from(dst),
            })
            .collect::<Vec<_>>();
        program.push(LinearOp::TensorConcatenate {
            dst_start: k,
            sources: (0..k)
                .map(|start| TensorConcatenateSource {
                    start,
                    dimensions: Box::new([1]),
                })
                .collect(),
            dimensions: Box::new([k]),
            axis: 0,
            lanes: 1,
        });
        program.push(LinearOp::StoreOutputRange {
            start: k,
            count: k as usize,
            stride: 1,
        });
        program
    }

    #[test]
    fn source_checks_grow_with_the_sources_not_their_square() {
        // n x n matrices for n = 8, 16 and 32.
        for k in [64, 256, 1024] {
            let program = packed_literals(k);
            assert!(ScalarProgramRegisterFlow::derive(&program).is_ok());
            super::super::defined_registers::LOOKUPS.with(|lookups| lookups.set(0));
            assert_eq!(prune_dead_constants(program.clone()), program);
            let lookups = super::super::defined_registers::LOOKUPS.with(std::cell::Cell::get);
            assert!(
                lookups <= 3 * k as usize,
                "{lookups} source checks for {k} sources"
            );
        }
    }

    #[test]
    fn only_the_strided_reads_of_a_range_are_kept() {
        let program = vec![
            LinearOp::Const { dst: 0, value: 1.0 },
            LinearOp::Const { dst: 1, value: 2.0 },
            LinearOp::Const { dst: 2, value: 3.0 },
            LinearOp::StoreOutputRange {
                start: 0,
                count: 2,
                stride: 2,
            },
        ];
        assert_eq!(
            prune_dead_constants(program),
            [
                LinearOp::Const { dst: 0, value: 1.0 },
                LinearOp::Const { dst: 2, value: 3.0 },
                LinearOp::StoreOutputRange {
                    start: 0,
                    count: 2,
                    stride: 2,
                },
            ]
        );
    }

    #[test]
    fn a_negation_that_redefines_a_loaded_register_is_kept_when_read() {
        let program = vec![
            LinearOp::LoadTime { dst: 0 },
            LinearOp::LoadTime { dst: 1 },
            LinearOp::Unary {
                dst: 0,
                op: UnaryOp::Neg,
                arg: 1,
            },
            LinearOp::StoreOutput { src: 0 },
        ];
        assert_eq!(prune_dead_constants(program.clone()), program);
    }

    #[test]
    fn a_literal_that_redefines_a_loaded_register_is_kept_when_read() {
        let program = vec![
            LinearOp::LoadTime { dst: 0 },
            LinearOp::Const { dst: 0, value: 2.0 },
            LinearOp::StoreOutput { src: 0 },
        ];
        assert_eq!(prune_dead_constants(program.clone()), program);
    }

    #[test]
    fn a_redefined_literal_register_keeps_only_the_read_definition() {
        let program = vec![
            LinearOp::Const { dst: 0, value: 1.0 },
            LinearOp::Const { dst: 0, value: 2.0 },
            LinearOp::StoreOutput { src: 0 },
        ];
        assert_eq!(
            prune_dead_constants(program),
            [
                LinearOp::Const { dst: 0, value: 2.0 },
                LinearOp::StoreOutput { src: 0 },
            ]
        );
    }
}
