//! Borrow contiguous model inputs staged for a pure call or matrix product.
use std::collections::{BTreeMap, BTreeSet};

use serde::Serialize;

use super::RegisterVersionProgram;
use crate::{LinearOp, TensorInputKind};

/// One contiguous input used in place of a materialized register range.
#[derive(Clone, Copy, Debug, PartialEq, Eq, Serialize)]
pub struct BorrowedCallInput {
    source: TensorInputKind,
    start: usize,
    count: usize,
}

/// The CUDA numeric call has no host callbacks. A source coordinate read
/// directly at the call must still equal the coordinate read at staging.
#[derive(Debug, Default)]
pub struct BorrowedCallInputs {
    calls: BTreeMap<usize, Vec<Option<BorrowedCallInput>>>,
    skipped: BTreeSet<usize>,
}

impl BorrowedCallInputs {
    pub fn derive(program: &[LinearOp]) -> Self {
        Self::derive_for(program, false)
    }

    /// Borrow both operands of a matrix product when neither needs staging.
    pub fn derive_matrices(program: &[LinearOp]) -> Self {
        Self::derive_for(program, true)
    }

    fn derive_for(program: &[LinearOp], matrices: bool) -> Self {
        let mut candidates = candidates(program, matrices);
        if candidates.is_empty() {
            return Self::default();
        }
        let Some(versions) = RegisterVersionProgram::derive(program) else {
            return Self::default();
        };
        if matrices && !versions.single_writer() {
            return Self::default();
        }
        for argument in candidates.values_mut().flatten() {
            *argument = argument.filter(|candidate| candidate.is_current(&versions));
        }
        let mut allowed = BTreeSet::new();
        let mut skipped = BTreeSet::new();
        for candidate in candidates.values().flatten().flatten() {
            allowed.insert((candidate.call, candidate.load, candidate.register));
            skipped.insert(candidate.load);
        }
        let reads = versions
            .operations()
            .iter()
            .enumerate()
            .flat_map(|(reader, op)| op.operands().iter().map(move |piece| (reader, piece)));
        for (reader, piece) in reads {
            if !allowed.contains(&(reader, piece.producer(), piece.selection().0)) {
                skipped.remove(&piece.producer());
            }
        }
        if matrices {
            candidates.retain(|_, args| {
                args.iter()
                    .all(|arg| arg.is_some_and(|arg| skipped.contains(&arg.load)))
            });
            skipped = candidates
                .values()
                .flatten()
                .flatten()
                .map(|arg| arg.load)
                .collect();
        }
        let calls = candidates
            .into_iter()
            .filter_map(|(op, args)| {
                let args: Vec<_> = args
                    .into_iter()
                    .map(|arg| {
                        arg.filter(|arg| skipped.contains(&arg.load))
                            .map(|arg| arg.input)
                    })
                    .collect();
                args.iter().any(Option::is_some).then_some((op, args))
            })
            .collect();
        Self { calls, skipped }
    }

    pub fn arguments(&self, operation: usize) -> Option<&[Option<BorrowedCallInput>]> {
        self.calls.get(&operation).map(Vec::as_slice)
    }

    pub fn skips(&self, operation: usize) -> bool {
        self.skipped.contains(&operation)
    }
}

#[derive(Clone, Copy)]
struct Candidate {
    call: usize,
    load: usize,
    register: usize,
    input: BorrowedCallInput,
}

impl Candidate {
    // Adjacent inputs can share one compact load. The register version
    // proof below still has to establish the producer of the entire slice.
    fn staged(
        staged: &BTreeMap<u32, (usize, BorrowedCallInput)>,
        call: usize,
        register: u32,
        count: usize,
    ) -> Option<Self> {
        let (&base, &(load, input)) = staged.range(..=register).next_back()?;
        let offset = (register - base) as usize;
        if count == 0 || offset.checked_add(count)? > input.count {
            return None;
        }
        let start = input.start.checked_add(offset)?;
        start.checked_add(count)?;
        Some(Self {
            call,
            load,
            register: register as usize,
            input: BorrowedCallInput {
                source: input.source,
                start,
                count,
            },
        })
    }

    fn is_current(self, versions: &RegisterVersionProgram) -> bool {
        let range = self.register..self.register + self.input.count;
        versions.operations()[self.call]
            .operands()
            .iter()
            .any(|piece| {
                piece.selection() == (self.register, 1)
                    && piece.registers() == range
                    && piece.producer() == self.load
            })
    }
}

fn candidates(program: &[LinearOp], matrices: bool) -> BTreeMap<usize, Vec<Option<Candidate>>> {
    let mut result = BTreeMap::new();
    let mut staged = BTreeMap::<u32, (usize, BorrowedCallInput)>::new();
    for (index, op) in program.iter().enumerate() {
        match op {
            LinearOp::PureCall {
                input_starts, site, ..
            } if !matrices && !staged.is_empty() => {
                let args: Vec<_> = input_starts
                    .iter()
                    .zip(site.inputs())
                    .map(|(&register, ty)| {
                        let distinct = input_starts
                            .iter()
                            .filter(|&&start| start == register)
                            .count()
                            == 1;
                        Candidate::staged(&staged, index, register, ty.scalar_count() as usize)
                            .filter(|_| distinct)
                    })
                    .collect();
                if args.iter().any(Option::is_some) {
                    result.insert(index, args);
                }
            }
            LinearOp::MatrixMultiply {
                lhs_start,
                rhs_start,
                rows,
                inner,
                columns,
                lanes: 1,
                ..
            } if matrices && lhs_start != rhs_start => {
                let operands = [
                    (*lhs_start, rows.checked_mul(*inner)),
                    (*rhs_start, inner.checked_mul(*columns)),
                ];
                let args = operands
                    .map(|(register, count)| Candidate::staged(&staged, index, register, count?));
                if args.iter().all(Option::is_some) {
                    result.insert(index, Vec::from(args));
                }
            }
            LinearOp::TensorLoad {
                dst_start,
                input,
                input_start,
                count,
                seed_start: None,
                lanes: 1,
            } if *count > 0 => {
                staged.insert(
                    *dst_start,
                    (
                        index,
                        BorrowedCallInput {
                            source: *input,
                            start: *input_start,
                            count: *count,
                        },
                    ),
                );
                continue;
            }
            // Additional scalar arguments may be staged after a tensor.
            // These operations leave model storage unchanged. The register
            // version proof still rejects any overwrite of the tensor span.
            LinearOp::Const { .. }
            | LinearOp::LoadTime { .. }
            | LinearOp::LoadY { .. }
            | LinearOp::LoadP { .. }
            | LinearOp::LoadSeed { .. } => continue,
            _ => {}
        }
        // Other operations end staging. In particular, a call or store
        // cannot intervene between the owned load and its use.
        staged.clear();
    }
    result
}

#[cfg(test)]
mod tests {
    use std::num::NonZeroU64;

    use super::*;
    use crate::{
        SolveArithmeticProfile, SolvePureCallIdentity, SolvePureCallOutput, SolvePureCallTable,
        SolveScalarType, SolveValueType, SourceId, Span,
    };

    fn load(dst_start: u32, count: usize) -> LinearOp {
        LinearOp::TensorLoad {
            dst_start,
            input: TensorInputKind::P,
            input_start: 12,
            count,
            seed_start: None,
            lanes: 1,
        }
    }

    fn fixture() -> Vec<LinearOp> {
        let arithmetic = SolveArithmeticProfile::BINARY64;
        let ty = SolveValueType::tensor(SolveScalarType::real(arithmetic), vec![3]).unwrap();
        let span = Span::from_offsets(SourceId::from_source_name("borrowed_inputs.mo"), 0, 1);
        let table = SolvePureCallTable::construct(arithmetic, |table| {
            table.add_owner(
                SolvePureCallIdentity::issued(NonZeroU64::MIN),
                vec![ty.clone()],
                vec![SolvePureCallOutput::result(ty)],
                span,
                |builder, inputs, outputs| {
                    let value = builder.load(inputs[0], span)?;
                    builder.store(outputs[0], value, span)
                },
            )?;
            Ok(())
        })
        .unwrap();
        vec![
            load(0, 3),
            LinearOp::PureCall {
                dst_start: 3,
                input_starts: vec![0].into_boxed_slice(),
                site: table.owners()[0].call_site(),
            },
            LinearOp::StoreOutputRange {
                start: 3,
                count: 3,
                stride: 1,
            },
        ]
    }

    #[test]
    fn borrows_the_exact_tensor_input_and_retains_other_reads() {
        let mut program = fixture();
        let plan = BorrowedCallInputs::derive(&program);
        assert_eq!(
            plan.arguments(1).unwrap(),
            [Some(BorrowedCallInput {
                source: TensorInputKind::P,
                start: 12,
                count: 3,
            })]
        );
        assert!(plan.skips(0));
        program.push(LinearOp::StoreOutput { src: 1 });
        let plan = BorrowedCallInputs::derive(&program);
        assert!(!plan.skips(0));
        assert!(plan.arguments(1).is_none());
    }

    #[test]
    fn tensor_staging_crosses_read_only_scalar_staging() {
        let mut program = fixture();
        program.insert(1, LinearOp::LoadY { dst: 6, index: 20 });
        program.insert(2, LinearOp::LoadP { dst: 7, index: 21 });
        program.insert(3, LinearOp::Const { dst: 8, value: 0.0 });
        let plan = BorrowedCallInputs::derive(&program);
        assert!(plan.skips(0));
        assert!(plan.arguments(4).unwrap()[0].is_some());

        program[2] = LinearOp::LoadP { dst: 1, index: 21 };
        let plan = BorrowedCallInputs::derive(&program);
        assert!(!plan.skips(0));
        assert!(plan.arguments(4).is_none());
    }

    #[test]
    fn an_overlap_or_an_intervening_store_keeps_materialization() {
        for operation in [load(1, 1), LinearOp::StoreOutput { src: 1 }] {
            let mut program = fixture();
            program.insert(1, operation);
            let plan = BorrowedCallInputs::derive(&program);
            assert!(plan.arguments(2).is_none());
            assert!(!plan.skips(0));
        }
    }

    #[test]
    fn a_compacted_load_supplies_both_matrix_slices_until_another_reader_needs_it() {
        let mut program = vec![
            load(4, 3072),
            LinearOp::MatrixMultiply {
                dst_start: 3076,
                lhs_start: 4,
                rhs_start: 2052,
                rows: 2,
                inner: 1024,
                columns: 1,
                lanes: 1,
            },
            LinearOp::StoreOutputRange {
                start: 3076,
                count: 2,
                stride: 1,
            },
        ];
        let plan = BorrowedCallInputs::derive_matrices(&program);
        assert!(plan.skips(0));
        assert_eq!(
            plan.arguments(1).unwrap(),
            [
                Some(BorrowedCallInput {
                    source: TensorInputKind::P,
                    start: 12,
                    count: 2048,
                }),
                Some(BorrowedCallInput {
                    source: TensorInputKind::P,
                    start: 2060,
                    count: 1024,
                }),
            ]
        );
        program.push(LinearOp::StoreOutput { src: 2052 });
        let plan = BorrowedCallInputs::derive_matrices(&program);
        assert!(!plan.skips(0));
        assert!(plan.arguments(1).is_none());
    }

    #[test]
    fn a_call_borrows_only_the_uninterrupted_live_slice_of_a_larger_load() {
        let mut program = fixture();
        program[0] = LinearOp::TensorLoad {
            input: TensorInputKind::Y,
            input_start: 19,
            dst_start: 0,
            count: 5,
            seed_start: None,
            lanes: 1,
        };
        let LinearOp::PureCall {
            input_starts,
            dst_start,
            ..
        } = &mut program[1]
        else {
            unreachable!()
        };
        input_starts[0] = 2;
        *dst_start = 5;
        program[2] = LinearOp::StoreOutput { src: 5 };
        let plan = BorrowedCallInputs::derive(&program);
        assert!(plan.skips(0));
        assert_eq!(
            plan.arguments(1).unwrap(),
            [Some(BorrowedCallInput {
                source: TensorInputKind::Y,
                start: 21,
                count: 3,
            })]
        );
        program.insert(1, LinearOp::LoadY { dst: 3, index: 7 });
        let plan = BorrowedCallInputs::derive(&program);
        assert!(!plan.skips(0));
        assert!(plan.arguments(2).is_none());
    }

    #[test]
    fn a_matrix_borrows_both_complete_operands_or_keeps_both_loads() {
        let mut program = vec![
            load(0, 6),
            load(6, 3),
            LinearOp::MatrixMultiply {
                dst_start: 9,
                lhs_start: 0,
                rhs_start: 6,
                rows: 2,
                inner: 3,
                columns: 1,
                lanes: 1,
            },
            LinearOp::StoreOutputRange {
                start: 9,
                count: 2,
                stride: 1,
            },
        ];
        let plan = BorrowedCallInputs::derive_matrices(&program);
        assert!(plan.skips(0) && plan.skips(1));
        assert_eq!(plan.arguments(2).unwrap().len(), 2);
        program.push(LinearOp::StoreOutput { src: 0 });
        let plan = BorrowedCallInputs::derive_matrices(&program);
        assert!(plan.arguments(2).is_none());
        assert!(!plan.skips(0) && !plan.skips(1));
    }
}
