//! Contiguous call arguments that can borrow the producing call's result.

use std::collections::{BTreeMap, BTreeSet};

use rumoca_ir_solve::{LinearOp, RegisterOperationVersions, RegisterVersionProgram};
use serde::Serialize;

#[derive(Debug, Clone, Copy, Serialize)]
pub struct CallResultView {
    producer: usize,
    offset: usize,
}

#[derive(Debug, Default)]
pub struct CallResultViews {
    arguments: BTreeMap<usize, Vec<Option<CallResultView>>>,
    producers: BTreeSet<usize>,
}

impl CallResultViews {
    /// Borrow only a complete, consecutive operand from one reaching call
    /// result. The producer's scalar result remains alive throughout the
    /// enclosing program. Calls with mixed definitions keep their own copy.
    pub fn prepare(program: &[LinearOp], min_cells: usize) -> Self {
        let calls = program.iter().filter_map(|op| match op {
            LinearOp::PureCall { site, .. } => Some(site),
            _ => None,
        });
        if calls.count() < 2 {
            return Self::default();
        }
        let Some(versions) = RegisterVersionProgram::derive(program) else {
            return Self::default();
        };
        let mut views = Self::default();
        for (index, (op, version)) in program.iter().zip(versions.operations()).enumerate() {
            let LinearOp::PureCall {
                site, input_starts, ..
            } = op
            else {
                continue;
            };
            let arguments: Vec<_> = input_starts
                .iter()
                .zip(site.inputs())
                .map(|(&start, ty)| {
                    argument_view(
                        program,
                        version,
                        start as usize,
                        ty.scalar_count() as usize,
                        min_cells,
                    )
                })
                .collect();
            if arguments.iter().any(Option::is_some) {
                views
                    .producers
                    .extend(arguments.iter().flatten().map(|view| view.producer));
                views.arguments.insert(index, arguments);
            }
        }
        views
    }

    pub fn arguments(&self, consumer: usize) -> Option<&[Option<CallResultView>]> {
        self.arguments.get(&consumer).map(Vec::as_slice)
    }

    pub fn retains_result(&self, producer: usize) -> bool {
        self.producers.contains(&producer)
    }
}

fn argument_view(
    program: &[LinearOp],
    version: &RegisterOperationVersions,
    start: usize,
    width: usize,
    min_cells: usize,
) -> Option<CallResultView> {
    if width < min_cells || width == 0 {
        return None;
    }
    let end = start.checked_add(width)?;
    let operand = version
        .operands()
        .iter()
        .find(|operand| operand.selection() == (start, 1) && operand.registers() == (start..end))?;
    let producer = operand.producer();
    let LinearOp::PureCall { dst_start, .. } = &program[producer] else {
        return None;
    };
    Some(CallResultView {
        producer,
        offset: start.checked_sub(*dst_start as usize)?,
    })
}

#[cfg(test)]
mod tests {
    use std::num::NonZeroU64;

    use rumoca_core::{SourceId, Span};
    use rumoca_ir_solve::{
        SolveArithmeticProfile, SolvePureCallIdentity, SolvePureCallOutput, SolvePureCallTable,
        SolveScalarType, SolveValueType, TensorInputKind,
    };

    use super::*;

    #[test]
    fn a_call_borrows_one_whole_reaching_result() {
        let profile = SolveArithmeticProfile::BINARY64;
        let ty = SolveValueType::tensor(SolveScalarType::real(profile), vec![32]).unwrap();
        let at = Span::from_offsets(SourceId::from_source_name("call_result_views"), 1, 2);
        let table = SolvePureCallTable::construct(profile, |table| {
            table.add_owner(
                SolvePureCallIdentity::issued(NonZeroU64::MIN),
                vec![ty.clone()],
                vec![SolvePureCallOutput::result(ty)],
                at,
                |body, inputs, outputs| {
                    let value = body.load(inputs[0], at)?;
                    body.store(outputs[0], value, at)
                },
            )?;
            Ok(())
        })
        .unwrap();
        let call = |dst_start, start| LinearOp::PureCall {
            dst_start,
            input_starts: Box::new([start]),
            site: table.owners()[0].call_site(),
        };
        let mut row = vec![
            LinearOp::TensorLoad {
                dst_start: 0,
                input: TensorInputKind::P,
                input_start: 0,
                count: 32,
                lanes: 1,
                seed_start: None,
            },
            call(32, 0),
            call(64, 32),
            LinearOp::StoreOutput { src: 64 },
        ];
        let views = CallResultViews::prepare(&row, 16);
        let view = views.arguments(2).unwrap()[0].unwrap();
        assert_eq!((view.producer, view.offset), (1, 0));
        assert!(views.retains_result(1));

        row.insert(
            2,
            LinearOp::Const {
                dst: 47,
                value: 0.0,
            },
        );
        let views = CallResultViews::prepare(&row, 16);
        assert!(views.arguments(3).is_none());
        assert!(!views.retains_result(1));
    }
}
