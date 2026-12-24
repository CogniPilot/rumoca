//! Borrow model coordinates staged by scalar loads for an in-lane pure call.

use std::collections::BTreeMap;

use rumoca_ir_solve::{LinearOp, Reg, RegisterVersionProgram, TensorInputKind};

pub(super) fn coordinates(program: &[LinearOp]) -> BTreeMap<usize, Vec<Option<usize>>> {
    if !program.iter().any(|op| {
        matches!(
            op,
            LinearOp::LoadY { .. }
                | LinearOp::TensorLoad {
                    input: TensorInputKind::Y,
                    ..
                }
        )
    }) {
        return BTreeMap::new();
    }
    let Some(versions) = RegisterVersionProgram::derive(program) else {
        return BTreeMap::new();
    };
    let mut calls = BTreeMap::new();
    let mut stable_from = 0;
    for (index, op) in program.iter().enumerate() {
        match op {
            LinearOp::PureCall {
                input_starts, site, ..
            } => {
                // Lane calls write their private result and assertion status.
                // Their device observer cannot change the coordinate buffer.
                let args = input_starts
                    .iter()
                    .zip(site.inputs())
                    .map(|(&register, ty)| {
                        coordinate_start(
                            program,
                            &versions.operations()[index],
                            stable_from,
                            register,
                            ty.scalar_count(),
                        )
                    })
                    .collect::<Vec<_>>();
                if args.iter().any(Option::is_some) {
                    calls.insert(index, args);
                }
            }
            LinearOp::Const { .. }
            | LinearOp::Move { .. }
            | LinearOp::LoadTime { .. }
            | LinearOp::LoadY { .. }
            | LinearOp::LoadP { .. }
            | LinearOp::LoadSeed { .. }
            | LinearOp::TensorLoad { .. } => {}
            // Assignments may publish into the coordinate buffer. Other
            // operations outside this read-only sequence renew the proof.
            _ => stable_from = index + 1,
        }
    }
    calls
}

fn coordinate_start(
    program: &[LinearOp],
    call: &rumoca_ir_solve::RegisterOperationVersions,
    stable_from: usize,
    register: Reg,
    count: u32,
) -> Option<usize> {
    if count < 2 {
        return None;
    }
    let source = |offset: u32| {
        let cell_register = register.checked_add(offset)?;
        let (producer, _) = call.source(cell_register)?;
        if producer < stable_from {
            return None;
        }
        match program.get(producer)? {
            LinearOp::LoadY { index, .. } => Some(*index),
            LinearOp::TensorLoad {
                dst_start,
                input: TensorInputKind::Y,
                input_start,
                seed_start: None,
                lanes: 1,
                ..
            } => input_start.checked_add(cell_register.checked_sub(*dst_start)? as usize),
            _ => None,
        }
    };
    let start = source(0)?;
    (1..count)
        .all(|offset| {
            let Some(expected) = start.checked_add(offset as usize) else {
                return false;
            };
            source(offset) == Some(expected)
        })
        .then_some(start)
}

#[cfg(test)]
mod tests {
    use std::num::NonZeroU64;

    use super::*;
    use rumoca_core::{SourceId, Span};
    use rumoca_ir_solve::{
        SolveArithmeticProfile, SolvePureCallIdentity, SolvePureCallOutput, SolvePureCallTable,
        SolveScalarType, SolveValueType,
    };

    #[test]
    fn borrows_contiguous_coordinates_across_a_pure_call_but_not_across_a_store() {
        let arithmetic = SolveArithmeticProfile::BINARY64;
        let real = SolveValueType::tensor(SolveScalarType::real(arithmetic), vec![2]).unwrap();
        let span = Span::from_offsets(SourceId::from_source_name("LaneInputs.mo"), 0, 1);
        let table = SolvePureCallTable::construct(arithmetic, |table| {
            table.add_owner(
                SolvePureCallIdentity::issued(NonZeroU64::MIN),
                vec![real.clone()],
                vec![SolvePureCallOutput::result(real)],
                span,
                |builder, inputs, outputs| {
                    let value = builder.load(inputs[0], span)?;
                    builder.store(outputs[0], value, span)
                },
            )?;
            Ok(())
        })
        .unwrap();
        let call = |dst_start| LinearOp::PureCall {
            dst_start,
            input_starts: vec![0].into_boxed_slice(),
            site: table.owners()[0].call_site(),
        };
        let mut ops = vec![
            LinearOp::LoadY { dst: 0, index: 5 },
            LinearOp::LoadY { dst: 1, index: 6 },
            call(2),
            call(4),
        ];
        assert_eq!(coordinates(&ops)[&3], [Some(5)]);
        ops.insert(3, LinearOp::StoreOutput { src: 2 });
        assert!(!coordinates(&ops).contains_key(&4));
        ops[1] = LinearOp::LoadY { dst: 1, index: 7 };
        assert!(coordinates(&ops).is_empty());

        let tensor = LinearOp::TensorLoad {
            dst_start: 0,
            input: TensorInputKind::Y,
            input_start: 5,
            count: 2,
            seed_start: None,
            lanes: 1,
        };
        assert_eq!(coordinates(&[tensor, call(2)])[&1], [Some(5)]);
    }
}
