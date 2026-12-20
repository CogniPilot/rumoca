//! Exact scalar Boolean call argument origins in a checked register program.

use rumoca_ir_solve::{
    LinearOp, Reg, RegisterVersionProgram, ScalarCallDemand, SolveBooleanInput,
    SolvePureCallOwnerId, SolveScalarType, SolveValueType,
};
use std::collections::BTreeMap;

#[derive(Clone, Copy, Debug)]
enum Origin {
    Literal(bool),
    Storage(usize),
}

#[derive(Clone, Debug)]
pub struct ScalarBooleanCall {
    owner: SolvePureCallOwnerId,
    directional: bool,
    observation: bool,
    output_count: usize,
    demand: Option<Vec<bool>>,
    origins: Vec<(usize, Origin)>,
}

impl ScalarBooleanCall {
    #[cfg(test)]
    fn in_program(ops: &[LinearOp]) -> BTreeMap<usize, Self> {
        let mut calls = Self::origins_in_program(ops);
        if !calls.is_empty() {
            Self::attach_demands(&mut calls, &ScalarCallDemand::in_program(ops));
        }
        calls
    }

    /// Pair Boolean input origins with the caller's issued output demand.
    pub fn with_demands(
        ops: &[LinearOp],
        demands: &BTreeMap<usize, ScalarCallDemand>,
    ) -> BTreeMap<usize, Self> {
        let mut calls = Self::origins_in_program(ops);
        Self::attach_demands(&mut calls, demands);
        calls
    }

    fn origins_in_program(ops: &[LinearOp]) -> BTreeMap<usize, Self> {
        let calls = ops.iter().enumerate().filter_map(call_interface);
        // The enclosing checked program owns capture bounds. The local
        // inventory needs only the reaching writes within each region.
        let mut versions = None;
        let mut result = BTreeMap::new();
        for (index, call, starts, inputs) in calls {
            if !inputs.iter().any(is_scalar_boolean) {
                continue;
            }
            let Some(versions) = versions
                .get_or_insert_with(|| RegisterVersionProgram::from_checked_scope(ops))
                .as_ref()
            else {
                return BTreeMap::new();
            };
            let origins = starts
                .iter()
                .zip(inputs)
                .enumerate()
                .filter(|(_, (_, ty))| is_scalar_boolean(ty))
                .filter_map(|(input, (&start, _))| {
                    origin(ops, versions, index, start).map(|value| (input, value))
                })
                .collect::<Vec<_>>();
            if !origins.is_empty() {
                result.insert(index, Self { origins, ..call });
            }
        }
        result
    }

    fn attach_demands(
        calls: &mut BTreeMap<usize, Self>,
        demands: &BTreeMap<usize, ScalarCallDemand>,
    ) {
        for (index, call) in calls {
            if let Some(demand) = demands.get(index) {
                call.demand = Some(demand.reads.clone());
            }
        }
    }

    pub fn owner(&self) -> SolvePureCallOwnerId {
        self.owner
    }

    pub fn directional(&self) -> bool {
        self.directional
    }

    pub fn observation(&self) -> bool {
        self.observation
    }

    pub fn output_reads(&self) -> Vec<bool> {
        self.demand
            .clone()
            .unwrap_or_else(|| vec![true; self.output_count])
    }

    /// Resolve parameter loads only with a model's invariant storage proof.
    pub fn bindings(&self, fixed: impl Fn(usize) -> Option<bool>) -> Vec<SolveBooleanInput> {
        self.origins
            .iter()
            .filter_map(|&(input, origin)| {
                let value = match origin {
                    Origin::Literal(value) => value,
                    Origin::Storage(index) => fixed(index)?,
                };
                Some(SolveBooleanInput { input, value })
            })
            .collect()
    }
}

fn call_interface(
    (index, op): (usize, &LinearOp),
) -> Option<(usize, ScalarBooleanCall, &[Reg], &[SolveValueType])> {
    let (owner, directional, observation, inputs, outputs, starts) = match op {
        LinearOp::PureCall {
            input_starts, site, ..
        } => (
            site.owner(),
            false,
            false,
            site.inputs(),
            site.outputs(),
            input_starts,
        ),
        LinearOp::PureCallDirectional {
            input_starts, site, ..
        } => (
            site.owner(),
            true,
            false,
            site.inputs(),
            site.outputs(),
            input_starts,
        ),
        LinearOp::PureCallObservation {
            input_starts, site, ..
        } => {
            let site = site.value_site();
            (
                site.owner(),
                false,
                true,
                site.inputs(),
                site.outputs(),
                input_starts,
            )
        }
        _ => return None,
    };
    let call = ScalarBooleanCall {
        owner,
        directional,
        observation,
        output_count: outputs.len(),
        demand: None,
        origins: Vec::new(),
    };
    Some((index, call, starts, inputs))
}

fn is_scalar_boolean(ty: &SolveValueType) -> bool {
    ty.element_type() == SolveScalarType::Boolean && ty.dimensions().is_empty()
}

fn origin(
    ops: &[LinearOp],
    versions: &RegisterVersionProgram,
    mut use_at: usize,
    mut register: Reg,
) -> Option<Origin> {
    loop {
        let (producer, _) = versions.operations()[use_at].source(register)?;
        match ops[producer] {
            LinearOp::Const { value, .. } if value == 0.0 || value == 1.0 => {
                return Some(Origin::Literal(value != 0.0));
            }
            LinearOp::LoadP { index, .. } => return Some(Origin::Storage(index)),
            LinearOp::Move { src, .. } => {
                use_at = producer;
                register = src;
            }
            _ => return None,
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use rumoca_core::{SourceId, Span};
    use rumoca_ir_solve::{
        SolveArithmeticProfile, SolveOperation, SolvePureCallIdentity, SolvePureCallOutput,
        SolvePureCallTable, SolveValueKind,
    };
    use std::num::NonZeroU64;

    fn table() -> SolvePureCallTable {
        let boolean = SolveValueType::scalar(SolveScalarType::Boolean);
        let span = Span::from_offsets(SourceId::from_source_name("constant_guard.mo"), 0, 1);
        SolvePureCallTable::construct(SolveArithmeticProfile::BINARY64, |table| {
            table.add_owner(
                SolvePureCallIdentity::issued(NonZeroU64::MIN),
                vec![boolean.clone()],
                vec![SolvePureCallOutput::result(boolean)],
                span,
                |builder, inputs, outputs| {
                    let value = builder.load(inputs[0], span)?;
                    builder.store(outputs[0], value, span)
                },
            )?;
            Ok(())
        })
        .unwrap()
    }

    #[test]
    fn bindings_use_the_reaching_source_and_require_proof_for_storage() {
        let table = table();
        let mut ops = vec![
            LinearOp::LoadP { dst: 0, index: 12 },
            LinearOp::Move { dst: 1, src: 0 },
            LinearOp::LoadY { dst: 0, index: 4 },
            LinearOp::PureCall {
                dst_start: 2,
                input_starts: Box::new([1]),
                site: table.owners()[0].call_site(),
            },
        ];
        let calls = ScalarBooleanCall::in_program(&ops);
        assert_eq!(
            calls[&3].bindings(|index| (index == 12).then_some(false)),
            [SolveBooleanInput {
                input: 0,
                value: false
            }]
        );
        assert!(calls[&3].bindings(|_| None).is_empty());
        ops[2] = LinearOp::LoadY { dst: 1, index: 4 };
        assert!(ScalarBooleanCall::in_program(&ops).is_empty());
    }

    #[test]
    fn bound_body_replaces_load_with_a_literal_at_the_same_location() {
        let table = table();
        let body = table.owners()[0].body();
        let bindings = [SolveBooleanInput {
            input: 0,
            value: true,
        }];
        let rewritten = body.bind_boolean_inputs(&bindings).unwrap();
        let operation = &rewritten.operations()[0];
        assert!(
            matches!(operation.operation(), SolveOperation::Constant { value, .. } if value.kind() == SolveValueKind::Boolean(true))
        );
        assert!(matches!(
            body.operations()[0].operation(),
            SolveOperation::Load { .. }
        ));
        assert_eq!(operation.provenance(), body.operations()[0].provenance());
        assert_eq!(body.slots(), rewritten.slots());
        assert_eq!(body.register_types(), rewritten.register_types());
        assert!(
            body.bind_boolean_inputs(&[bindings[0], bindings[0]])
                .is_none()
        );
    }
}
