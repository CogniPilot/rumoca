//! Checked pure-call closure for whole-model execution products.

use std::collections::BTreeSet;
use std::convert::Infallible;

use rumoca_ir_solve as solve;
use solve::SolveVisitor;

/// Owner IDs reached from the model's scalar programs and its derived
/// programs. The closure includes shared body sources needed for linking.
pub struct ReachableCallOwners(BTreeSet<u32>);

impl ReachableCallOwners {
    pub fn for_model(
        table: &solve::SolvePureCallTable,
        problem: &solve::SolveProblem,
        artifacts: &solve::SolveArtifacts,
        directional: bool,
    ) -> Option<Self> {
        Self::including_programs(table, problem, artifacts, directional, std::iter::empty())
    }

    /// Include target-owned scalar programs in the same transitive walk as
    /// the host. A direct owner can itself call other functions.
    pub fn including_programs<'a>(
        table: &solve::SolvePureCallTable,
        problem: &solve::SolveProblem,
        artifacts: &solve::SolveArtifacts,
        directional: bool,
        extra: impl IntoIterator<Item = &'a solve::ScalarProgramBlock>,
    ) -> Option<Self> {
        let mut walk = Calls::default();
        for block in extra {
            let Ok(()) = walk.visit_scalar_program_block(block);
        }
        let Ok(()) = walk.visit_solve_problem(problem);
        let Ok(()) = walk.visit_solve_artifacts(artifacts);
        let mut reached = BTreeSet::new();
        while let Some(id) = walk.pending.pop() {
            if !reached.insert(id.index()) {
                continue;
            }
            let owner = table.owner(id)?;
            walk.pending.extend(table.shared_body_source(id));
            let Ok(()) = walk.visit_typed_program(owner.body());
            if directional && let Some(direction) = owner.directional() {
                let Ok(()) = walk.visit_typed_program(direction.body());
            }
        }
        Some(Self(reached))
    }

    pub fn contains(&self, id: solve::SolvePureCallOwnerId) -> bool {
        self.0.contains(&id.index())
    }
}

#[derive(Default)]
struct Calls {
    pending: Vec<solve::SolvePureCallOwnerId>,
}

impl SolveVisitor for Calls {
    type Error = Infallible;

    fn visit_linear_op(
        &mut self,
        _: solve::LinearOpSliceKind,
        _: usize,
        op: &solve::LinearOp,
    ) -> Result<(), Self::Error> {
        let owner = match op {
            solve::LinearOp::PureCall { site, .. } => site.owner(),
            solve::LinearOp::PureCallDirectional { site, .. } => site.owner(),
            solve::LinearOp::PureCallObservation { site, .. } => site.value_site().owner(),
            _ => return Ok(()),
        };
        self.pending.push(owner);
        Ok(())
    }

    fn visit_typed_operation(
        &mut self,
        _: &solve::TypedProgram,
        _: usize,
        operation: &solve::SolveSpannedOperation,
    ) -> Result<(), Self::Error> {
        if let solve::SolveOperation::Call { owner, .. } = operation.operation() {
            self.pending.push(*owner);
        }
        Ok(())
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use rumoca_core::{SourceId, Span};
    use std::num::NonZeroU64;

    #[test]
    fn closure_keeps_nested_callees_and_omits_unrelated_owners() {
        let ty = solve::SolveValueType::scalar(solve::SolveScalarType::Boolean);
        let span = Span::from_offsets(SourceId::from_source_name("reachability.mo"), 0, 1);
        let leaf = |table: &mut solve::SolvePureCallTableBuilder, ordinal| {
            table.add_owner(
                solve::SolvePureCallIdentity::issued(NonZeroU64::new(ordinal).unwrap()),
                vec![ty.clone()],
                vec![solve::SolvePureCallOutput::result(ty.clone())],
                span,
                |builder, input, output| {
                    let value = builder.load(input[0], span)?;
                    builder.store(output[0], value, span)
                },
            )
        };
        let table = solve::SolvePureCallTable::construct(
            solve::SolveArithmeticProfile::BINARY64,
            |table| {
                let child = leaf(table, 1)?;
                leaf(table, 2)?;
                table.add_owner(
                    solve::SolvePureCallIdentity::issued(NonZeroU64::new(3).unwrap()),
                    vec![ty.clone()],
                    vec![solve::SolvePureCallOutput::result(ty.clone())],
                    span,
                    |builder, input, output| {
                        let value = builder.load(input[0], span)?;
                        let result = builder.call(child, &[value], span)?;
                        builder.store(output[0], result[0], span)
                    },
                )?;
                Ok(())
            },
        )
        .unwrap();
        let root = &table.owners()[2];
        let mut problem = solve::SolveProblem::default();
        let row = vec![
            solve::LinearOp::Const { dst: 0, value: 1.0 },
            solve::LinearOp::PureCall {
                dst_start: 1,
                input_starts: Box::new([0]),
                site: root.call_site(),
            },
            solve::LinearOp::StoreOutput { src: 1 },
        ];
        let block =
            solve::ScalarProgramBlock::with_output_indices(vec![row], vec![span], vec![0]).unwrap();
        problem.continuous.derivative_rhs.nodes = vec![solve::ComputeNode::ScalarPrograms(block)];
        let reached = ReachableCallOwners::for_model(
            &table,
            &problem,
            &solve::SolveArtifacts::default(),
            false,
        )
        .unwrap();
        assert!(reached.contains(root.id()));
        assert!(reached.contains(table.owners()[0].id()));
        assert!(!reached.contains(table.owners()[1].id()));
    }
}
