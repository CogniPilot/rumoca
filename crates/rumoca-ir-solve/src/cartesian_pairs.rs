//! Checked direct-read kinematics for the optional Cartesian step profile.

use serde::{Deserialize, Serialize};

use crate::index_runs::PairRuns;
use crate::{ComputeBlock, ComputeNode, LinearOp};

/// Complete, disjoint position/velocity pairs bound to their derivative rows.
/// No caller-provided names or coordinate offsets establish kinematics.
#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct CartesianPairPlan {
    state_count: usize,
    pairs: PairRuns,
}

#[derive(Clone, Debug, PartialEq, Eq, thiserror::Error)]
#[error("Cartesian partition refused: {0}")]
pub struct CartesianPairError(pub String);

impl CartesianPairPlan {
    /// Check a producer's complete partition against the actual derivative
    /// program. Replay invokes this same check at the Solve root boundary.
    pub fn checked(
        state_count: usize,
        pairs: PairRuns,
        derivative: &ComputeBlock,
    ) -> Result<Self, CartesianPairError> {
        let reads = direct_state_derivative_reads(derivative, state_count)
            .ok_or_else(|| CartesianPairError("unsupported derivative output form".into()))?;
        // Extent, bounds and uniqueness are checked on the runs before any
        // pair is walked; the runs are never expanded.
        if state_count == 0 || pairs.len().checked_mul(2) != Some(state_count) {
            return Err(CartesianPairError(
                "partition does not cover all states".into(),
            ));
        }
        pairs
            .check_within(state_count)
            .map_err(|_| CartesianPairError("invalid position/velocity extent".into()))?;
        pairs
            .check_disjoint()
            .map_err(|_| CartesianPairError("overlapping position/velocity pairs".into()))?;
        for [position, velocity] in pairs.iter() {
            if reads[position] != Some(velocity) || reads[velocity].is_some() {
                return Err(CartesianPairError(
                    "position derivative is not its velocity".into(),
                ));
            }
        }
        Ok(Self { state_count, pairs })
    }

    pub fn state_count(&self) -> usize {
        self.state_count
    }

    pub fn pairs(&self) -> &PairRuns {
        &self.pairs
    }

    pub fn validate(&self, derivative: &ComputeBlock) -> Result<(), CartesianPairError> {
        Self::checked(self.state_count, self.pairs.clone(), derivative).map(|_| ())
    }
}

/// Read-only register provenance: `Some(i)` means this output is exactly a
/// direct `Y[i]` read, including copies. Arithmetic and calls never prove one.
/// Checked affine identity Maps retain their original index maps. A coupled
/// LinSolve owns nonidentity acceleration rows; other aggregates decline.
pub fn direct_state_derivative_reads(
    block: &ComputeBlock,
    state_count: usize,
) -> Option<Vec<Option<usize>>> {
    block.direct_y_reads(state_count, state_count)
}

/// This query proves only a single direct state read per affine invocation.
/// Every executed op is accounted for, including unused loads. It does not
/// turn a Map into backend scalar programs or infer physical coordinates.
pub(crate) fn identity_map_reads(
    node: &ComputeNode,
    output_count: usize,
    y_count: usize,
) -> Option<(Vec<usize>, Vec<usize>)> {
    use std::collections::BTreeMap;
    let ComputeNode::Map {
        domain,
        output_map,
        base_ops,
        load_strides,
        const_strides,
        ..
    } = node
    else {
        return None;
    };
    node.validate_shape_contract("Cartesian identity Map", 0)
        .ok()?;
    if domain.scalar_count().ok()? > output_count || !const_strides.is_empty() {
        return None;
    }
    crate::RegisterVersionProgram::derive(base_ops)?;
    let mut registers = BTreeMap::new();
    let mut output = None;
    for (position, op) in base_ops.iter().enumerate() {
        match *op {
            LinearOp::LoadY { dst, index } => {
                let map = crate::TensorOutputMap {
                    start: index,
                    strides: load_strides
                        .iter()
                        .find(|s| s.op_position == position)
                        .map(|s| s.terms.clone())
                        .unwrap_or_default(),
                };
                if map.output_count(domain).ok()? > y_count {
                    return None;
                }
                registers.insert(dst, map);
            }
            LinearOp::Move { dst, src } => {
                let source = registers.get(&src)?.clone();
                registers.insert(dst, source);
            }
            LinearOp::StoreOutput { src } if output.is_none() => {
                output = Some(registers.get(&src)?.clone());
            }
            _ => return None,
        }
    }
    let indices = output_map.output_indices(domain).ok()?;
    let sources = output?.output_indices(domain).ok()?;
    (indices.len() == sources.len()).then_some((indices, sources))
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::{ScalarProgramBlock, TensorInputKind, UnaryOp};
    use rumoca_core::{ProvenanceSpan, SourceId, Span};

    fn provenance() -> ProvenanceSpan {
        Span::from_offsets(SourceId::from_source_name(file!()), 0, 1)
            .require_provenance("Cartesian fixture")
            .unwrap()
    }

    fn derivative(second: Vec<LinearOp>) -> ComputeBlock {
        ComputeBlock::from_scalar_program_block(
            ScalarProgramBlock::with_source_span(
                vec![
                    vec![
                        LinearOp::LoadY { dst: 0, index: 1 },
                        LinearOp::StoreOutput { src: 0 },
                    ],
                    second,
                ],
                provenance(),
            )
            .unwrap(),
        )
    }

    fn oscillator() -> ComputeBlock {
        derivative(vec![
            LinearOp::LoadY { dst: 0, index: 0 },
            LinearOp::Unary {
                dst: 1,
                op: UnaryOp::Neg,
                arg: 0,
            },
            LinearOp::StoreOutput { src: 1 },
        ])
    }

    #[test]
    fn actual_direct_read_is_required_and_pairs_cover_exactly_once() {
        let rhs = oscillator();
        assert!(CartesianPairPlan::checked(2, PairRuns::from_entries([[0, 1]]), &rhs).is_ok());
        for pairs in [
            vec![],
            vec![[1, 0]],
            vec![[0, 0]],
            vec![[0, 2]],
            vec![[0, 1], [0, 1]],
        ] {
            let pairs = PairRuns::from_entries(pairs);
            assert!(CartesianPairPlan::checked(2, pairs, &rhs).is_err());
        }
    }

    #[test]
    fn algebraic_rate_reads_do_not_become_state_pairs() {
        let rhs = derivative(vec![
            LinearOp::LoadY { dst: 0, index: 2 },
            LinearOp::StoreOutput { src: 0 },
        ]);
        assert_eq!(rhs.direct_y_reads(2, 3), Some(vec![Some(1), Some(2)]));
        assert_eq!(
            direct_state_derivative_reads(&rhs, 2),
            Some(vec![Some(1), None])
        );
        assert!(rhs.direct_y_reads(3, 3).is_none());
        assert!(rhs.direct_y_reads(1, 3).is_none());
    }

    #[test]
    fn packed_loads_and_copies_preserve_exact_state_components() {
        let rhs = ComputeBlock::from_scalar_program_block(
            ScalarProgramBlock::with_source_span(
                vec![
                    vec![
                        LinearOp::TensorLoad {
                            dst_start: 0,
                            input: TensorInputKind::Y,
                            input_start: 2,
                            count: 2,
                            seed_start: None,
                            lanes: 1,
                        },
                        LinearOp::Move { dst: 2, src: 0 },
                        LinearOp::Const {
                            dst: 0,
                            value: 99.0,
                        },
                        LinearOp::StoreOutput { src: 2 },
                        LinearOp::StoreOutputRange {
                            start: 1,
                            count: 1,
                            stride: 1,
                        },
                    ],
                    vec![
                        LinearOp::Const { dst: 0, value: 0.0 },
                        LinearOp::Move { dst: 1, src: 0 },
                        LinearOp::StoreOutputRange {
                            start: 0,
                            count: 2,
                            stride: 1,
                        },
                    ],
                ],
                provenance(),
            )
            .unwrap(),
        );
        let plan =
            CartesianPairPlan::checked(4, PairRuns::from_entries([[0, 2], [1, 3]]), &rhs).unwrap();
        assert_eq!(plan.pairs().iter().collect::<Vec<_>>(), [[0, 2], [1, 3]]);
    }

    #[test]
    fn register_overwrites_invalidate_identity_and_wire_rebinds_to_source() {
        let good = oscillator();
        let plan = CartesianPairPlan::checked(2, PairRuns::from_entries([[0, 1]]), &good).unwrap();
        let mut bad = good.clone();
        bad.nodes = derivative(vec![
            LinearOp::Const { dst: 0, value: 1.0 },
            LinearOp::StoreOutput { src: 0 },
        ])
        .nodes;
        let ComputeNode::ScalarPrograms(rows) = &bad.nodes[0] else {
            unreachable!()
        };
        let mut programs = rows.programs().to_vec();
        programs[0].insert(1, LinearOp::Const { dst: 0, value: 0.0 });
        bad = ComputeBlock::from_scalar_program_block(
            ScalarProgramBlock::with_source_span(programs, provenance()).unwrap(),
        );
        let replay: CartesianPairPlan =
            serde_json::from_str(&serde_json::to_string(&plan).unwrap()).unwrap();
        assert!(replay.validate(&bad).is_err());
    }

    /// An oscillator problem with its checked partition (q, v).
    fn oscillator_problem() -> crate::SolveProblem {
        let layout = crate::VarLayout::from_parts(
            [
                ("q".into(), crate::scalar_slot_y(0)),
                ("v".into(), crate::scalar_slot_y(1)),
            ]
            .into(),
            2,
            0,
        );
        let mut problem = crate::SolveProblem::with_derivative_rhs(oscillator(), layout).unwrap();
        let pairs = PairRuns::from_entries([[0, 1]]);
        problem.cartesian_pairs =
            Some(CartesianPairPlan::checked(2, pairs, &problem.continuous.derivative_rhs).unwrap());
        problem
    }

    /// Runs claiming more entries than the model holds are read without
    /// expansion (a 2^62-entry list would not fit in memory) and refused by
    /// the root's extent checks. On a 32-bit target the claim doesn't fit a
    /// usize and is refused on read.
    #[test]
    fn run_claims_past_the_state_extent_are_refused_at_the_root_without_expansion() {
        let wire = serde_json::to_value(oscillator_problem()).unwrap();
        let claim: u64 = u64::MAX / 4;
        let fits = usize::try_from(claim).is_ok();
        let refused = |field: &str, path: [&str; 2], runs: serde_json::Value| {
            let mut forged = wire.clone();
            forged[path[0]][path[1]] = runs;
            let error = serde_json::from_value::<crate::SolveProblem>(forged).unwrap_err();
            let error = error.to_string();
            assert!(!fits || error.contains(field), "{field}: {error}");
        };
        let pairs = ["cartesian_pairs", "pairs"];
        refused(
            "cover all states",
            pairs,
            serde_json::json!([[0, 1, claim]]),
        );
        let given = ["initialization", "given_state_indices"];
        refused(
            "given_state_indices",
            given,
            serde_json::json!([[0, claim]]),
        );
        refused("given_state_indices", given, serde_json::json!([[1, 2]]));
        refused("another writer", given, serde_json::json!([[0, 1], [0, 1]]));
    }

    #[test]
    fn root_json_and_binary_replay_bind_the_partition_to_the_actual_rows() {
        let problem = oscillator_problem();
        let wire = serde_json::to_value(&problem).unwrap();
        let replay: crate::SolveProblem = serde_json::from_value(wire.clone()).unwrap();
        assert_eq!(replay.cartesian_pairs, problem.cartesian_pairs);
        let binary: crate::SolveProblem =
            bincode::deserialize(&bincode::serialize(&problem).unwrap()).unwrap();
        assert_eq!(binary.cartesian_pairs, problem.cartesian_pairs);

        let mut forged = wire.clone();
        forged["cartesian_pairs"]["pairs"][0][1] = 0.into();
        assert!(serde_json::from_value::<crate::SolveProblem>(forged).is_err());
        let mut old = wire.clone();
        old["schema_version"] = (crate::SOLVE_SCHEMA_VERSION - 1).into();
        assert!(serde_json::from_value::<crate::SolveProblem>(old).is_err());
        let mut absent = wire;
        absent.as_object_mut().unwrap().remove("cartesian_pairs");
        assert!(
            serde_json::from_value::<crate::SolveProblem>(absent)
                .unwrap()
                .cartesian_pairs
                .is_none()
        );
    }
}
