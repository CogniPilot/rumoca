//! Scalar calls that can pass an immutable image in the callee's type.
//!
//! A literal input reaches the wrapper as a `double` table that the wrapper
//! rounds to `float` on every call. When the callee's input is Binary32 the
//! rounded image is fixed at generation, so the call site declares it and
//! passes it to the wrapper's typed entry, which reads it in place. The same
//! owner set gates both the call site and the emission of the typed entry.

use std::collections::{BTreeMap, BTreeSet};
use std::convert::Infallible;
use std::sync::Arc;

use rumoca_ir_solve::{self as solve, SolveVisitor};
use rumoca_phase_solve::literal_call_inputs::{ScalarLiteralInputs, constant_integer_result};
use serde_json::Value as Json;

#[derive(Debug, Default)]
pub(super) struct LaneIntegerLiterals {
    tables: BTreeMap<u32, Arc<[i64]>>,
    calls: BTreeMap<ScalarLiteralInputs, Vec<(usize, u32)>>,
}

impl LaneIntegerLiterals {
    pub(super) fn prepare(
        table: &solve::SolvePureCallTable,
        problem: &solve::SolveProblem,
        artifacts: &solve::SolveArtifacts,
    ) -> (Self, BTreeSet<usize>) {
        let tables = table
            .owners()
            .iter()
            .filter_map(|owner| Some((owner.id().index(), constant_integer_result(owner)?)))
            .collect::<BTreeMap<_, _>>();
        if tables.is_empty() {
            return (Self::default(), BTreeSet::new());
        }
        let mut uses = LaneIntegerUses {
            table,
            tables: &tables,
            calls: BTreeMap::new(),
            callees: BTreeSet::new(),
        };
        let Ok(()) = uses.visit_solve_problem(problem);
        let Ok(()) = uses.visit_solve_artifacts(artifacts);
        let used: BTreeSet<_> = uses
            .calls
            .values()
            .flatten()
            .map(|&(_, owner)| owner)
            .collect();
        (
            Self {
                tables: tables
                    .iter()
                    .filter(|(owner, _)| used.contains(owner))
                    .map(|(&owner, cells)| (owner, Arc::clone(cells)))
                    .collect(),
                calls: uses.calls,
            },
            uses.callees,
        )
    }

    pub(super) fn input_symbols(
        &self,
        call: &ScalarLiteralInputs,
    ) -> Option<BTreeMap<usize, String>> {
        Some(
            self.calls
                .get(call)?
                .iter()
                .map(|&(input, owner)| (input, integer_symbol(owner)))
                .collect(),
        )
    }

    pub(super) fn table_view(&self) -> minijinja::Value {
        minijinja::Value::from_serialize(
            self.tables
                .iter()
                .map(|(&owner, cells)| (integer_symbol(owner), cells.as_ref()))
                .collect::<BTreeMap<_, _>>(),
        )
    }
}

fn integer_symbol(owner: u32) -> String {
    format!("rmc_lane_integer_result_{owner}")
}

struct LaneIntegerUses<'table> {
    table: &'table solve::SolvePureCallTable,
    tables: &'table BTreeMap<u32, Arc<[i64]>>,
    calls: BTreeMap<ScalarLiteralInputs, Vec<(usize, u32)>>,
    callees: BTreeSet<usize>,
}

impl SolveVisitor for LaneIntegerUses<'_> {
    type Error = Infallible;

    fn enter_linear_op_slice(
        &mut self,
        _: solve::LinearOpSliceKind,
        ops: &[solve::LinearOp],
    ) -> Result<(), Infallible> {
        for (index, call) in ScalarLiteralInputs::in_program(ops) {
            let inputs = call
                .nullary_result_inputs()
                .filter(|&(_, owner)| self.tables.contains_key(&owner))
                .collect::<Vec<_>>();
            if inputs.is_empty() {
                continue;
            }
            let solve::LinearOp::PureCall { site, .. } = &ops[index] else {
                continue;
            };
            if self.table.matches_site(site) {
                self.callees.insert(site.owner().index() as usize);
                self.calls.insert(call, inputs);
            }
        }
        Ok(())
    }
}

#[derive(Default)]
struct Collector {
    owners: BTreeSet<usize>,
}

impl SolveVisitor for Collector {
    type Error = Infallible;

    fn enter_linear_op_slice(
        &mut self,
        _: solve::LinearOpSliceKind,
        ops: &[solve::LinearOp],
    ) -> Result<(), Infallible> {
        for input in solve::passed_constant_call_inputs(ops) {
            let Some(solve::LinearOp::PureCall { site, .. }) = ops.get(input.call) else {
                continue;
            };
            if super::scalar_program_plan::binary32_literal(
                site.inputs().get(input.input),
                &input.values,
            )
            .is_some()
            {
                self.owners.insert(site.owner().index() as usize);
            }
        }
        Ok(())
    }
}

/// The owners some scalar call passes a Binary32 literal image.
pub(super) fn typed_literal_owners(
    problem: &solve::SolveProblem,
    artifacts: &solve::SolveArtifacts,
) -> BTreeSet<usize> {
    let mut collector = Collector::default();
    let Ok(()) = collector.visit_solve_problem(problem);
    let Ok(()) = collector.visit_solve_artifacts(artifacts);
    collector.owners
}

/// Mark the primal wrappers of those owners' families: each emits the typed
/// entry the call sites name. A view's family is its symbol's leading id.
pub(super) fn mark_typed_entries(owners: &mut [Json], typed: &BTreeSet<usize>, symbols: &[u32]) {
    mark_entries(owners, typed, symbols, false);
}

pub(super) fn mark_integer_entries(owners: &mut [Json], typed: &BTreeSet<usize>, symbols: &[u32]) {
    mark_entries(owners, typed, symbols, true);
}

fn mark_entries(owners: &mut [Json], typed: &BTreeSet<usize>, symbols: &[u32], integers: bool) {
    let families: BTreeSet<u32> = typed
        .iter()
        .filter_map(|&owner| symbols.get(owner).copied())
        .collect();
    for view in owners {
        let family = match view["symbol"].as_str() {
            Some(symbol) => symbol
                .split('_')
                .next()
                .and_then(|id| id.parse::<u32>().ok()),
            None => view["id"].as_u64().and_then(|id| u32::try_from(id).ok()),
        };
        if family.is_some_and(|family| families.contains(&family)) {
            view["typed_literal_entry"] = Json::Bool(true);
            if integers {
                view["typed_integer_entry"] = Json::Bool(true);
            }
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::codegen::scalar_program_plan::binary32_literal;
    use rumoca_core::{SourceId, Span};
    use std::num::NonZeroU64;

    #[test]
    fn integer_lanes_use_only_the_complete_proven_literal_result() {
        let arithmetic = solve::SolveArithmeticProfile::BINARY64;
        let indices =
            solve::SolveValueType::tensor(solve::SolveScalarType::integer(arithmetic), vec![2])
                .unwrap();
        let span = Span::from_offsets(SourceId::from_source_name("Lane.mo"), 0, 1);
        let table = solve::SolvePureCallTable::construct(arithmetic, |table| {
            table.add_owner(
                solve::SolvePureCallIdentity::issued(NonZeroU64::MIN),
                vec![],
                vec![solve::SolvePureCallOutput::result(indices.clone())],
                span,
                |builder, _, outputs| {
                    let cells =
                        [2, 3].map(|value| solve::SolveValue::integer(arithmetic, value).unwrap());
                    let first = builder.constant(cells[0].clone(), span)?;
                    let second = builder.constant(cells[1].clone(), span)?;
                    let result = builder.construct_aggregate(&[first, second], vec![2], span)?;
                    builder.store(outputs[0], result, span)
                },
            )?;
            table.add_owner(
                solve::SolvePureCallIdentity::issued(NonZeroU64::new(2).unwrap()),
                vec![indices.clone()],
                vec![solve::SolvePureCallOutput::result(indices)],
                span,
                |builder, inputs, outputs| {
                    let value = builder.load(inputs[0], span)?;
                    builder.store(outputs[0], value, span)
                },
            )?;
            Ok(())
        })
        .unwrap();
        let owner = &table.owners()[0];
        let tables =
            BTreeMap::from([(owner.id().index(), constant_integer_result(owner).unwrap())]);
        let producer = solve::LinearOp::PureCall {
            dst_start: 0,
            input_starts: Box::new([]),
            site: owner.call_site(),
        };
        let consumer = solve::LinearOp::PureCall {
            dst_start: 2,
            input_starts: Box::new([0]),
            site: table.owners()[1].call_site(),
        };
        let collect = |ops: &[solve::LinearOp]| {
            let mut uses = LaneIntegerUses {
                table: &table,
                tables: &tables,
                calls: BTreeMap::new(),
                callees: BTreeSet::new(),
            };
            uses.enter_linear_op_slice(
                solve::LinearOpSliceKind::ScalarProgram {
                    program_index: 0,
                    span: Some(span),
                },
                ops,
            )
            .unwrap();
            uses.calls.into_values().flatten().collect::<Vec<_>>()
        };
        assert_eq!(
            collect(&[producer.clone(), consumer.clone()]),
            [(0, owner.id().index())]
        );
        let replace_first = solve::LinearOp::LoadP { dst: 0, index: 0 };
        assert!(collect(&[producer, replace_first, consumer]).is_empty());
    }

    fn real(format: solve::SolveRealFormat) -> solve::SolveValueType {
        solve::SolveValueType::scalar(solve::SolveScalarType::Real { format })
    }

    /// The image is the wrapper's `(float)` rounding of each value, done once.
    #[test]
    fn a_binary32_input_gets_the_rounded_image_of_finite_literals() {
        let ty = real(solve::SolveRealFormat::Binary32);
        let values = [0.1, -2.5, 1.0e-40, 3.0e38];
        let image = binary32_literal(Some(&ty), &values).expect("finite image");
        let expected: Vec<u32> = values.iter().map(|&v| (v as f32).to_bits()).collect();
        assert_eq!(image, expected);
    }

    /// A value the rounding leaves non-finite keeps the runtime import, and a
    /// Binary64 input passes the caller's table unconverted already.
    #[test]
    fn non_finite_images_and_binary64_inputs_are_not_typed() {
        let single = real(solve::SolveRealFormat::Binary32);
        assert_eq!(binary32_literal(Some(&single), &[1.0, 1.0e39]), None);
        assert_eq!(binary32_literal(Some(&single), &[f64::NAN]), None);
        let double = real(solve::SolveRealFormat::Binary64);
        assert_eq!(binary32_literal(Some(&double), &[1.0]), None);
        assert_eq!(binary32_literal(None, &[1.0]), None);
    }

    /// Every wrapper of a marked family, its variants included, gets the
    /// typed entry; other families keep the plain wrapper only.
    #[test]
    fn the_typed_entry_marks_every_wrapper_of_a_called_family() {
        let mut owners = vec![
            serde_json::json!({ "id": 3 }),
            serde_json::json!({ "id": 7, "symbol": "3_reads_0_packed2" }),
            serde_json::json!({ "id": 4 }),
            serde_json::json!({ "id": 5, "symbol": "30_reads_1" }),
        ];
        // Owners 3 and 6 share family 3.
        let symbols = [0, 1, 2, 3, 4, 30, 3];
        mark_typed_entries(&mut owners, &BTreeSet::from([6]), &symbols);
        let marked: Vec<bool> = owners
            .iter()
            .map(|view| view["typed_literal_entry"] == Json::Bool(true))
            .collect();
        assert_eq!(marked, [true, true, false, false]);
    }
}
