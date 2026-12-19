//! Scalar calls whose literal Real inputs the callee reads as Binary32.
//!
//! A literal input reaches the wrapper as a `double` table that the wrapper
//! rounds to `float` on every call. When the callee's input is Binary32 the
//! rounded image is fixed at generation, so the call site declares it and
//! passes it to the wrapper's typed entry, which reads it in place. The same
//! owner set gates both the call site and the emission of the typed entry.

use std::collections::BTreeSet;
use std::convert::Infallible;

use rumoca_ir_solve::{self as solve, SolveVisitor};
use serde_json::Value as Json;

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
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::codegen::scalar_program_plan::binary32_literal;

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
