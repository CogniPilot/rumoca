//! Link the FMI typed entries for the output sets read by scalar and typed callers.
use super::{CodegenError, Json, PureCallFamilies, owner_json, route_calls};
use rumoca_ir_solve::{self as solve, SolveVisitor};
use std::collections::BTreeSet;
use std::convert::Infallible;
use std::sync::Arc;

mod program;

pub(crate) fn demand_suffix(reads: &[bool]) -> String {
    let mut name = String::from("_reads");
    for (index, &read) in reads.iter().enumerate() {
        if read {
            name.push('_');
            name.push_str(&index.to_string());
        }
    }
    name
}

#[derive(Clone, Copy, PartialEq, Eq, PartialOrd, Ord, serde::Serialize)]
struct ConstantBoolean {
    input: usize,
    value: bool,
}

#[derive(Clone, PartialEq, Eq, PartialOrd, Ord)]
struct Demand {
    family: usize,
    directional: bool,
    reads: Vec<bool>,
    constant_booleans: Vec<ConstantBoolean>,
}

impl Demand {
    fn symbol(&self) -> String {
        format!("{}{}", self.family, demand_suffix(&self.reads))
    }

    fn scalar_symbol(&self) -> String {
        let kind = if self.directional { "directional_" } else { "" };
        format!("rumoca_scalar_pure_{kind}{}", self.symbol())
    }
}

#[derive(Default)]
struct ScalarDemands(BTreeSet<(usize, bool, Vec<bool>)>);

impl SolveVisitor for ScalarDemands {
    type Error = Infallible;

    fn enter_linear_op_slice(
        &mut self,
        _: solve::LinearOpSliceKind,
        ops: &[solve::LinearOp],
    ) -> Result<(), Infallible> {
        self.0.extend(
            solve::ScalarCallDemand::in_program(ops)
                .into_values()
                .map(|call| (call.owner.index() as usize, call.directional, call.reads)),
        );
        Ok(())
    }
}

impl PureCallFamilies {
    pub(in crate::codegen) fn for_model(
        table: &solve::SolvePureCallTable,
        problem: &solve::SolveProblem,
        artifacts: &solve::SolveArtifacts,
    ) -> Result<Self, CodegenError> {
        let mut families = Self::new(table)?;
        let mut demands = ScalarDemands::default();
        let Ok(()) = demands.visit_solve_problem(problem);
        let Ok(()) = demands.visit_solve_artifacts(artifacts);
        families.link_demands(table, demands.0)?;
        Ok(families)
    }

    pub(super) fn link_demands(
        &mut self,
        table: &solve::SolvePureCallTable,
        scalar: impl IntoIterator<Item = (usize, bool, Vec<bool>)>,
    ) -> Result<(), CodegenError> {
        let linker = program::Linker {
            table,
            symbols: &self.symbols,
        };
        let scalar = scalar
            .into_iter()
            .map(|(owner, directional, reads)| {
                Ok(Demand {
                    family: linker.family(owner)?,
                    directional,
                    reads,
                    constant_booleans: Vec::new(),
                })
            })
            .collect::<Result<BTreeSet<_>, CodegenError>>()?;
        let mut pending = scalar.clone();
        linker.link_complete(
            Arc::make_mut(&mut self.owners).as_mut_slice(),
            false,
            &mut pending,
        )?;
        linker.link_complete(
            Arc::make_mut(&mut self.directional).as_mut_slice(),
            true,
            &mut pending,
        )?;
        let mut emitted = BTreeSet::new();
        while let Some(demand) = pending.pop_first() {
            if !emitted.insert(demand.clone()) {
                continue;
            }
            let scalar_entry = scalar.contains(&demand);
            let json = linker.specialized(&demand, scalar_entry, &mut pending)?;
            let target = if demand.directional {
                &mut self.directional
            } else {
                &mut self.owners
            };
            Arc::make_mut(target).push(json);
            if scalar_entry {
                self.variants.insert(demand.scalar_symbol());
            }
        }
        Ok(())
    }
}
