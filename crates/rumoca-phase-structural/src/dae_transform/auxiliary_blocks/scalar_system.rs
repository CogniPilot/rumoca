//! Square blocks of source-authored scalar equations, never tensor row views.

mod affine;

use std::sync::Arc;

use rumoca_ir_dae as dae;

use super::linear_map::MaterializedSources;
use super::tensor_expression::TensorExpression;
use super::{AuxiliaryBlock, AuxiliarySystem};
use affine::{AffineExpression, AffinePlan};

struct SupportedRow<'dae, 'plan> {
    residual: dae::ExprId<'dae>,
    support: &'plan [u32],
}

/// Source-order residuals and their shared affine proof. Only terminal
/// materialization can change between passes of the same facts collection.
pub(super) struct CarriedSupports<'dae> {
    residuals: Vec<dae::ExprId<'dae>>,
    plan: AffinePlan<'dae>,
}

impl<'dae> CarriedSupports<'dae> {
    fn new(view: dae::DaeView<'dae>) -> Self {
        let residuals: Vec<_> = view
            .continuous_owners()
            .filter_map(|owner| match owner {
                dae::ContinuousOwnerView::Residual { equation, .. } => Some(equation.residual()),
                _ => None,
            })
            .collect();
        let plan = AffinePlan::new(view, &residuals);
        Self { residuals, plan }
    }

    fn rows(&self) -> Vec<SupportedRow<'dae, '_>> {
        self.residuals
            .iter()
            .filter_map(|&residual| {
                let support = self.plan.support(residual)?;
                (!support.is_empty()).then_some(SupportedRow { residual, support })
            })
            .collect()
    }
}

/// Only connected components with as many residuals as variables can define
/// a block. Their support proof also determines which coefficients to build.
pub(super) fn derive_systems<'dae>(
    sources: &mut MaterializedSources<'dae, '_>,
    blocks: &mut [Option<Arc<AuxiliaryBlock>>],
    earlier: Option<CarriedSupports<'dae>>,
) -> CarriedSupports<'dae> {
    let mut carried = earlier.unwrap_or_else(|| CarriedSupports::new(sources.view));
    carried.plan.refresh(sources);
    let rows = carried.rows();
    let square = square_components(&rows, sources.view.variable_count());
    if square.is_empty() {
        return carried;
    }
    let roots = square
        .iter()
        .flat_map(|(_, component)| component)
        .map(|&row| rows[row].residual);
    let coefficients = carried.plan.coefficients(roots);
    for (variables, component) in square {
        let block = source_block(sources, &rows, &coefficients, &variables, &component);
        if let Some(block) = block {
            let block = Arc::new(block);
            for variable in variables {
                blocks[variable as usize] = Some(Arc::clone(&block));
            }
        }
    }
    carried
}

/// Declaration and row ordinals are dense. Visit each bipartite edge once
/// from either end, restoring the source order of both sides before assembly.
fn square_components(
    rows: &[SupportedRow<'_, '_>],
    variable_count: usize,
) -> Vec<(Vec<u32>, Vec<usize>)> {
    let mut incidence = vec![Vec::new(); variable_count];
    for (row, equation) in rows.iter().enumerate() {
        for &variable in equation.support {
            incidence[variable as usize].push(row);
        }
    }
    let mut visited = vec![false; rows.len()];
    let mut square = Vec::new();
    let mut pending = Vec::new();
    for first in 0..variable_count {
        if incidence[first].is_empty() {
            continue;
        }
        let (mut variables, mut component) =
            collect_component(first, rows, &mut incidence, &mut visited, &mut pending);
        if variables.len() == component.len() {
            variables.sort_unstable();
            component.sort_unstable();
            square.push((variables, component));
        }
    }
    square
}

fn collect_component(
    first: usize,
    rows: &[SupportedRow<'_, '_>],
    incidence: &mut [Vec<usize>],
    visited: &mut [bool],
    pending: &mut Vec<usize>,
) -> (Vec<u32>, Vec<usize>) {
    pending.push(first);
    let mut variables = Vec::new();
    let mut component = Vec::new();
    while let Some(variable) = pending.pop() {
        if incidence[variable].is_empty() {
            continue;
        }
        variables.push(variable as u32);
        for row in incidence[variable].drain(..) {
            if !std::mem::replace(&mut visited[row], true) {
                component.push(row);
                pending.extend(rows[row].support.iter().map(|&id| id as usize));
            }
        }
    }
    (variables, component)
}

fn source_block(
    sources: &mut MaterializedSources<'_, '_>,
    rows: &[SupportedRow<'_, '_>],
    coefficients: &[Option<Box<AffineExpression>>],
    variables: &[u32],
    selected: &[usize],
) -> Option<AuxiliaryBlock> {
    let equations: Vec<_> = selected
        .iter()
        .map(|&row| {
            coefficients[rows[row].residual.index() as usize]
                .as_deref()
                .expect("a residual with an affine support has an affine decomposition")
        })
        .collect();
    let matrix = TensorExpression::Array(
        equations
            .iter()
            .map(|row| {
                TensorExpression::Array(
                    variables
                        .iter()
                        .map(|variable| {
                            row.terms
                                .get(variable)
                                .cloned()
                                .unwrap_or_else(affine::zero)
                        })
                        .collect(),
                )
            })
            .collect(),
    );
    let rhs = TensorExpression::Array(
        equations
            .iter()
            .map(|row| TensorExpression::Negate(Box::new(row.offset.clone())))
            .collect(),
    );
    AuxiliaryBlock::derive(
        sources,
        *variables.first()?,
        u32::try_from(variables.len()).ok()?,
        AuxiliarySystem::Scalars {
            variables: variables.into(),
            residuals: selected
                .iter()
                .map(|&row| rows[row].residual.index())
                .collect(),
            matrix,
            rhs,
        },
    )
}
