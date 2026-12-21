//! Square blocks of source-authored scalar equations, never tensor row views.

mod affine;

use std::collections::{BTreeMap, BTreeSet};
use std::rc::Rc;
use std::sync::Arc;

use rumoca_ir_dae as dae;

use super::linear_map::MaterializedSources;
use super::tensor_expression::TensorExpression;
use super::{AuxiliaryBlock, AuxiliarySystem};
use affine::{AffineExpression, AffineProof, AffineSupport};

struct ScalarEquation {
    residual: u32,
    affine: AffineExpression,
}

/// A residual the affine support admits: the variables its decomposition
/// carries terms for.
struct SupportedRow<'dae> {
    residual: dae::ExprId<'dae>,
    support: Rc<BTreeSet<u32>>,
}

/// Square connected blocks of affine residuals. The blocks are found from
/// each residual's affine support alone; coefficients are built only for the
/// rows of a square block, the only rows a block reads.
pub(super) fn derive_systems(
    sources: &mut MaterializedSources<'_, '_>,
    blocks: &mut [Option<Arc<AuxiliaryBlock>>],
) {
    let view = sources.view;
    let mut support = AffineSupport::new(sources);
    let rows: Vec<_> = view
        .continuous_owners()
        .filter_map(|owner| {
            let dae::ContinuousOwnerView::Residual { equation, .. } = owner else {
                return None;
            };
            let residual = equation.residual();
            let support = support.expression(residual)?;
            (!support.is_empty()).then_some(SupportedRow { residual, support })
        })
        .collect();
    let mut incidence = BTreeMap::<u32, Vec<usize>>::new();
    for (row, equation) in rows.iter().enumerate() {
        for &variable in equation.support.iter() {
            incidence.entry(variable).or_default().push(row);
        }
    }
    let mut remaining: BTreeSet<_> = incidence.keys().copied().collect();
    let mut square = Vec::new();
    while let Some(first) = remaining.pop_first() {
        let (variables, component) = connected_rows(first, &rows, &incidence, &mut remaining);
        if variables.len() == component.len() {
            square.push((variables, component));
        }
    }
    let mut proof = AffineProof::new(sources);
    #[cfg(debug_assertions)]
    for row in &rows {
        let proved = proof
            .expression(row.residual)
            .map(|affine| affine.terms.into_keys());
        debug_assert!(
            proved.is_some_and(|keys| keys.eq(row.support.iter().copied())),
            "the affine support of residual {} is its decomposition's terms",
            row.residual.index()
        );
    }
    let mut equations = BTreeMap::new();
    for &row in square.iter().flat_map(|(_, component)| component) {
        let affine = proof
            .expression(rows[row].residual)
            .expect("a residual with an affine support has an affine decomposition");
        equations.insert(
            row,
            ScalarEquation {
                residual: rows[row].residual.index(),
                affine,
            },
        );
    }
    for (variables, component) in square {
        let block = source_block(sources, &equations, &variables, &component);
        if let Some(block) = block {
            let block = Arc::new(block);
            for variable in variables {
                blocks[variable as usize] = Some(Arc::clone(&block));
            }
        }
    }
}

fn connected_rows(
    first: u32,
    rows: &[SupportedRow<'_>],
    incidence: &BTreeMap<u32, Vec<usize>>,
    remaining: &mut BTreeSet<u32>,
) -> (BTreeSet<u32>, BTreeSet<usize>) {
    let mut variables = BTreeSet::from([first]);
    let mut selected = BTreeSet::new();
    let mut pending = vec![first];
    while let Some(variable) = pending.pop() {
        for &row in &incidence[&variable] {
            if !selected.insert(row) {
                continue;
            }
            discover_variables(&rows[row], &mut variables, remaining, &mut pending);
        }
    }
    (variables, selected)
}

fn discover_variables(
    row: &SupportedRow<'_>,
    variables: &mut BTreeSet<u32>,
    remaining: &mut BTreeSet<u32>,
    pending: &mut Vec<u32>,
) {
    for &variable in row.support.iter() {
        if variables.insert(variable) {
            remaining.remove(&variable);
            pending.push(variable);
        }
    }
}

fn source_block(
    sources: &mut MaterializedSources<'_, '_>,
    rows: &BTreeMap<usize, ScalarEquation>,
    variables: &BTreeSet<u32>,
    selected: &BTreeSet<usize>,
) -> Option<AuxiliaryBlock> {
    let matrix = TensorExpression::Array(
        selected
            .iter()
            .map(|&row| {
                TensorExpression::Array(
                    variables
                        .iter()
                        .map(|variable| {
                            rows[&row]
                                .affine
                                .terms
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
        selected
            .iter()
            .map(|&row| TensorExpression::Negate(Box::new(rows[&row].affine.offset.clone())))
            .collect(),
    );
    let mut operands = Vec::new();
    matrix.operands(&mut operands);
    rhs.operands(&mut operands);
    let mut states = BTreeSet::new();
    for operand in operands {
        states.extend(sources.value_anchors(operand.expression)?.iter());
    }
    Some(AuxiliaryBlock {
        variable: *variables.first()?,
        extent: u32::try_from(variables.len()).ok()?,
        system: AuxiliarySystem::Scalars {
            variables: variables.iter().copied().collect(),
            residuals: selected.iter().map(|&row| rows[&row].residual).collect(),
            matrix,
            rhs,
        },
        state_anchors: states.into_iter().collect(),
    })
}
