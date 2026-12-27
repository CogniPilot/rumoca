//! Source-owned affine tensor blocks available to index reduction.

mod linear_map;
mod reconstruction;
mod scalar_system;
mod tensor_expression;
mod tensor_reconstruction;

use std::collections::{BTreeMap, BTreeSet};
use std::sync::Arc;

use rumoca_ir_dae as dae;

use super::constraints::{DifferentiationFacts, FactRead};

pub(super) use linear_map::derive_state_blocks;
#[cfg(test)]
pub(super) use linear_map::relevance_report;
pub(super) use reconstruction::{
    AuxiliaryExpression, AuxiliaryFunctions, LinearSolveHelper, create_functions,
    create_source_functions,
};
use tensor_expression::{SourceValue, TensorExpression};

/// One source-authored scalar dot equation, `unknown * coefficient = rhs`.
/// Neither the vector entries nor its scalar equation views become owners.
#[derive(Clone, PartialEq)]
pub(super) struct DotEquation {
    pub(super) residual: u32,
    pub(super) coefficient: SourceValue,
    pub(super) rhs: SourceValue,
}

#[derive(Clone, PartialEq)]
enum AuxiliarySystem {
    DotRows(Box<[DotEquation]>),
    Map {
        residual: u32,
        matrix: TensorExpression,
        rhs: TensorExpression,
    },
    VectorRows {
        residuals: Box<[u32]>,
        matrix: TensorExpression,
        rhs: TensorExpression,
    },
    Scalars {
        variables: Box<[u32]>,
        residuals: Box<[u32]>,
        matrix: TensorExpression,
        rhs: TensorExpression,
    },
}

/// A square source block whose coefficient and RHS values have independent
/// state/invariant definitions. Its runtime domain is the nonsingular matrix
/// domain enforced by the checked aggregate solve.
#[derive(Clone, PartialEq)]
pub(super) struct AuxiliaryBlock {
    pub(super) variable: u32,
    pub(super) extent: u32,
    system: AuxiliarySystem,
    operands: Box<[SourceValue]>,
    pub(super) state_anchors: Box<[u32]>,
}

impl AuxiliaryBlock {
    fn has_identity_coefficient(&self) -> bool {
        matches!(&self.system, AuxiliarySystem::Map { matrix, .. } if matrix.is_identity(self.extent))
    }

    #[cfg(test)]
    pub(super) fn coefficient_node_count(&self) -> usize {
        match &self.system {
            AuxiliarySystem::DotRows(rows) => rows.len(),
            AuxiliarySystem::Map { matrix, rhs, .. }
            | AuxiliarySystem::VectorRows { matrix, rhs, .. } => {
                matrix.node_count() + rhs.node_count()
            }
            AuxiliarySystem::Scalars { matrix, rhs, .. } => matrix.node_count() + rhs.node_count(),
        }
    }

    pub(super) fn contains_residual(&self, residual: u32) -> bool {
        match &self.system {
            AuxiliarySystem::DotRows(rows) => rows.iter().any(|row| row.residual == residual),
            AuxiliarySystem::Map {
                residual: owner, ..
            } => *owner == residual,
            AuxiliarySystem::Scalars { residuals, .. }
            | AuxiliarySystem::VectorRows { residuals, .. } => residuals.contains(&residual),
        }
    }

    pub(super) fn residual(&self) -> u32 {
        match &self.system {
            AuxiliarySystem::DotRows(rows) => rows[0].residual,
            AuxiliarySystem::Map { residual, .. } => *residual,
            AuxiliarySystem::Scalars { residuals, .. }
            | AuxiliarySystem::VectorRows { residuals, .. } => residuals[0],
        }
    }

    /// Gather the leaves and prove their anchors on the same source block.
    /// Every differentiation proof sees that exact traversal, including the
    /// call path of each leaf in a shared tensor expression.
    fn derive(
        sources: &mut linear_map::MaterializedSources<'_, '_>,
        variable: u32,
        extent: u32,
        system: AuxiliarySystem,
    ) -> Option<Self> {
        let mut operands = Vec::new();
        match &system {
            AuxiliarySystem::DotRows(rows) => {
                for row in rows {
                    operands.extend([&row.coefficient, &row.rhs]);
                }
            }
            AuxiliarySystem::Map { matrix, rhs, .. }
            | AuxiliarySystem::VectorRows { matrix, rhs, .. }
            | AuxiliarySystem::Scalars { matrix, rhs, .. } => {
                matrix.operands(&mut operands);
                rhs.operands(&mut operands);
            }
        }
        let mut anchors = Vec::new();
        for operand in &operands {
            anchors.extend_from_slice(&operand.state_anchors(sources)?);
        }
        anchors.sort_unstable();
        anchors.dedup();
        let operands = operands.into_iter().cloned().collect();
        Some(Self {
            variable,
            extent,
            system,
            operands,
            state_anchors: anchors.into_boxed_slice(),
        })
    }

    pub(super) fn operands(&self) -> std::slice::Iter<'_, SourceValue> {
        self.operands.iter()
    }
}

struct CandidateBlock {
    variable_expression: u32,
    extent: u32,
    rows: Vec<DotEquation>,
}

/// What one block-derivation pass keeps for the next pass of the same fact
/// collection: its materialization witnesses and answers and its rows' affine supports.
pub(super) struct BlockPass<'dae> {
    sources: linear_map::CarriedSources,
    supports: scalar_system::CarriedSupports<'dae>,
}

/// The auxiliary blocks `facts` prove. `earlier` is the previous pass of the
/// same collection with the algebraics whose facts changed since; its
/// witnesses and supports are reused wherever they read none of them.
pub(super) fn derive_blocks<'dae>(
    view: dae::DaeView<'dae>,
    facts: &DifferentiationFacts,
    earlier: Option<(BlockPass<'dae>, &BTreeSet<u32>)>,
) -> (Vec<Option<Arc<AuxiliaryBlock>>>, BlockPass<'dae>) {
    #[cfg(debug_assertions)]
    let resumed = earlier.is_some();
    let (blocks, pass) = derive_blocks_from(view, facts, earlier);
    #[cfg(debug_assertions)]
    if resumed {
        let (scratch, _) = derive_blocks_from(view, facts, None);
        debug_assert!(
            blocks == scratch,
            "blocks derived from carried witnesses and supports are the blocks a fresh pass derives"
        );
    }
    (blocks, pass)
}

fn derive_blocks_from<'dae>(
    view: dae::DaeView<'dae>,
    facts: &DifferentiationFacts,
    earlier: Option<(BlockPass<'dae>, &BTreeSet<u32>)>,
) -> (Vec<Option<Arc<AuxiliaryBlock>>>, BlockPass<'dae>) {
    let mut candidates = BTreeMap::<u32, CandidateBlock>::new();
    for owner in view.continuous_owners() {
        let dae::ContinuousOwnerView::Residual { equation, .. } = owner else {
            continue;
        };
        collect_equation(view, equation.residual(), &mut candidates);
    }
    let (mut sources, supports) = match earlier {
        None => (linear_map::MaterializedSources::new(view, facts), None),
        Some((pass, changed)) => (
            linear_map::MaterializedSources::resume(
                view,
                facts,
                pass.sources,
                |read| matches!(read, FactRead::Algebraic(algebraic) if changed.contains(&algebraic)),
            ),
            Some(pass.supports),
        ),
    };
    let mut blocks = vec![None; view.variable_count()];
    for (variable, candidate) in candidates {
        if candidate.rows.len() != candidate.extent as usize
            || sources.can_materialize(candidate.variable_expression)
        {
            continue;
        }
        blocks[variable as usize] = AuxiliaryBlock::derive(
            &mut sources,
            variable,
            candidate.extent,
            AuxiliarySystem::DotRows(candidate.rows.into_boxed_slice()),
        )
        .map(Arc::new);
    }
    linear_map::derive_maps(&mut sources, &mut blocks);
    let supports = scalar_system::derive_systems(&mut sources, &mut blocks, supports);
    let pass = BlockPass {
        sources: sources.into_carried(),
        supports,
    };
    (blocks, pass)
}

fn collect_equation<'dae>(
    view: dae::DaeView<'dae>,
    residual: dae::ExprId<'dae>,
    candidates: &mut BTreeMap<u32, CandidateBlock>,
) {
    let Some(node) = view.expression(residual) else {
        return;
    };
    if !node.value_type().is_scalar() || node.binder_domain().is_some() {
        return;
    }
    let Some((lhs, rhs)) = crate::residual_normalization::equation_sides(view, residual) else {
        return;
    };
    for (dot, value) in [(lhs, rhs), (rhs, lhs)] {
        collect_dot(view, residual, dot, value, candidates);
    }
}

fn collect_dot<'dae>(
    view: dae::DaeView<'dae>,
    residual: dae::ExprId<'dae>,
    dot: dae::ExprId<'dae>,
    value: dae::ExprId<'dae>,
    candidates: &mut BTreeMap<u32, CandidateBlock>,
) {
    let Some(dot) = view.expression(dot) else {
        return;
    };
    let dae::ExpressionOperation::Binary {
        operator: dae::BinaryOperator::Multiply,
        lhs,
        rhs,
    } = dot.operation()
    else {
        return;
    };
    for (unknown, coefficient) in [(lhs, rhs), (rhs, lhs)] {
        let Some((variable, extent)) = vector_unknown(view, unknown) else {
            continue;
        };
        let coefficient_type = view.expression(coefficient).unwrap().value_type();
        if coefficient_type.scalar_type() != dae::ScalarType::Real
            || coefficient_type.dimensions() != [extent]
        {
            continue;
        }
        candidates
            .entry(variable)
            .or_insert_with(|| CandidateBlock {
                variable_expression: unknown.index(),
                extent,
                rows: Vec::new(),
            })
            .rows
            .push(DotEquation {
                residual: residual.index(),
                coefficient: SourceValue::model(coefficient.index()),
                rhs: SourceValue::model(value.index()),
            });
    }
}

fn vector_unknown<'dae>(
    view: dae::DaeView<'dae>,
    expression: dae::ExprId<'dae>,
) -> Option<(u32, u32)> {
    let node = view.expression(expression)?;
    let dae::ExpressionOperation::Coordinate(dae::CoordinateView::Algebraic(variable)) =
        node.operation()
    else {
        return None;
    };
    let variable_view = view.variable(variable.into())?;
    let [extent] = node.value_type().dimensions() else {
        return None;
    };
    (node.value_type().scalar_type() == dae::ScalarType::Real
        && variable_view.variability() == dae::ExpressionVariability::Continuous
        && *extent > 0)
        .then_some((variable.index(), *extent))
}
