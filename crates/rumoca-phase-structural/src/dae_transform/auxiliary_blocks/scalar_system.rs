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

/// Every residual's affine support from one pass, with the materialization
/// answers at the supports' terminals, for the next pass of the same facts
/// collection.
pub(super) struct CarriedSupports<'dae> {
    rows: Vec<CarriedRow<'dae>>,
    /// Every row's terminal once, with the answer the pass got.
    answers: Vec<(u32, bool)>,
}

struct CarriedRow<'dae> {
    residual: dae::ExprId<'dae>,
    support: Option<Rc<BTreeSet<u32>>>,
    /// The nodes of the residual at which the support walk asks
    /// `can_materialize`: by its structure, every scalar non-binder node that
    /// is not a sign, a sum, a difference or a product.
    terminals: Box<[u32]>,
}

/// Square connected blocks of affine residuals. The blocks are found from
/// each residual's affine support alone; coefficients are built only for the
/// rows of a square block, the only rows a block reads. `earlier` is the
/// previous pass of the same collection, whose supports are reused where they
/// still hold; the supports of this pass are returned for the next.
pub(super) fn derive_systems<'dae>(
    sources: &mut MaterializedSources<'dae, '_>,
    blocks: &mut [Option<Arc<AuxiliaryBlock>>],
    earlier: Option<CarriedSupports<'dae>>,
) -> CarriedSupports<'dae> {
    let carried = residual_supports(sources, earlier);
    let rows: Vec<_> = carried
        .rows
        .iter()
        .filter_map(|row| {
            let support = row.support.clone()?;
            (!support.is_empty()).then_some(SupportedRow {
                residual: row.residual,
                support,
            })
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
    carried
}

/// Every residual's affine support. A support depends only on its residual's
/// structure and the materialization answers at its terminals, so a row of
/// `earlier` whose terminals all answer as they did keeps its support, and
/// only the others are walked again.
fn residual_supports<'dae>(
    sources: &mut MaterializedSources<'dae, '_>,
    earlier: Option<CarriedSupports<'dae>>,
) -> CarriedSupports<'dae> {
    let view = sources.view;
    let Some(earlier) = earlier else {
        let mut support = AffineSupport::new(sources);
        let mut marks = TerminalMarks::new(view);
        let rows: Vec<_> = view
            .continuous_owners()
            .filter_map(|owner| match owner {
                dae::ContinuousOwnerView::Residual { equation, .. } => Some(equation.residual()),
                _ => None,
            })
            .map(|residual| CarriedRow {
                residual,
                support: support.expression(residual),
                terminals: marks.terminals(residual),
            })
            .collect();
        let mut seen = vec![false; view.expression_count()];
        let mut answers = Vec::new();
        for &terminal in rows.iter().flat_map(|row| row.terminals.iter()) {
            if !std::mem::replace(&mut seen[terminal as usize], true) {
                answers.push((terminal, sources.can_materialize(terminal)));
            }
        }
        return CarriedSupports { rows, answers };
    };
    let mut flipped = vec![false; view.expression_count()];
    let answers: Vec<(u32, bool)> = earlier
        .answers
        .into_iter()
        .map(|(terminal, earlier)| {
            let answer = sources.can_materialize(terminal);
            flipped[terminal as usize] = answer != earlier;
            (terminal, answer)
        })
        .collect();
    let mut support = AffineSupport::new(sources);
    let rows = earlier
        .rows
        .into_iter()
        .map(|row| {
            if row
                .terminals
                .iter()
                .any(|&terminal| flipped[terminal as usize])
            {
                CarriedRow {
                    support: support.expression(row.residual),
                    ..row
                }
            } else {
                row
            }
        })
        .collect();
    CarriedSupports { rows, answers }
}

/// Finds residuals' terminals, visiting each shared node once per residual.
struct TerminalMarks<'dae> {
    view: dae::DaeView<'dae>,
    stamp: u32,
    marks: Vec<u32>,
}

impl<'dae> TerminalMarks<'dae> {
    fn new(view: dae::DaeView<'dae>) -> Self {
        Self {
            view,
            stamp: 0,
            marks: vec![0; view.expression_count()],
        }
    }

    /// The nodes of `root` at which the support walk asks `can_materialize`,
    /// sorted: it descends through signs, sums, differences and products of
    /// scalar non-binder nodes and asks at every other scalar non-binder node.
    fn terminals(&mut self, root: dae::ExprId<'dae>) -> Box<[u32]> {
        self.stamp += 1;
        let mut found = Vec::new();
        let mut pending = vec![root];
        while let Some(expression) = pending.pop() {
            let slot = &mut self.marks[expression.index() as usize];
            if *slot == self.stamp {
                continue;
            }
            *slot = self.stamp;
            let node = self.view.expression(expression).unwrap();
            if !node.value_type().is_scalar() || node.binder_domain().is_some() {
                continue;
            }
            match node.operation() {
                dae::ExpressionOperation::Unary {
                    operator: dae::UnaryOperator::Plus | dae::UnaryOperator::Negate,
                    operand,
                } => pending.push(operand),
                dae::ExpressionOperation::Binary {
                    operator:
                        dae::BinaryOperator::Add
                        | dae::BinaryOperator::Subtract
                        | dae::BinaryOperator::Multiply,
                    lhs,
                    rhs,
                } => pending.extend([rhs, lhs]),
                _ => found.push(expression.index()),
            }
        }
        found.sort_unstable();
        found.into()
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
