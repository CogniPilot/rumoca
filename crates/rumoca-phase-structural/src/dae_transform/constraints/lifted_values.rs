//! Independent source equations supporting an additive coordinate lift.

#[cfg(test)]
mod tests;

use rumoca_ir_dae as dae;

use super::super::equalities::{AdditiveOperands, additive_operands};

pub(in crate::dae_transform) struct AdditiveValueFacts {
    rows: Vec<ValueRow>,
    incident: Vec<Vec<usize>>,
    coordinates: Vec<Option<u32>>,
}

struct ValueRow {
    residual: u32,
    operands: AdditiveOperands,
}

/// A postordered derivation over whole source payloads, independent of the
/// equation being lifted. Only its constructor can issue nodes or references.
pub(in crate::dae_transform) struct LiftedValueProof {
    nodes: Vec<ValueNode>,
    root: usize,
}

pub(in crate::dae_transform) enum ValueNode {
    Source(u32),
    Sum {
        source: u32,
        terms: Box<[(usize, bool)]>,
    },
}

impl LiftedValueProof {
    fn issue(nodes: Vec<ValueNode>, root: usize) -> Self {
        let mut needed = vec![false; nodes.len()];
        needed[root] = true;
        for index in (0..nodes.len()).rev() {
            if !needed[index] {
                continue;
            }
            let ValueNode::Sum { terms, .. } = &nodes[index] else {
                continue;
            };
            for &(child, _) in terms {
                needed[child] = true;
            }
        }
        let mut remapped = vec![0; nodes.len()];
        let mut retained = Vec::new();
        for (index, node) in nodes.into_iter().enumerate() {
            if !needed[index] {
                continue;
            }
            remapped[index] = retained.len();
            retained.push(match node {
                ValueNode::Source(source) => ValueNode::Source(source),
                ValueNode::Sum { source, terms } => ValueNode::Sum {
                    source,
                    terms: terms
                        .iter()
                        .map(|&(child, sign)| (remapped[child], sign))
                        .collect(),
                },
            });
        }
        Self {
            root: remapped[root],
            nodes: retained,
        }
    }

    pub(in crate::dae_transform) fn nodes(&self) -> &[ValueNode] {
        &self.nodes
    }

    pub(in crate::dae_transform) fn root(&self) -> usize {
        self.root
    }

    pub(super) fn sources(&self) -> impl Iterator<Item = u32> + '_ {
        self.nodes.iter().filter_map(|node| match node {
            ValueNode::Source(source) => Some(*source),
            ValueNode::Sum { .. } => None,
        })
    }
}

impl AdditiveValueFacts {
    pub(super) fn collect(view: dae::DaeView<'_>) -> Self {
        let mut facts = Self {
            rows: Vec::new(),
            incident: vec![Vec::new(); view.variable_count()],
            coordinates: whole_coordinates(view),
        };
        for owner in view.continuous_owners() {
            facts.add_owner(view, owner);
        }
        facts
    }

    fn add_owner<'dae>(&mut self, view: dae::DaeView<'dae>, owner: dae::ContinuousOwnerView<'dae>) {
        match owner {
            dae::ContinuousOwnerView::Residual { equation, .. } => {
                self.add_row(view, equation.residual());
            }
            dae::ContinuousOwnerView::Structured { family, .. }
                if family.scalar_view()
                    == rumoca_core::ComprehensionScalarView::RowMajorProjection =>
            {
                for residual in family.bodies().iter() {
                    self.add_row(view, residual);
                }
            }
            dae::ContinuousOwnerView::Structured { .. } => {}
        }
    }

    fn add_row<'dae>(&mut self, view: dae::DaeView<'dae>, residual: dae::ExprId<'dae>) {
        let Some(operands) = additive_operands(view, residual) else {
            return;
        };
        for &(variable, _) in &operands.variables {
            self.incident[variable as usize].push(self.rows.len());
        }
        self.rows.push(ValueRow {
            residual: residual.index(),
            operands,
        });
    }

    pub(super) fn search(&self) -> AdditiveValueSearch<'_> {
        AdditiveValueSearch {
            facts: self,
            marks: Vec::new(),
            touched: Vec::new(),
        }
    }
}

/// Storage shared by searches on one immutable source system. A new owner
/// or lifted coordinate invalidates every mark from the previous question.
pub(super) struct AdditiveValueSearch<'facts> {
    facts: &'facts AdditiveValueFacts,
    marks: Vec<Mark>,
    touched: Vec<usize>,
}

/// A non-additive definition keeps its source expression. An additive one
/// can proceed only with an independent proof of its exact operands.
pub(super) enum LiftedDefinition {
    Direct,
    Additive(LiftedValueProof),
}

impl AdditiveValueSearch<'_> {
    pub(super) fn prove<'dae>(
        &mut self,
        view: dae::DaeView<'dae>,
        owner: u32,
        lifted: u32,
        definition: dae::ExprId<'dae>,
    ) -> Option<LiftedDefinition> {
        let Some(operands) = additive_operands(view, definition) else {
            return Some(LiftedDefinition::Direct);
        };
        self.prove_in(
            &ViewModel(view),
            owner,
            lifted,
            definition.index(),
            &operands,
        )
        .map(LiftedDefinition::Additive)
    }

    /// [`Self::prove`] over any [`ValueModel`]; `definition` is the source
    /// expression whose additive `operands` define the lifted value.
    fn prove_in(
        &mut self,
        model: &impl ValueModel,
        owner: u32,
        lifted: u32,
        definition: u32,
        operands: &AdditiveOperands,
    ) -> Option<LiftedValueProof> {
        let mut walk = ValueWalk::new(self, model, owner, lifted);
        let root = walk.sum(definition, operands, None)?;
        Some(LiftedValueProof::issue(walk.nodes, root))
    }
}

/// What the walk asks of the model beyond the additive rows.
trait ValueModel {
    /// Whether `variable` is a state; `None` when it does not resolve.
    fn is_state(&self, variable: u32) -> Option<bool>;
    /// Equality of source dimensions, an equivalence relation.
    fn same_shape(&self, left: u32, right: u32) -> bool;
}

struct ViewModel<'dae>(dae::DaeView<'dae>);

impl ValueModel for ViewModel<'_> {
    fn is_state(&self, variable: u32) -> Option<bool> {
        let declaration = self.0.variable(self.0.variable_id(variable as usize)?)?;
        Some(declaration.role() == dae::VariableRole::State)
    }

    fn same_shape(&self, left: u32, right: u32) -> bool {
        let dimensions = |expression| {
            self.0
                .expression(self.0.expression_id(expression as usize).unwrap())
                .unwrap()
                .value_type()
                .dimensions()
        };
        dimensions(left) == dimensions(right)
    }
}

/// "No cut": a failed search met no variable on the path above it.
const NO_CUT: u32 = u32::MAX;

/// The status of one coordinate within a single lift proof.
#[derive(Clone, Copy)]
enum Mark {
    Unknown,
    OnPath(u32),
    Proved(usize),
    /// The lifted coordinate, an incompatible shape, or a failure without a cut.
    Unavailable,
    /// The search was cut at path variables, the shallowest at `depth`.
    /// It fails again while no variable has been proved since (`epoch`) and
    /// the frame at `depth` is still the one it was cut at (`frame`): every
    /// cut it rests on is then still on the path, or itself failed in the
    /// same epoch.
    Cut {
        epoch: u64,
        depth: u32,
        frame: u64,
    },
}

/// Today's depth-first walk, which takes for each variable the first
/// incident row (in row order) that is provable without the variables on
/// the current path, and remembers each proof. It also remembers failures,
/// each with the cut it rests on, and answers a repeated search from that
/// record only where the search would fail again: a failure that met no cut
/// fails from every path, and one that met cuts fails again while those
/// cuts stand and nothing new has been proved. A skipped search would have
/// created no node that [`LiftedValueProof::issue`] keeps (the proofs below
/// it are already remembered), so every proof, its rows and its node order
/// stay those of the plain walk. Each variable is searched again at most
/// once per proof found or cut withdrawn, so the walk is polynomial where
/// the plain one is exponential on chains of additive rows.
struct ValueWalk<'facts, 'model, M> {
    facts: &'facts AdditiveValueFacts,
    model: &'model M,
    owner: u32,
    marks: &'facts mut [Mark],
    touched: &'facts mut Vec<usize>,
    /// A unique id for the frame at each depth; index 0 is unused.
    frames: Vec<u64>,
    next_frame: u64,
    /// Bumped by every proof of a non-state variable.
    epoch: u64,
    /// The shallowest path depth the current frame's search was cut at.
    low: u32,
    nodes: Vec<ValueNode>,
    #[cfg(test)]
    row_attempts: usize,
    /// Control switches for the tests' deliberate mistakes; always false
    /// outside them.
    remember_every_failure: bool,
    ignore_new_proofs: bool,
}

impl<'facts, 'model, M: ValueModel> ValueWalk<'facts, 'model, M> {
    fn new(
        search: &'facts mut AdditiveValueSearch<'_>,
        model: &'model M,
        owner: u32,
        lifted: u32,
    ) -> Self {
        for index in search.touched.drain(..) {
            search.marks[index] = Mark::Unknown;
        }
        search
            .marks
            .resize(search.facts.coordinates.len(), Mark::Unknown);
        search.marks[lifted as usize] = Mark::Unavailable;
        search.touched.push(lifted as usize);
        Self {
            facts: search.facts,
            model,
            owner,
            marks: &mut search.marks,
            touched: &mut search.touched,
            frames: vec![0],
            next_frame: 0,
            epoch: 0,
            low: NO_CUT,
            nodes: Vec::new(),
            #[cfg(test)]
            row_attempts: 0,
            remember_every_failure: false,
            ignore_new_proofs: false,
        }
    }

    fn source(&mut self, expression: u32) -> usize {
        let index = self.nodes.len();
        self.nodes.push(ValueNode::Source(expression));
        index
    }

    fn variable(&mut self, source: u32, variable: u32) -> Option<usize> {
        let index = variable as usize;
        let coordinate = self.facts.coordinates[index]?;
        match self.marks[index] {
            Mark::Unavailable => return None,
            Mark::Proved(proof) => return Some(proof),
            Mark::OnPath(depth) => {
                self.low = self.low.min(depth);
                return None;
            }
            // One depth is enough although a failure may rest on several
            // cuts: if the frame at the shallowest cut is the same, so is
            // every frame above it, and each frame between it and this
            // variable that has changed left failed (a proof bumps the
            // epoch), resting on cuts above itself that again still stand.
            // The epoch alone keeps a stored failure true; the frame check
            // keeps the depth it hands on from naming another variable.
            Mark::Cut {
                epoch,
                depth,
                frame,
            } if (epoch == self.epoch || self.ignore_new_proofs)
                && self.frames.get(depth as usize) == Some(&frame) =>
            {
                self.low = self.low.min(depth);
                return None;
            }
            Mark::Cut { .. } => {}
            Mark::Unknown => {
                self.touched.push(index);
                self.marks[index] = Mark::Unavailable;
                // Every sum is entered through a coordinate of its parent's
                // shape. By induction the whole walk has the root shape.
                if !self.model.same_shape(source, coordinate) {
                    return None;
                }
                if self.model.is_state(variable)? {
                    let proof = self.source(coordinate);
                    self.marks[index] = Mark::Proved(proof);
                    return Some(proof);
                }
            }
        }
        let depth = u32::try_from(self.frames.len()).expect("path depth fits u32");
        self.next_frame += 1;
        self.frames.push(self.next_frame);
        self.marks[index] = Mark::OnPath(depth);
        let outer = std::mem::replace(&mut self.low, NO_CUT);
        let proof = self.definition(variable, coordinate);
        self.frames.pop();
        let cut = if self.low < depth { self.low } else { NO_CUT };
        self.low = outer;
        match proof {
            Some(proof) => {
                // A proof never rests on the path: it is final, and it may
                // turn any failure that met a cut into a success.
                self.marks[index] = Mark::Proved(proof);
                self.epoch += 1;
            }
            None => {
                self.low = self.low.min(cut);
                self.marks[index] = if cut == NO_CUT || self.remember_every_failure {
                    Mark::Unavailable
                } else {
                    Mark::Cut {
                        epoch: self.epoch,
                        depth: cut,
                        frame: self.frames[cut as usize],
                    }
                };
            }
        }
        proof
    }

    fn definition(&mut self, variable: u32, coordinate: u32) -> Option<usize> {
        let facts = self.facts;
        for &row in &facts.incident[variable as usize] {
            let row = &facts.rows[row];
            if row.residual == self.owner {
                continue;
            }
            let mut occurrences = row
                .operands
                .variables
                .iter()
                .filter(|&&(id, _)| id == variable);
            let &(_, negated) = occurrences.next()?;
            if occurrences.next().is_some() {
                continue;
            }
            #[cfg(test)]
            {
                self.row_attempts += 1;
            }
            if let Some(proof) = self.sum(coordinate, &row.operands, Some((variable, negated))) {
                return Some(proof);
            }
        }
        None
    }

    fn sum(
        &mut self,
        source: u32,
        operands: &AdditiveOperands,
        solved: Option<(u32, bool)>,
    ) -> Option<usize> {
        let mut terms = Vec::new();
        let flip = solved.is_some_and(|(_, negated)| !negated);
        for &(variable, negated) in &operands.variables {
            if solved.is_some_and(|(target, _)| variable == target) {
                continue;
            }
            terms.push((self.variable(source, variable)?, negated != flip));
        }
        for invariant in &operands.invariants {
            if !invariant.zero {
                terms.push((self.source(invariant.expression), invariant.negated != flip));
            }
        }
        let index = self.nodes.len();
        self.nodes.push(ValueNode::Sum {
            source,
            terms: terms.into_boxed_slice(),
        });
        Some(index)
    }
}

fn whole_coordinates(view: dae::DaeView<'_>) -> Vec<Option<u32>> {
    let mut coordinates = vec![None; view.variable_count()];
    for index in 0..view.expression_count() {
        let expression = view.expression(view.expression_id(index).unwrap()).unwrap();
        if expression.function_scope().is_some() || expression.binder_domain().is_some() {
            continue;
        }
        let variable = match expression.operation() {
            dae::ExpressionOperation::Coordinate(dae::CoordinateView::State(state)) => {
                state.index()
            }
            dae::ExpressionOperation::Coordinate(dae::CoordinateView::Algebraic(variable)) => {
                variable.index()
            }
            _ => continue,
        };
        coordinates[variable as usize].get_or_insert(index as u32);
    }
    coordinates
}
