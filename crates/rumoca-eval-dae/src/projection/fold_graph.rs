#[cfg(test)]
mod closure;
mod coverage;
mod fragments;

use crate::projection::{HashMap, HashSet};
use std::sync::Arc;

use rumoca_ir_dae as dae;

use super::dependencies::OrderedDependencies;
use super::domain_context::Context;
use super::fold_calls::ProjectedCall;
use super::fold_nodes::Node;
use super::{FieldPath, FunctionParameterDependency};

/// One source transition at an exact lexical parent environment. The selected
/// initial/update expressions retain the construction-issued read versions.
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub(super) struct FoldNode<'dae> {
    pub(super) activation: super::Activation,
    pub(super) integer_profile: Arc<[super::IntegerBinding]>,
    pub(super) fold: dae::FunctionFoldId<'dae>,
    pub(super) carried: u32,
    pub(super) field: Option<FieldPath>,
    pub(super) scalar: usize,
    pub(super) initial: dae::ExprId<'dae>,
    pub(super) update: dae::ExprId<'dae>,
    pub(super) parent: Arc<Context>,
}

/// One fully checked node body, preserving both direct reads and edge order.
#[derive(Clone, Debug, PartialEq, Eq)]
pub(super) struct FoldRecipe<'dae> {
    direct: Arc<[FunctionParameterDependency]>,
    edges: Arc<[Node<'dae>]>,
    targets: Option<Arc<coverage::Targets>>,
}

impl<'dae> FoldRecipe<'dae> {
    pub(super) fn direct(&self) -> &Arc<[FunctionParameterDependency]> {
        &self.direct
    }
}

#[derive(Debug, Default)]
pub(super) struct FoldReads {
    call: Option<ProjectedCall>,
    dependencies: fragments::Recording,
    edges: Vec<usize>,
    membership: HashSet<usize>,
}

impl FoldReads {
    fn edge(&mut self, index: usize) -> bool {
        if self.membership.insert(index) {
            self.edges.push(index);
            true
        } else {
            false
        }
    }
}

/// A reachable dependency graph, not a collection of reusable partial walks.
/// Pending and cyclic edges are retained until every node has been checked.
#[derive(Debug, Default)]
pub(super) struct FoldGraph<'dae> {
    inventory: HashMap<Node<'dae>, usize>,
    queued: coverage::Coverage,
    nodes: Vec<Node<'dae>>,
    from_source: Vec<bool>,
    edges: Vec<Vec<usize>>,
    direct: Vec<Option<Arc<[FunctionParameterDependency]>>>,
    direct_inventory: fragments::Inventories,
    active_reads: FoldReads,
    active: Option<usize>,
    cursor: usize,
    #[cfg(test)]
    pub(super) repeated_edges: usize,
    #[cfg(test)]
    pub(super) recorded_edges: usize,
    #[cfg(test)]
    pub(super) replayed_edges: usize,
    #[cfg(test)]
    pub(super) skipped_interns: usize,
    #[cfg(test)]
    pub(super) recipe_emissions: std::cell::Cell<usize>,
}

impl<'dae> FoldGraph<'dae> {
    pub(super) fn projected_call(&self) -> Option<&ProjectedCall> {
        self.active_reads.call.as_ref()
    }

    pub(super) fn active_call_slot(&mut self) -> Option<&mut Option<ProjectedCall>> {
        self.active.map(|_| &mut self.active_reads.call)
    }

    pub(super) fn enqueue(&mut self, node: Node<'dae>) {
        let index = self.node_index(&node);
        let _inserted = self.active.is_some() && self.active_reads.edge(index);
        #[cfg(test)]
        if _inserted {
            self.recorded_edges += 1;
        }
    }

    fn node_index(&mut self, node: &Node<'dae>) -> usize {
        if let Some(index) = self.inventory.get(node) {
            #[cfg(test)]
            {
                self.repeated_edges += 1;
            }
            *index
        } else {
            let index = self.nodes.len();
            self.inventory.insert(node.clone(), index);
            self.queued.insert(node);
            self.nodes.push(node.clone());
            self.from_source.push(true);
            self.edges.push(Vec::new());
            self.direct.push(None);
            index
        }
    }

    /// A recipe's constructor has already issued its unique ordered edges.
    /// Re-interning their immutable handles preserves that uniqueness, so the
    /// replay arm needs no second edge-membership proof or allocation.
    pub(super) fn replay_edges(&mut self, recipe: &FoldRecipe<'dae>) {
        let active = self.active.expect("a replay has one active node");
        assert!(
            self.active_reads.edges.is_empty(),
            "replay replaces no source walk"
        );
        // If every edge is already queued, replay cannot append any nodes
        // or change their first-occurrence order. Never skip a node body.
        if !recipe
            .targets
            .as_ref()
            .is_some_and(|targets| self.queued.contains(targets))
        {
            for node in recipe.edges.iter() {
                self.node_index(node);
            }
        } else {
            #[cfg(test)]
            {
                self.skipped_interns += recipe.edges.len();
                self.repeated_edges += recipe.edges.len();
            }
        }
        #[cfg(test)]
        self.active_reads
            .edges
            .extend(recipe.edges.iter().map(|node| self.inventory[node]));
        self.direct[active] = Some(Arc::clone(&recipe.direct));
        self.from_source[active] = false;
        #[cfg(test)]
        {
            self.replayed_edges += recipe.edges.len();
        }
    }

    pub(super) fn begin_next(&mut self) -> Option<Node<'dae>> {
        let node = self.nodes.get(self.cursor)?.clone();
        self.active = Some(self.cursor);
        self.cursor += 1;
        Some(node)
    }

    pub(super) fn finish_node(&mut self) {
        let index = self.active.expect("only an active checked node can finish");
        if self.from_source[index] {
            let completed = self
                .direct_inventory
                .finish(std::mem::take(&mut self.active_reads.dependencies));
            self.direct[index] = Some(completed);
        }
        self.edges[index] = std::mem::take(&mut self.active_reads.edges);
        self.active_reads.membership.clear();
        self.active_reads.call = None;
        self.active = None;
    }

    pub(super) fn capture(&mut self, dependency: &FunctionParameterDependency) {
        if self.active.is_some() {
            self.active_reads.dependencies.scalar(dependency);
        }
    }

    pub(super) fn capture_completed(&mut self, dependencies: &Arc<[FunctionParameterDependency]>) {
        if self.active.is_some() {
            self.active_reads.dependencies.completed(dependencies);
        }
    }

    pub(super) fn begin_fragment(&mut self) -> FoldReads {
        std::mem::take(&mut self.active_reads)
    }

    pub(super) fn finish_fragment(&mut self, previous: FoldReads) -> FoldRecipe<'dae> {
        let fragment = std::mem::replace(&mut self.active_reads, previous);
        let direct = self.direct_inventory.finish(fragment.dependencies);
        self.capture_completed(&direct);
        let edges = fragment
            .edges
            .into_iter()
            .map(|index| {
                self.active_reads.edge(index);
                self.nodes[index].clone()
            })
            .collect::<Vec<_>>()
            .into();
        FoldRecipe {
            direct,
            edges,
            targets: None,
        }
    }

    pub(super) fn replay_fragment(&mut self, recipe: &FoldRecipe<'dae>) {
        self.capture_completed(&recipe.direct);
        for node in recipe.edges.iter().cloned() {
            self.enqueue(node);
        }
    }

    #[cfg(test)]
    pub(super) fn ordered_edges(&self) -> Vec<(FoldNode<'dae>, Vec<FoldNode<'dae>>)> {
        self.nodes
            .iter()
            .map(|node| (**node).clone())
            .zip(self.edges.iter().map(|edges| {
                edges
                    .iter()
                    .map(|index| (*self.nodes[*index]).clone())
                    .collect()
            }))
            .collect()
    }

    /// Issue new retained source bodies only after the whole graph succeeds.
    /// Replayed bodies already own their recipe. Capacity limits construction
    /// itself, before cloning any edge vector.
    pub(super) fn recipes(
        &self,
        available: usize,
    ) -> impl Iterator<Item = (Node<'dae>, FoldRecipe<'dae>)> + '_ {
        assert_eq!(
            self.cursor,
            self.nodes.len(),
            "the whole reachable graph was checked"
        );
        assert!(self.active.is_none(), "an active node cannot be published");
        self.nodes
            .iter()
            .enumerate()
            .filter(|(index, node)| self.from_source[*index] && node.retained())
            .take(available)
            .map(|(index, node)| {
                #[cfg(test)]
                self.recipe_emissions.set(self.recipe_emissions.get() + 1);
                let edges = self.edges[index]
                    .iter()
                    .map(|edge| self.nodes[*edge].clone())
                    .collect::<Vec<_>>();
                (
                    node.clone(),
                    FoldRecipe {
                        direct: Arc::clone(
                            self.direct[index]
                                .as_ref()
                                .expect("the source node finished"),
                        ),
                        targets: coverage::Targets::new(&edges),
                        edges: edges.into(),
                    },
                )
            })
    }

    /// Completed closures are a test oracle, never a production replay path.
    #[cfg(test)]
    pub(super) fn completed(self) -> Vec<(FoldNode<'dae>, Arc<[FunctionParameterDependency]>)> {
        assert_eq!(
            self.cursor,
            self.nodes.len(),
            "the whole reachable graph was checked"
        );
        assert!(self.active.is_none(), "no active node can be completed");
        let direct = self
            .direct
            .into_iter()
            .map(Option::unwrap)
            .collect::<Vec<_>>();
        let (closures, _) = closure::complete(&self.edges, &direct);
        self.nodes
            .into_iter()
            .map(|node| (*node).clone())
            .zip(closures)
            .collect()
    }
}
