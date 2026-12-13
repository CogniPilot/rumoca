//! Schedule authored families with external dependencies on the matched graph.
//!
//! Only an acyclic vertex of the contracted graph can issue a family block.
//! Contraction can introduce cycles that do not exist between individual rows.
//! For a cyclic component, analyze its original rows and edges instead.

use std::collections::BTreeMap;
use std::ops::Range;

use rumoca_ir_dae as dae;

use crate::incidence::matched_structured_family;

use super::{
    BltBlock, Incidence, StructuredScalarBlock, matched_declarations, scc_to_block,
    structured_scalar_block, tarjan_scc,
};

pub(super) fn schedule<'dae>(
    view: dae::DaeView<'dae>,
    incidence: &Incidence<'dae>,
    matching: &[Option<usize>],
    adjacency: &[Vec<usize>],
    keep: Option<&[bool]>,
) -> Option<Vec<BltBlock<'dae>>> {
    let candidates = candidates(view, incidence, matching, adjacency, keep);
    if candidates.is_empty() {
        return None;
    }
    let graph = ContractedGraph::new(incidence.n_eq, candidates, keep)?;
    let edges = graph.edges(adjacency);
    let components = tarjan_scc(edges.len(), &edges);

    // A failed optimization leaves the existing scalar block order intact.
    if !components.iter().any(
        |component| matches!(component.as_slice(), [node] if graph.families.contains_key(node)),
    ) {
        return None;
    }

    let mut ordered = Vec::new();
    let mut local_rows = None;
    for component in components {
        if let [node] = component.as_slice()
            && let Some(family) = graph.families.get(node)
        {
            ordered.push(BltBlock::StructuredScalar(family.clone()));
        } else if component
            .iter()
            .any(|node| graph.families.contains_key(node))
        {
            let local_rows = local_rows.get_or_insert_with(|| vec![usize::MAX; incidence.n_eq]);
            let rows = graph.rows_in(&component);
            ordered.extend(exact_component(
                rows, adjacency, local_rows, incidence, matching,
            ));
        } else {
            let rows: Vec<_> = graph.rows_in(&component).collect();
            ordered.push(scc_to_block(&rows, incidence, matching));
        }
    }
    Some(ordered)
}

fn candidates<'dae>(
    view: dae::DaeView<'dae>,
    incidence: &Incidence<'dae>,
    matching: &[Option<usize>],
    adjacency: &[Vec<usize>],
    keep: Option<&[bool]>,
) -> Vec<StructuredScalarBlock<'dae>> {
    view.continuous_owners()
        .enumerate()
        .filter_map(|(owner, source)| {
            let dae::ContinuousOwnerView::Structured { family, .. } = source else {
                return None;
            };
            let rows = *incidence.owner_first_row.get(owner)?
                ..*incidence.owner_first_row.get(owner + 1)?;
            if rows.len() < 2 || !rows.clone().all(|row| is_kept(keep, row)) {
                return None;
            }
            let family = matched_structured_family(view, owner, family, rows.start, matching)?;
            if family.row_range()? != rows {
                return None;
            }
            let declarations =
                matched_declarations(&family, incidence, matching, |row, target| {
                    // The matching identifies the target, not the row's other reads.
                    // Every such read within the candidate prevents treating it as
                    // a set of independent lanes.
                    incidence.eq_unknowns.row(row).contains(&target)
                        && adjacency[row]
                            .iter()
                            .all(|dependency| !rows.contains(dependency))
                })??;
            let block = structured_scalar_block(Some(view), &family, incidence, Some(declarations));
            block.context().is_some().then_some(block)
        })
        .collect()
}

struct ContractedGraph<'dae> {
    rows: Vec<Range<usize>>,
    row_nodes: Vec<usize>,
    families: BTreeMap<usize, StructuredScalarBlock<'dae>>,
}

impl<'dae> ContractedGraph<'dae> {
    fn new(
        row_count: usize,
        mut candidates: Vec<StructuredScalarBlock<'dae>>,
        keep: Option<&[bool]>,
    ) -> Option<Self> {
        candidates.sort_unstable_by_key(StructuredScalarBlock::first_equation_index);
        let mut candidates = candidates.into_iter().peekable();
        let mut rows = Vec::new();
        let mut row_nodes = vec![usize::MAX; row_count];
        let mut families = BTreeMap::new();
        let mut row = 0;
        while row < row_count {
            if !is_kept(keep, row) {
                row += 1;
                continue;
            }
            let node = rows.len();
            let range = match candidates.next_if(|family| family.first_equation_index() == row) {
                Some(family) => {
                    let range = family.row_range();
                    families.insert(node, family);
                    range
                }
                None => row..row + 1,
            };
            row_nodes[range.clone()].fill(node);
            row = range.end;
            rows.push(range);
        }
        // Overlapping or misplaced candidates cannot share a graph vertex.
        candidates.next().is_none().then_some(Self {
            rows,
            row_nodes,
            families,
        })
    }

    fn rows_in<'a>(&'a self, component: &'a [usize]) -> impl Iterator<Item = usize> + 'a {
        component.iter().flat_map(|&node| self.rows[node].clone())
    }

    fn edges(&self, adjacency: &[Vec<usize>]) -> Vec<Vec<usize>> {
        let mut seen = vec![usize::MAX; self.rows.len()];
        self.rows
            .iter()
            .enumerate()
            .map(|(node, rows)| {
                rows.clone()
                    .flat_map(|row| {
                        adjacency[row]
                            .iter()
                            .map(|&dependency| self.row_nodes[dependency])
                    })
                    .filter(|&target| target != usize::MAX && target != node)
                    .filter(|&target| {
                        let first = seen[target] != node;
                        seen[target] = node;
                        first
                    })
                    .collect()
            })
            .collect()
    }
}

fn exact_component<'dae>(
    rows: impl Iterator<Item = usize>,
    adjacency: &[Vec<usize>],
    local_rows: &mut [usize],
    incidence: &Incidence<'dae>,
    matching: &[Option<usize>],
) -> Vec<BltBlock<'dae>> {
    let mut rows: Vec<_> = rows.collect();
    rows.sort_unstable();
    for (local, &row) in rows.iter().enumerate() {
        local_rows[row] = local;
    }
    let edges: Vec<Vec<_>> = rows
        .iter()
        .map(|&row| {
            adjacency[row]
                .iter()
                .map(|&dependency| local_rows[dependency])
                .filter(|&dependency| dependency != usize::MAX)
                .collect()
        })
        .collect();
    for &row in &rows {
        local_rows[row] = usize::MAX;
    }
    tarjan_scc(rows.len(), &edges)
        .into_iter()
        .map(|component| {
            let global: Vec<_> = component.into_iter().map(|row| rows[row]).collect();
            scc_to_block(&global, incidence, matching)
        })
        .collect()
}

fn is_kept(keep: Option<&[bool]>, row: usize) -> bool {
    keep.is_none_or(|keep| keep[row])
}
