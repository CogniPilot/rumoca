use super::{AncestryElimination, EliminationContribution};

/// One parent-first path that can execute independently of other paths in its
/// stage once its external parent, if present, has completed.
#[derive(Debug, PartialEq, Eq)]
pub struct AncestryChain {
    parent: Option<usize>,
    rows: Vec<usize>,
}

impl AncestryChain {
    pub const fn parent(&self) -> Option<usize> {
        self.parent
    }

    pub fn rows(&self) -> &[usize] {
        &self.rows
    }

    fn tail(&self) -> usize {
        *self.rows.last().expect("a chain has a head")
    }
}

/// Independent destinations of a root chain's update from its descendants.
/// Local elimination within the root chain runs after these updates.
#[derive(Debug)]
pub struct AncestryRootFront<'plan> {
    plan: &'plan AncestryElimination,
    chain: AncestryChain,
}

impl AncestryRootFront<'_> {
    /// The right-hand-side destinations in root-chain order.
    pub fn rows(&self) -> &[usize] {
        self.chain.rows()
    }

    /// Each matrix destination's (row, column) and packed slot.
    pub fn matrix_cells(&self) -> impl Iterator<Item = ((usize, usize), usize)> + '_ {
        self.rows().iter().flat_map(|&row| {
            let (slots, columns) = self.plan.layout().row(row);
            columns
                .iter()
                .zip(slots)
                .map(move |(&column, slot)| ((row, column), slot))
        })
    }

    /// The descendant pivots seen by every destination, in elimination order.
    pub fn descendant_pivots(&self) -> impl Iterator<Item = usize> + '_ {
        self.plan
            .contributions(self.chain.tail())
            .iter()
            .map(EliminationContribution::pivot)
    }
}

impl AncestryElimination {
    /// Construct forward substitution stages by following each independent
    /// path through its single-child rows. A fork ends the path and supplies
    /// the heads of paths in the next stage. A row's earlier ancestors also
    /// precede that row, because the witness checked every parent prefix.
    pub fn forward_chains(&self) -> Vec<Vec<AncestryChain>> {
        let children = self.children();
        let mut heads = self.levels[0]
            .iter()
            .map(|&root| (None, root))
            .collect::<Vec<_>>();
        let mut stages = Vec::new();
        while !heads.is_empty() {
            let mut next = Vec::new();
            let stage = heads
                .into_iter()
                .map(|(parent, root)| {
                    let chain = follow_chain(&children, parent, root);
                    let tail = chain.tail();
                    next.extend(children[tail].iter().map(|&child| (Some(tail), child)));
                    chain
                })
                .collect();
            stages.push(stage);
            heads = next;
        }
        stages
    }

    /// Derive one independent root update per tree. Every pivot outside a
    /// tree's root chain that affects its first row also affects its last row,
    /// because there are no forks within the chain and each row inherits its
    /// parent's exact column prefix.
    pub fn root_fronts(&self) -> Vec<AncestryRootFront<'_>> {
        let children = self.children();
        self.levels[0]
            .iter()
            .map(|&root| AncestryRootFront {
                plan: self,
                chain: follow_chain(&children, None, root),
            })
            .collect()
    }

    fn children(&self) -> Vec<Vec<usize>> {
        let mut children = vec![Vec::new(); self.layout.rows()];
        for row in 0..self.layout.rows() {
            let columns = self.layout.row(row).1;
            if let [.., parent, _diagonal] = columns {
                children[*parent].push(row);
            }
        }
        children
    }
}

fn follow_chain(children: &[Vec<usize>], parent: Option<usize>, head: usize) -> AncestryChain {
    let mut rows = vec![head];
    let mut tail = head;
    while let [child] = children[tail].as_slice() {
        tail = *child;
        rows.push(tail);
    }
    AncestryChain { parent, rows }
}
