//! Membership in the current fold queue, including nodes pending a walk.
//! An ordinal is meaningful only under its original, still-live issuer.

use super::{Arc, Node};

#[derive(Debug, Default)]
pub(super) struct Coverage {
    owner: Option<Arc<()>>,
    words: Vec<u64>,
}

impl Coverage {
    pub(super) fn insert(&mut self, node: &Node<'_>) {
        let Some((owner, ordinal)) = node.ordinal() else {
            return;
        };
        if !Arc::ptr_eq(self.owner.get_or_insert_with(|| Arc::clone(owner)), owner) {
            return;
        }
        let index = ordinal / 64;
        if index >= self.words.len() {
            self.words.resize(index + 1, 0);
        }
        self.words[index] |= 1 << (ordinal % 64);
    }

    pub(super) fn contains(&self, targets: &Targets) -> bool {
        self.owner
            .as_ref()
            .is_some_and(|owner| Arc::ptr_eq(owner, &targets.owner))
            && targets.words.iter().all(|&(index, mask)| {
                self.words
                    .get(index)
                    .is_some_and(|bits| bits & mask == mask)
            })
    }
}

/// A compact membership test for a dense recipe. The ordered edge list
/// remains the source of truth on every miss.
#[derive(Debug, PartialEq, Eq)]
pub(super) struct Targets {
    owner: Arc<()>,
    words: Vec<(usize, u64)>,
}

impl Targets {
    pub(super) fn new(edges: &[Node<'_>]) -> Option<Arc<Self>> {
        if edges.len() < 64 {
            return None;
        }
        let (owner, _) = edges[0].ordinal()?;
        let mut set = Coverage::default();
        for edge in edges {
            let (issuer, _) = edge.ordinal()?;
            if !Arc::ptr_eq(owner, issuer) {
                return None;
            }
            set.insert(edge);
        }
        let words = set
            .words
            .into_iter()
            .enumerate()
            .filter(|&(_, bits)| bits != 0)
            .collect::<Vec<_>>();
        if words.len() > edges.len() / 4 {
            return None;
        }
        Some(Arc::new(Self {
            owner: Arc::clone(owner),
            words,
        }))
    }
}
