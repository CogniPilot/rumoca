use crate::projection::HashMap;
use std::sync::Arc;

use rumoca_ir_dae as dae;

/// Equality of one exact lexical domain-point sequence within a projection.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, Default)]
pub(super) struct DomainContextId(usize);

impl DomainContextId {
    /// Address within a sparse fixed-size page, never a dense allocation index.
    pub(super) fn page_address(self) -> (usize, usize) {
        (self.0 / 64, self.0 % 64)
    }

    #[cfg(test)]
    pub(super) fn test_identity(index: usize) -> Self {
        Self(index)
    }
}

pub(super) type DomainPoint<'dae> = (dae::DomainId<'dae>, Vec<i64>);
pub(super) type Context = Vec<(u32, Vec<i64>)>;

/// Projection-local identities for checked lexical environments, never IR data.
///
/// Point order and repeated domains remain significant. Each active prefix
/// caches its derived lookups, and equal sequences reuse an identity.
#[derive(Default)]
pub(super) struct DomainContexts<'dae> {
    pub(super) points: Vec<DomainPoint<'dae>>,
    lexical_domains: HashMap<u32, Vec<u32>>,
    frames: Vec<HashMap<u32, DomainContextId>>,
    interned: HashMap<Arc<Context>, DomainContextId>,
    contexts: Vec<Arc<Context>>,
    empty: Arc<Context>,
    #[cfg(test)]
    pub(super) builds: usize,
}

impl<'dae> DomainContexts<'dae> {
    pub(super) fn new(points: Vec<DomainPoint<'dae>>) -> Self {
        Self {
            points,
            ..Self::default()
        }
    }

    pub(super) fn push(&mut self, domain: dae::DomainId<'dae>, point: Vec<i64>) {
        self.points.push((domain, point));
        if let Some(frame) = self.frames.get_mut(self.points.len()) {
            frame.clear();
        }
    }

    pub(super) fn pop(&mut self) {
        self.points.pop();
    }

    pub(super) fn replace(&mut self, points: Vec<DomainPoint<'dae>>) -> Vec<DomainPoint<'dae>> {
        for frame in &mut self.frames {
            frame.clear();
        }
        std::mem::replace(&mut self.points, points)
    }

    pub(super) fn snapshot(&self, identity: DomainContextId) -> Arc<Context> {
        if identity == DomainContextId::default() {
            Arc::clone(&self.empty)
        } else {
            Arc::clone(&self.contexts[identity.0 - 1])
        }
    }

    pub(super) fn for_domain(
        &mut self,
        view: dae::DaeView<'dae>,
        domain: Option<dae::DomainId<'dae>>,
    ) -> DomainContextId {
        let Some(domain) = domain else {
            return DomainContextId::default();
        };
        let depth = self.points.len();
        if self.frames.len() <= depth {
            self.frames.resize_with(depth + 1, HashMap::default);
        }
        if let Some(context) = self.frames[depth].get(&domain.index()) {
            return *context;
        }
        let lexical_domains = self
            .lexical_domains
            .entry(domain.index())
            .or_insert_with(|| {
                let mut domains = Vec::new();
                let mut current = Some(domain);
                while let Some(domain) = current {
                    domains.push(domain.index());
                    current = view
                        .domain(domain)
                        .expect("checked expression binder domain resolves")
                        .parent();
                }
                domains
            });
        if let Some((point_domain, _)) = self.points.last()
            && !lexical_domains.contains(&point_domain.index())
            && let Some(&identity) = self.frames[depth - 1].get(&domain.index())
        {
            self.frames[depth].insert(domain.index(), identity);
            return identity;
        }
        #[cfg(test)]
        {
            self.builds += 1;
        }
        let context = self
            .points
            .iter()
            .filter(|(domain, _)| lexical_domains.contains(&domain.index()))
            .map(|(domain, point)| (domain.index(), point.clone()))
            .collect::<Context>();
        let identity = self.intern(context);
        self.frames[depth].insert(domain.index(), identity);
        identity
    }

    fn intern(&mut self, context: Context) -> DomainContextId {
        if context.is_empty() {
            DomainContextId::default()
        } else if let Some(identity) = self.interned.get(&context) {
            *identity
        } else {
            self.intern_new(context)
        }
    }

    /// The caller has already proved this nonempty exact context is absent.
    fn intern_new(&mut self, context: Context) -> DomainContextId {
        let next = DomainContextId(self.contexts.len() + 1);
        let context = Arc::new(context);
        self.contexts.push(Arc::clone(&context));
        let previous = self.interned.insert(context, next);
        debug_assert!(previous.is_none());
        next
    }
}
