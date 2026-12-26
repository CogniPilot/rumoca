//! Share immutable model-scope shape facts with function specializations.

use super::{Arc, HashMap, VarName};

/// The model inventory is frozen before call discovery. Derived scopes carry
/// only local changes, including a tombstone when a binder hides a model fact.
#[derive(Clone, Debug)]
pub(super) struct InheritedFacts<T> {
    inherited: Option<Arc<HashMap<VarName, Option<T>>>>,
    local: HashMap<VarName, Option<T>>,
}

impl<T> Default for InheritedFacts<T> {
    fn default() -> Self {
        Self {
            inherited: None,
            local: HashMap::new(),
        }
    }
}

impl<T: Clone> InheritedFacts<T> {
    pub(super) fn with_capacity(capacity: usize) -> Self {
        Self {
            inherited: None,
            local: HashMap::with_capacity(capacity),
        }
    }

    pub(super) fn inherit_for_children(&mut self) {
        debug_assert!(self.inherited.is_none());
        self.inherited = Some(Arc::new(std::mem::take(&mut self.local)));
    }

    fn inherited_entry(&self, name: &VarName) -> Option<&Option<T>> {
        self.inherited.as_ref()?.get(name)
    }

    pub(super) fn get(&self, name: &VarName) -> Option<&T> {
        self.local
            .get(name)
            .or_else(|| self.inherited_entry(name))?
            .as_ref()
    }

    pub(super) fn insert(&mut self, name: VarName, value: T) {
        self.local.insert(name, Some(value));
    }

    pub(super) fn remove(&mut self, name: &VarName) -> Option<T> {
        let inherited = self.inherited_entry(name).and_then(Option::as_ref);
        if inherited.is_some() {
            let previous = self
                .local
                .get(name)
                .map_or_else(|| inherited.cloned(), Option::clone);
            self.local.insert(name.clone(), None);
            previous
        } else {
            self.local.remove(name).flatten()
        }
    }

    #[cfg(test)]
    pub(super) fn len(&self) -> usize {
        let inherited = self
            .inherited
            .as_ref()
            .into_iter()
            .flat_map(|facts| facts.keys());
        inherited.filter(|name| self.get(name).is_some()).count()
            + self
                .local
                .iter()
                .filter(|(name, value)| value.is_some() && self.inherited_entry(name).is_none())
                .count()
    }
}
