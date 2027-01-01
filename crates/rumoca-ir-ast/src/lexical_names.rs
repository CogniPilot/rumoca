//! The names a class body can use because of the classes around it (MLS §5.3).
//!
//! Both tables below depend on the class tree and one class alone, and many
//! instances of that class ask for them. [`ClassDefIndex`], which is built once
//! per tree, computes each on first use and keeps it.

use crate::{ClassDef, ClassDefIndex};
use rumoca_core::{ClassType, ComponentPath, DefId};
use rustc_hash::{FxHashMap, FxHashSet};
use std::sync::{Arc, PoisonError, RwLock};

/// A class's own and inherited member names, by declaration.
pub type MemberDefIds = FxHashMap<String, DefId>;

/// Short package names, by the qualified name each stands for.
pub type PackageAliases = FxHashMap<String, String>;

/// The tables of the classes asked about so far.
#[derive(Default)]
pub(crate) struct LexicalNames {
    members: Table<MemberDefIds>,
    package_aliases: Table<PackageAliases>,
}

type Table<T> = RwLock<FxHashMap<DefId, Arc<T>>>;

/// The entry of `class`, computed outside the lock on first use.
fn entry<T>(table: &Table<T>, class: DefId, compute: impl FnOnce() -> T) -> Arc<T> {
    let known = table.read().unwrap_or_else(PoisonError::into_inner);
    if let Some(known) = known.get(&class) {
        return Arc::clone(known);
    }
    drop(known);
    let computed = Arc::new(compute());
    let mut table = table.write().unwrap_or_else(PoisonError::into_inner);
    Arc::clone(table.entry(class).or_insert(computed))
}

impl ClassDefIndex<'_> {
    /// The declaration a name denotes and the class supplying it as a
    /// member. An import can refer to the same declaration as a lexical
    /// member while selecting a different package instance (MLS §13.2).
    pub fn lexical_binding(
        &self,
        class: DefId,
        first: &str,
        exclude: Option<DefId>,
    ) -> Option<(DefId, Option<DefId>)> {
        let scope = self.get(class)?.scope_id?;
        let name = ComponentPath::from_parts([first]);
        let (definition, owner) = self
            .tree
            .scope_tree
            .lookup_with_member_scope(scope, &name, exclude)?;
        Some((
            definition,
            owner.and_then(|id| self.tree.scope_to_class.get(&id).copied()),
        ))
    }

    /// The names `class` declares or inherits, a declaration of its own before
    /// an inherited one. Empty for a declaration that is not a class.
    pub fn member_def_ids(&self, class: DefId) -> Arc<MemberDefIds> {
        entry(&self.lexical_names.members, class, || {
            let mut members = FxHashMap::default();
            if let Some(class) = self.get(class) {
                self.collect_members(class, &mut FxHashSet::default(), &mut members);
            }
            members
        })
    }

    /// The packages `class` can name by their short names because a class
    /// around it declares them (`Common` inside `Modelica.Media.IdealGases`).
    /// A name that `class` or a nearer scope gives another meaning is left out.
    pub fn lexical_package_aliases(&self, class: DefId) -> Arc<PackageAliases> {
        entry(&self.lexical_names.package_aliases, class, || {
            self.collect_package_aliases(class)
        })
    }

    fn collect_members(
        &self,
        class: &ClassDef,
        visited: &mut FxHashSet<DefId>,
        members: &mut MemberDefIds,
    ) {
        members.reserve(class.components.len() + class.classes.len());
        for (name, component) in &class.components {
            if let Some(def_id) = component
                .def_id
                .or(component.type_def_id)
                .or(component.type_name.def_id)
            {
                members.entry(name.clone()).or_insert(def_id);
            }
        }
        for (name, nested) in &class.classes {
            if let Some(def_id) = nested.def_id {
                members.entry(name.clone()).or_insert(def_id);
            }
        }
        for extend in &class.extends {
            let Some(base) = extend.base_def_id.or(extend.base_name.def_id) else {
                continue;
            };
            if !visited.insert(base) {
                continue;
            }
            if let Some(base) = self.get(base) {
                self.collect_members(base, visited, members);
            }
        }
    }

    fn collect_package_aliases(&self, class: DefId) -> PackageAliases {
        let mut aliases = PackageAliases::default();
        let Some(source) = self.get(class) else {
            return aliases;
        };
        let mut ancestors: Vec<_> =
            std::iter::successors(self.parent_def_id(class), |id| self.parent_def_id(*id))
                .collect();
        ancestors.reverse();
        let packages = ancestors
            .into_iter()
            .filter_map(|ancestor| self.get(ancestor))
            .flat_map(|ancestor| &ancestor.classes)
            .filter(|(_, child)| matches!(child.class_type, ClassType::Package))
            .filter_map(|(name, child)| Some((name, child.def_id?)));
        for (name, package) in packages {
            if aliases.contains_key(name.as_str()) {
                continue;
            }
            let member = self.member_def_ids(class).get(name.as_str()).copied();
            if member.is_some_and(|member| member != package) {
                continue;
            }
            let visible = source.scope_id.and_then(|scope| {
                let name = ComponentPath::from_flat_path(name);
                self.tree.scope_tree.lookup(scope, &name)
            });
            if visible.is_some_and(|visible| visible != package) {
                continue;
            }
            let qualified_name = self
                .qualified_name(package)
                .expect("class index package child must have a canonical qualified name");
            aliases.insert(name.clone(), qualified_name.to_string());
        }
        aliases
    }
}
