use indexmap::{IndexMap, IndexSet};
use rumoca_core::{DefId, dependency_first_sccs};
use rumoca_ir_ast as ast;
use serde::{Deserialize, Serialize};
use std::collections::HashMap;

use super::PhaseResult;
use crate::traversal_adapter::{RedeclareSubstitutions, collect_class_dependencies};

pub(crate) type Fingerprint = [u8; 32];

#[derive(Debug, Clone)]
pub(crate) struct CompileCacheEntry {
    pub(crate) fingerprint: Fingerprint,
    pub(crate) result: CachedCompileResult,
}

#[derive(Debug, Clone)]
pub(crate) enum CachedCompileResult {
    Full(PhaseResult),
    Success,
}

impl CachedCompileResult {
    pub(crate) fn from_phase_result(result: &PhaseResult) -> Self {
        match result {
            PhaseResult::Success(_) => Self::Success,
            result => Self::Full(result.clone()),
        }
    }
}

#[derive(Debug, Clone, Default, Serialize, Deserialize)]
pub(crate) struct DependencyFingerprintCache {
    class_hashes: IndexMap<String, Fingerprint>,
    class_deps: IndexMap<String, IndexSet<String>>,
    #[serde(skip)]
    model_fingerprints: IndexMap<String, Fingerprint>,
}

enum LifecycleDependency<'tree> {
    Ordinary,
    Complete {
        constructor_def_id: DefId,
        destructor_def_id: DefId,
    },
    Malformed {
        owner: &'tree ast::ClassDef,
    },
}

fn lifecycle_dependency<'tree>(
    class_index: &ast::ClassDefIndex<'tree>,
    owner_def_id: DefId,
    owner: &'tree ast::ClassDef,
) -> LifecycleDependency<'tree> {
    match class_index.external_object_lifecycle(owner_def_id) {
        Ok(None) => LifecycleDependency::Ordinary,
        Ok(Some(lifecycle)) => LifecycleDependency::Complete {
            constructor_def_id: lifecycle.constructor_def_id(),
            destructor_def_id: lifecycle.destructor_def_id(),
        },
        Err(_error) => LifecycleDependency::Malformed { owner },
    }
}

fn extend_class_dependencies(
    dependencies: &mut IndexSet<String>,
    class_index: &ast::ClassDefIndex<'_>,
    def_ids: impl IntoIterator<Item = DefId>,
) {
    dependencies.extend(
        def_ids
            .into_iter()
            .filter_map(|def_id| class_index.qualified_name(def_id))
            .map(str::to_string),
    );
}

/// Retain the declaration set that owns typed operator selection for an
/// operator record (MLS §14.3).
///
/// A source call `C(...)` resolves to the operator-record declaration `C`;
/// overload/default selection against its operator members is deliberately
/// owned by later typed phases. Strict source-closure pruning must therefore
/// keep every direct operator declaration and function, plus the functions
/// nested in an operator declaration. The resolved child `DefId`s are the only
/// dependency identities carried from the planning tree; no rendered callable
/// name is reconstructed downstream.
fn extend_operator_member_dependencies(
    dependencies: &mut IndexSet<String>,
    class_index: &ast::ClassDefIndex<'_>,
    owner: &ast::ClassDef,
) {
    if !owner.operator_record {
        return;
    }
    let operator_members = owner.classes.values().filter(|member| {
        matches!(
            member.class_type,
            rumoca_core::ClassType::Function | rumoca_core::ClassType::Operator
        )
    });
    for member in operator_members {
        debug_assert!(
            member.def_id.is_some(),
            "resolved operator-record member must have a declaration identity"
        );
        debug_assert!(
            member.classes.values().all(|child| child.def_id.is_some()),
            "resolved nested operator function must have a declaration identity"
        );
        extend_class_dependencies(
            dependencies,
            class_index,
            member
                .def_id
                .into_iter()
                .chain(member.classes.values().filter_map(|child| child.def_id)),
        );
    }
}

/// Retain the declaration that makes a record overdetermined (MLS §9.4.1).
///
/// `equalityConstraint` is selected implicitly from the record type rather
/// than by an ordinary source call. Strict source-closure pruning must keep
/// that exact child so Instantiate can classify every record occurrence and
/// later phases can validate the required function prototype. Name and owner
/// identity establish reachability here. A same-name non-function remains
/// inert because Instantiate only classifies functions; a function with an
/// invalid prototype remains visible to Resolve and is rejected with ER117.
fn extend_overconstrained_equality_dependency(
    dependencies: &mut IndexSet<String>,
    class_index: &ast::ClassDefIndex<'_>,
    owner: &ast::ClassDef,
) {
    if owner.class_type != rumoca_core::ClassType::Record {
        return;
    }
    let Some(equality_constraint) = owner.classes.get("equalityConstraint") else {
        return;
    };
    extend_class_dependencies(dependencies, class_index, equality_constraint.def_id);
}

/// Exact dependency edges of one lookup tree. A strict target asks only for
/// the classes it reaches. A persisted fingerprint inventory asks for all of
/// them, using the same class and lexical-ancestry edges.
pub(super) struct ClassDependencyEdges<'tree> {
    tree: &'tree ast::ClassTree,
    index: ast::ClassDefIndex<'tree>,
    substitutions: RedeclareSubstitutions,
    names: HashMap<DefId, &'tree str>,
    direct: HashMap<DefId, IndexSet<String>>,
}

impl<'tree> ClassDependencyEdges<'tree> {
    pub(super) fn new(tree: &'tree ast::ClassTree) -> Self {
        let index = ast::ClassDefIndex::from_tree(tree);
        let substitutions = RedeclareSubstitutions::from_index(&index);
        let mut names = HashMap::new();
        for (name, &id) in &tree.name_map {
            names.entry(id).or_insert(name.as_str());
        }
        Self {
            tree,
            index,
            substitutions,
            names,
            direct: HashMap::new(),
        }
    }

    pub(super) fn dependencies(&mut self, name: &str, id: DefId) -> IndexSet<String> {
        // A class depends on the edges of its lexical ancestors (MLS §5.3).
        // Memoize the direct edges using the exact declaration identity.
        let mut effective = IndexSet::new();
        for ancestor in self.index.def_ancestry(id) {
            let direct = self.direct.entry(ancestor).or_insert_with(|| {
                direct_class_dependencies(
                    self.tree,
                    &self.index,
                    &self.substitutions,
                    &self.names,
                    ancestor,
                )
            });
            effective.extend(direct.iter().cloned());
        }
        effective.shift_remove(name);
        effective
    }
}

fn direct_class_dependencies(
    tree: &ast::ClassTree,
    index: &ast::ClassDefIndex<'_>,
    substitutions: &RedeclareSubstitutions,
    names: &HashMap<DefId, &str>,
    id: DefId,
) -> IndexSet<String> {
    let (Some(name), Some(class)) = (names.get(&id), tree.get_class_by_def_id(id)) else {
        return IndexSet::new();
    };
    let mut dependencies = collect_class_dependencies(tree, index, substitutions, class, name);
    extend_class_dependencies(
        &mut dependencies,
        index,
        rumoca_phase_flatten::external_modelica::implementation(tree, class),
    );
    match lifecycle_dependency(index, id, class) {
        LifecycleDependency::Complete {
            constructor_def_id,
            destructor_def_id,
        } => {
            // MLS §12.9.7 gives the class both lifecycle functions.
            extend_class_dependencies(
                &mut dependencies,
                index,
                [constructor_def_id, destructor_def_id],
            );
        }
        LifecycleDependency::Ordinary => {}
        LifecycleDependency::Malformed { owner } => {
            // Keep the declarations strict resolution needs to diagnose the
            // actual malformed lifecycle.
            extend_class_dependencies(
                &mut dependencies,
                index,
                owner.classes.values().filter_map(|child| child.def_id),
            );
        }
    }
    extend_operator_member_dependencies(&mut dependencies, index, class);
    extend_overconstrained_equality_dependency(&mut dependencies, index, class);
    dependencies
}

/// MLS §§5.3 and 7.1. A dependency edge records the base declaration,
/// not how its members are modified or imported in an enclosing scope.
/// Fingerprint those clauses once per owner, without including sibling bodies.
fn enclosing_clauses(index: &ast::ClassDefIndex<'_>) -> HashMap<DefId, Fingerprint> {
    let mut clauses = HashMap::new();
    for id in index.def_ids() {
        let Some(class) = index.get(id) else {
            continue;
        };
        if class.classes.is_empty()
            || (class.imports.is_empty()
                && class.extends.is_empty()
                && class.constraining_modifications.is_empty())
        {
            continue;
        }
        let mut hasher = blake3::Hasher::new();
        hasher.update(b"rumoca-enclosing-clauses-v1");
        let inputs = (
            &class.imports,
            &class.extends,
            &class.constraining_modifications,
        );
        bincode::serialize_into(&mut hasher, &inputs).expect("serializable class clauses");
        clauses.insert(id, *hasher.finalize().as_bytes());
    }
    clauses
}

fn scoped_artifact_fingerprint(
    index: &ast::ClassDefIndex<'_>,
    clauses: &HashMap<DefId, Fingerprint>,
    class: DefId,
    artifact: Fingerprint,
) -> Fingerprint {
    std::iter::successors(index.parent_def_id(class), |id| index.parent_def_id(*id))
        .filter_map(|id| clauses.get(&id).copied())
        .fold(artifact, super::hash_query_fingerprint_pair)
}

impl DependencyFingerprintCache {
    pub(crate) fn from_tree(tree: &ast::ClassTree) -> Self {
        let mut cache = Self::default();
        let mut file_bytes_cache: HashMap<String, Option<Vec<u8>>> = HashMap::new();
        let mut edges = ClassDependencyEdges::new(tree);
        let clauses = enclosing_clauses(&edges.index);

        for (qualified_name, &def_id) in &tree.name_map {
            if let Some(class) = tree.get_class_by_def_id(def_id) {
                let artifact =
                    class_artifact_fingerprint(tree, class, qualified_name, &mut file_bytes_cache);
                let hash = scoped_artifact_fingerprint(&edges.index, &clauses, def_id, artifact);
                cache.class_hashes.insert(qualified_name.clone(), hash);
            }
            cache.class_deps.insert(
                qualified_name.clone(),
                edges.dependencies(qualified_name, def_id),
            );
        }

        cache
    }

    pub(super) fn covers(&self, name: &str) -> bool {
        self.class_deps.contains_key(name)
    }

    // Strict recovery resolves a subset of the session for each requested root.
    // A missing root in that subset says nothing about its dependencies.
    pub(super) fn for_target(&mut self, tree: &ast::ClassTree, name: &str) -> &mut Self {
        if !self.covers(name) && tree.name_map.contains_key(name) {
            *self = Self::from_tree(tree);
        }
        self
    }

    pub(crate) fn model_fingerprint(&mut self, model_name: &str) -> Fingerprint {
        if let Some(&fingerprint) = self.model_fingerprints.get(model_name) {
            return fingerprint;
        }
        if self.class_deps.get(model_name).is_none_or(|deps| {
            deps.iter()
                .all(|dep| self.model_fingerprints.contains_key(dep))
        }) {
            let hash = self.class_fingerprint(model_name);
            self.model_fingerprints.insert(model_name.to_owned(), hash);
            return hash;
        }
        let (names, edges) =
            uncached_dependencies(model_name, &self.class_deps, &self.model_fingerprints);
        let components = dependency_first_sccs(&edges)
            .expect("all dependency indices come from the same reachable class set");
        for component in components {
            if component.recursive {
                let members = component.members.iter().map(|&i| names[i]).collect();
                let hashes = self.cycle_fingerprints(members);
                self.model_fingerprints.extend(hashes);
            } else {
                let name = names[component.members[0]];
                let hash = self.class_fingerprint(name);
                self.model_fingerprints.insert(name.to_owned(), hash);
            }
        }
        self.model_fingerprints[model_name]
    }

    fn cycle_fingerprints<'a>(
        &self,
        mut members: Vec<&'a str>,
    ) -> impl Iterator<Item = (String, Fingerprint)> + use<'a> {
        // Hash every member and every outgoing dependency before publishing any
        // member. A back edge alone cannot stand for the source it points to.
        members.sort_unstable();
        let mut cycle = blake3::Hasher::new();
        cycle.update(b"rumoca-dependency-cycle-v2");
        for name in &members {
            cycle.update(&self.class_fingerprint(name));
        }
        members.into_iter().map(move |name| {
            let fingerprint = cycle.clone().update(name.as_bytes()).finalize();
            (name.to_owned(), *fingerprint.as_bytes())
        })
    }

    pub(crate) fn class_dependencies(&self) -> &IndexMap<String, IndexSet<String>> {
        &self.class_deps
    }

    pub(crate) fn merge_from(&mut self, other: &Self) {
        let mut changed_classes = IndexSet::new();

        for (qualified_name, hash) in &other.class_hashes {
            if self.class_hashes.get(qualified_name) != Some(hash) {
                changed_classes.insert(qualified_name.clone());
            }
            self.class_hashes.insert(qualified_name.clone(), *hash);
        }
        for (qualified_name, deps) in &other.class_deps {
            if self.class_deps.get(qualified_name) != Some(deps) {
                changed_classes.insert(qualified_name.clone());
            }
            self.class_deps.insert(qualified_name.clone(), deps.clone());
        }
        self.invalidate_model_fingerprints_for(changed_classes);
    }

    pub(crate) fn aggregate_fingerprint(&self) -> Fingerprint {
        let mut hasher = blake3::Hasher::new();
        hasher.update(b"rumoca-dependency-fingerprint-aggregate-v1");

        let mut class_hashes = self.class_hashes.iter().collect::<Vec<_>>();
        class_hashes.sort_by_key(|(qualified_name, _)| *qualified_name);
        for (qualified_name, fingerprint) in class_hashes {
            hasher.update(qualified_name.as_bytes());
            hasher.update(fingerprint);
        }

        let mut class_deps = self.class_deps.iter().collect::<Vec<_>>();
        class_deps.sort_by_key(|(qualified_name, _)| *qualified_name);
        for (qualified_name, deps) in class_deps {
            hasher.update(qualified_name.as_bytes());
            let mut sorted_deps = deps.iter().collect::<Vec<_>>();
            sorted_deps.sort_unstable();
            for dep in sorted_deps {
                hasher.update(dep.as_bytes());
            }
        }

        *hasher.finalize().as_bytes()
    }

    #[cfg(test)]
    pub(crate) fn replace_class_dependencies_for_test(
        &mut self,
        class_name: &str,
        deps: impl IntoIterator<Item = String>,
    ) {
        let mut changed_classes = IndexSet::new();
        changed_classes.insert(class_name.to_string());
        self.class_deps
            .insert(class_name.to_string(), deps.into_iter().collect());
        self.invalidate_model_fingerprints_for(changed_classes);
    }

    fn invalidate_model_fingerprints_for(&mut self, changed_classes: IndexSet<String>) {
        if changed_classes.is_empty() || self.model_fingerprints.is_empty() {
            return;
        }

        let affected = self.affected_classes(changed_classes);
        self.model_fingerprints
            .retain(|model_name, _| !affected.contains(model_name));
    }

    fn affected_classes(&self, changed_classes: IndexSet<String>) -> IndexSet<String> {
        let reverse_deps = self.reverse_dependencies();
        let mut affected = IndexSet::new();
        let mut pending = changed_classes.into_iter().collect::<Vec<_>>();

        while let Some(class_name) = pending.pop() {
            if !affected.insert(class_name.clone()) {
                continue;
            }
            if let Some(dependents) = reverse_deps.get(&class_name) {
                pending.extend(dependents.iter().cloned());
            }
        }

        affected
    }

    fn reverse_dependencies(&self) -> IndexMap<String, IndexSet<String>> {
        let mut reverse_deps: IndexMap<String, IndexSet<String>> = IndexMap::new();
        for (class_name, deps) in &self.class_deps {
            for dep in deps {
                reverse_deps
                    .entry(dep.clone())
                    .or_default()
                    .insert(class_name.clone());
            }
        }
        reverse_deps
    }

    fn class_fingerprint(&self, model_name: &str) -> Fingerprint {
        let own_hash = self
            .class_hashes
            .get(model_name)
            .copied()
            .unwrap_or_else(|| {
                let mut hasher = blake3::Hasher::new();
                hasher.update(b"rumoca-model-missing-v1");
                hasher.update(model_name.as_bytes());
                *hasher.finalize().as_bytes()
            });
        let mut deps = self
            .class_deps
            .get(model_name)
            .map(|set| set.iter().collect::<Vec<_>>())
            .unwrap_or_default();
        deps.sort_unstable();

        let mut hasher = blake3::Hasher::new();
        hasher.update(b"rumoca-model-fingerprint-v1");
        hasher.update(model_name.as_bytes());
        hasher.update(&own_hash);
        for dep in deps {
            hasher.update(dep.as_bytes());
            // Only edges inside the current cycle are still unpublished.
            // Their targets are part of the same group digest.
            hasher.update(self.model_fingerprints.get(dep).unwrap_or(&[0; 32]));
        }
        *hasher.finalize().as_bytes()
    }
}

/// Stop at warm dependencies. Edges point to indices minted by this traversal.
fn uncached_dependencies<'a>(
    root: &'a str,
    deps: &'a IndexMap<String, IndexSet<String>>,
    known: &IndexMap<String, Fingerprint>,
) -> (IndexSet<&'a str>, Vec<Vec<usize>>) {
    let mut names = IndexSet::from([root]);
    let mut edges = Vec::new();
    while edges.len() < names.len() {
        let name = names[edges.len()];
        let next = deps
            .get(name)
            .into_iter()
            .flatten()
            .filter(|dep| !known.contains_key(dep.as_str()))
            .map(|dep| names.insert_full(dep.as_str()).0)
            .collect();
        edges.push(next);
    }
    (names, edges)
}

/// Source content survives a move, but cached artifacts carry absolute byte
/// spans (SPEC_0008). A change of source or start moves those spans even if
/// the class text and every resolved edge are identical.
fn class_artifact_fingerprint(
    tree: &ast::ClassTree,
    class: &ast::ClassDef,
    class_name: &str,
    file_bytes_cache: &mut HashMap<String, Option<Vec<u8>>>,
) -> Fingerprint {
    let content = class_source_fingerprint(tree, class, class_name, file_bytes_cache);
    let mut hasher = blake3::Hasher::new();
    hasher.update(b"rumoca-located-class-v1");
    hasher.update(&content);
    hasher.update(&class.location.source.0.to_le_bytes());
    hasher.update(&class.location.start.to_le_bytes());
    *hasher.finalize().as_bytes()
}

fn class_source_fingerprint(
    tree: &ast::ClassTree,
    class: &ast::ClassDef,
    class_name: &str,
    file_bytes_cache: &mut HashMap<String, Option<Vec<u8>>>,
) -> Fingerprint {
    let location = &class.location;
    let start = location.start as usize;
    let end = location.end as usize;
    let mut hasher = blake3::Hasher::new();
    hasher.update(b"rumoca-class-source-v1");
    hasher.update(class_name.as_bytes());

    // Locations carry a `SourceId`, not a path, so the file name is recovered
    // through the source map. Registered source text hashes exactly the class
    // byte range the pre-`SourceId` compiler hashed, so warm caches survive.
    let registered = tree.source_map.get_source(location.source);
    if let Some((_, content)) = registered
        && !content.is_empty()
    {
        let bytes = content.as_bytes();
        if start < end && end <= bytes.len() {
            hasher.update(&bytes[start..end]);
            return *hasher.finalize().as_bytes();
        }
    }

    // A source map that kept names but dropped contents still yields the real
    // path, so the class bytes can be recovered from disk. A source that is not
    // registered at all has no path to read: `fs::read("")` would fail on every
    // class and collapse them onto one fingerprint, so it is not attempted.
    let file_name = registered.map(|(name, _)| name);
    if let Some(file_name) = file_name {
        let file_bytes = file_bytes_cache
            .entry(file_name.to_string())
            .or_insert_with(|| std::fs::read(file_name).ok());
        if let Some(bytes) = file_bytes.as_deref()
            && start < end
            && end <= bytes.len()
        {
            hasher.update(&bytes[start..end]);
            return *hasher.finalize().as_bytes();
        }
    }

    // Fallback for virtual or unavailable files. `SourceId` is the stable
    // identity derived from the file name (SPEC_0008), so it keeps classes in
    // different files apart even when the map has no name for them or when
    // several files share one placeholder display name. Hashing only the name
    // here would let two files collide and serve a stale compile cache.
    hasher.update(&location.source.0.to_le_bytes());
    if let Some(file_name) = file_name {
        hasher.update(file_name.as_bytes());
    }
    hasher.update(&location.start.to_le_bytes());
    hasher.update(&location.end.to_le_bytes());
    hasher.update(format!("{:?}", class.class_type).as_bytes());
    hasher.update(class.name.text.as_bytes());
    *hasher.finalize().as_bytes()
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::Session;

    fn test_fingerprint(byte: u8) -> Fingerprint {
        [byte; 32]
    }

    fn cache_with_classes(classes: &[(&str, u8, &[&str])]) -> DependencyFingerprintCache {
        let mut cache = DependencyFingerprintCache::default();
        for (class_name, hash_byte, deps) in classes {
            cache
                .class_hashes
                .insert((*class_name).to_string(), test_fingerprint(*hash_byte));
            cache.class_deps.insert(
                (*class_name).to_string(),
                deps.iter().map(|dep| (*dep).to_string()).collect(),
            );
        }
        cache
    }

    #[test]
    fn from_tree_collects_import_dependencies() {
        let source = r#"
            package P
              model Dep
                Real y;
              equation
                y = 1;
              end Dep;

              model Root
                import P.Dep;
                Real x;
              equation
                x = 1;
              end Root;
            end P;
        "#;

        let mut session = Session::default();
        session
            .add_document("test.mo", source)
            .expect("document should parse");
        session
            .build_resolved()
            .expect("resolved tree should be available");
        let tree = session
            .ensure_resolved()
            .expect("resolved tree should be cached")
            .inner();
        let cache = DependencyFingerprintCache::from_tree(tree);
        let deps = cache
            .class_dependencies()
            .get("P.Root")
            .cloned()
            .unwrap_or_default();

        assert!(
            deps.iter().any(|dep| dep == "P.Dep"),
            "import dependency should be included in class dependency graph"
        );
    }

    #[test]
    fn from_tree_retains_implicit_overconstrained_equality_dependency() {
        let source = r#"
            package P
              record Reference
                Real gamma;
                function equalityConstraint
                  input Reference left;
                  input Reference right;
                  output Real residue[0];
                algorithm
                end equalityConstraint;
              end Reference;

              model Root
                Reference reference;
              end Root;
            end P;
        "#;

        let tree = resolved_tree_for("overconstrained_dependency.mo", source);
        let cache = DependencyFingerprintCache::from_tree(&tree);

        assert_eq!(
            cache.class_dependencies().get("P.Reference"),
            Some(&IndexSet::from([
                "P.Reference.equalityConstraint".to_string()
            ])),
            "an overdetermined record implicitly owns its exact equalityConstraint dependency"
        );
    }

    #[test]
    fn direct_selection_matches_the_inventory_edges_without_reading_sibling_bodies() {
        let tree = resolved_tree_for(
            "select_dependencies.mo",
            "package P
               import S = Q.Source;
               model Root S s; end Root;
               model Unrelated Real x; end Unrelated;
             end P;
             package Q
               model Source Real x; end Source;
             end Q;",
        );
        let mut selected = ClassDependencyEdges::new(&tree);
        let actual = selected.dependencies("P.Root", tree.name_map["P.Root"]);
        let inventory = DependencyFingerprintCache::from_tree(&tree);
        assert_eq!(Some(&actual), inventory.class_dependencies().get("P.Root"));
        assert!(actual.contains("Q.Source"));
        assert!(!selected.direct.contains_key(&tree.name_map["P.Unrelated"]));
    }

    #[test]
    fn from_tree_retains_the_exact_owner_of_an_imported_component() {
        let source = r#"
            package P
              package Constants
                constant Real pi = 3.141592653589793;
              end Constants;

              model Root
                import P.Constants.pi;
                Real x;
              equation
                x = pi;
              end Root;
            end P;
        "#;

        let mut session = Session::default();
        session
            .add_document("component_import.mo", source)
            .expect("document should parse");
        session
            .build_resolved()
            .expect("resolved tree should be available");
        let tree = session
            .ensure_resolved()
            .expect("resolved tree should be cached")
            .inner();
        let cache = DependencyFingerprintCache::from_tree(tree);

        assert_eq!(
            cache.class_dependencies().get("P.Root"),
            Some(&IndexSet::from(["P.Constants".to_string()])),
            "a component DefId dependency must retain its exact owning class"
        );

        let report = session.compile_model_strict_reachable_uncached_with_recovery("P.Root");
        assert!(
            report.requested_succeeded(),
            "strict closure must preserve the imported component owner: {:?}",
            report.requested_result
        );
    }

    #[test]
    fn strict_closure_keeps_distinct_same_leaf_package_targets() {
        let source = r#"
            package A
              package Constants
                constant Real eps = 0.125;
              end Constants;
            end A;

            package B
              package Constants
                constant Real eps = 0.5;
              end Constants;
            end B;

            model Root
              Real x = A.Constants.eps;
              Real y = B.Constants.eps;
            end Root;
        "#;

        let mut session = Session::default();
        session
            .add_document("same_leaf_packages.mo", source)
            .expect("document should parse");
        session
            .build_resolved()
            .expect("resolved tree should be available");
        let dependencies = {
            let tree = session
                .ensure_resolved()
                .expect("resolved tree should be cached")
                .inner();
            DependencyFingerprintCache::from_tree(tree)
                .class_dependencies()
                .get("Root")
                .cloned()
                .unwrap_or_default()
        };

        assert!(
            dependencies.contains("A.Constants"),
            "the exact A.Constants owner must survive strict pruning"
        );
        assert!(
            dependencies.contains("B.Constants"),
            "the exact B.Constants owner must survive strict pruning"
        );
        assert!(
            session.resolve_strict_target("Root").is_ok(),
            "strict Resolve should retain both same-leaf package targets"
        );
    }

    #[test]
    fn strict_closure_keeps_root_anchor_and_inherited_function_target() {
        let source = r#"
            package BaseOperations
              function evaluate
                input Real u;
                output Real y;
              algorithm
                y := u;
              end evaluate;
            end BaseOperations;

            package DerivedOperations
              extends BaseOperations;
            end DerivedOperations;

            model Root
              Real y = DerivedOperations.evaluate(1.0);
            end Root;
        "#;

        let mut session = Session::default();
        session
            .add_document("inherited_package_function.mo", source)
            .expect("document should parse");
        session
            .build_resolved()
            .expect("resolved tree should be available");
        let dependencies = {
            let tree = session
                .ensure_resolved()
                .expect("resolved tree should be cached")
                .inner();
            DependencyFingerprintCache::from_tree(tree)
                .class_dependencies()
                .get("Root")
                .cloned()
                .unwrap_or_default()
        };

        assert!(
            dependencies.contains("DerivedOperations"),
            "the written path anchor must survive strict pruning"
        );
        assert!(
            dependencies.contains("BaseOperations.evaluate"),
            "the exact inherited function target must survive strict pruning"
        );
        assert!(
            session.resolve_strict_target("Root").is_ok(),
            "strict Resolve should retain the inherited function target"
        );
    }

    #[test]
    fn from_tree_includes_dependencies_declared_by_lexical_ancestors() {
        let source = r#"
            package Icons
              partial package ExamplesPackage
              end ExamplesPackage;
            end Icons;
            package P
              extends Icons.ExamplesPackage;
              package Sub
                model M
                  Real x;
                end M;
              end Sub;
            end P;
        "#;

        let tree = resolved_tree_for("nested.mo", source);
        let cache = DependencyFingerprintCache::from_tree(&tree);

        assert_eq!(
            cache.class_dependencies().get("P.Sub.M"),
            Some(&IndexSet::from(["Icons.ExamplesPackage".to_string()])),
            "a nested target must inherit dependencies declared by its exact DefId ancestors"
        );
    }

    #[test]
    fn cyclic_dependencies_do_not_depend_on_the_first_query() {
        let graph = [("A", 1, &["B"][..]), ("B", 2, &["A"][..])];
        let mut first = cache_with_classes(&graph);
        let mut second = cache_with_classes(&graph);
        first.model_fingerprint("A");
        assert_eq!(first.model_fingerprint("B"), second.model_fingerprint("B"));
        assert_eq!(first.model_fingerprint("A"), second.model_fingerprint("A"));
        assert_ne!(first.model_fingerprint("A"), first.model_fingerprint("B"));
    }

    #[test]
    fn changes_reach_every_cycle_member_and_their_consumers() {
        let mut cache = cache_with_classes(&[
            ("A", 1, &["B", "Input"]),
            ("B", 2, &["C"]),
            ("C", 3, &["A"]),
            ("Input", 4, &[]),
            ("Root", 5, &["B"]),
        ]);
        let models = ["A", "B", "C", "Root"];
        let initial = models.map(|name| cache.model_fingerprint(name));
        cache.merge_from(&cache_with_classes(&[("Input", 6, &[])]));
        for (name, old) in models.into_iter().zip(initial) {
            assert_ne!(old, cache.model_fingerprint(name), "{name}");
        }
    }

    #[test]
    fn merge_from_keeps_unaffected_model_fingerprint_cache_entries() {
        let mut cache = cache_with_classes(&[
            ("P.Root", 1, &["P.Dep"]),
            ("P.Dep", 2, &[]),
            ("P.Sibling", 3, &[]),
        ]);

        let root_fingerprint = cache.model_fingerprint("P.Root");
        let sibling_fingerprint = cache.model_fingerprint("P.Sibling");

        let updated = cache_with_classes(&[("P.Sibling", 4, &[])]);
        cache.merge_from(&updated);

        assert_eq!(
            cache.model_fingerprints.get("P.Root"),
            Some(&root_fingerprint),
            "unaffected reachable closures should stay warm after an unrelated class changes"
        );
        assert_ne!(
            cache.model_fingerprint("P.Sibling"),
            sibling_fingerprint,
            "changed classes should be recomputed"
        );
    }

    #[test]
    fn merge_from_invalidates_reverse_dependency_closure() {
        let mut cache = cache_with_classes(&[
            ("P.Root", 1, &["P.Dep"]),
            ("P.Dep", 2, &[]),
            ("P.Sibling", 3, &[]),
        ]);

        cache.model_fingerprint("P.Root");
        let sibling_fingerprint = cache.model_fingerprint("P.Sibling");

        let updated = cache_with_classes(&[("P.Dep", 5, &[])]);
        cache.merge_from(&updated);

        assert!(
            !cache.model_fingerprints.contains_key("P.Root"),
            "dependent model fingerprints must be invalidated when a dependency changes"
        );
        assert_eq!(
            cache.model_fingerprints.get("P.Sibling"),
            Some(&sibling_fingerprint),
            "unrelated cached model fingerprints should remain warm"
        );
    }

    #[test]
    fn model_fingerprint_ignores_unreachable_classes() {
        let source_v1 = r#"
            package P
              model Dep
                Real y;
              equation
                y = 1;
              end Dep;

              model Root
                Dep d;
              equation
                d.y = 2;
              end Root;

              model Unused
                Real z;
              equation
                z = 3;
              end Unused;
            end P;
        "#;

        let source_v2 = r#"
            package P
              model Dep
                Real y;
              equation
                y = 1;
              end Dep;

              model Root
                Dep d;
              equation
                d.y = 2;
              end Root;

              model Unused
                Real z;
              equation
                z = 30;
              end Unused;
            end P;
        "#;

        let mut session_v1 = Session::default();
        session_v1
            .add_document("test.mo", source_v1)
            .expect("first document should parse");
        session_v1
            .build_resolved()
            .expect("first tree should resolve");
        let tree_v1 = session_v1
            .ensure_resolved()
            .expect("first resolved tree should be cached")
            .inner();
        let mut cache_v1 = DependencyFingerprintCache::from_tree(tree_v1);
        let fingerprint_v1 = cache_v1.model_fingerprint("P.Root");

        let mut session_v2 = Session::default();
        session_v2
            .add_document("test.mo", source_v2)
            .expect("second document should parse");
        session_v2
            .build_resolved()
            .expect("second tree should resolve");
        let tree_v2 = session_v2
            .ensure_resolved()
            .expect("second resolved tree should be cached")
            .inner();
        let mut cache_v2 = DependencyFingerprintCache::from_tree(tree_v2);
        let fingerprint_v2 = cache_v2.model_fingerprint("P.Root");

        assert_eq!(
            fingerprint_v1, fingerprint_v2,
            "reachable model fingerprint should not change when an unreachable class changes"
        );
    }

    #[test]
    fn nested_model_fingerprint_includes_ancestor_dependencies() {
        let source_v1 = r#"
            package Icons
              partial package ExamplesPackage
                constant Integer version = 1;
              end ExamplesPackage;
            end Icons;
            package P
              extends Icons.ExamplesPackage;
              package Sub
                model M
                  Real x;
                end M;
              end Sub;
            end P;
        "#;
        let source_v2 = source_v1.replace("version = 1", "version = 2");

        let tree_v1 = resolved_tree_for("ancestor-v1.mo", source_v1);
        let tree_v2 = resolved_tree_for("ancestor-v2.mo", &source_v2);
        let mut cache_v1 = DependencyFingerprintCache::from_tree(&tree_v1);
        let mut cache_v2 = DependencyFingerprintCache::from_tree(&tree_v2);

        assert_ne!(
            cache_v1.model_fingerprint("P.Sub.M"),
            cache_v2.model_fingerprint("P.Sub.M"),
            "a dependency reached through a lexical ancestor must invalidate the nested target"
        );
    }

    #[test]
    fn from_tree_collects_external_function_argument_dependencies() {
        let source = r#"
            package P
              function Helper
                input Real u;
                output Real y;
              algorithm
                y := u;
              end Helper;

              function ExternalUser
                input Real u;
                output Real y;
              external "C" y = native_call(Helper(u));
              end ExternalUser;
            end P;
        "#;

        let mut session = Session::default();
        session
            .add_document("test.mo", source)
            .expect("document should parse");
        session
            .build_resolved()
            .expect("resolved tree should be available");
        let tree = session
            .ensure_resolved()
            .expect("resolved tree should be cached")
            .inner();
        let cache = DependencyFingerprintCache::from_tree(tree);
        let deps = cache
            .class_dependencies()
            .get("P.ExternalUser")
            .cloned()
            .unwrap_or_default();

        assert!(
            deps.iter().any(|dep| dep == "P.Helper"),
            "external declaration arguments should participate in dependency collection"
        );
    }

    const FINGERPRINT_MODEL: &str = "model M\n  Real x;\nequation\n  x = 1;\nend M;\n";

    fn resolved_tree_for(uri: &str, source: &str) -> ast::ClassTree {
        let mut session = Session::default();
        session
            .add_document(uri, source)
            .expect("document should parse");
        session
            .build_resolved()
            .expect("resolved tree should be available");
        session
            .ensure_resolved()
            .expect("resolved tree should be cached")
            .inner()
            .clone()
    }

    #[test]
    fn class_source_fingerprint_hashes_the_registered_class_source_bytes() {
        // Pins the exact hash input: domain tag, qualified class name, and the
        // class byte range of the registered source. This is the value the
        // pre-`SourceId` compiler produced, so warm caches stay valid.
        let tree = resolved_tree_for("fingerprint_test.mo", FINGERPRINT_MODEL);
        let class = tree.definitions.classes.get("M").expect("class M");
        assert_eq!(
            tree.source_map.name(class.location.source),
            Some("fingerprint_test.mo"),
            "the class location must resolve back to its registered file name"
        );

        let start = class.location.start as usize;
        let end = class.location.end as usize;
        assert!(start < end && end <= FINGERPRINT_MODEL.len());
        let mut expected = blake3::Hasher::new();
        expected.update(b"rumoca-class-source-v1");
        expected.update(b"M");
        expected.update(&FINGERPRINT_MODEL.as_bytes()[start..end]);

        let mut cache = HashMap::new();
        assert_eq!(
            class_source_fingerprint(&tree, class, "M", &mut cache),
            *expected.finalize().as_bytes()
        );
    }

    #[test]
    fn class_source_fingerprint_survives_a_file_rename() {
        // The content key is portable. An artifact containing source spans
        // belongs to one placement of that content (SPEC_0008).
        let first = resolved_tree_for("before_rename.mo", FINGERPRINT_MODEL);
        let second = resolved_tree_for("after/rename.mo", FINGERPRINT_MODEL);
        let first_class = first.definitions.classes.get("M").expect("class M");
        let second_class = second.definitions.classes.get("M").expect("class M");
        assert_ne!(
            first_class.location.source, second_class.location.source,
            "the two files must have distinct source identities"
        );

        let mut cache = HashMap::new();
        assert_eq!(
            class_source_fingerprint(&first, first_class, "M", &mut cache),
            class_source_fingerprint(&second, second_class, "M", &mut cache)
        );
        assert_ne!(
            class_artifact_fingerprint(&first, first_class, "M", &mut cache),
            class_artifact_fingerprint(&second, second_class, "M", &mut cache)
        );
    }

    #[test]
    fn class_source_fingerprint_keeps_unregistered_sources_apart() {
        // Without registered source text the fallback has no bytes to hash. It
        // must still separate identical classes that live in different files,
        // otherwise one stale entry is served for the other file's compile.
        let mut first = resolved_tree_for("unregistered/a.mo", FINGERPRINT_MODEL);
        let mut second = resolved_tree_for("unregistered/b.mo", FINGERPRINT_MODEL);
        first.source_map = rumoca_core::SourceMap::new();
        second.source_map = rumoca_core::SourceMap::new();
        let first_class = first.definitions.classes.get("M").expect("class M").clone();
        let second_class = second
            .definitions
            .classes
            .get("M")
            .expect("class M")
            .clone();
        assert_eq!(first_class.location.start, second_class.location.start);
        assert_eq!(first_class.location.end, second_class.location.end);
        assert_ne!(first_class.location.source, second_class.location.source);

        let mut cache = HashMap::new();
        let first_fingerprint = class_source_fingerprint(&first, &first_class, "M", &mut cache);
        let second_fingerprint = class_source_fingerprint(&second, &second_class, "M", &mut cache);
        assert_ne!(
            first_fingerprint, second_fingerprint,
            "classes from different files must not share a fingerprint"
        );
        assert_eq!(
            first_fingerprint,
            class_source_fingerprint(&first, &first_class, "M", &mut cache),
            "the fallback must stay deterministic"
        );
        assert!(
            !cache.contains_key(""),
            "an unregistered source must never be read as the empty path"
        );
    }
}
