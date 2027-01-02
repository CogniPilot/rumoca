use rumoca_core::{Causality, ClassType, DefId};
use rumoca_ir_ast::{
    AstIndexMap as IndexMap, ClassDef, ClassOverrideMap, ClassTree, Component, Expression,
    ExtendModification,
};
use std::collections::{HashMap, HashSet};

#[derive(Clone, Default)]
pub(crate) struct FunctionSignature {
    pub(crate) inputs: Vec<(String, Component)>,
    pub(crate) outputs: Vec<(String, Component)>,
}

#[derive(Clone, Debug, Default, PartialEq)]
pub(crate) struct CallTypeOverrides {
    by_alias_def_id: HashMap<DefId, HashMap<DefId, DefId>>,
    unqualified: HashMap<DefId, DefId>,
}

impl CallTypeOverrides {
    pub(crate) fn specialized_type(
        &self,
        call: &rumoca_ir_ast::ComponentReference,
        declaration_type: DefId,
    ) -> Option<DefId> {
        let overrides = if call.parts.len() == 1 {
            &self.unqualified
        } else {
            self.call_alias_overrides(call)?
        };
        overrides.get(&declaration_type).copied()
    }

    pub(crate) fn specialized_declared_type(&self, declaration_type: DefId) -> Option<DefId> {
        self.unqualified.get(&declaration_type).copied()
    }

    /// A package alias is the resolved declaration, never the spelling of
    /// the first segment. Two same-spelled aliases in distinct lexical scopes
    /// cannot select each other's specialized types.
    fn call_alias_overrides(
        &self,
        call: &rumoca_ir_ast::ComponentReference,
    ) -> Option<&HashMap<DefId, DefId>> {
        let (_, namespace) = call.parts.split_last()?;
        namespace
            .iter()
            .rev()
            .find_map(|part| self.by_alias_def_id.get(&part.def_id?))
    }

    pub(crate) fn call_substitutions(
        &self,
        call: &rumoca_ir_ast::ComponentReference,
    ) -> Vec<(DefId, DefId)> {
        let overrides = if call.parts.len() == 1 {
            Some(&self.unqualified)
        } else {
            self.call_alias_overrides(call)
        };
        let mut substitutions = overrides
            .into_iter()
            .flat_map(|overrides| overrides.iter())
            .map(|(&source, &effective)| (source, effective))
            .collect::<Vec<_>>();
        substitutions.sort_unstable_by_key(|(source, _)| source.index());
        substitutions
    }

    pub(crate) fn apply_substitutions(&mut self, substitutions: &[(DefId, DefId)]) {
        self.unqualified.extend(substitutions.iter().copied());
    }

    pub(super) fn specialized_declared_type_by_alias_def_id(
        &self,
        alias: DefId,
        declaration_type: DefId,
    ) -> Option<DefId> {
        self.by_alias_def_id
            .get(&alias)
            .and_then(|overrides| overrides.get(&declaration_type))
            .copied()
    }
}

pub(crate) fn build_function_signatures(tree: &ClassTree) -> HashMap<DefId, FunctionSignature> {
    let mut component_cache = HashMap::new();
    let mut visiting = HashSet::new();
    let mut signatures = HashMap::new();

    for def_id in tree.def_map.keys().copied() {
        let Some(class) = tree.get_class_by_def_id(def_id) else {
            continue;
        };
        if !matches!(class.class_type, ClassType::Function) {
            continue;
        }
        let components =
            collect_function_components(tree, def_id, &mut component_cache, &mut visiting);
        let inputs = components
            .iter()
            .filter(|(_, component)| matches!(component.causality, Causality::Input(_)))
            .map(|(name, component)| (name.clone(), component.clone()))
            .collect();
        let outputs = components
            .iter()
            .filter(|(_, component)| matches!(component.causality, Causality::Output(_)))
            .map(|(name, component)| (name.clone(), component.clone()))
            .collect();
        signatures.insert(def_id, FunctionSignature { inputs, outputs });
    }

    signatures
}

/// All semantic inputs to the per-tree override computation are resolved
/// declaration identities. A rendered alias name is neither a key nor a value.
#[derive(Clone, PartialEq, Eq, Hash)]
struct CallTypeOverridesKey {
    class_def_id: DefId,
    instance_overrides: Option<Vec<(DefId, DefId)>>,
}

impl CallTypeOverridesKey {
    fn new(class_def_id: DefId, instance_overrides: Option<&ClassOverrideMap>) -> Self {
        Self {
            class_def_id,
            instance_overrides: instance_overrides.map(|overrides| {
                let mut identities = overrides
                    .iter()
                    .map(|(&slot, replacement)| (slot, replacement.target_def_id))
                    .collect::<Vec<_>>();
                identities.sort_unstable_by_key(|(slot, _)| slot.index());
                identities
            }),
        }
    }
}

/// Call type overrides for one class tree, built once per distinct input.
///
/// Typechecking asks for the overrides of the same class instance once per
/// binding, class body and overlay specialization; the result depends only on
/// the tree and the key, so each distinct key is built once and handed out by
/// value (callers extend their copy with call substitutions). The owner resets
/// it whenever it switches to another tree.
#[derive(Default)]
pub(crate) struct CallTypeOverridesMemo {
    built: HashMap<CallTypeOverridesKey, CallTypeOverrides>,
    #[cfg(test)]
    builds: usize,
}

impl CallTypeOverridesMemo {
    pub(crate) fn get(
        &mut self,
        tree: &ClassTree,
        class_def_id: DefId,
        instance_overrides: Option<&ClassOverrideMap>,
    ) -> CallTypeOverrides {
        let key = CallTypeOverridesKey::new(class_def_id, instance_overrides);
        let overrides = match self.built.entry(key) {
            std::collections::hash_map::Entry::Occupied(entry) => entry.into_mut(),
            std::collections::hash_map::Entry::Vacant(entry) => {
                #[cfg(test)]
                {
                    self.builds += 1;
                }
                entry.insert(build_call_type_overrides(
                    tree,
                    class_def_id,
                    instance_overrides,
                ))
            }
        };
        debug_assert_eq!(
            *overrides,
            build_call_type_overrides(tree, class_def_id, instance_overrides),
            "a memoized call type override must equal a fresh build"
        );
        overrides.clone()
    }

    /// How many times an override set has been built.
    #[cfg(test)]
    pub(crate) fn built_count(&self) -> usize {
        self.builds
    }
}

fn build_call_type_overrides(
    tree: &ClassTree,
    class_def_id: DefId,
    instance_overrides: Option<&ClassOverrideMap>,
) -> CallTypeOverrides {
    let Some(class) = tree.get_class_by_def_id(class_def_id) else {
        return CallTypeOverrides::default();
    };
    let mut alias_targets = HashMap::new();
    for scope in std::iter::successors(class.scope_id, |scope| tree.scope_tree.parent(*scope)) {
        let visible = tree.scope_tree.effective_members(scope);
        let imports = tree
            .scope_tree
            .get(scope)
            .into_iter()
            .flat_map(|scope| &scope.imports)
            .flat_map(|import| match import {
                rumoca_ir_ast::ScopeImport::Qualified { def_id, .. }
                | rumoca_ir_ast::ScopeImport::Renamed { def_id, .. } => vec![*def_id],
                rumoca_ir_ast::ScopeImport::Unqualified { names, .. } => {
                    names.values().copied().collect()
                }
            });
        for def_id in visible.values().copied().chain(imports) {
            if tree
                .get_class_by_def_id(def_id)
                .is_some_and(|member| member.class_type == ClassType::Package)
            {
                alias_targets.insert(def_id, def_id);
            }
        }
    }
    if let Some(instance_overrides) = instance_overrides {
        for (&slot, replacement) in instance_overrides {
            alias_targets.insert(slot, replacement.target_def_id);
        }
    }
    let by_alias_def_id = alias_targets
        .into_iter()
        .map(|(slot, target)| (slot, nested_type_specializations(tree, target)))
        .collect();
    let unqualified = enclosing_package_def_id(tree, class_def_id)
        .map(|package_def_id| nested_type_specializations(tree, package_def_id))
        .unwrap_or_default();
    CallTypeOverrides {
        by_alias_def_id,
        unqualified,
    }
}

fn enclosing_package_def_id(tree: &ClassTree, class_def_id: DefId) -> Option<DefId> {
    let scope = tree.get_class_by_def_id(class_def_id)?.scope_id?;
    let enclosing = tree.scope_tree.parent(scope)?;
    std::iter::successors(Some(enclosing), |scope| tree.scope_tree.parent(*scope))
        .filter_map(|scope| tree.scope_to_class.get(&scope).copied())
        .find(|id| {
            tree.get_class_by_def_id(*id)
                .is_some_and(|class| class.class_type == ClassType::Package)
        })
}

fn nested_type_specializations(
    tree: &ClassTree,
    effective_package_def_id: DefId,
) -> HashMap<DefId, DefId> {
    let hierarchy = class_hierarchy(tree, effective_package_def_id);
    let mut member_names = IndexMap::<String, ()>::default();
    // MLS §7.3: `extends Base(redeclare record R = Other)` names the replaced
    // slot by its member name, so the extends modification is itself the
    // authoritative statement that `Base.R` and `Other` are the same slot. The
    // structural `declaration_slot_related` walk cannot see that: a record
    // redeclaration only has to be a subtype of the constraining type, which
    // MSL's `Common.BaseProps_Tpoly` satisfies without extending
    // `ThermodynamicState` and without an element-level redeclare target.
    let mut redeclared_targets = HashMap::<String, DefId>::new();
    for class_def_id in &hierarchy {
        let Some(class) = tree.get_class_by_def_id(*class_def_id) else {
            continue;
        };
        for name in class.classes.keys() {
            member_names.entry(name.clone()).or_insert(());
        }
        for (name, target_def_id) in class_redeclared_members(tree, class, None) {
            member_names.entry(name.clone()).or_insert(());
            redeclared_targets.entry(name).or_insert(target_def_id);
        }
    }

    let mut overrides = HashMap::new();
    for member_name in member_names.keys() {
        let Some(effective_member_def_id) =
            find_effective_nested_class(tree, effective_package_def_id, member_name)
        else {
            continue;
        };
        let redeclared_here = redeclared_targets.get(member_name) == Some(&effective_member_def_id);
        for class_def_id in &hierarchy {
            let Some(class) = tree.get_class_by_def_id(*class_def_id) else {
                continue;
            };
            let Some(member_def_id) = class
                .classes
                .get(member_name)
                .and_then(|member| member.def_id)
            else {
                continue;
            };
            if redeclared_here
                || declaration_slot_related(tree, member_def_id, effective_member_def_id)
            {
                overrides.insert(member_def_id, effective_member_def_id);
            }
        }
    }
    overrides
}

pub(crate) fn class_hierarchy(tree: &ClassTree, root_def_id: DefId) -> Vec<DefId> {
    const MAX_DEPTH: usize = 64;
    let mut hierarchy = Vec::new();
    let mut pending = vec![(root_def_id, 0usize)];
    let mut visited = HashSet::new();
    while let Some((def_id, depth)) = pending.pop() {
        if depth > MAX_DEPTH || !visited.insert(def_id) {
            continue;
        }
        hierarchy.push(def_id);
        let Some(class) = tree.get_class_by_def_id(def_id) else {
            continue;
        };
        pending.extend(
            class
                .extends
                .iter()
                .filter_map(|extend| extend.base_def_id)
                .rev()
                .map(|base_def_id| (base_def_id, depth + 1)),
        );
    }
    hierarchy
}

fn find_effective_nested_class(
    tree: &ClassTree,
    root_def_id: DefId,
    member_name: &str,
) -> Option<DefId> {
    const MAX_DEPTH: usize = 64;
    let mut pending = vec![(root_def_id, 0usize)];
    let mut visited = HashSet::new();
    while let Some((def_id, depth)) = pending.pop() {
        if depth > MAX_DEPTH || !visited.insert(def_id) {
            continue;
        }
        let class = tree.get_class_by_def_id(def_id)?;
        if let Some((_, target_def_id)) = class_redeclared_members(tree, class, Some(member_name))
            .into_iter()
            .next()
        {
            return Some(target_def_id);
        }
        if let Some(member_def_id) = class
            .classes
            .get(member_name)
            .and_then(|member| member.def_id)
        {
            return Some(member_def_id);
        }
        pending.extend(
            class
                .extends
                .iter()
                .filter_map(|extend| extend.base_def_id)
                .rev()
                .map(|base_def_id| (base_def_id, depth + 1)),
        );
    }
    None
}

fn class_redeclared_members(
    tree: &ClassTree,
    class: &ClassDef,
    member_name: Option<&str>,
) -> Vec<(String, DefId)> {
    class
        .extends
        .iter()
        .flat_map(|extend| &extend.modifications)
        .filter_map(|modification| {
            redeclared_member(tree, class.def_id, modification, member_name)
                .map(|(name, target_def_id)| (name.to_string(), target_def_id))
        })
        .collect()
}

fn redeclared_member<'a>(
    tree: &ClassTree,
    origin_def_id: Option<DefId>,
    modification: &'a ExtendModification,
    member_name: Option<&str>,
) -> Option<(&'a str, DefId)> {
    if !modification.redeclare {
        return None;
    }
    let Expression::Modification { target, value, .. } = &modification.expr else {
        return None;
    };
    let name = target.parts.first()?.ident.text.as_ref();
    // A qualified replacement may refer to a different member of this same
    // package. Select the requested slot before resolving any replacement.
    if member_name.is_some_and(|requested| requested != name) {
        return None;
    }
    expression_class_def_id(tree, origin_def_id, value.as_ref()).map(|def_id| (name, def_id))
}

fn expression_class_def_id(
    tree: &ClassTree,
    origin_def_id: Option<DefId>,
    expression: &Expression,
) -> Option<DefId> {
    match expression {
        Expression::Modification { value, .. } => {
            expression_class_def_id(tree, origin_def_id, value)
        }
        Expression::ComponentReference(reference) => {
            resolve_class_reference(tree, origin_def_id, reference)
        }
        Expression::ClassModification { target, .. } => {
            resolve_class_reference(tree, origin_def_id, target)
        }
        Expression::FunctionCall { comp, .. } => resolve_class_reference(tree, origin_def_id, comp),
        _ => None,
    }
}

fn resolve_class_reference(
    tree: &ClassTree,
    origin_def_id: Option<DefId>,
    reference: &rumoca_ir_ast::ComponentReference,
) -> Option<DefId> {
    if let Some(class) = tree.get_class_by_qualified_name(&reference.to_string()) {
        return class.def_id;
    }
    resolve_class_reference_from_root(tree, reference)
        .or_else(|| resolve_class_reference_lexically(tree, origin_def_id?, reference))
}

fn resolve_class_reference_from_root(
    tree: &ClassTree,
    reference: &rumoca_ir_ast::ComponentReference,
) -> Option<DefId> {
    let mut current = reference.root_def_id()?;
    if reference.parts.len() == 1 {
        return tree
            .get_class_by_def_id(current)
            .and_then(|class| class.def_id);
    }
    for part in reference.parts.iter().skip(1) {
        current = find_effective_nested_class(tree, current, part.ident.text.as_ref())?;
    }
    Some(current)
}

/// MLS §5.3.2: a composite name written in a modification is resolved by
/// looking its first identifier up in the lexically enclosing scopes,
/// innermost first, and then following the remaining identifiers through the
/// nested classes of whatever that names.
///
/// `redeclare record ThermodynamicState = Common.BaseProps_Tpoly` in
/// `Modelica.Media.Incompressible.TableBased` therefore names
/// `Modelica.Media.Incompressible.Common.BaseProps_Tpoly`. Neither a
/// root-relative lookup of the written name nor the reference's own resolved
/// `DefId` reaches it, so without this walk the redeclaration is silently not
/// recorded and every function whose declared output type is the replaced
/// slot keeps the constraining type.
fn resolve_class_reference_lexically(
    tree: &ClassTree,
    origin_def_id: DefId,
    reference: &rumoca_ir_ast::ComponentReference,
) -> Option<DefId> {
    let first = reference.parts.first()?.ident.text.as_ref();
    let origin_name = tree.def_map.get(&origin_def_id)?;
    let scope_names = std::iter::once(origin_name.as_str())
        .chain(tree.enclosing_class_names_of(origin_name))
        .collect::<Vec<_>>();
    for scope_name in scope_names {
        let Some(scope_def_id) = tree
            .get_class_by_qualified_name(scope_name)
            .and_then(|class| class.def_id)
        else {
            continue;
        };
        let Some(resolved) = follow_nested_class_path(tree, scope_def_id, first, reference) else {
            continue;
        };
        return Some(resolved);
    }
    None
}

fn follow_nested_class_path(
    tree: &ClassTree,
    scope_def_id: DefId,
    first: &str,
    reference: &rumoca_ir_ast::ComponentReference,
) -> Option<DefId> {
    let mut current = find_declared_nested_class(tree, scope_def_id, first)?;
    for part in reference.parts.iter().skip(1) {
        current = find_declared_nested_class(tree, current, part.ident.text.as_ref())?;
    }
    Some(current)
}

/// Nested-class lookup that reads only declarations and inheritance, never
/// redeclarations. The lexical walk that resolves a redeclaration's target
/// name must not itself consult redeclarations: resolving
/// `redeclare record R = Common.X` inside class `C` would look `Common` up in
/// `C`, which would re-enter the very modification being resolved.
fn find_declared_nested_class(
    tree: &ClassTree,
    root_def_id: DefId,
    member_name: &str,
) -> Option<DefId> {
    const MAX_DEPTH: usize = 64;
    let mut pending = vec![(root_def_id, 0usize)];
    let mut visited = HashSet::new();
    while let Some((def_id, depth)) = pending.pop() {
        if depth > MAX_DEPTH || !visited.insert(def_id) {
            continue;
        }
        let Some(class) = tree.get_class_by_def_id(def_id) else {
            continue;
        };
        if let Some(member_def_id) = class
            .classes
            .get(member_name)
            .and_then(|member| member.def_id)
        {
            return Some(member_def_id);
        }
        pending.extend(
            class
                .extends
                .iter()
                .filter_map(|extend| extend.base_def_id)
                .rev()
                .map(|base_def_id| (base_def_id, depth + 1)),
        );
    }
    None
}

fn declaration_slot_related(tree: &ClassTree, left: DefId, right: DefId) -> bool {
    left == right
        || class_identity_reaches(tree, left, right)
        || class_identity_reaches(tree, right, left)
}

fn class_identity_reaches(tree: &ClassTree, root_def_id: DefId, target_def_id: DefId) -> bool {
    const MAX_DEPTH: usize = 64;
    let mut pending = vec![(root_def_id, 0usize)];
    let mut visited = HashSet::new();
    while let Some((def_id, depth)) = pending.pop() {
        if def_id == target_def_id {
            return true;
        }
        if depth > MAX_DEPTH || !visited.insert(def_id) {
            continue;
        }
        let Some(class) = tree.get_class_by_def_id(def_id) else {
            continue;
        };
        if let Some(redeclare_target_def_id) = class.redeclare_target_def_id {
            pending.push((redeclare_target_def_id, depth + 1));
        }
        pending.extend(
            class
                .extends
                .iter()
                .filter_map(|extend| extend.base_def_id)
                .map(|base_def_id| (base_def_id, depth + 1)),
        );
    }
    false
}

fn collect_function_components(
    tree: &ClassTree,
    def_id: DefId,
    cache: &mut HashMap<DefId, IndexMap<String, Component>>,
    visiting: &mut HashSet<DefId>,
) -> IndexMap<String, Component> {
    if let Some(existing) = cache.get(&def_id) {
        return existing.clone();
    }
    if !visiting.insert(def_id) {
        return IndexMap::default();
    }
    let Some(class) = tree.get_class_by_def_id(def_id) else {
        visiting.remove(&def_id);
        return IndexMap::default();
    };

    let mut components = IndexMap::default();
    let base_ids = class
        .extends
        .iter()
        .filter_map(|extend| extend.base_def_id)
        .chain(class.redeclare_target_def_id);
    for base_def_id in base_ids {
        for (name, component) in collect_function_components(tree, base_def_id, cache, visiting) {
            components.insert(name, component);
        }
    }
    for extend in &class.extends {
        for break_name in &extend.break_names {
            components.shift_remove(break_name);
        }
    }
    for (name, component) in &class.components {
        components.insert(name.clone(), component.clone());
    }

    visiting.remove(&def_id);
    cache.insert(def_id, components.clone());
    components
}

#[cfg(test)]
mod identity_tests {
    use super::*;
    use rumoca_ir_ast::{ComponentRefPart, ComponentReference};

    fn same_spelling_call(root: DefId) -> ComponentReference {
        ComponentReference {
            local: false,
            parts: vec![
                ComponentRefPart {
                    ident: rumoca_core::Token {
                        text: "Medium".into(),
                        ..Default::default()
                    },
                    subs: None,
                    def_id: Some(root),
                },
                ComponentRefPart {
                    ident: rumoca_core::Token {
                        text: "f".into(),
                        ..Default::default()
                    },
                    subs: None,
                    def_id: Some(DefId::new(3)),
                },
            ],
            span: rumoca_core::Span::DUMMY,
            qualified_display_name: None,
        }
    }

    #[test]
    fn specialized_aliases_compare_declarations_not_spelling() {
        let (a, b, c, source, target_a, target_b) = (
            DefId::new(10),
            DefId::new(11),
            DefId::new(12),
            DefId::new(20),
            DefId::new(21),
            DefId::new(22),
        );
        let overrides = CallTypeOverrides {
            by_alias_def_id: [
                (a, HashMap::from([(source, target_a)])),
                (b, HashMap::from([(source, target_b)])),
            ]
            .into_iter()
            .collect(),
            unqualified: HashMap::from([(source, DefId::new(99))]),
        };
        assert_eq!(
            overrides.specialized_type(&same_spelling_call(a), source),
            Some(target_a)
        );
        assert_eq!(
            overrides.specialized_type(&same_spelling_call(b), source),
            Some(target_b)
        );
        assert_eq!(
            overrides.specialized_type(&same_spelling_call(c), source),
            None
        );
        assert_eq!(
            overrides.call_substitutions(&same_spelling_call(a)),
            vec![(source, target_a)]
        );
        assert_eq!(
            overrides.call_substitutions(&same_spelling_call(b)),
            vec![(source, target_b)]
        );
    }
}
