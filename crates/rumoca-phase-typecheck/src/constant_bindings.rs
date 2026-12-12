//! Bindings of the class constants a checked model reads (MLS 4.4.4).
//!
//! A constant read through a class path (`L.b`, `M.c`, `Medium.c`) is not an
//! instance component, so the instance walk never visits its binding. When a
//! checked expression reads one, its binding is checked here in the scope of
//! the class that declares it, and so is every `extends P(c = ...)`
//! modification of it along the class the path names. A binding the
//! declared type does not admit (`constant Boolean b = +t`) is refused at
//! the binding instead of being folded into a value.

use super::*;

/// A constant read through a class path: the class that names it (`None` for
/// an unqualified read, which reaches only an enclosing package's constant
/// here) and the declaration it resolves to.
#[derive(Clone, Copy, Eq, Hash, PartialEq)]
pub(crate) struct ConstantRead {
    class: Option<DefId>,
    target: DefId,
}

impl TypeChecker {
    /// Remember each segment of a reference read by a checked expression,
    /// with the segment before it: the drain keeps the ones that name a
    /// constant of a class (`L.r` in `L.r.a`).
    pub(crate) fn queue_constant_binding(&mut self, reference: &rumoca_ir_ast::ComponentReference) {
        let Some(pending) = self.reachable_constant_bindings.as_mut() else {
            return;
        };
        let mut class = None;
        for part in &reference.parts {
            let Some(target) = part.def_id else {
                return;
            };
            pending.push(ConstantRead { class, target });
            class = Some(target);
        }
    }

    /// Check the binding of every class constant reached from the model, and
    /// from those bindings in turn, once each.
    pub(crate) fn check_reachable_constant_bindings(
        &mut self,
        tree: &ClassTree,
        types: &TypeTable,
        checked: &mut HashSet<ConstantRead>,
    ) {
        let declarations = std::mem::take(&mut self.current_declaration_semantics);
        let instances = std::mem::take(&mut self.current_instance_semantics);
        let scope = self.current_instance_scope.take();
        let class_instance = self.current_class_instance_id.take();
        let domain = std::mem::take(&mut self.current_instance_domain_shape);
        let iterators = std::mem::take(&mut self.current_iterators);
        let overrides = std::mem::take(&mut self.current_call_type_overrides);
        let mut owners = None;
        while let Some(read) = self.reachable_constant_bindings.as_mut().and_then(Vec::pop) {
            if checked.insert(read) {
                let owners = owners.get_or_insert_with(|| component_owners(tree));
                self.check_class_constant_read(tree, owners, read, types);
            }
        }
        self.current_declaration_semantics = declarations;
        self.current_instance_semantics = instances;
        self.current_instance_scope = scope;
        self.current_class_instance_id = class_instance;
        self.current_instance_domain_shape = domain;
        self.current_iterators = iterators;
        self.current_call_type_overrides = overrides;
    }

    fn check_class_constant_read(
        &mut self,
        tree: &ClassTree,
        owners: &ComponentOwners<'_>,
        read: ConstantRead,
        types: &TypeTable,
    ) {
        let Some(&(owner, member, component)) = owners.get(&read.target) else {
            return;
        };
        let Some(owner_name) = owner.def_id.and_then(|id| tree.def_map.get(&id)) else {
            return;
        };
        // A segment named through a component (`sub.x`) is an instance read,
        // which the instance walk checks; so is an unqualified read of the
        // model's own component. An unqualified read here reaches only an
        // enclosing package's constant.
        let named_through_class = match read.class {
            Some(class) => tree.get_class_by_def_id(class).is_some(),
            None => owner.class_type == rumoca_core::ClassType::Package,
        };
        if !named_through_class {
            return;
        }
        if !matches!(component.variability, rumoca_core::Variability::Constant(_)) {
            return;
        }
        let expected = self.resolve_type_name(
            &component.type_name.to_string(),
            component.type_def_id,
            types,
        );
        if let Some(owner_id) = owner.def_id {
            self.extend_member_types_with_closure_of(tree, owner_id, types);
        }
        if let Some(binding) = &component.binding {
            self.install_class_scope(tree, owner, owner_name, types);
            self.check_binding_expression(expected, binding, &component.location, types);
        }
        if let Some(class) = read.class {
            self.check_extends_modifications_of(tree, class, member, expected, types);
        }
    }

    /// The member-type table is built from the model's roots, but a class constant's
    /// binding is read in its owner's scope, whose record types no component of the
    /// model may have (MoistAir's `steam.MM`). Extend the table with the owner
    /// class's type closure, the one the instance roots use, before checking it.
    fn extend_member_types_with_closure_of(
        &mut self,
        tree: &ClassTree,
        owner: DefId,
        types: &TypeTable,
    ) {
        let mut roots = HashSet::from([owner]);
        self.expand_component_type_root_closure(tree, types, &mut roots);
        roots.retain(|id| !self.component_modifier_member_types.contains_key(id));
        if roots.is_empty() {
            return;
        }
        match crate::modifier_targets::build_component_modifier_member_types_for_def_ids(
            tree,
            types,
            &self.type_ids_by_def_id,
            &self.source_map,
            roots,
        ) {
            Ok(member_types) => self.component_modifier_member_types.extend(member_types),
            Err(error) => self.emit_typecheck_error(*error),
        }
    }

    /// `extends P(c = v)` along the class the path names replaces `c`'s
    /// binding with `v`, written in the extending class's scope.
    fn check_extends_modifications_of(
        &mut self,
        tree: &ClassTree,
        class: DefId,
        member: &str,
        expected: TypeId,
        types: &TypeTable,
    ) {
        let mut pending = vec![class];
        let mut visited = HashSet::new();
        let mut modifications = Vec::new();
        while let Some(id) = pending.pop() {
            if !visited.insert(id) {
                continue;
            }
            let Some(class) = tree.get_class_by_def_id(id) else {
                continue;
            };
            for extend in &class.extends {
                pending.extend(extend.base_def_id);
                modifications.extend(modifications_of(extend, member).map(|found| (id, found)));
            }
        }
        for (id, (value, location)) in modifications {
            let (Some(class), Some(name)) = (tree.get_class_by_def_id(id), tree.def_map.get(&id))
            else {
                continue;
            };
            self.install_class_scope(tree, class, name, types);
            self.check_binding_expression(expected, value, location, types);
        }
    }

    /// The declarations visible in `class` and the classes enclosing it.
    fn install_class_scope(
        &mut self,
        tree: &ClassTree,
        class: &ClassDef,
        name: &str,
        types: &TypeTable,
    ) {
        self.current_declaration_semantics.clear();
        self.install_function_scope_hierarchy(tree, class, types);
        for enclosing in tree.enclosing_class_names_of(name) {
            if let Some(enclosing) = tree.get_class_by_qualified_name(enclosing) {
                self.install_function_scope_hierarchy(tree, enclosing, types);
            }
        }
    }
}

/// The values `extend` assigns to `member` (`extends P(member = value)`),
/// each with its source location.
fn modifications_of<'a>(
    extend: &'a rumoca_ir_ast::Extend,
    member: &'a str,
) -> impl Iterator<Item = (&'a Expression, &'a rumoca_core::Location)> + 'a {
    extend.modifications.iter().filter_map(move |modification| {
        let Expression::Modification { target, value, .. } = &modification.expr else {
            return None;
        };
        let [part] = target.parts.as_slice() else {
            return None;
        };
        if part.ident.text.as_ref() != member {
            return None;
        }
        Some((value.as_ref(), value.get_location()?))
    })
}

/// Each component's declaring class, its name there and the declaration,
/// keyed by the component's `DefId`.
type ComponentOwners<'a> = HashMap<DefId, (&'a ClassDef, &'a str, &'a Component)>;

/// Find every component's declaring class by walking the class tree, so a
/// constant's owner comes from the tree's structure, not from its name.
fn component_owners(tree: &ClassTree) -> ComponentOwners<'_> {
    let mut owners = HashMap::new();
    let mut pending: Vec<&ClassDef> = tree.definitions.classes.values().collect();
    while let Some(class) = pending.pop() {
        for (name, component) in &class.components {
            if let Some(id) = component.def_id {
                owners.insert(id, (class, name.as_str(), component));
            }
        }
        pending.extend(class.classes.values());
    }
    owners
}
