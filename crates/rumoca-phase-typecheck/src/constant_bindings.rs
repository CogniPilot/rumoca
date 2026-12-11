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

/// A constant read through a class path: the class the path starts at and
/// the declaration it resolves to.
#[derive(Clone, Copy, Eq, Hash, PartialEq)]
pub(crate) struct ConstantRead {
    root: DefId,
    target: DefId,
}

impl TypeChecker {
    /// Remember a reference read by a checked expression; the drain keeps
    /// the ones whose path starts at a class and names a component of one.
    pub(crate) fn queue_constant_binding(&mut self, reference: &rumoca_ir_ast::ComponentReference) {
        let (Some(pending), Some(root), Some(target)) = (
            self.reachable_constant_bindings.as_mut(),
            reference.root_def_id(),
            reference.target_def_id(),
        ) else {
            return;
        };
        if root != target {
            pending.push(ConstantRead { root, target });
        }
    }

    /// Check the binding of every class constant reached from the model, and
    /// from those bindings in turn, once each.
    pub(crate) fn check_reachable_constant_bindings(
        &mut self,
        tree: &ClassTree,
        types: &TypeTable,
    ) {
        let declarations = std::mem::take(&mut self.current_declaration_semantics);
        let instances = std::mem::take(&mut self.current_instance_semantics);
        let scope = self.current_instance_scope.take();
        let class_instance = self.current_class_instance_id.take();
        let domain = std::mem::take(&mut self.current_instance_domain_shape);
        let iterators = std::mem::take(&mut self.current_iterators);
        let overrides = std::mem::take(&mut self.current_call_type_overrides);
        let mut checked = HashSet::new();
        while let Some(read) = self.reachable_constant_bindings.as_mut().and_then(Vec::pop) {
            if checked.insert(read) {
                self.check_class_constant_read(tree, read, types);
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
        read: ConstantRead,
        types: &TypeTable,
    ) {
        // The path must start at a class: a reference rooted at a component
        // is an instance read, which the instance walk already checks.
        if tree.get_class_by_def_id(read.root).is_none() {
            return;
        }
        let Some((owner_name, member)) = tree
            .def_map
            .get(&read.target)
            .and_then(|name| name.rsplit_once('.'))
        else {
            return;
        };
        let Some(owner) = tree.get_class_by_qualified_name(owner_name) else {
            return;
        };
        let Some(component) = owner.components.get(member) else {
            return;
        };
        if !matches!(component.variability, rumoca_core::Variability::Constant(_)) {
            return;
        }
        let expected = self.resolve_type_name(
            &component.type_name.to_string(),
            component.type_def_id,
            types,
        );
        if let Some(binding) = &component.binding {
            self.install_class_scope(tree, owner, owner_name, types);
            self.check_binding_expression(expected, binding, &component.location, types);
        }
        self.check_extends_modifications_of(tree, read.root, member, expected, types);
    }

    /// `extends P(c = v)` along the class the path starts at replaces `c`'s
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
