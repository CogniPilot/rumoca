//! Check each projection against its resolved declaration (MLS §4.4 and §7.1.2).
use super::*;
use ast::ComponentReferenceContext as Context;

#[derive(Default)]
pub(super) struct Visibility {
    pub(super) non_constant: HashSet<DefId>,
    protected: HashSet<DefId>,
    receiver_types: HashMap<DefId, DefId>,
    inherited: HashMap<DefId, HashSet<DefId>>,
    reported: HashSet<Span>,
}

impl Visibility {
    pub(super) fn new(tree: &ast::ClassTree) -> Self {
        let mut index = Self::default();
        let mut derived = HashMap::new();
        for class in tree.definitions.classes.values() {
            index.index_class(tree, class, &mut derived);
        }
        index.propagate(&derived);
        index
    }

    fn index_class(
        &mut self,
        tree: &ast::ClassTree,
        class: &ClassDef,
        derived: &mut HashMap<DefId, Vec<DefId>>,
    ) {
        let Some(owner) = class.def_id else { return };
        if class.is_protected {
            self.protected.insert(owner);
        }
        for comp in class.components.values() {
            let Some(id) = comp.def_id else { continue };
            if !matches!(comp.variability, Variability::Constant(_)) {
                self.non_constant.insert(id);
            }
            if comp.is_protected {
                self.protected.insert(id);
            }
            if let Some(ty) = comp.type_def_id {
                self.receiver_types.insert(id, ty);
            }
        }
        for ext in &class.extends {
            let Some(base) = ext.base_def_id else {
                continue;
            };
            derived.entry(base).or_default().push(owner);
            if ext.is_protected
                && let Some(scope) = tree.get_class_by_def_id(base).and_then(|b| b.scope_id)
            {
                self.inherited
                    .entry(owner)
                    .or_default()
                    .extend(enclosing_references::index_class_members(tree, scope));
            }
        }
        for nested in class.classes.values() {
            self.index_class(tree, nested, derived);
        }
    }

    // A protected extends hides a member only on that inheritance path. The
    // declaration itself can still be public to a different receiver.
    fn propagate(&mut self, derived: &HashMap<DefId, Vec<DefId>>) {
        let mut pending: Vec<_> = self.inherited.keys().copied().collect();
        while let Some(current) = pending.pop() {
            let Some(children) = derived.get(&current) else {
                continue;
            };
            let members = self.inherited[&current].clone();
            for child in children {
                let destination = self.inherited.entry(*child).or_default();
                let before = destination.len();
                destination.extend(&members);
                pending.extend((destination.len() != before).then_some(*child));
            }
        }
    }

    fn hidden(&self, receiver: Option<DefId>, member: DefId) -> bool {
        // An enum literal carries the identity of its type. Selecting a
        // literal within scope is legal even when the type is protected.
        if receiver == Some(member) {
            return false;
        }
        if self.protected.contains(&member) {
            return true;
        }
        let Some(receiver) = receiver else {
            return false;
        };
        let class = self.receiver_types.get(&receiver).unwrap_or(&receiver);
        self.inherited
            .get(class)
            .is_some_and(|ids| ids.contains(&member))
    }

    pub(super) fn check_path(
        &mut self,
        path: &ComponentReference,
        context: Context,
    ) -> Option<Diagnostic> {
        let (i, parts) = path.parts.windows(2).enumerate().find(|(_, pair)| {
            pair[1]
                .def_id
                .is_some_and(|id| self.hidden(pair[0].def_id, id))
        })?;
        let token = &parts[1].ident;
        if !self.reported.insert(token.location.span()) {
            return None;
        }
        let connector = matches!(
            context,
            Context::EquationConnectLhs | Context::EquationConnectRhs
        ) && i + 2 == path.parts.len();
        let (code, message) = if connector {
            (
                ER113_CONNECT_PROTECTED_CONNECTOR,
                format!(
                    "cannot connect to protected connector '{path}' from outside its class (MLS §9.2)"
                ),
            )
        } else {
            (
                ER025_PROTECTED_DOT_ACCESS,
                format!(
                    "cannot access protected member '{}' in '{path}' (MLS §4.4)",
                    token.text
                ),
            )
        };
        Some(semantic_error(
            code,
            message,
            label_from_token(
                token,
                "visibility/protected",
                format!("protected member '{}'", token.text),
            ),
        ))
    }

    pub(super) fn check_field(&mut self, expr: &Expression) -> Option<Diagnostic> {
        let Expression::FieldAccess {
            base,
            field,
            field_def_id: Some(id),
            span,
        } = expr
        else {
            return None;
        };
        if !self.hidden(crate::contents::base_declaration_identity(base), *id)
            || !self.reported.insert(*span)
        {
            return None;
        }
        Some(semantic_error(
            ER025_PROTECTED_DOT_ACCESS,
            format!("cannot access protected member '{field}' (MLS §4.4)"),
            PrimaryLabel::new(*span).with_message(format!("protected member '{field}'")),
        ))
    }
}
