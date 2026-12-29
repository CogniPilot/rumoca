//! Scope-identity checks that require the fully resolved class tree.

use super::*;
use rumoca_core::ScopeId;
use rumoca_ir_ast::{InheritedMember, walk_class_def_default, walk_component_reference_default};
use std::collections::{HashMap, HashSet};
use std::ops::ControlFlow;

const ER130_NON_CONSTANT_ENCLOSING_REFERENCE: &str = "ER130";

pub(super) fn run_enclosing_reference_checks(tree: &ast::ClassTree) -> Vec<Diagnostic> {
    let mut visitor = EnclosingReferenceVisitor {
        tree,
        visibility: visibility::Visibility::new(tree),
        enclosing_members: HashMap::new(),
        current_scope: None,
        current_class_is_short: false,
        diagnostics: Vec::new(),
    };
    let _ = visitor.visit_stored_definition(&tree.definitions);
    visitor.diagnostics
}

struct EnclosingReferenceVisitor<'a> {
    tree: &'a ast::ClassTree,
    visibility: visibility::Visibility,
    enclosing_members: HashMap<ScopeId, HashSet<DefId>>,
    current_scope: Option<ScopeId>,
    current_class_is_short: bool,
    diagnostics: Vec<Diagnostic>,
}

impl EnclosingReferenceVisitor<'_> {
    fn is_declared_in_enclosing_class(&mut self, current_scope: ScopeId, target: DefId) -> bool {
        // A nested class and its enclosing class can inherit the same
        // declaration. The nearest scope owns this use of the shared DefId.
        let mut search = Some(current_scope);
        while let Some(scope) = search {
            let members = self
                .enclosing_members
                .entry(scope)
                .or_insert_with(|| index_class_members(self.tree, scope));
            if members.contains(&target) {
                return scope != current_scope;
            }
            search = self.tree.scope_tree.parent(scope);
        }
        false
    }
}

pub(super) fn index_class_members(tree: &ast::ClassTree, scope: ScopeId) -> HashSet<DefId> {
    if !tree.scope_to_class.contains_key(&scope) {
        return HashSet::new();
    }
    let Some(scope) = tree.scope_tree.get(scope) else {
        return HashSet::new();
    };
    scope
        .members
        .values()
        .copied()
        .chain(
            scope
                .inherited_members
                .values()
                .filter_map(|member| match member {
                    InheritedMember::Unique(def_id) => Some(*def_id),
                    InheritedMember::Ambiguous => None,
                }),
        )
        .collect()
}

impl Visitor for EnclosingReferenceVisitor<'_> {
    fn visit_class_def(&mut self, class: &ClassDef) -> ControlFlow<()> {
        let previous_scope = self.current_scope.replace(
            class
                .scope_id
                .expect("resolved class definitions must carry a ScopeId"),
        );
        let previous_short = std::mem::replace(
            &mut self.current_class_is_short,
            class.reads_modifiers_in_enclosing_class(),
        );
        let result = walk_class_def_default(self, class);
        self.current_class_is_short = previous_short;
        self.current_scope = previous_scope;
        result
    }

    fn visit_expression_ctx(
        &mut self,
        expression: &Expression,
        context: rumoca_ir_ast::ExpressionContext,
    ) -> ControlFlow<()> {
        if context == rumoca_ir_ast::ExpressionContext::ExtendModification
            && self.current_class_is_short
        {
            // A short-class modification is written and evaluated in the
            // enclosing instance scope. For example, in
            // `function f = Base(g0 = g)`, `g` is a component beside `f`,
            // not an illegal capture from inside `f`.
            let previous_scope = self.current_scope;
            self.current_scope =
                previous_scope.and_then(|scope| self.tree.scope_tree.parent(scope));
            let result = self.visit_expression(expression);
            self.current_scope = previous_scope;
            return result;
        }
        self.visit_expression(expression)
    }

    fn enter_expression(&mut self, expr: &Expression) -> ControlFlow<()> {
        if let Some(diag) = self.visibility.check_field(expr) {
            self.diagnostics.push(diag);
        }
        ControlFlow::Continue(())
    }

    fn visit_component_reference_ctx(
        &mut self,
        reference: &ComponentReference,
        context: ast::ComponentReferenceContext,
    ) -> ControlFlow<()> {
        if let Some(diag) = self.visibility.check_path(reference, context) {
            self.diagnostics.push(diag);
        }
        self.visit_component_reference(reference)
    }

    fn visit_component_reference(&mut self, reference: &ComponentReference) -> ControlFlow<()> {
        let Some(target) = reference.root_def_id() else {
            return walk_component_reference_default(self, reference);
        };
        if !self.visibility.non_constant.contains(&target) {
            return walk_component_reference_default(self, reference);
        }
        let Some(current_scope) = self.current_scope else {
            return walk_component_reference_default(self, reference);
        };
        let Some(first_part) = reference.parts.first() else {
            return walk_component_reference_default(self, reference);
        };
        if self.is_declared_in_enclosing_class(current_scope, target) {
            self.diagnostics.push(semantic_error(
                ER130_NON_CONSTANT_ENCLOSING_REFERENCE,
                format!(
                    "reference to non-constant variable '{}' from a lexically nested class is not allowed (MLS §5.3.1)",
                    first_part.ident.text
                ),
                label_from_token(
                    &first_part.ident,
                    "enclosing_references/non_constant",
                    "variables referenced through an enclosing class must be constant",
                ),
            ));
        }
        walk_component_reference_default(self, reference)
    }
}
