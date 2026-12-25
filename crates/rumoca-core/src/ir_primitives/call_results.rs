//! Shared record calls (MLS §7.2.3): the identity of one call several field
//! bindings read, the table a walker follows it through, and the walkers of
//! [`Expression`] that follow each call once.

use std::fmt::{Display, Formatter};

use indexmap::IndexSet;
use serde::{Deserialize, Serialize};

use super::{BuiltinFunction, Expression, Reference, VarName, derivative_state_name};
use crate::Subscript;

/// Identity of one record-returning call that several field bindings share.
///
/// MLS §7.2.3: a record binding `p = f(a)` is one evaluation of `f`, and each
/// field of `p` reads its own field of that one result. The owning model keeps
/// the call once under this id, and every field binding reads it through
/// [`Expression::CallResult`], so the call is neither copied nor run per field.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, PartialOrd, Ord, Serialize, Deserialize)]
pub struct CallResultId(pub u32);

impl CallResultId {
    pub fn index(self) -> usize {
        self.0 as usize
    }
}

impl Display for CallResultId {
    fn fmt(&self, f: &mut Formatter<'_>) -> std::fmt::Result {
        write!(f, "CallResultId({})", self.0)
    }
}

/// Where an expression's shared calls live (MLS §7.2.3).
///
/// A walker that reaches [`Expression::CallResult`] asks this table for the
/// call. Model stages pass their model's table; code whose expressions come
/// from no model binding (function bodies, source-level expressions) passes
/// [`WithoutCallResults`], so the choice is written at every call site.
pub trait CallResultTable {
    /// The shared call stored under `id`, if this table holds it.
    fn call_result(&self, id: CallResultId) -> Option<&Expression>;
}

/// The table for expressions that cannot contain a shared call result.
pub struct WithoutCallResults;

impl CallResultTable for WithoutCallResults {
    fn call_result(&self, _id: CallResultId) -> Option<&Expression> {
        None
    }
}

/// Follows each shared call once per walk: a visitor holds one and, in its
/// `visit_call_result`, walks the call [`CallResultWalk::first_visit`] returns.
pub struct CallResultWalk<'t> {
    table: &'t dyn CallResultTable,
    seen: std::collections::BTreeSet<CallResultId>,
}

impl<'t> CallResultWalk<'t> {
    pub fn new(table: &'t dyn CallResultTable) -> Self {
        Self {
            table,
            seen: std::collections::BTreeSet::new(),
        }
    }

    /// The call to walk for `id`, the first time it is reached.
    pub fn first_visit(&mut self, id: CallResultId) -> Option<&'t Expression> {
        if !self.seen.insert(id) {
            return None;
        }
        self.table.call_result(id)
    }
}

/// One shared visitor for every predicate type, so callers do not each compile
/// a copy of the traversal methods.
pub(super) struct ContainsExpressionChecker<'a, 't> {
    pub(super) found: bool,
    pub(super) predicate: &'a mut dyn FnMut(&Expression) -> bool,
    pub(super) calls: CallResultWalk<'t>,
}

impl crate::ExpressionVisitor for ContainsExpressionChecker<'_, '_> {
    fn visit_expression(&mut self, expr: &Expression) {
        if self.found {
            return;
        }
        if (self.predicate)(expr) {
            self.found = true;
            return;
        }
        self.walk_expression(expr);
    }

    fn visit_call_result(&mut self, id: CallResultId) {
        if let Some(call) = self.calls.first_visit(id) {
            self.visit_expression(call);
        }
    }
}

pub(super) struct StateVariableCollector<'a, 't> {
    pub(super) states: &'a mut IndexSet<VarName>,
    pub(super) calls: CallResultWalk<'t>,
}

impl crate::ExpressionVisitor for StateVariableCollector<'_, '_> {
    fn visit_builtin_call(&mut self, function: &BuiltinFunction, args: &[Expression]) {
        if *function == BuiltinFunction::Der {
            if let Some(Expression::VarRef { name, .. }) = args.first() {
                self.states.insert(derivative_state_name(name.var_name()));
            }
            return;
        }
        self.walk_builtin_call(function, args);
    }

    fn visit_call_result(&mut self, id: CallResultId) {
        if let Some(call) = self.calls.first_visit(id) {
            self.visit_expression(call);
        }
    }
}

pub(super) struct VarRefCollector<'a, 't> {
    pub(super) vars: &'a mut IndexSet<VarName>,
    pub(super) calls: CallResultWalk<'t>,
}

impl crate::ExpressionVisitor for VarRefCollector<'_, '_> {
    fn visit_var_ref(&mut self, name: &Reference, subscripts: &[Subscript]) {
        self.vars.insert(name.var_name().clone());
        self.walk_var_ref(name, subscripts);
    }

    fn visit_call_result(&mut self, id: CallResultId) {
        if let Some(call) = self.calls.first_visit(id) {
            self.visit_expression(call);
        }
    }
}
