//! One entry per record-returning call that several field bindings read.
//!
//! Instantiation projects a record binding such as `R r = f(u)` onto each
//! field as `f(u).x`, `f(u).y`, ..., all pointing at one shared `Arc` of the
//! call. MLS §7.2.3 makes that one call: here the call is qualified and
//! lowered once into `flat::Model::call_results`, and each field binding reads
//! it as `FieldAccess { base: CallResult { id } }`.

use std::hash::{Hash, Hasher};
use std::sync::Arc;

use rumoca_ir_ast as ast;
use rumoca_ir_flat as flat;
use rustc_hash::FxHashMap;

use crate::qualify::{SharedBaseIds, shared_base_key};

/// What decides how one shared base is qualified and lowered: the base
/// itself (held, so its address stays its own) and the scope it is written
/// in. One base under two prefixes (two instances of one component) is two
/// calls.
pub(crate) struct SharedCallKey {
    pub(crate) base: Arc<ast::Expression>,
    pub(crate) prefix: String,
    pub(crate) from_modification: bool,
    pub(crate) source_scope: Option<String>,
    pub(crate) binding_scope: rumoca_core::InstanceId,
    pub(crate) receiver_scope: String,
}

impl SharedCallKey {
    fn identity(
        &self,
    ) -> (
        usize,
        &str,
        bool,
        Option<&str>,
        rumoca_core::InstanceId,
        &str,
    ) {
        (
            shared_base_key(&self.base),
            &self.prefix,
            self.from_modification,
            self.source_scope.as_deref(),
            self.binding_scope,
            &self.receiver_scope,
        )
    }
}

impl PartialEq for SharedCallKey {
    fn eq(&self, other: &Self) -> bool {
        self.identity() == other.identity()
    }
}

impl Eq for SharedCallKey {}

impl Hash for SharedCallKey {
    fn hash<H: Hasher>(&self, state: &mut H) {
        self.identity().hash(state);
    }
}

/// The entries made so far while creating the model's variables.
#[derive(Default)]
pub(crate) struct SharedCalls {
    ids: FxHashMap<SharedCallKey, rumoca_core::CallResultId>,
}

/// Where one variable's binding puts and finds its shared calls.
pub(crate) struct SharedCallSink<'s> {
    pub(crate) calls: &'s mut SharedCalls,
    pub(crate) entries: &'s mut flat::CallResults,
    /// The class occurrence the binding's references are scoped to.
    pub(crate) binding_scope: rumoca_core::InstanceId,
    /// The component path whose overrides apply to calls in the binding.
    pub(crate) receiver_scope: String,
    /// The path of the variable whose binding this is.
    pub(crate) field_path: rumoca_core::ComponentPath,
    /// Entries this binding created, which still need the scope and override
    /// rewrites its own expression gets.
    pub(crate) created: Vec<rumoca_core::CallResultId>,
}

impl SharedCallSink<'_> {
    /// The entry for `key`, lowering its call with `lower` the first time.
    pub(crate) fn entry<E>(
        &mut self,
        key: SharedCallKey,
        record: rumoca_core::VarName,
        lower: impl FnOnce(&ast::Expression) -> Result<rumoca_core::Expression, E>,
    ) -> Result<rumoca_core::CallResultId, E> {
        if let Some(id) = self.calls.ids.get(&key) {
            return Ok(*id);
        }

        let span = key.base.span();
        let call = lower(&key.base)?;
        let id = self.entries.push(flat::CallResult { call, record, span });
        self.created.push(id);
        self.calls.ids.insert(key, id);
        Ok(id)
    }
}

/// The record-call bases of field reads in `expression`: each
/// `FieldAccess` whose base is a function call. A base's own arguments are
/// not searched; they are lowered with the base.
pub(crate) fn call_bases(expression: &ast::Expression) -> Vec<Arc<ast::Expression>> {
    let mut finder = CallBases::default();
    let _ = rumoca_ir_ast::Visitor::visit_expression(&mut finder, expression);
    finder.bases
}

/// How many field reads separate `expression`'s root from `base`, when the
/// whole expression is a chain of field reads ending at that call.
///
/// Instantiate projects a record binding `o = g(u)` onto each field as such a
/// chain (`o.part.x` reads `g(u).part.x`), so the depth says which record
/// component the binding was written for: the field's path without its last
/// `depth` names. A call read inside a larger expression has no depth.
pub(crate) fn projection_depth(
    expression: &ast::Expression,
    base: &Arc<ast::Expression>,
) -> Option<usize> {
    let mut depth = 0;
    let mut current = expression;
    while let ast::Expression::FieldAccess { base: inner, .. } = current {
        depth += 1;
        if Arc::ptr_eq(inner, base) {
            return Some(depth);
        }
        current = inner;
    }
    None
}

/// The shared bases, or `None` when there are none, so such a binding lowers
/// exactly as before.
pub(crate) fn shared(ids: &SharedBaseIds) -> Option<&SharedBaseIds> {
    (!ids.is_empty()).then_some(ids)
}

#[derive(Default)]
struct CallBases {
    bases: Vec<Arc<ast::Expression>>,
}

impl rumoca_ir_ast::Visitor for CallBases {
    fn visit_expression(&mut self, expr: &ast::Expression) -> std::ops::ControlFlow<()> {
        if let ast::Expression::FieldAccess { base, .. } = expr
            && matches!(base.as_ref(), ast::Expression::FunctionCall { .. })
        {
            self.bases.push(Arc::clone(base));
            return std::ops::ControlFlow::Continue(());
        }
        rumoca_ir_ast::visitor::walk_expression_default(self, expr)
    }
}
