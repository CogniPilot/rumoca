//! The memo that lets one emitted call serve every later use of it.
//!
//! A materialized call is remembered by the guard facts that held where it was
//! emitted, and a later use may take its result temporaries only where all of
//! those facts hold again. That domination rule is the whole admission proof
//! for sharing a call across statement groups, so it lives here with the group
//! boundary operations that carry the memo across one, and with the record of
//! which schedule node wrote each entry.

use super::*;

#[derive(Clone, PartialEq, Eq, Hash)]
pub(super) struct MaterializedFunctionCallKey {
    pub(super) call_path: Vec<MaterializedCallKey>,
    pub(super) activation_path: Vec<ConditionalActivationKey>,
    pub(super) owner: u32,
    pub(super) function: u32,
    pub(super) arguments: Vec<u32>,
}

impl MaterializedFunctionCallKey {
    /// Whether this already-emitted call dominates a use in `current`.
    ///
    /// The construction-issued owner distinguishes source invocations. Within
    /// that owner, every guard fact required by the earlier emission must also
    /// hold at the later use. The projection kind is deliberately absent from
    /// a guard fact: one checked DAE conditional can reach GALEC through the
    /// function-correlation and scalar-expression views, but its ordered
    /// condition identities and selected branch remain the same proof.
    pub(super) fn dominates(&self, current: &Self) -> bool {
        self.owner == current.owner
            && self.function == current.function
            && self.arguments == current.arguments
            && self.call_path == current.call_path
            && self.activation_path.iter().all(|required| {
                current.activation_path.iter().any(|active| {
                    required.operands == active.operands && required.branch == active.branch
                })
            })
    }
}

pub(super) type SharedMaterializedFunctionCalls =
    HashMap<MaterializedFunctionCallKey, Vec<gast::Name>>;

impl<'a, 'dae> ExpressionLowerer<'a, 'dae> {
    /// Open one schedulable state-assignment group, naming the shared-call
    /// temporaries it may restore.
    ///
    /// A group's guard lowers before its first statement boundary, so the memo
    /// has to be installed here rather than only at that boundary: otherwise a
    /// guard reads whatever the previous group left behind, which for an
    /// activation-keyed memo is temporaries written under a different guard.
    pub(super) fn begin_shared_call_group(&mut self, shared: &SharedMaterializedFunctionCalls) {
        self.finish_statement_group();
        self.materialized_function_calls.clone_from(shared);
    }

    /// Finish one schedulable state-assignment group while retaining only
    /// call temporaries initialized by a dominating shared-call node.
    pub(super) fn take_prefix_statements_with_shared_calls(
        &mut self,
        shared: &SharedMaterializedFunctionCalls,
    ) -> Vec<gast::Spanned<gast::Statement>> {
        self.finish_statement_group();
        self.materialized_function_calls.clone_from(shared);
        self.drain_prefix_statements()
    }

    pub(super) fn shared_materialized_function_calls(&self) -> SharedMaterializedFunctionCalls {
        self.materialized_function_calls.clone()
    }

    /// The memo entries lowering added over `before`, with their temporaries.
    ///
    /// The entries a node writes are the difference between the memo it
    /// inherited and the memo it leaves, so this needs no bookkeeping inside
    /// the materialization itself and cannot miss an entry a nested argument
    /// lowering produced.
    pub(super) fn shared_call_entries_added(
        &self,
        before: &SharedMaterializedFunctionCalls,
    ) -> Vec<(MaterializedFunctionCallKey, Vec<gast::Name>)> {
        self.materialized_function_calls
            .iter()
            .filter(|(key, _)| !before.contains_key(*key))
            .map(|(key, names)| (key.clone(), names.clone()))
            .collect()
    }

    /// Attribute to `node` every shared-call memo entry it added over `before`.
    pub(super) fn register_shared_call_node(
        &mut self,
        before: &SharedMaterializedFunctionCalls,
        node: u32,
    ) {
        for (key, _) in self.shared_call_entries_added(before) {
            self.scheduled_shared_calls.insert(key, node);
        }
    }

    /// Attribute one re-published entry to the node whose temporaries it names.
    ///
    /// A node's entry may be offered again under a guard fact the node itself
    /// did not carry, so the alias has to be attributed explicitly: a consumer
    /// that takes it still has to be ordered after the node that wrote the
    /// temporaries, and `scheduled_shared_calls` is what carries that edge.
    pub(super) fn register_shared_call_alias(
        &mut self,
        key: MaterializedFunctionCallKey,
        node: u32,
    ) {
        self.scheduled_shared_calls.insert(key, node);
    }

    /// Take the scheduled shared calls the group just lowered has consumed.
    pub(super) fn take_consumed_scheduled_calls(&mut self) -> HashSet<u32> {
        std::mem::take(&mut self.consumed_scheduled_calls)
    }
}

/// Separate consumers prove the same activation but definite assignment
/// also needs a definition on the inactive path. Initialize only fresh memo
/// results, in declaration order, without evaluating any inactive argument.
pub(super) fn inactive_results(
    lowerer: &ExpressionLowerer<'_, '_>,
    first_local: usize,
) -> Option<Vec<gast::Spanned<gast::Statement>>> {
    let results = lowerer
        .materialized_function_calls
        .values()
        .flatten()
        .map(gast::Name::lexeme)
        .collect::<HashSet<_>>();
    lowerer.temporary_locals[first_local..]
        .iter()
        .filter(|local| results.contains(local.name.lexeme()))
        .map(inactive_result)
        .collect()
}

/// Define a fresh result slot on the path where it has no consumers. Keep
/// the initialization bounded in source size even for large tensor results.
fn inactive_result(local: &gast::VariableDeclaration) -> Option<gast::Spanned<gast::Statement>> {
    let gast::TypeRef::Primitive(scalar) = local.ty else {
        return None;
    };
    let value = match scalar {
        gast::ScalarType::Boolean => gast::Expression::Bool(false),
        gast::ScalarType::Integer => gast::Expression::Integer(0),
        gast::ScalarType::Real => gast::Expression::Real(0.0),
    };
    let span = local.span;
    let mut part = gast::RefPart::plain(local.name.clone());
    part.span = span;
    let mut axes = Vec::new();
    for (axis, dimension) in local.dimensions.iter().enumerate() {
        let gast::Dimension::Expr(gast::Expression::Integer(extent)) = dimension else {
            return None;
        };
        let index = gast::Name::ident(format!("rumoca_inactive_axis_{axis}"));
        part.subscripts
            .push(gast::Expression::Ref(gast::Reference::local(index.clone())));
        axes.push((index, *extent));
    }
    let target = gast::Reference::Local(part);
    let mut body = gast::Spanned::new(gast::Statement::Assignment { target, value }, span);
    for (index, extent) in axes.into_iter().rev() {
        let loop_ = gast::ForLoop::new(
            Some(index),
            gast::Expression::Integer(1),
            None,
            gast::Expression::Integer(extent),
            vec![body],
        );
        body = gast::Spanned::new(gast::Statement::for_loop(loop_), span);
    }
    Some(body)
}
