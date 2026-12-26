//! Parameters a slice subscript's bounds read are structural.
//!
//! A slice `x[a:b]` (MLS §10.5) has an extent the checked model fixes at
//! translation: its result is declared and checked with that size, so the
//! parameters its bounds read are settled there too. If such a parameter
//! stayed tunable, a host could retune it and the slice would keep its
//! translation-time extent while reading from a shifted start, which is a
//! silently different result, not the retuned model. So each one is
//! evaluable (not tunable), together with every parameter its binding reads.
//!
//! The rule is deliberately conservative: a parameter that only shifts a
//! slice without changing its extent (`x[k:k+3]`) is made structural too. That
//! is safe, since a host cannot retune it at all, rather than retuning it into
//! a result the model does not describe. A single-index subscript `x[n]` is
//! not a slice, so a tunable `n` keeps its run-time selection.

use super::*;
use rumoca_core::{ExpressionVisitor, Reference, Subscript};

/// The parameters slice bounds read, closed over the parameters their
/// bindings read. A chain that reaches a parameter without a binding is left
/// out whole: translation could not have settled that slice from it.
pub(super) fn slice_bound_parameters(flat: &flat::Model) -> HashSet<VarName> {
    let mut scan = SliceBounds {
        calls: flat,
        depth: 0,
        reads: HashSet::new(),
    };
    for expression in all_model_expressions(flat) {
        scan.visit_expression(expression);
    }
    for algorithm in flat.algorithms.iter().chain(&flat.initial_algorithms) {
        for expression in function_shapes::statement_expression_roots(&algorithm.statements) {
            scan.visit_expression(expression);
        }
    }
    let mut structural = HashSet::new();
    for name in scan.reads {
        if let Some(closure) = binding_closure(flat, &name) {
            structural.extend(closure);
        }
    }
    structural
}

/// `name` and every parameter its binding reads, transitively, when each one
/// is a parameter with a binding; `None` when the name is not a parameter or
/// some parameter in the chain has no binding.
fn binding_closure(flat: &flat::Model, name: &VarName) -> Option<HashSet<VarName>> {
    let mut closure = HashSet::new();
    let mut pending = vec![name.clone()];
    while let Some(next) = pending.pop() {
        let Some(variable) = flat.variables.get(&next) else {
            continue;
        };
        match variable.variability {
            Variability::Constant(_) => continue,
            Variability::Parameter(_) => {}
            _ => return None,
        }
        if !closure.insert(next) {
            continue;
        }
        let mut reads = BindingReads {
            calls: flat,
            names: Vec::new(),
        };
        reads.visit_expression(variable.binding.as_ref()?);
        pending.extend(reads.names);
    }
    Some(closure)
}

/// Variables read inside the range bound of a slice subscript.
struct SliceBounds<'flat> {
    calls: &'flat flat::Model,
    depth: usize,
    reads: HashSet<VarName>,
}

impl ExpressionVisitor for SliceBounds<'_> {
    /// Each call is scanned once as an owner; a read inside a slice bound
    /// also reads everything its call reads.
    fn visit_call_result(&mut self, id: rumoca_core::CallResultId) {
        if self.depth > 0
            && let Some(call) = rumoca_core::CallResultTable::call_result(self.calls, id)
        {
            self.visit_expression(call);
        }
    }
    fn visit_subscript(&mut self, subscript: &Subscript) {
        match subscript {
            Subscript::Expr { expr, .. } if matches!(**expr, Expression::Range { .. }) => {
                self.depth += 1;
                self.visit_expression(expr);
                self.depth -= 1;
            }
            _ => self.walk_subscript(subscript),
        }
    }

    fn visit_var_ref(&mut self, name: &Reference, subscripts: &[Subscript]) {
        if self.depth > 0 {
            self.reads.insert(name.var_name().clone());
        }
        self.walk_var_ref(name, subscripts);
    }
}

/// Variables a binding reads, a shared call's reads included.
struct BindingReads<'flat> {
    calls: &'flat flat::Model,
    names: Vec<VarName>,
}

impl ExpressionVisitor for BindingReads<'_> {
    fn visit_call_result(&mut self, id: rumoca_core::CallResultId) {
        if let Some(call) = rumoca_core::CallResultTable::call_result(self.calls, id) {
            self.visit_expression(call);
        }
    }

    fn visit_var_ref(&mut self, name: &Reference, subscripts: &[Subscript]) {
        self.names.push(name.var_name().clone());
        self.walk_var_ref(name, subscripts);
    }
}
