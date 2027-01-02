//! MLS §8.3.4 parameter if-equation branch selection.
//!
//! An if-equation whose branch conditions are parameter expressions is
//! resolved at translation time: only the equations of the selected branch
//! become part of the flat model, and the branches that are not selected are
//! removed before any later rule (array bounds of MLS §10.5.1, equation type
//! compatibility of MLS §6.7) can apply to them. This is what lets
//! `Modelica.Fluid.Pipes.BaseClasses.PartialTwoPortFlow` write `lengths[2]`
//! in a branch that only exists when `n >= 2`.
//!
//! The late typecheck pass therefore asks this module which branch a
//! parameter if-equation selects, and walks only that branch. When the
//! conditions are not evaluable in the current instance the answer is `None`
//! and every branch is walked, which is the behaviour MLS §8.3.4 requires for
//! conditions that vary at simulation time.

use super::*;
use rumoca_ir_ast::Visitor;
use std::ops::ControlFlow;

impl TypeChecker {
    /// Test the first element against the inclusive bound, without computing
    /// a cardinality, allocating the range, or assuming an iterator value.
    pub(super) fn iteration_has_element(
        &self,
        range: &Expression,
        types: &TypeTable,
    ) -> Option<bool> {
        match range {
            Expression::Parenthesized { inner, .. } => self.iteration_has_element(inner, types),
            Expression::Array { elements, .. } => Some(!elements.is_empty()),
            Expression::Range {
                start, step, end, ..
            } => {
                let bound = |expr: &Expression| self.iteration_bound(expr);
                let step = step.as_deref().map_or(Some(1), bound)?;
                match step.cmp(&0) {
                    std::cmp::Ordering::Less => Some(bound(start)? >= bound(end)?),
                    std::cmp::Ordering::Greater => Some(bound(start)? <= bound(end)?),
                    std::cmp::Ordering::Equal => None,
                }
            }
            Expression::ComponentReference(_) => self
                .infer_expression_shape(range, types)?
                .first()
                .map(|&extent| extent != 0),
            _ => None,
        }
    }

    fn iteration_bound(&self, expr: &Expression) -> Option<i64> {
        rumoca_eval_ast::ast_scalar::eval_integer_index(expr, &|| None, &|leaf| {
            self.iteration_reference_value(leaf)
        })
    }

    fn iteration_reference_value(&self, leaf: &Expression) -> Option<i64> {
        let Expression::ComponentReference(reference) = leaf else {
            return None;
        };
        if self.is_iterator_reference(reference)
            || self.is_simulation_time_reference(reference)
            || reference.parts.iter().any(|part| part.subs.is_some())
        {
            return None;
        }
        let scope = self.current_instance_scope.as_ref()?;
        rumoca_eval_ast::eval::eval_integer_with_scope(leaf, &self.eval_ctx, scope.as_str())
    }

    /// Index of the branch a parameter if-equation selects (MLS §8.3.4).
    ///
    /// Returns `Some(index)` into `cond_blocks`, `Some(cond_blocks.len())`
    /// when the `else` branch is selected, and `None` when the conditions are
    /// not translation-time evaluable in the current instance scope.
    pub(crate) fn select_parameter_if_branch(
        &self,
        cond_blocks: &[rumoca_ir_ast::EquationBlock],
        types: &TypeTable,
    ) -> Option<usize> {
        for (index, block) in cond_blocks.iter().enumerate() {
            if self.parameter_condition_value(&block.cond, types)? {
                return Some(index);
            }
        }
        Some(cond_blocks.len())
    }

    pub(super) fn parameter_condition_value(
        &self,
        condition: &Expression,
        types: &TypeTable,
    ) -> Option<bool> {
        let scope = self.current_instance_scope.as_ref()?;
        if !self.condition_is_translation_time(condition) {
            return None;
        }
        // A Boolean projection must use the same typed array and end
        // semantics here as it does inside a coordinate or a scalar operand.
        let facts = super::index_value::SourceOperand::new(self, types);
        rumoca_eval_ast::ast_scalar::eval_boolean(condition, &facts, facts.scope(), 0).or_else(
            || {
                rumoca_eval_ast::eval::eval_boolean_with_scope(
                    condition,
                    &self.eval_ctx,
                    &scope.to_flat_string(),
                )
            },
        )
    }

    /// MLS §3.8: an if-equation is resolved at translation time only when its
    /// condition is a parameter expression. A reference this instance declares
    /// with discrete or continuous variability rules that out, so the branch
    /// stays in the model and is checked. References the instance does not
    /// declare (enumeration literals, package constants reached through a type
    /// scope) do not by themselves disqualify the condition; whether they have
    /// a translation-time value is then the evaluator's answer.
    fn condition_is_translation_time(&self, condition: &Expression) -> bool {
        let mut collector = ConditionReferences::default();
        let _ = collector.visit_expression(condition);
        collector.references.iter().all(|reference| {
            !self.is_iterator_reference(reference) && !self.is_simulation_time_reference(reference)
        })
    }

    pub(in crate::typechecker) fn is_simulation_time_reference(
        &self,
        reference: &rumoca_ir_ast::ComponentReference,
    ) -> bool {
        if reference.parts.len() == 1
            && reference.parts[0].ident.text.as_ref() == "time"
            && reference.parts[0].subs.iter().flatten().next().is_none()
        {
            return true;
        }
        match self.lookup_component_reference_variability(reference) {
            SemanticLookup::Found(
                rumoca_eval_ast::eval::VariabilityLevel::Constant
                | rumoca_eval_ast::eval::VariabilityLevel::Parameter,
            )
            | SemanticLookup::Missing => false,
            SemanticLookup::Found(_) | SemanticLookup::Ambiguous => true,
        }
    }
}

/// Collects the component-reference paths that appear in one expression.
#[derive(Default)]
struct ConditionReferences {
    references: Vec<rumoca_ir_ast::ComponentReference>,
}

impl Visitor for ConditionReferences {
    fn visit_component_reference_ctx(
        &mut self,
        cr: &rumoca_ir_ast::ComponentReference,
        _context: rumoca_ir_ast::ComponentReferenceContext,
    ) -> ControlFlow<()> {
        self.references.push(cr.clone());
        self.visit_component_reference(cr)
    }
}
