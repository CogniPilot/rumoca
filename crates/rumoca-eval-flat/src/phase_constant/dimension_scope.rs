//! Lexical scalar-index bindings used during dimension inference.

use rumoca_core::{ComprehensionIndex, Expression, ExpressionVisitor, Reference, Subscript};
use std::cell::{OnceCell, RefCell};
use std::rc::Rc;

use super::{ParamEvalContext, ParamEvaluator, Value};

/// Dimension requests over one immutable parameter and dimension inventory.
/// The borrowed indexes live until the next change to that inventory, while
/// local scalar indices and expression-specific literals belong to one request.
pub struct DimensionInference<'a> {
    parameters: ParamEvalContext<'a>,
    evaluator: Rc<OnceCell<RefCell<ParamEvaluator<'a>>>>,
}

impl<'a> DimensionInference<'a> {
    pub fn new(parameters: ParamEvalContext<'a>) -> Self {
        Self {
            parameters,
            evaluator: Rc::default(),
        }
    }

    /// Infer the array dimensions of a binding in its declaration scope.
    pub fn infer(&mut self, expression: &Expression, name: Option<&'a str>) -> Option<Vec<i64>> {
        self.parameters.var_context = name;
        if let Some(evaluator) = self.evaluator.get() {
            evaluator.borrow_mut().eval_ctx.literals = crate::constant::EvalContext::new();
        }
        let scope = DimensionScope {
            parameters: &self.parameters,
            evaluator: Rc::clone(&self.evaluator),
            indices: Vec::new(),
        };
        super::infer_dimensions_scoped(expression, &scope).filter(|shape| !shape.is_empty())
    }
}

#[derive(Clone)]
pub(super) struct DimensionScope<'a, 'b> {
    parameters: &'a ParamEvalContext<'b>,
    evaluator: Rc<OnceCell<RefCell<ParamEvaluator<'b>>>>,
    indices: Vec<(rumoca_core::IndexBinderProvenance, String)>,
}

impl<'a, 'b> std::ops::Deref for DimensionScope<'a, 'b> {
    type Target = ParamEvalContext<'b>;
    fn deref(&self) -> &Self::Target {
        self.parameters
    }
}

impl<'a, 'b> DimensionScope<'a, 'b> {
    pub(super) fn new(parameters: &'a ParamEvalContext<'b>) -> Self {
        Self {
            parameters,
            evaluator: Rc::default(),
            indices: Vec::new(),
        }
    }

    pub(super) fn bind_index(&mut self, index: &ComprehensionIndex) {
        self.indices.push((index.binder, index.name.clone()));
    }

    pub(super) fn is_index(&self, reference: &Reference) -> bool {
        is_lexical_index(reference, &self.indices)
    }

    pub(super) fn value_of(&self, expr: &Expression) -> Option<Value> {
        if !self.indices.is_empty() {
            let mut reads = IndexReads {
                indices: self.indices.clone(),
                found: false,
            };
            reads.visit_expression(expr);
            if reads.found {
                return None;
            }
        }
        self.evaluator
            .get_or_init(|| RefCell::new(ParamEvaluator::new(self.parameters)))
            .borrow_mut()
            .eval_value(expr, self.parameters.var_context)
    }

    pub(super) fn integer(&self, expr: &Expression) -> Option<i64> {
        self.value_of(expr)?.as_integer()
    }

    pub(super) fn boolean(&self, expr: &Expression) -> Option<bool> {
        self.value_of(expr)?.as_bool()
    }

    pub(super) fn has_scalar_value(&self, expr: &Expression) -> bool {
        self.value_of(expr)
            .is_some_and(|value| !matches!(value, Value::Array(_)))
    }
}

struct IndexReads {
    indices: Vec<(rumoca_core::IndexBinderProvenance, String)>,
    found: bool,
}

fn is_lexical_index(
    reference: &Reference,
    indices: &[(rumoca_core::IndexBinderProvenance, String)],
) -> bool {
    indices.iter().any(|(binder, name)| match binder {
        rumoca_core::IndexBinderProvenance::Source(id) => reference.target_def_id() == Some(*id),
        rumoca_core::IndexBinderProvenance::Generated => {
            reference.is_generated() && name == reference.as_str()
        }
    })
}

impl ExpressionVisitor for IndexReads {
    fn visit_var_ref(&mut self, name: &Reference, subscripts: &[Subscript]) {
        self.found |= is_lexical_index(name, &self.indices);
        self.walk_var_ref(name, subscripts);
    }

    fn visit_array_comprehension(
        &mut self,
        expr: &Expression,
        indices: &[ComprehensionIndex],
        filter: Option<&Expression>,
    ) {
        let outer = self.indices.clone();
        for index in indices.iter().rev() {
            self.visit_expression(&index.range);
            self.indices.retain(|(binder, name)| {
                *binder != index.binder
                    || (*binder == rumoca_core::IndexBinderProvenance::Generated
                        && name != &index.name)
            });
        }
        self.visit_expression(expr);
        if let Some(filter) = filter {
            self.visit_expression(filter);
        }
        self.indices = outer;
    }

    /// A shared call is a model-level binding built outside every
    /// comprehension, so it cannot read a lexical comprehension index.
    fn visit_call_result(&mut self, _id: rumoca_core::CallResultId) {}
}
