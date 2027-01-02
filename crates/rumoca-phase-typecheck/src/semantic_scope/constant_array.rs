//! Compact facts for explicit arrays. Closed elements cannot bind a name
//! or an enclosing end in the scope where the array is later read.
use rumoca_core::{ArrayConstructor, OpBinary, Span};
use rumoca_eval_ast::ast_scalar::{self, AstScalarContext};
use rumoca_ir_ast::{ComponentReference, Expression, InstanceData};

#[derive(Debug)]
pub(crate) struct ConstantArray {
    shape: Box<[u32]>,
    elements: Elements,
}

#[derive(Debug)]
enum Elements {
    Boolean(Box<[bool]>),
    Integer(Box<[i64]>),
}

pub(crate) enum Element {
    Boolean(bool),
    Integer(i64),
}

pub(crate) fn ungroup(mut expr: &Expression) -> &Expression {
    while let Expression::Parenthesized { inner, .. } = expr {
        expr = inner;
    }
    expr
}

impl ConstantArray {
    pub(super) fn from_binding(data: &InstanceData) -> Option<Self> {
        if data.dims.is_empty() {
            return None;
        }
        let binding = if data.binding_from_modification {
            data.binding_source.as_ref()?
        } else {
            data.binding.as_ref()?
        };
        let array = Self::from_constructor(binding)?;
        array
            .shape
            .iter()
            .copied()
            .map(i64::from)
            .eq(data.dims.iter().copied())
            .then_some(array)
    }

    pub(crate) fn from_constructor(expr: &Expression) -> Option<Self> {
        let Expression::Array { elements, .. } = ungroup(expr) else {
            return None;
        };
        let mut leaves = Vec::with_capacity(elements.len());
        let dims = collect_elements(expr, &mut leaves)?;
        if leaves.is_empty() {
            return None;
        }
        let elements = if let Some(values) = leaves
            .iter()
            .map(|e| ast_scalar::eval_integer(e, &Closed, "", 0))
            .collect::<Option<_>>()
        {
            Elements::Integer(values)
        } else {
            Elements::Boolean(
                leaves
                    .iter()
                    .map(|e| ast_scalar::eval_boolean(e, &Closed, "", 0))
                    .collect::<Option<_>>()?,
            )
        };
        let shape = dims
            .into_iter()
            .map(|n| u32::try_from(n).ok())
            .collect::<Option<_>>()?;
        Some(Self { shape, elements })
    }

    pub(crate) fn project(
        &self,
        subs: &[rumoca_ir_ast::Subscript],
        mut position: impl FnMut(&Expression, usize) -> Option<i64>,
    ) -> Option<Element> {
        if self.shape.len() != subs.len() {
            return None;
        }
        let coordinates = subs
            .iter()
            .zip(&self.shape)
            .map(|(sub, &axis)| {
                let rumoca_ir_ast::Subscript::Expression(expr) = sub else {
                    return None;
                };
                u32::try_from(position(expr, axis as usize)?)
                    .ok()?
                    .checked_sub(1)
            })
            .collect::<Option<Vec<_>>>()?;
        let index = rumoca_core::flatten_coordinates(&self.shape, &coordinates)?;
        match &self.elements {
            Elements::Boolean(v) => v.get(index).copied().map(Element::Boolean),
            Elements::Integer(v) => v.get(index).copied().map(Element::Integer),
        }
    }
}

/// Record leaves in row-major order only where source order proves that
/// layout. Concatenating multi-row blocks horizontally would interleave them.
fn collect_elements<'a>(
    expr: &'a Expression,
    leaves: &mut Vec<&'a Expression>,
) -> Option<Vec<usize>> {
    let Expression::Array { elements, kind, .. } = ungroup(expr) else {
        leaves.push(expr);
        return Some(Vec::new());
    };
    let shapes = elements
        .iter()
        .map(|e| collect_elements(e, leaves))
        .collect::<Option<Vec<_>>>()?;
    let shape = kind.checked_dimensions(&shapes)?;
    if *kind == ArrayConstructor::Horizontal && elements.len() > 1 && *shape.first()? != 1 {
        return None;
    }
    Some(shape)
}

struct Closed;
impl AstScalarContext for Closed {
    fn lookup_integer(&self, _: &Expression, _: &str, _: usize) -> Option<i64> {
        None
    }
    fn lookup_boolean(&self, _: &Expression, _: &str, _: usize) -> Option<bool> {
        None
    }
    fn integer_binary(&self, op: &OpBinary, lhs: i64, rhs: i64, _: Span) -> Option<i64> {
        ast_scalar::index_binary_operator(op)?(lhs, rhs)
    }
    fn call_integer(
        &self,
        _: &ComponentReference,
        _: &[Expression],
        _: &str,
        _: usize,
        _: Span,
    ) -> Option<i64> {
        None
    }
}
