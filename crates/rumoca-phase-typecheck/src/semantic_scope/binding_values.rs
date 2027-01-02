//! Typed scalar dependencies of explicit constant arrays. Resolve every edge
//! in the binding writer's instance, before entering the reader (MLS §7.2.4).
use super::constant_array::{ConstantArray, Element, ungroup};
use super::{InstanceSemanticScope, SemanticLookup, VariabilityLevel};
use crate::TypeChecker;
use rumoca_core::{InstanceId, OpBinary, Span, dependency_first_sccs};
use rumoca_eval_ast::ast_scalar::{self, AstScalarContext};
use rumoca_ir_ast::{
    ComponentReference, ComponentReferenceContext, Expression, InstanceData, InstanceOverlay,
    SourceScope, TypeTable, Visitor,
};
use std::collections::HashMap;
use std::ops::ControlFlow;

impl InstanceSemanticScope {
    pub(crate) fn for_typecheck(
        overlay: &InstanceOverlay,
        checker: &TypeChecker,
        types: &TypeTable,
    ) -> Self {
        let mut scope = Self::from_overlay(overlay);
        let mut graph = Dependencies::default();
        let mut arrays = Vec::new();
        for (&id, data) in &overlay.components {
            if data.dims.is_empty()
                || scope.by_id[&id].variability != VariabilityLevel::Constant
                || !scope.terminal_subscripts_by_id[&id].is_empty()
            {
                continue;
            }
            let Some(expr) = binding(data) else { continue };
            if !matches!(ungroup(expr), Expression::Array { .. }) {
                continue;
            }
            graph.discover(&scope, data, expr);
            arrays.push(id);
        }
        if arrays.is_empty() {
            return scope;
        }
        let facts = graph.evaluate(&scope, overlay, checker, types);
        for id in arrays {
            let data = &overlay.components[&id];
            let context = BindingValues {
                scope: &scope,
                owner: writer(&scope, data),
                facts: &facts,
            };
            if let Some(array) = ConstantArray::from_binding(data, &context) {
                scope.constant_arrays.insert(id, array);
            }
        }
        scope
    }

    fn scalar_dependency(
        &self,
        owner: Option<InstanceId>,
        cr: &ComponentReference,
    ) -> Option<InstanceId> {
        if cr.parts.iter().any(|p| p.subs.is_some()) {
            return None;
        }
        let SemanticLookup::Found(ids) =
            self.resolve_reference_by_identity(cr, cr.parts.len(), owner)
        else {
            return None;
        };
        let [id] = ids.as_slice() else { return None };
        let value = self.by_id.get(id)?;
        (value.variability == VariabilityLevel::Constant
            && value.shape.as_ref()?.is_empty()
            && self.terminal_subscripts_by_id.get(id)?.is_empty())
        .then_some(*id)
    }
}

pub(super) fn binding(data: &InstanceData) -> Option<&Expression> {
    if data.binding_from_modification {
        data.binding_source.as_ref()
    } else {
        data.binding.as_ref()
    }
}

fn writer(scope: &InstanceSemanticScope, data: &InstanceData) -> Option<InstanceId> {
    if !data.binding_from_modification {
        return data.owner_class_id;
    }
    match data.binding_scope()? {
        SourceScope::Occurrence(body) => Some(body.0),
        SourceScope::Root => super::unique_candidate_id(
            scope
                .class_path_ids
                .get(&rumoca_core::ComponentPath::root()),
        ),
        SourceScope::Lexical(_) => None,
    }
}

/// Only visit scalar bindings reachable from the array elements. Both
/// discovery and evaluation are iterative across instance dependencies.
#[derive(Default)]
struct Dependencies {
    nodes: Vec<InstanceId>,
    indices: HashMap<InstanceId, usize>,
    edges: Vec<Vec<usize>>,
}

struct References<'a> {
    scope: &'a InstanceSemanticScope,
    owner: Option<InstanceId>,
    graph: &'a mut Dependencies,
    edges: Vec<usize>,
}

impl Visitor for References<'_> {
    fn visit_component_reference_ctx(
        &mut self,
        cr: &ComponentReference,
        context: ComponentReferenceContext,
    ) -> ControlFlow<()> {
        if matches!(context, ComponentReferenceContext::Expression)
            && let Some(id) = self.scope.scalar_dependency(self.owner, cr)
        {
            let index = *self.graph.indices.entry(id).or_insert_with(|| {
                self.graph.nodes.push(id);
                self.graph.nodes.len() - 1
            });
            self.edges.push(index);
        }
        ControlFlow::Continue(())
    }
}

impl Dependencies {
    fn discover(
        &mut self,
        scope: &InstanceSemanticScope,
        data: &InstanceData,
        expr: &Expression,
    ) -> Vec<usize> {
        let mut refs = References {
            scope,
            owner: writer(scope, data),
            graph: self,
            edges: Vec::new(),
        };
        let _ = refs.visit_expression(expr);
        refs.edges
    }

    fn evaluate(
        mut self,
        scope: &InstanceSemanticScope,
        overlay: &InstanceOverlay,
        checker: &TypeChecker,
        types: &TypeTable,
    ) -> HashMap<InstanceId, Element> {
        let mut facts = HashMap::new();
        while let Some(&id) = self.nodes.get(self.edges.len()) {
            let data = &overlay.components[&id];
            let edges = binding(data)
                .map(|expr| self.discover(scope, data, expr))
                .unwrap_or_default();
            self.edges.push(edges);
        }
        let Ok(order) = dependency_first_sccs(&self.edges) else {
            return facts;
        };
        for component in order {
            if component.recursive {
                continue;
            }
            let id = self.nodes[component.members[0]];
            let data = &overlay.components[&id];
            let Some(expr) = binding(data) else { continue };
            let context = BindingValues {
                scope,
                owner: writer(scope, data),
                facts: &facts,
            };
            let ty = checker.resolve_type_root(types, data.type_id);
            let value = if ty == types.integer() {
                ast_scalar::eval_integer(expr, &context, "", 0).map(Element::Integer)
            } else if ty == types.boolean() {
                ast_scalar::eval_boolean(expr, &context, "", 0).map(Element::Boolean)
            } else {
                None
            };
            if let Some(value) = value {
                facts.insert(id, value);
            }
        }
        facts
    }
}

struct BindingValues<'a> {
    scope: &'a InstanceSemanticScope,
    owner: Option<InstanceId>,
    facts: &'a HashMap<InstanceId, Element>,
}

impl BindingValues<'_> {
    fn read(&self, expr: &Expression) -> Option<&Element> {
        let Expression::ComponentReference(cr) = expr else {
            return None;
        };
        self.facts
            .get(&self.scope.scalar_dependency(self.owner, cr)?)
    }
}

impl AstScalarContext for BindingValues<'_> {
    fn lookup_integer(&self, expr: &Expression, _: &str, _: usize) -> Option<i64> {
        let Element::Integer(n) = self.read(expr)? else {
            return None;
        };
        Some(*n)
    }
    fn lookup_real(&self, expr: &Expression, scope: &str, depth: usize) -> Option<f64> {
        let value = self.lookup_integer(expr, scope, depth)?;
        rumoca_core::integer_within_binary64_exact_range(value).then_some(value as f64)
    }
    fn lookup_boolean(&self, expr: &Expression, _: &str, _: usize) -> Option<bool> {
        let Element::Boolean(b) = self.read(expr)? else {
            return None;
        };
        Some(*b)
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
