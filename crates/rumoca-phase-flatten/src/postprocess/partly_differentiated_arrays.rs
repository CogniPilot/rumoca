//! An array whose elements are differentiated in part (MLS 3.7 §3.7.4.2:
//! `der(Q[2])` makes `Q[2]` a state, not `Q`).
//!
//! The variable is one array in Flat, and every later phase gives a role to
//! a whole variable, so `der(Q[2])` would make every element of `Q` a state.
//! An array some of whose elements are differentiated and some are not is
//! split here into its element variables `Q[1]`, ..., `Q[n]`, named as the
//! elements of a component array are. Each one is a materialized occurrence
//! of `Q`'s declaration at its indices, and takes its element of each
//! attribute. Every use of `Q` is rewritten: `Q[k]` to the element and a
//! whole `Q` to the array of its elements.
//!
//! This is the one owner of which elements are states. It runs once every
//! subscript of a `der` operand is a literal, after constants are
//! substituted: the variables exist before any equation is flattened, so
//! `Q` cannot be born as elements.
//!
//! A subscript fixed at translation, such as `Q[n + 1]` or `Q[2:n]` with a
//! parameter `n`, is evaluated and picks its element variables.
//!
//! A runtime subscript on an otherwise partially differentiated array is
//! refused by name. A resolved structured loop binder can keep the whole-array
//! role for a family whose interior cells are not materialized. Arrays used in
//! an algorithm or a when-clause are still refused if they need splitting.

use crate::FlattenError;
use rumoca_core::{
    BuiltinFunction, ComponentReference, DefId, Expression, ExpressionRewriter, ExpressionVisitor,
    IndexBinderProvenance, Reference, Span, Subscript, VarName, Variability,
};
use rumoca_ir_flat as flat;
use rustc_hash::{FxHashMap, FxHashSet};

pub(crate) fn split_partly_differentiated_arrays(
    flat: &mut flat::Model,
) -> Result<(), FlattenError> {
    let binder_ids = flat
        .structured_equations
        .iter()
        .chain(&flat.initial_structured_equations)
        .flat_map(|family| &family.domain.binders)
        .filter_map(|binder| match binder.provenance {
            IndexBinderProvenance::Source(id) => Some(id),
            IndexBinderProvenance::Generated => None,
        })
        .collect();
    let translation_parameters = flat
        .parameter_branch_selections
        .iter()
        .flat_map(|selection| selection.declared_references(flat))
        .filter(|name| {
            matches!(
                flat.variables[name].variability,
                Variability::Parameter(_) | Variability::Constant(_)
            )
        })
        .collect();
    let mut operands = DerivativeOperands {
        binder_ids,
        translation_parameters,
        calls: rumoca_core::CallResultWalk::new(&flat.call_results),
        elements: FxHashMap::default(),
        whole: FxHashSet::default(),
        non_literal: FxHashSet::default(),
        runtime_indices: FxHashMap::default(),
    };
    for equation in flat.equations.iter().chain(&flat.initial_equations) {
        operands.visit_expression(&equation.residual);
    }
    let mut split = FxHashMap::default();
    for (name, elements) in operands.elements {
        let Some(variable) = flat.variables.get(&name) else {
            continue;
        };
        if operands.whole.contains(&name) || variable.dims.is_empty() {
            continue;
        }
        let Some(count) = element_count(&variable.dims) else {
            continue;
        };
        // A subscript list shorter than the rank differentiates every element
        // under that prefix (`der(w[1])` of a `Real w[2, 3]`).
        let covered: FxHashSet<Vec<i64>> = elements
            .iter()
            .flat_map(|prefix| elements_under(prefix, &variable.dims))
            .collect();
        if covered.len() < count {
            split.insert(name, variable.dims.clone());
        }
    }
    if split.is_empty() {
        return Ok(());
    }
    if let Some((name, span)) = operands
        .runtime_indices
        .iter()
        .filter(|(name, _)| split.contains_key(*name))
        .min_by_key(|(name, _)| *name)
    {
        return Err(refusal(
            name,
            "a derivative subscript depends on a runtime expression rather than a structured loop binder or translation-fixed parameter",
            *span,
        ));
    }
    // A retained binder-indexed derivative still belongs to its whole family.
    split.retain(|name, _| !operands.non_literal.contains(name));
    refuse_statement_uses(flat, &split)?;
    keep_unmaterialized_families_whole(flat, &mut split);
    if split.is_empty() {
        return Ok(());
    }
    fold_static_subscripts(flat, &split);
    drop_families_of_split_arrays(flat, &split);
    let elements = split_variables(flat, &split)?;
    let mut rewriter = ElementRewriter {
        elements: &elements,
        refused: None,
    };
    rewrite_model(flat, &mut rewriter);
    if let Some(refusal) = rewriter.refused {
        return Err(refusal);
    }
    Ok(())
}

fn refusal(name: &VarName, reason: &str, span: Span) -> FlattenError {
    FlattenError::unsupported_equation(
        format!(
            "`{name}` is differentiated only in part (MLS 3.7 §3.7.4.2), so each of its elements is its own variable, but {reason}"
        ),
        span,
    )
}

fn element_count(dims: &[i64]) -> Option<usize> {
    dims.iter().try_fold(1usize, |count, dim| {
        count.checked_mul(usize::try_from(*dim).ok().filter(|dim| *dim > 0)?)
    })
}

/// The literal indices of `subscripts`, when every one is a literal.
fn literal_indices(subscripts: &[Subscript]) -> Option<Vec<i64>> {
    subscripts
        .iter()
        .map(|subscript| match subscript {
            Subscript::Index { value, .. } => Some(*value),
            Subscript::Colon { .. } | Subscript::Expr { .. } => None,
        })
        .collect()
}

/// The operands of `der` in the equations, by variable: the elements named
/// by literal subscripts, the variables differentiated whole, and those with
/// an element chosen by a subscript that is not a literal.
struct DerivativeOperands<'t> {
    /// A `der` in a shared call's arguments is reached through its field reads.
    calls: rumoca_core::CallResultWalk<'t>,
    elements: FxHashMap<VarName, FxHashSet<Vec<i64>>>,
    whole: FxHashSet<VarName>,
    non_literal: FxHashSet<VarName>,
    runtime_indices: FxHashMap<VarName, Span>,
    binder_ids: FxHashSet<DefId>,
    translation_parameters: FxHashSet<VarName>,
}

impl DerivativeOperands<'_> {
    fn record(&mut self, variable: VarName, subscripts: &[Subscript]) {
        if subscripts.is_empty() {
            self.whole.insert(variable);
        } else if let Some(indices) = literal_indices(subscripts) {
            self.elements.entry(variable).or_default().insert(indices);
        } else {
            if let Some(span) = self.first_runtime_index(subscripts) {
                self.runtime_indices.entry(variable.clone()).or_insert(span);
            }
            self.non_literal.insert(variable);
        }
    }

    fn first_runtime_index(&self, subscripts: &[Subscript]) -> Option<Span> {
        subscripts.iter().find_map(|subscript| {
            let Subscript::Expr { expr, span } = subscript else {
                return None;
            };
            let mut refs = SubscriptReferences {
                binder_ids: &self.binder_ids,
                translation_parameters: &self.translation_parameters,
                has_static_reference: false,
                has_other: false,
            };
            refs.visit_expression(expr);
            (!refs.has_static_reference || refs.has_other).then_some(*span)
        })
    }
}

impl ExpressionVisitor for DerivativeOperands<'_> {
    fn visit_call_result(&mut self, id: rumoca_core::CallResultId) {
        if let Some(call) = self.calls.first_visit(id) {
            self.visit_expression(call);
        }
    }

    fn visit_builtin_call(&mut self, function: &BuiltinFunction, args: &[Expression]) {
        if matches!(function, BuiltinFunction::Der)
            && let [
                Expression::VarRef {
                    name, subscripts, ..
                },
            ] = args
        {
            self.record(name.var_name().clone(), subscripts);
        }
        self.walk_builtin_call(function, args);
    }
}

struct SubscriptReferences<'a> {
    binder_ids: &'a FxHashSet<DefId>,
    translation_parameters: &'a FxHashSet<VarName>,
    has_static_reference: bool,
    has_other: bool,
}

impl ExpressionVisitor for SubscriptReferences<'_> {
    /// A subscript read through a shared call is not a static reference.
    fn visit_call_result(&mut self, _id: rumoca_core::CallResultId) {
        self.has_other = true;
    }

    fn visit_var_ref(&mut self, name: &Reference, subscripts: &[Subscript]) {
        if name
            .target_def_id()
            .is_some_and(|id| self.binder_ids.contains(&id))
            || self.translation_parameters.contains(name.var_name())
        {
            self.has_static_reference = true;
        } else {
            self.has_other = true;
        }
        self.walk_var_ref(name, subscripts);
    }
}

/// Algorithms and when-clauses assign and reinitialize through component
/// references this pass does not rewrite; an array split here that appears
/// in one is refused by name rather than left half rewritten.
fn refuse_statement_uses(
    flat: &flat::Model,
    split: &FxHashMap<VarName, Vec<i64>>,
) -> Result<(), FlattenError> {
    let used = crate::connections::variables_referenced_in_statements(flat);
    let mut refused: Vec<&VarName> = split.keys().filter(|name| used.contains(*name)).collect();
    refused.sort();
    match refused.first() {
        Some(name) => Err(refusal(
            name,
            "it is used in an algorithm or a when-clause, which are not rewritten to its elements",
            flat.variables[*name].source_span,
        )),
        None => Ok(()),
    }
}

/// A family whose interior cells are not materialized keeps its body only in
/// its template, which names the whole array; such an array is not split.
fn keep_unmaterialized_families_whole(
    flat: &flat::Model,
    split: &mut FxHashMap<VarName, Vec<i64>>,
) {
    let families = [
        (&flat.structured_equations, &flat.equations),
        (&flat.initial_structured_equations, &flat.initial_equations),
    ];
    for (families, equations) in families {
        for family in families
            .iter()
            .filter(|family| !family.interiors_materialized())
        {
            let mut names = NameCollector::new(&flat.call_results);
            names.visit_all(family.template.iter().flat_map(|template| &template.body));
            let rows = family
                .materialized_rows()
                .and_then(|rows| equations.get(rows))
                .unwrap_or_default();
            names.visit_all(rows.iter().map(|equation| &equation.residual));
            split.retain(|name, _| !names.names.contains(name));
        }
    }
}

struct NameCollector<'t> {
    names: FxHashSet<VarName>,
    /// A name read in a shared call's arguments is read by its field reads.
    calls: rumoca_core::CallResultWalk<'t>,
}

impl<'t> NameCollector<'t> {
    fn new(calls: &'t flat::CallResults) -> Self {
        Self {
            names: FxHashSet::default(),
            calls: rumoca_core::CallResultWalk::new(calls),
        }
    }

    fn visit_all<'a>(&mut self, expressions: impl IntoIterator<Item = &'a Expression>) {
        for expression in expressions {
            self.visit_expression(expression);
        }
    }
}

impl ExpressionVisitor for NameCollector<'_> {
    fn visit_call_result(&mut self, id: rumoca_core::CallResultId) {
        if let Some(call) = self.calls.first_visit(id) {
            self.visit_expression(call);
        }
    }

    fn visit_var_ref(&mut self, name: &Reference, subscripts: &[Subscript]) {
        self.names.insert(name.var_name().clone());
        self.walk_var_ref(name, subscripts);
    }
}

/// The element variables of each split array, in row-major order.
struct Elements {
    shape: Vec<i64>,
    references: Vec<Reference>,
}

impl Elements {
    /// The element, or the array of elements, that literal `indices` select:
    /// a full index list names one element variable, a shorter one the
    /// nested array of the elements under it.
    fn select(&self, indices: &[i64], span: Span) -> Option<Expression> {
        let (outer, inner) = self.shape.split_at_checked(indices.len())?;
        let block = element_count(inner)?;
        let start = indices
            .iter()
            .zip(outer)
            .try_fold(0usize, |position, (index, extent)| {
                let extent = usize::try_from(*extent).ok()?;
                let index = usize::try_from(*index)
                    .ok()
                    .filter(|index| (1..=extent).contains(index))?;
                Some(position * extent + index - 1)
            })?
            * block;
        Some(nest(
            inner,
            self.references.get(start..start + block)?,
            span,
        ))
    }

    /// The whole array, as nested array constructors of its elements.
    fn whole(&self, span: Span) -> Expression {
        nest(&self.shape, &self.references, span)
    }
}

/// `references`, row-major over `shape`, as nested array constructors.
fn nest(shape: &[i64], references: &[Reference], span: Span) -> Expression {
    let [extent, inner @ ..] = shape else {
        return Expression::VarRef {
            name: references[0].clone(),
            subscripts: Vec::new(),
            span,
        };
    };
    let stride = references.len() / usize::try_from(*extent).unwrap_or(1).max(1);
    Expression::Array {
        elements: references
            .chunks(stride.max(1))
            .map(|chunk| nest(inner, chunk, span))
            .collect(),
        kind: rumoca_core::ArrayConstructor::Array,
        span,
    }
}

/// Every element index under `prefix` in an array of shape `dims`.
fn elements_under(prefix: &[i64], dims: &[i64]) -> Vec<Vec<i64>> {
    let Some(rest) = dims.get(prefix.len()..) else {
        return vec![prefix.to_vec()];
    };
    index_tuples(rest)
        .into_iter()
        .map(|tail| prefix.iter().copied().chain(tail).collect())
        .collect()
}

/// Every index tuple of `shape`, row-major.
fn index_tuples(shape: &[i64]) -> Vec<Vec<i64>> {
    shape.iter().fold(vec![Vec::new()], |tuples, extent| {
        tuples
            .into_iter()
            .flat_map(|prefix| {
                (1..=*extent).map(move |index| {
                    let mut tuple = prefix.clone();
                    tuple.push(index);
                    tuple
                })
            })
            .collect()
    })
}

/// Replace each split array by its element variables, in its place.
fn split_variables(
    flat: &mut flat::Model,
    split: &FxHashMap<VarName, Vec<i64>>,
) -> Result<FxHashMap<VarName, Elements>, FlattenError> {
    let mut elements = FxHashMap::default();
    let variables = std::mem::take(&mut flat.variables);
    for (name, variable) in variables {
        let Some(shape) = split.get(&name) else {
            flat.variables.insert(name, variable);
            continue;
        };
        let declaration = flat
            .instance_relations
            .get(&variable.instance_id)
            .and_then(|relation| relation.declaration);
        let type_name = flat.variable_type_names.shift_remove(&name);
        let final_flag = flat.variable_final_flags.shift_remove(&name);
        let tuples = index_tuples(shape);
        let mut references = Vec::with_capacity(tuples.len());
        for (position, indices) in tuples.iter().enumerate() {
            let element_name = VarName::new(format!(
                "{name}[{}]",
                indices
                    .iter()
                    .map(i64::to_string)
                    .collect::<Vec<_>>()
                    .join(",")
            ));
            let instance_id = flat.materialize_instance(flat::InstanceRelation {
                owner: Some(variable.instance_id),
                declaration,
                indices: indices.clone().into(),
                kind: flat::InstanceKind::Materialized,
            });
            let component_ref = element_component_ref(&variable, &name, indices)?;
            let reference =
                Reference::with_component_reference(element_name.as_str(), component_ref.clone())
                    .with_instance_id(instance_id);
            let element = element_variable(
                &variable,
                ElementOf {
                    name: element_name.clone(),
                    instance_id,
                    component_ref,
                    indices,
                    position,
                    count: tuples.len(),
                },
            );
            if let Some(type_name) = &type_name {
                flat.variable_type_names
                    .insert(element_name.clone(), type_name.clone());
            }
            if let Some(final_flag) = final_flag {
                flat.variable_final_flags
                    .insert(element_name.clone(), final_flag);
            }
            flat.variables.insert(element_name, element);
            references.push(reference);
        }
        elements.insert(
            name,
            Elements {
                shape: shape.clone(),
                references,
            },
        );
    }
    Ok(elements)
}

/// The component reference of one element: the array's own, subscripted.
fn element_component_ref(
    variable: &flat::Variable,
    name: &VarName,
    indices: &[i64],
) -> Result<ComponentReference, FlattenError> {
    let internal = |what: &str| FlattenError::internal(format!("array variable `{name}` {what}"));
    let component_ref = variable
        .component_ref
        .as_ref()
        .ok_or_else(|| internal("has no component reference"))?;
    let mut parts = component_ref.parts().to_vec();
    let last = parts
        .last_mut()
        .ok_or_else(|| internal("has an empty component reference"))?;
    last.subs = indices
        .iter()
        .map(|index| Subscript::index(*index, variable.source_span))
        .collect();
    component_ref
        .with_replaced_parts(parts)
        .map_err(|_| internal("has no element component reference"))
}

struct ElementOf<'a> {
    name: VarName,
    instance_id: rumoca_core::InstanceId,
    component_ref: ComponentReference,
    indices: &'a [i64],
    position: usize,
    count: usize,
}

/// One element of `variable`, with its element of every attribute.
fn element_variable(variable: &flat::Variable, element: ElementOf<'_>) -> flat::Variable {
    let span = variable.source_span;
    let of = |expression: &Option<Expression>| {
        expression
            .as_ref()
            .map(|expression| element_of(expression, element.indices, span))
    };
    flat::Variable {
        instance_id: element.instance_id,
        name: element.name,
        component_ref: Some(element.component_ref),
        dims: Vec::new(),
        start: of(&variable.start),
        min: of(&variable.min),
        max: of(&variable.max),
        nominal: of(&variable.nominal),
        binding: of(&variable.binding),
        fixed: variable.fixed.as_ref().map(|fixed| match fixed.as_slice() {
            [each] => vec![*each],
            all if all.len() == element.count => vec![all[element.position]],
            all => all.to_vec(),
        }),
        ..variable.clone()
    }
}

/// Select the leading axes of a `fill` before indexing its value:
/// `fill(v, n)[i, j]` selects `v[j]` (MLS §10.3.3).
fn element_of(expression: &Expression, indices: &[i64], span: Span) -> Expression {
    match (expression, indices) {
        (_, []) => expression.clone(),
        (Expression::Array { elements, .. }, [index, rest @ ..]) => usize::try_from(index - 1)
            .ok()
            .and_then(|position| elements.get(position))
            .map_or_else(
                || indexed(expression, indices, span),
                |element| element_of(element, rest, span),
            ),
        (
            Expression::BuiltinCall {
                function: BuiltinFunction::Fill,
                args,
                ..
            },
            _,
        ) if args.len() > 1 => {
            let (outer, inner) = indices.split_at(indices.len().min(args.len() - 1));
            let subscripts: Vec<_> = outer.iter().map(|&i| Subscript::index(i, span)).collect();
            match super::index_collapse::fill_element(expression, &subscripts, span) {
                Some(value) if inner.is_empty() => value,
                Some(value) => element_of(&value, inner, span),
                None => indexed(expression, indices, span),
            }
        }
        (Expression::Literal { .. }, _) => expression.clone(),
        _ => indexed(expression, indices, span),
    }
}

fn indexed(expression: &Expression, indices: &[i64], span: Span) -> Expression {
    let subscripts = indices
        .iter()
        .map(|index| Subscript::index(*index, span))
        .collect();
    match expression {
        Expression::VarRef {
            name,
            subscripts: existing,
            span,
        } if existing.is_empty() => Expression::VarRef {
            name: name.clone(),
            subscripts,
            span: *span,
        },
        _ => Expression::Index {
            base: Box::new(expression.clone()),
            subscripts,
            span,
        },
    }
}

/// Makes the subscripts of a split array literal where the structural
/// parameters fix them: `Q[n + 1]` becomes `Q[3]`, and a slice `Q[2:n]` or
/// `Q[:]` the array of the elements it selects.
struct SubscriptFolder<'a> {
    flat: &'a flat::Model,
    split: &'a FxHashMap<VarName, Vec<i64>>,
}

impl SubscriptFolder<'_> {
    fn value(&self, expression: &Expression) -> Option<i64> {
        rumoca_eval_flat::flat_int::try_eval_flat_expr_i64(expression, self.flat, 0)
    }

    /// The indices that one subscript selects along an axis of `extent`
    /// elements, and whether it is a slice; `None` if it is not fixed at
    /// translation or leaves the axis.
    fn selection(&self, subscript: &Subscript, extent: i64) -> Option<(Vec<i64>, bool)> {
        let (indices, slice) = self.indices(subscript, extent)?;
        let inside = indices.iter().all(|index| (1..=extent).contains(index));
        inside.then_some((indices, slice))
    }

    fn indices(&self, subscript: &Subscript, extent: i64) -> Option<(Vec<i64>, bool)> {
        match subscript {
            Subscript::Index { value, .. } => Some((vec![*value], false)),
            Subscript::Colon { .. } => Some(((1..=extent).collect(), true)),
            Subscript::Expr { expr, .. } => match expr.as_ref() {
                Expression::Range {
                    start, step, end, ..
                } => {
                    let first = self.value(start)?;
                    let last = self.value(end)?;
                    let step = match step {
                        Some(step) => self.value(step)?,
                        None => 1,
                    };
                    if step == 0 {
                        return None;
                    }
                    let mut indices = Vec::new();
                    let mut index = first;
                    while (step > 0 && index <= last) || (step < 0 && index >= last) {
                        indices.push(index);
                        index += step;
                    }
                    Some((indices, true))
                }
                other => Some((vec![self.value(other)?], false)),
            },
        }
    }
}

/// The elements selected by `selections`, one list of indices per axis: one
/// element reference, or nested array constructors over the sliced axes.
fn selected(
    name: &Reference,
    selections: &[(Vec<i64>, bool)],
    prefix: &mut Vec<i64>,
    span: Span,
) -> Expression {
    let Some(((indices, slice), rest)) = selections.split_first() else {
        return Expression::VarRef {
            name: name.clone(),
            subscripts: prefix
                .iter()
                .map(|index| Subscript::index(*index, span))
                .collect(),
            span,
        };
    };
    let element = |index: i64, prefix: &mut Vec<i64>| {
        prefix.push(index);
        let expression = selected(name, rest, prefix, span);
        prefix.pop();
        expression
    };
    if !*slice {
        return element(indices[0], prefix);
    }
    Expression::Array {
        elements: indices
            .iter()
            .map(|index| element(*index, prefix))
            .collect(),
        kind: rumoca_core::ArrayConstructor::Array,
        span,
    }
}

impl ExpressionRewriter for SubscriptFolder<'_> {
    /// The read of a shared call keeps pointing at its entry: function
    /// bodies never hold one, and a model pass rewrites each entry once with
    /// the model (`flat.call_results`), never once per field (MLS §7.2.3).
    fn rewrite_call_result(
        &mut self,
        id: rumoca_core::CallResultId,
        span: rumoca_core::Span,
    ) -> rumoca_core::Expression {
        rumoca_core::Expression::CallResult { id, span }
    }
    fn rewrite_var_ref_expression(
        &mut self,
        name: &Reference,
        subscripts: &[Subscript],
        span: Span,
    ) -> Expression {
        let Some(shape) = self.split.get(name.var_name()) else {
            return self.walk_var_ref_expression(name, subscripts, span);
        };
        if subscripts.len() != shape.len() || literal_indices(subscripts).is_some() {
            return self.walk_var_ref_expression(name, subscripts, span);
        }
        let selections: Option<Vec<_>> = subscripts
            .iter()
            .zip(shape)
            .map(|(subscript, extent)| self.selection(subscript, *extent))
            .collect();
        match selections {
            Some(selections) => selected(name, &selections, &mut Vec::new(), span),
            None => self.walk_var_ref_expression(name, subscripts, span),
        }
    }
}

fn fold_static_subscripts(flat: &mut flat::Model, split: &FxHashMap<VarName, Vec<i64>>) {
    let fold = |equations: &[flat::Equation], flat: &flat::Model| -> Vec<Expression> {
        let mut folder = SubscriptFolder { flat, split };
        equations
            .iter()
            .map(|equation| folder.rewrite_expression(&equation.residual))
            .collect()
    };
    let equations = fold(&flat.equations, flat);
    let initial = fold(&flat.initial_equations, flat);
    for (equation, residual) in flat.equations.iter_mut().zip(equations) {
        equation.residual = residual;
    }
    for (equation, residual) in flat.initial_equations.iter_mut().zip(initial) {
        equation.residual = residual;
    }
}

/// Rewrites each use of a split array to its elements.
struct ElementRewriter<'a> {
    elements: &'a FxHashMap<VarName, Elements>,
    refused: Option<FlattenError>,
}

impl ExpressionRewriter for ElementRewriter<'_> {
    /// The read of a shared call keeps pointing at its entry: function
    /// bodies never hold one, and a model pass rewrites each entry once with
    /// the model (`flat.call_results`), never once per field (MLS §7.2.3).
    fn rewrite_call_result(
        &mut self,
        id: rumoca_core::CallResultId,
        span: rumoca_core::Span,
    ) -> rumoca_core::Expression {
        rumoca_core::Expression::CallResult { id, span }
    }
    fn rewrite_var_ref_expression(
        &mut self,
        name: &Reference,
        subscripts: &[Subscript],
        span: Span,
    ) -> Expression {
        let Some(elements) = self.elements.get(name.var_name()) else {
            return self.walk_var_ref_expression(name, subscripts, span);
        };
        if subscripts.is_empty() {
            return elements.whole(span);
        }
        match literal_indices(subscripts).and_then(|indices| elements.select(&indices, span)) {
            Some(selected) => selected,
            None => {
                self.refused.get_or_insert_with(|| {
                    refusal(
                        name.var_name(),
                        "one of its uses selects elements by a subscript that is not a constant",
                        span,
                    )
                });
                self.walk_var_ref_expression(name, subscripts, span)
            }
        }
    }
}

fn rewrite_model(flat: &mut flat::Model, rewriter: &mut ElementRewriter<'_>) {
    for entry in flat.call_results.iter_mut() {
        entry.call = rewriter.rewrite_expression(&entry.call);
    }
    for equation in flat
        .equations
        .iter_mut()
        .chain(flat.initial_equations.iter_mut())
    {
        equation.residual = rewriter.rewrite_expression(&equation.residual);
    }
    for assertion in flat
        .assert_equations
        .iter_mut()
        .chain(flat.initial_assert_equations.iter_mut())
    {
        assertion.condition = rewriter.rewrite_expression(&assertion.condition);
        assertion.message = rewriter.rewrite_expression(&assertion.message);
        if let Some(level) = &assertion.level {
            assertion.level = Some(rewriter.rewrite_expression(level));
        }
    }
    for variable in flat.variables.values_mut() {
        for attribute in [
            &mut variable.start,
            &mut variable.min,
            &mut variable.max,
            &mut variable.nominal,
            &mut variable.binding,
        ] {
            if let Some(expression) = attribute.as_ref() {
                *attribute = Some(rewriter.rewrite_expression(expression));
            }
        }
    }
}

/// A materialized family that names an array about to be split is read from
/// its scalar rows, which are rewritten; the family groups whole-array rows
/// and is dropped, so no later phase reads it as one owner of the array.
fn drop_families_of_split_arrays(flat: &mut flat::Model, split: &FxHashMap<VarName, Vec<i64>>) {
    let calls = &flat.call_results;
    let names_split = |family: &flat::StructuredEquationFamily, equations: &[flat::Equation]| {
        let mut names = NameCollector::new(calls);
        names.visit_all(family.template.iter().flat_map(|template| &template.body));
        let rows = family
            .materialized_rows()
            .and_then(|rows| equations.get(rows))
            .unwrap_or_default();
        names.visit_all(rows.iter().map(|equation| &equation.residual));
        names.names.iter().any(|name| split.contains_key(name))
    };
    let equations = &flat.equations;
    flat.structured_equations
        .retain(|family| !names_split(family, equations));
    let initial = &flat.initial_equations;
    flat.initial_structured_equations
        .retain(|family| !names_split(family, initial));
}
