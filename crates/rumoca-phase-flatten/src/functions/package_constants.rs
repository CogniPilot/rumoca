//! A function inherited by a class reads that occurrence's redeclared
//! package members (MLS §7.1, §7.3). Specialize by the resolved selections
//! a function actually uses, before its constants are folded.

use crate::{Context, FlattenError, pipeline::PackageBinding};
use rumoca_core::{
    CallResultId, DefId, Expression, ExpressionVisitor, FallibleExpressionRewriter,
    FallibleStatementRewriter, Function, FunctionInstanceId, InstanceId, Reference, Span,
    Subscript, VarName,
};
use rumoca_ir_ast::{self as ast, Visitor};
use rumoca_ir_flat::{self as flat, StatementVisitor};
use rustc_hash::{FxHashMap, FxHashSet};
use std::ops::ControlFlow;

#[derive(Eq, Hash, PartialEq)]
struct Selections {
    slots: Vec<(DefId, PackageBinding)>,
    receivers: std::sync::Arc<[PackageBinding]>,
}

struct Caller {
    owner: InstanceId,
    receivers: std::sync::Arc<[PackageBinding]>,
}

type Uses = FxHashMap<FunctionInstanceId, Vec<DefId>>;

pub(crate) fn specialize_package_constants(
    flat: &mut flat::Model,
    ctx: &mut Context,
    overlay: &ast::InstanceOverlay,
    tree: &ast::ClassTree,
    classes: &ast::ClassDefIndex<'_>,
) -> Result<(), FlattenError> {
    if ctx.class_package_selections.is_empty() && ctx.package_modifiers.is_empty() {
        crate::postprocess::mark_record_constructor_calls(flat, tree)?;
        return super::canonicalize_collected_function_calls(flat, classes);
    }
    let mut lexical = LexicalCalls::collect(flat, tree, classes, ctx)?;
    let extra = super::call_collection::package_calls(lexical.captures.expressions());
    if !extra.is_empty() {
        super::collect_requested_functions(flat, overlay, tree, classes, None, extra)?;
    }
    crate::postprocess::mark_record_constructors_with_bindings(
        flat,
        tree,
        lexical.captures.expressions_mut(),
    )?;
    super::call_canonicalization::canonicalize_calls(
        flat,
        classes,
        lexical.captures.expressions_mut(),
    )?;
    let uses = package_dependencies(flat, ctx, &lexical);
    if uses.is_empty() && lexical.captures.is_empty() {
        return Ok(());
    }
    let mut rewriter = Specializer {
        ctx,
        uses,
        lexical: &lexical,
        next: flat
            .functions
            .values()
            .filter_map(|f| f.instance_id)
            .map(|id| id.index())
            .max()
            .unwrap_or(0)
            + 1,
        indices: flat
            .functions
            .values()
            .enumerate()
            .filter_map(|(index, function)| Some((function.instance_id?, index)))
            .collect(),
        functions: std::mem::take(&mut flat.functions),
        selected: FxHashMap::default(),
        pending: Vec::new(),
        caller: None,
        expanding: Default::default(),
        function_scopes: Default::default(),
    };
    flat::rewrite_model_expressions(flat, &mut rewriter)?;
    while let Some((caller, mut function)) = rewriter.pending.pop() {
        rewriter.caller = Some(caller);
        for default in function
            .inputs
            .iter_mut()
            .chain(&mut function.outputs)
            .chain(&mut function.locals)
            .filter_map(|param| param.default.as_mut())
        {
            *default = rewriter.rewrite_expression(default)?;
        }
        function.body = rewriter.rewrite_statements(&function.body)?;
        rewriter.functions.insert(function.name.clone(), function);
    }
    flat.functions = rewriter.functions;
    ctx.function_package_scopes.extend(rewriter.function_scopes);
    Ok(())
}

fn slot_read(name: &Reference) -> Option<DefId> {
    let path = name.component_ref()?;
    let [slot, _, ..] = path.parts() else {
        return None;
    };
    Some(slot.def_id)
}

#[derive(Clone, Copy, Eq, Hash, PartialEq)]
struct Receiver {
    slot: DefId,
    member_of: Option<DefId>,
}

/// Qualification gives both `f` and `Base.f` the same declaration chain.
/// Check the resolved source occurrence to distinguish an inherited call
/// from an explicit selection of the base class's own package (MLS §5.3).
#[derive(Default)]
struct LexicalCalls {
    unqualified: FxHashSet<(DefId, Span)>,
    receivers: FxHashMap<Span, Receiver>,
    modified: FxHashSet<DefId>,
    captures: crate::pipeline::CapturedConstants,
    /// A relative call through a nested package can read its enclosing
    /// package's constants. Record the declarations, even through aliases.
    enclosing: FxHashMap<Receiver, Vec<DefId>>,
}

impl LexicalCalls {
    fn collect(
        model: &flat::Model,
        tree: &ast::ClassTree,
        classes: &ast::ClassDefIndex<'_>,
        ctx: &mut Context,
    ) -> Result<Self, FlattenError> {
        let mut calls = Self {
            modified: ctx
                .package_modifiers
                .values()
                .flat_map(|package| package.declarations())
                .collect(),
            ..Self::default()
        };
        let mut visited = FxHashSet::default();
        let mut pending = model
            .functions
            .values()
            .filter_map(|function| function.def_id)
            .collect::<Vec<_>>();
        if !calls.modified.is_empty() {
            pending.extend(Self::modified_classes(model, ctx));
        }
        let mut collector = CallCollector {
            classes,
            calls: &mut calls,
            class: None,
            imported_constants: &mut ctx.imported_constants,
            packages: &ctx.package_def_ids,
            reads: Default::default(),
        };
        while let Some(id) = pending.pop() {
            if visited.insert(id)
                && let Some(class) = classes.get(id)
            {
                pending.extend(class.extends.iter().filter_map(|base| base.base_def_id));
                let _ = collector.visit_class_def(class);
            }
        }
        if collector.calls.modified.is_empty() {
            return Ok(calls);
        }
        // A redeclaration can leave the source tail unresolved until
        // instantiation. Include the exposures extracted for those reads.
        collector
            .reads
            .pending
            .extend(ctx.constant_values_by_declaration.keys().copied());
        while let Some(id) = collector.reads.pending.pop() {
            if visited.insert(id) {
                collector.visit_dependency(id);
            }
        }
        let reads = collector.reads;
        calls.index_nested_packages(classes, ctx);
        let relative = calls.enclosing.keys().map(|receiver| receiver.slot);
        calls.captures = reads.finish(ctx, tree, classes, &calls.modified, relative)?;
        Ok(calls)
    }

    fn index_nested_packages(&mut self, classes: &ast::ClassDefIndex<'_>, ctx: &Context) {
        let selected = ctx
            .package_modifiers
            .values()
            .map(|p| p.target)
            .collect::<FxHashSet<_>>();
        let receivers = self.receivers.values().copied().collect::<FxHashSet<_>>();
        for receiver in receivers {
            let Some((_, Some(anchor))) =
                crate::pipeline::relative_package(classes, receiver.slot, receiver.member_of)
            else {
                continue;
            };
            let owners = selected
                .iter()
                .copied()
                .filter(|&id| crate::pipeline::exposes_package(classes, id, anchor))
                .collect::<Vec<_>>();
            if !owners.is_empty() {
                self.enclosing.insert(receiver, owners);
            }
        }
    }

    /// A slot may be declared in a base and used by any derived class.
    /// Consult those sources because qualification can give two distinct
    /// slots (L.f and R.f) the same package path.
    fn modified_classes<'a>(
        model: &'a flat::Model,
        ctx: &'a Context,
    ) -> impl Iterator<Item = DefId> + 'a {
        let modified = ctx
            .class_package_selections
            .iter()
            .filter_map(|(&instance, selections)| {
                selections
                    .keys()
                    .filter_map(|&slot| ctx.selected_package_bindings(instance, slot))
                    .flatten()
                    .any(|binding| ctx.package_modifiers.contains_key(&binding))
                    .then_some(instance)
            });
        let nested = ctx
            .component_members
            .class_owner_components
            .iter()
            .filter_map(|(&class, &owner)| {
                ctx.type_package_bindings(owner)
                    .any(|binding| ctx.package_modifiers.contains_key(&binding))
                    .then_some(class)
            });
        modified
            .chain(nested)
            .filter_map(|id| model.instance_relations.get(&id)?.declaration)
    }

    fn target(&self, name: &Reference) -> Option<FunctionInstanceId> {
        let path = name.component_ref()?;
        if path.local()
            || self.receivers.contains_key(&path.span())
            || (path.parts().len() > 1
                && !self
                    .unqualified
                    .contains(&(path.target_def_id(), path.span())))
        {
            return None;
        }
        Some(name.resolved_function()?.instance_id)
    }

    fn receiver(&self, name: &Reference) -> Option<Receiver> {
        self.receivers.get(&name.span()?).copied()
    }
}

struct CallCollector<'a> {
    classes: &'a ast::ClassDefIndex<'a>,
    calls: &'a mut LexicalCalls,
    class: Option<DefId>,
    imported_constants: &'a mut FxHashMap<(DefId, Span), DefId>,
    packages: &'a FxHashSet<DefId>,
    reads: crate::pipeline::ConstantReads,
}

impl Visitor for CallCollector<'_> {
    fn visit_class_def(&mut self, class: &ast::ClassDef) -> ControlFlow<()> {
        let previous = self.class;
        let reader = self.reads.current;
        self.reads.current = class
            .def_id
            .filter(|_| class.class_type == rumoca_core::ClassType::Function);
        self.class = class.def_id;
        let result = ast::walk_class_def_default(self, class);
        self.class = previous;
        self.reads.current = reader;
        result
    }

    fn visit_component_reference_ctx(
        &mut self,
        comp: &ast::ComponentReference,
        context: ast::ComponentReferenceContext,
    ) -> ControlFlow<()> {
        use ast::ComponentReferenceContext as Use;
        if !comp.local && !comp.span.is_dummy() {
            match context {
                Use::Expression => self.record_constant(comp),
                Use::ExpressionFunctionCallTarget
                | Use::EquationFunctionCallTarget
                | Use::StatementFunctionCallTarget => self.record_selection(comp),
                _ => {}
            }
        }
        ast::walk_component_reference_default(self, comp)
    }
}

impl CallCollector<'_> {
    fn visit_dependency(&mut self, id: DefId) {
        if let Some((owner, expr)) = self.reads.binding(self.classes, id) {
            self.class = Some(owner);
            let _ = self.visit_expression(expr);
        } else if let Some(class) = self.classes.get(id)
            && class.class_type == rumoca_core::ClassType::Function
        {
            let _ = self.visit_class_def(class);
        }
    }

    fn binding(&self, head: &ast::ComponentRefPart) -> Option<(DefId, Option<DefId>)> {
        if self.calls.modified.is_empty() {
            return None;
        }
        self.classes
            .lexical_binding(self.class?, &head.ident.text, None)
    }

    fn record_constant(&mut self, comp: &ast::ComponentReference) {
        if self.calls.modified.is_empty() {
            return;
        }
        let Some(head) = comp.parts.first() else {
            return;
        };
        let Some(id) = head.def_id else { return };
        if self.packages.contains(&id) && comp.parts.len() > 1 {
            self.record_selection(comp);
            return;
        }
        let Some(package) = self
            .classes
            .parent_def_id(id)
            .filter(|p| self.packages.contains(p))
        else {
            return;
        };
        if let Some((found, source)) = self.binding(head)
            && found == id
        {
            if source.is_some() {
                self.reads.record(id);
            } else {
                self.imported_constants.insert((id, comp.span), package);
            }
        }
    }

    fn record_selection(&mut self, comp: &ast::ComponentReference) {
        let Some(head) = comp.parts.first() else {
            return;
        };
        let Some(slot) = head.def_id else { return };
        let binding = self.binding(head);
        let receiver = if comp.parts.len() > 1 {
            Receiver {
                slot,
                member_of: binding.and_then(|(_, owner)| owner),
            }
        } else if let Some((target, None)) = binding
            && target == slot
            && let Some(package) = self.classes.parent_def_id(slot)
        {
            Receiver {
                slot: package,
                member_of: None,
            }
        } else {
            if self.reads.current.is_some() && !self.calls.modified.is_empty() {
                self.reads.record(slot);
            }
            self.calls.unqualified.insert((slot, comp.span));
            return;
        };
        if receiver.member_of.is_some()
            && let Some(target) = comp.target_def_id()
        {
            self.reads.record(target);
        }
        self.calls.receivers.insert(comp.span, receiver);
    }
}

struct Dependencies<'a> {
    lexical: &'a LexicalCalls,
    slots: Vec<DefId>,
    calls: Vec<FunctionInstanceId>,
}

impl ExpressionVisitor for Dependencies<'_> {
    fn visit_call_result(&mut self, _: CallResultId) {}

    fn visit_var_ref(&mut self, name: &Reference, subscripts: &[Subscript]) {
        if let Some(slot) = slot_read(name) {
            self.slots.push(slot);
        }
        if !self.lexical.modified.is_empty()
            && let Some(declaration) = name.target_def_id()
        {
            if self.lexical.modified.contains(&declaration) {
                self.slots.push(declaration);
            }
            if let Some(inputs) = self.lexical.captures.inputs(declaration) {
                self.slots.extend(inputs.iter().copied());
            }
        }
        self.walk_var_ref(name, subscripts);
    }

    fn visit_function_call(&mut self, name: &Reference, args: &[Expression], constructor: bool) {
        if let Some(callee) = self.lexical.target(name) {
            self.calls.push(callee);
        } else if let Some(receiver) = self.lexical.receiver(name) {
            self.slots.push(receiver.slot);
            if self.lexical.enclosing.contains_key(&receiver)
                && let Some(callee) = name.resolved_function()
            {
                self.calls.push(callee.instance_id);
            }
        }
        self.walk_function_call(name, args, constructor);
    }
}

impl StatementVisitor for Dependencies<'_> {
    fn visit_statement_function_call(
        &mut self,
        comp: &Reference,
        args: &[Expression],
        outputs: &[Option<rumoca_core::ComponentReference>],
    ) {
        self.visit_function_call(comp, args, false);
        for output in outputs.iter().flatten() {
            self.visit_component_reference(output);
        }
    }
}

/// Propagate each reachable slot once per call edge, including recursive calls.
fn package_dependencies(flat: &flat::Model, ctx: &Context, lexical: &LexicalCalls) -> Uses {
    let slots: FxHashSet<_> = ctx
        .class_package_selections
        .values()
        .flat_map(|selections| selections.keys().copied())
        .collect();
    let mut callers = FxHashMap::<_, Vec<_>>::default();
    let mut pending = Vec::new();
    for function in flat.functions.values() {
        let Some(id) = function.instance_id else {
            continue;
        };
        let mut deps = Dependencies {
            lexical,
            slots: Vec::new(),
            calls: Vec::new(),
        };
        for statement in &function.body {
            deps.visit_statement(statement);
        }
        for parameter in function
            .inputs
            .iter()
            .chain(&function.outputs)
            .chain(&function.locals)
        {
            if let Some(default) = &parameter.default {
                deps.visit_expression(default);
            }
            for subscript in &parameter.shape_expr {
                deps.visit_subscript(subscript);
            }
        }
        for callee in deps.calls {
            callers.entry(callee).or_default().push(id);
        }
        for slot in deps.slots {
            if slots.contains(&slot) || lexical.modified.contains(&slot) {
                pending.push((id, slot));
            }
        }
    }
    let mut uses = Uses::default();
    while let Some((id, slot)) = pending.pop() {
        let used = uses.entry(id).or_default();
        if used.contains(&slot) {
            continue;
        }
        used.push(slot);
        if let Some(parents) = callers.get(&id) {
            pending.extend(parents.iter().map(|caller| (*caller, slot)));
        }
    }
    uses
}

struct Specializer<'a> {
    ctx: &'a Context,
    function_scopes: FxHashMap<FunctionInstanceId, String>,
    uses: Uses,
    lexical: &'a LexicalCalls,
    next: u32,
    indices: FxHashMap<FunctionInstanceId, usize>,
    functions: flat::VarNameIndexMap<Function>,
    selected: FxHashMap<(FunctionInstanceId, Selections), (VarName, FunctionInstanceId)>,
    pending: Vec<(Caller, Function)>,
    caller: Option<Caller>,
    expanding: indexmap::IndexMap<(PackageBinding, DefId), VarName>,
}

impl Specializer<'_> {
    fn receivers(&self, name: &Reference, owner: InstanceId, lexical: bool) -> Vec<PackageBinding> {
        let needed = |binding| self.lexical.captures.is_receiver(self.ctx, binding);
        let enclosing = || match &self.caller {
            Some(caller) => caller.receivers.to_vec(),
            None => self
                .ctx
                .constant_owner_for_class(owner)
                .into_iter()
                .flat_map(|component| self.ctx.type_package_bindings(component))
                .filter(|&binding| needed(binding))
                .collect(),
        };
        let Some(receiver) = self.lexical.receiver(name) else {
            return if lexical { enclosing() } else { Vec::new() };
        };
        if let Some(bindings) = self.ctx.selected_package_bindings(owner, receiver.slot) {
            return bindings
                .enumerate()
                .filter_map(|(i, b)| (i == 0 || needed(b)).then_some(b))
                .collect();
        }
        let mut bindings = Vec::new();
        if needed(PackageBinding::Package(receiver.slot)) {
            bindings.push(PackageBinding::Package(receiver.slot));
        }
        if let Some(parents) = self.lexical.enclosing.get(&receiver) {
            bindings.extend(
                enclosing()
                    .into_iter()
                    .filter(|binding| parents.contains(&binding.package(self.ctx))),
            );
        }
        bindings
    }

    fn bindings(&self, name: &Reference, id: FunctionInstanceId) -> Option<(Caller, Selections)> {
        let owner = self
            .caller
            .as_ref()
            .map(|caller| caller.owner)
            .or(name.instance_id())?;
        let reads = self.uses.get(&id)?;
        let lexical = self.lexical.target(name).is_some();
        let mut receivers = self.receivers(name, owner, lexical);
        receivers.retain(|binding| {
            self.ctx.package_modifiers.get(binding).map_or_else(
                || self.caller.is_some(),
                |package| reads.iter().any(|&read| package.contains(read)),
            )
        });
        let slots = reads
            .iter()
            .filter(|_| lexical)
            .filter_map(|&slot| Some((slot, PackageBinding::selected(self.ctx, owner, slot)?)))
            .collect::<Vec<_>>();
        if slots.is_empty() && receivers.is_empty() {
            return None;
        }
        let receivers = std::sync::Arc::<[PackageBinding]>::from(receivers);
        Some((
            Caller {
                owner,
                receivers: receivers.clone(),
            },
            Selections { slots, receivers },
        ))
    }

    fn callee(&mut self, name: &Reference) -> Option<Reference> {
        let id = name.resolved_function()?.instance_id;
        let (caller, bindings) = self.bindings(name, id)?;
        let key = (id, bindings);
        let (selected, instance_id) = match self.selected.get(&key) {
            Some(binding) => binding.clone(),
            None => {
                let index = self.indices.get(&id)?;
                let mut function = self.functions.get_index(*index)?.1.clone();
                let (selected, instance_id) =
                    self.allocate(&VarName::new(name.component_ref()?.last_ident()?));
                function.name = selected.clone();
                function.instance_id = Some(instance_id);
                self.selected.insert(key, (selected.clone(), instance_id));
                if let Some(receiver) = caller.receivers.first() {
                    let scope = receiver.scope(self.ctx).to_owned();
                    self.function_scopes.insert(instance_id, scope);
                }
                self.pending.push((caller, function));
                (selected, instance_id)
            }
        };
        let mut target = name.resolved_function()?;
        target.instance_id = instance_id;
        target.base_part_count = 1;
        let source = name.component_ref()?;
        let mut leaf = source.parts().last()?.clone();
        leaf.ident = selected.to_string();
        let path = source
            .with_replaced_parts(vec![leaf])
            .expect("a fresh function name preserves a checked path");
        let mut specialized =
            Reference::generated_component_reference(path).with_resolved_function(target);
        if let Some(owner) = name.instance_id() {
            specialized = specialized.with_instance_id(owner);
        }
        Some(specialized)
    }

    fn allocate(&mut self, base: &VarName) -> (VarName, FunctionInstanceId) {
        loop {
            let id = FunctionInstanceId::new(self.next);
            self.next += 1;
            let name = VarName::new(format!("{base}__package{}", id.index()));
            if !self.functions.contains_key(&name) {
                return (name, id);
            }
        }
    }

    /// Expand a binding where it is read. Nested reads and calls re-enter this
    /// same rewriter with the binding's receiver. Retain typed identities
    /// for cycle detection until all descendants have been rewritten.
    fn constant(
        &mut self,
        name: &Reference,
        span: Span,
    ) -> Result<Option<Expression>, FlattenError> {
        let Some(path) = name.component_ref() else {
            return Ok(None);
        };
        let declaration = path.target_def_id();
        if self.lexical.captures.inputs(declaration).is_none() && self.expanding.is_empty()
            || path.parts().len() > 1 && self.lexical.receiver(name).is_none()
            || self
                .ctx
                .imported_constants
                .contains_key(&(declaration, path.span()))
        {
            return Ok(None);
        }
        let Some(owner) = self
            .caller
            .as_ref()
            .map(|caller| caller.owner)
            .or(name.instance_id())
        else {
            return Ok(None);
        };
        let receivers = self.receivers(name, owner, true);
        let Some((binding, value)) = self
            .lexical
            .captures
            .value(self.ctx, &receivers, declaration)
        else {
            return Ok(None);
        };
        let key = (binding, declaration);
        if let Some(previous) = self.expanding.get(&key) {
            let chain = self
                .expanding
                .values()
                .map(VarName::as_str)
                .chain([name.as_str()])
                .collect::<Vec<_>>()
                .join(" -> ");
            return Err(FlattenError::cyclic_constant_binding(
                previous.as_str(),
                chain,
                span,
            ));
        }
        self.expanding.insert(key, name.var_name().clone());
        let previous = self.caller.replace(Caller {
            owner,
            receivers: receivers.into(),
        });
        let result = self.rewrite_expression(value);
        self.caller = previous;
        self.expanding.pop();
        result.map(|expr| Some(expr.with_span(span)))
    }

    fn member(&self, name: &Reference) -> Option<Reference> {
        let caller = self.caller.as_ref()?;
        let owner = caller.owner;
        let path = name.component_ref()?;
        let parts = path.parts();
        if self
            .ctx
            .imported_constants
            .contains_key(&(parts.first()?.def_id, path.span()))
        {
            return None;
        }
        let (binding, fields) = match parts {
            [leaf] => {
                let binding = caller.receivers.iter().copied().find(|binding| {
                    self.ctx
                        .constant_values_by_scope
                        .contains_key(&(binding.scope(self.ctx).to_owned(), leaf.def_id))
                })?;
                (binding, parts)
            }
            [slot, fields @ ..] => (
                PackageBinding::selected(self.ctx, owner, slot.def_id)?,
                fields,
            ),
            [] => return None,
        };
        let mut qualified = binding.scope(self.ctx).to_owned();
        for field in fields {
            qualified.push('.');
            qualified.push_str(&field.ident);
        }
        Some(
            name.with_var_name(VarName::new(qualified))
                .with_instance_id(owner),
        )
    }
}

impl FallibleExpressionRewriter for Specializer<'_> {
    type Error = FlattenError;

    fn rewrite_call_result(
        &mut self,
        id: CallResultId,
        span: Span,
    ) -> Result<Expression, Self::Error> {
        Ok(Expression::CallResult { id, span })
    }

    fn rewrite_var_ref_expression(
        &mut self,
        name: &Reference,
        subscripts: &[Subscript],
        span: Span,
    ) -> Result<Expression, Self::Error> {
        let subscripts = self.rewrite_subscripts(subscripts)?;
        if let Some(value) = self.constant(name, span)? {
            return Ok(if subscripts.is_empty() {
                value
            } else {
                Expression::Index {
                    base: Box::new(value),
                    subscripts,
                    span,
                }
            });
        }
        Ok(Expression::VarRef {
            name: self.member(name).unwrap_or_else(|| name.clone()),
            subscripts,
            span,
        })
    }

    fn walk_function_call_expression(
        &mut self,
        name: &Reference,
        args: &[Expression],
        is_constructor: bool,
        span: Span,
    ) -> Result<Expression, Self::Error> {
        Ok(Expression::FunctionCall {
            name: self.callee(name).unwrap_or_else(|| name.clone()),
            args: self.rewrite_expressions(args)?,
            is_constructor,
            span,
        })
    }
}

impl FallibleStatementRewriter for Specializer<'_> {
    fn rewrite_statement(
        &mut self,
        statement: &rumoca_core::Statement,
    ) -> Result<rumoca_core::Statement, Self::Error> {
        let mut result = self.walk_statement(statement)?;
        if let rumoca_core::Statement::FunctionCall { comp, .. } = &mut result
            && let Some(name) = self.callee(comp)
        {
            *comp = name;
        }
        Ok(result)
    }
}
