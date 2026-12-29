//! A function inherited by a class reads that occurrence's redeclared
//! package members (MLS §7.1, §7.3). Specialize by the resolved selections
//! a function actually uses, before its constants are folded.

use crate::{Context, FlattenError};
use rumoca_core::{
    CallResultId, DefId, Expression, ExpressionVisitor, FallibleExpressionRewriter,
    FallibleStatementRewriter, Function, FunctionInstanceId, InstanceId, Reference, Span,
    Subscript, VarName,
};
use rumoca_ir_ast::{self as ast, Visitor};
use rumoca_ir_flat::{self as flat, StatementVisitor};
use rustc_hash::{FxHashMap, FxHashSet};
use std::ops::ControlFlow;

type Selections = Vec<(DefId, DefId)>;
type Uses = FxHashMap<FunctionInstanceId, Vec<DefId>>;

pub(crate) fn specialize_package_constants(
    flat: &mut flat::Model,
    ctx: &Context,
    classes: &ast::ClassDefIndex<'_>,
) -> Result<(), FlattenError> {
    if ctx.class_package_selections.is_empty() || flat.functions.is_empty() {
        return Ok(());
    }
    let lexical = LexicalCalls::collect(flat, classes);
    let uses = package_dependencies(flat, ctx, &lexical);
    if uses.is_empty() {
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
        owner: None,
    };
    flat::rewrite_model_expressions(flat, &mut rewriter)?;
    while let Some((owner, mut function)) = rewriter.pending.pop() {
        rewriter.owner = Some(owner);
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
    Ok(())
}

fn slot_read(name: &Reference) -> Option<DefId> {
    let path = name.component_ref()?;
    let [slot, _, ..] = path.parts() else {
        return None;
    };
    Some(slot.def_id)
}

/// Qualification gives both `f` and `Base.f` the same declaration chain.
/// Check the resolved source occurrence to distinguish an inherited call
/// from an explicit selection of the base class's own package (MLS §5.3).
#[derive(Default)]
struct LexicalCalls(FxHashSet<(DefId, Span)>);

impl LexicalCalls {
    fn collect(model: &flat::Model, classes: &ast::ClassDefIndex<'_>) -> Self {
        let mut calls = Self::default();
        let mut visited = FxHashSet::default();
        for id in model
            .functions
            .values()
            .filter_map(|function| function.def_id)
        {
            if visited.insert(id)
                && let Some(class) = classes.get(id)
            {
                let _ = calls.visit_class_def(class);
            }
        }
        calls
    }

    fn target(&self, name: &Reference) -> Option<FunctionInstanceId> {
        let path = name.component_ref()?;
        if path.local()
            || (path.parts().len() > 1 && !self.0.contains(&(path.target_def_id(), path.span())))
        {
            return None;
        }
        Some(name.resolved_function()?.instance_id)
    }
}

impl Visitor for LexicalCalls {
    fn enter_expr_function_call(
        &mut self,
        comp: &ast::ComponentReference,
        _: &[ast::Expression],
        _: ast::visitor::FunctionCallContext,
    ) -> ControlFlow<()> {
        if !comp.local
            && comp.parts.len() == 1
            && !comp.span.is_dummy()
            && let Some(def) = comp.target_def_id()
        {
            self.0.insert((def, comp.span));
        }
        ControlFlow::Continue(())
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
        self.walk_var_ref(name, subscripts);
    }

    fn visit_function_call(&mut self, name: &Reference, args: &[Expression], constructor: bool) {
        if let Some(callee) = self.lexical.target(name) {
            self.calls.push(callee);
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
        .flat_map(|selections| selections.iter())
        .filter_map(|(slot, package)| ctx.package_names(*package).map(|_| *slot))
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
        for default in function
            .inputs
            .iter()
            .chain(&function.outputs)
            .chain(&function.locals)
            .filter_map(|param| param.default.as_ref())
        {
            deps.visit_expression(default);
        }
        for callee in deps.calls {
            callers.entry(callee).or_default().push(id);
        }
        for slot in deps.slots {
            if slots.contains(&slot) {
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
    uses: Uses,
    lexical: &'a LexicalCalls,
    next: u32,
    indices: FxHashMap<FunctionInstanceId, usize>,
    functions: flat::VarNameIndexMap<Function>,
    selected: FxHashMap<(FunctionInstanceId, Selections), (VarName, FunctionInstanceId)>,
    pending: Vec<(InstanceId, Function)>,
    owner: Option<InstanceId>,
}

impl Specializer<'_> {
    fn callee(&mut self, name: &Reference) -> Option<Reference> {
        let owner = self.owner.or(name.instance_id())?;
        let selections = self.ctx.class_package_selections.get(&owner)?;
        let id = self.lexical.target(name)?;
        let bindings: Selections = self
            .uses
            .get(&id)?
            .iter()
            .filter_map(|slot| selections.get(slot).map(|package| (*slot, *package)))
            .collect();
        if bindings.is_empty() {
            return None;
        }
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
                self.pending.push((owner, function));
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
        Some(
            name.with_rewritten_component_reference(selected.to_string(), path)
                .with_resolved_function(target),
        )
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

    fn member(&self, name: &Reference) -> Option<Reference> {
        let owner = self.owner?;
        let slot = slot_read(name)?;
        let (package, path) = self.ctx.selected_package(slot, Some(owner))?;
        if slot == package {
            return None;
        }
        let parts = name.component_ref()?.parts();
        let mut qualified = path.to_owned();
        for field in &parts[1..] {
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
        Ok(Expression::VarRef {
            name: self.member(name).unwrap_or_else(|| name.clone()),
            subscripts: self.rewrite_subscripts(subscripts)?,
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
