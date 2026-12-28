use crate::{
    ClassDef, Component, ComponentReference, Equation, EquationBlock, Expression, Extend,
    ExternalFunction, ForIndex, Import, Name, Statement, StatementBlock, StoredDefinition,
    Subscript,
};
use std::ops::ControlFlow::{self, Break, Continue};

/// Context for traversed function call targets.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum FunctionCallContext {
    Expression,
    Equation,
    Statement,
}

/// Context for traversed component references.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum ComponentReferenceContext {
    Expression,
    ExpressionFunctionCallTarget,
    EquationConnectLhs,
    EquationConnectRhs,
    EquationFunctionCallTarget,
    StatementFunctionCallTarget,
    AssignmentTarget,
    ReinitTarget,
    ClassModificationTarget,
    ModificationTarget,
    ExternalOutput,
}

/// Context for traversed type names.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum TypeNameContext {
    ExtendsBase,
    ComponentType,
    ClassConstrainedBy,
    ComponentConstrainedBy,
}

/// Context for traversed names that are not type names.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum NameContext {
    WithinClause,
    ImportPath,
}

/// Context for traversed subscript expressions.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum SubscriptContext {
    ComponentReferencePart,
    ArrayIndex,
    ClassArraySubscript,
    ComponentShape,
}

/// Context for traversed expressions from declaration/equation/statement fields.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum ExpressionContext {
    Generic,
    ComponentStart,
    ComponentBinding,
    ComponentModification,
    ComponentCondition,
    ComponentAnnotation,
    ClassAnnotation,
    ExtendAnnotation,
    EquationAssertCondition,
    EquationAssertMessage,
    EquationAssertLevel,
    StatementAssertCondition,
    StatementAssertMessage,
    StatementAssertLevel,
    StatementFunctionOutput,
    ExtendModification,
    ExternalArgument,
    ExternalAnnotation,
}

pub enum VisitScope<'a> {
    Class(&'a ClassDef),
    ForEquation(&'a [ForIndex]),
    ForStatement(&'a [ForIndex]),
    ArrayComprehension(&'a [ForIndex]),
}

fn walk_comprehension_scopes<V: Visitor + ?Sized>(
    visitor: &mut V,
    expr: &Expression,
    indices: &[ForIndex],
    filter: Option<&Expression>,
) -> ControlFlow<()> {
    if let Some((index, remaining)) = indices.split_last() {
        visitor.visit_for_index(index)?;
        visitor.enter_scope(VisitScope::ArrayComprehension(std::slice::from_ref(index)))?;
        let result = walk_comprehension_scopes(visitor, expr, remaining, filter);
        finish_scope(
            result,
            visitor.exit_scope(VisitScope::ArrayComprehension(std::slice::from_ref(index))),
        )
    } else {
        visitor.visit_expression(expr)?;
        if let Some(filter) = filter {
            visitor.visit_expression(filter)?;
        }
        Continue(())
    }
}

/// Default recursion for function calls with context-aware call-target traversal.
pub fn walk_expr_function_call_ctx_default<V: Visitor + ?Sized>(
    visitor: &mut V,
    comp: &ComponentReference,
    args: &[Expression],
    ctx: FunctionCallContext,
) -> ControlFlow<()> {
    visitor.enter_expr_function_call(comp, args, ctx)?;
    if matches!(ctx, FunctionCallContext::Expression) {
        visitor.visit_component_reference_ctx(
            comp,
            ComponentReferenceContext::ExpressionFunctionCallTarget,
        )?;
    }
    visitor.visit_expr_function_call(comp, args)
}

/// Default recursion for a component reference.
pub fn walk_component_reference_default<V: Visitor + ?Sized>(
    visitor: &mut V,
    cr: &ComponentReference,
) -> ControlFlow<()> {
    visitor.enter_component_reference(cr)?;
    for part in &cr.parts {
        let Some(subs) = &part.subs else {
            continue;
        };
        for subscript in subs {
            visitor.visit_subscript_ctx(subscript, SubscriptContext::ComponentReferencePart)?;
        }
    }
    Continue(())
}

/// Default recursion for an expression node.
pub fn walk_expression_default<V: Visitor + ?Sized>(
    visitor: &mut V,
    expr: &Expression,
) -> ControlFlow<()> {
    visitor.enter_expression(expr)?;
    match expr {
        Expression::Empty { .. } | Expression::Terminal { .. } => Continue(()),
        Expression::Range {
            start, step, end, ..
        } => {
            visitor.visit_expression(start)?;
            if let Some(s) = step {
                visitor.visit_expression(s)?;
            }
            visitor.visit_expression(end)
        }
        Expression::Unary { rhs, .. } => visitor.visit_expression(rhs),
        Expression::Binary { lhs, rhs, .. } => {
            visitor.visit_expression(lhs)?;
            visitor.visit_expression(rhs)
        }
        Expression::ComponentReference(cr) => {
            visitor.visit_component_reference_ctx(cr, ComponentReferenceContext::Expression)
        }
        Expression::FunctionCall { comp, args, .. } => {
            visitor.visit_expr_function_call_ctx(comp, args, FunctionCallContext::Expression)
        }
        Expression::ClassModification {
            target,
            modifications,
            binding,
            ..
        } => {
            visitor.visit_component_reference_ctx(
                target,
                ComponentReferenceContext::ClassModificationTarget,
            )?;
            visitor.visit_each(modifications, V::visit_expression)?;
            binding
                .as_deref()
                .map_or(ControlFlow::Continue(()), |value| {
                    visitor.visit_expression(value)
                })
        }
        Expression::NamedArgument { value, .. } => visitor.visit_expression(value),
        Expression::Modification { target, value, .. } => {
            visitor.visit_component_reference_ctx(
                target,
                ComponentReferenceContext::ModificationTarget,
            )?;
            visitor.visit_expression(value)
        }
        Expression::Array { elements, .. } | Expression::Tuple { elements, .. } => {
            visitor.visit_each(elements, V::visit_expression)
        }
        Expression::If {
            branches,
            else_branch,
            ..
        } => {
            for (cond, then_expr) in branches {
                visitor.visit_expression(cond)?;
                visitor.visit_expression(then_expr)?;
            }
            visitor.visit_expression(else_branch)
        }
        Expression::Parenthesized { inner, .. } => visitor.visit_expression(inner),
        Expression::ArrayComprehension {
            expr,
            indices,
            filter,
            ..
        } => walk_comprehension_scopes(visitor, expr, indices, filter.as_deref()),
        Expression::ArrayIndex {
            base, subscripts, ..
        } => {
            visitor.visit_expression(base)?;
            for subscript in subscripts {
                visitor.visit_subscript_ctx(subscript, SubscriptContext::ArrayIndex)?;
            }
            Continue(())
        }
        Expression::FieldAccess { base, .. } => visitor.visit_expression(base),
    }
}

/// Default recursion for an equation node.
pub fn walk_equation_default<V: Visitor + ?Sized>(
    visitor: &mut V,
    eq: &Equation,
) -> ControlFlow<()> {
    match eq {
        Equation::Empty => Continue(()),
        Equation::Simple { lhs, rhs } => visitor.visit_simple_equation(lhs, rhs),
        Equation::Connect { lhs, rhs } => visitor.visit_connect(lhs, rhs),
        Equation::For { indices, equations } => visitor.visit_for_equation(indices, equations),
        Equation::When(blocks) => visitor.visit_when_equation(blocks),
        Equation::If {
            cond_blocks,
            else_block,
        } => visitor.visit_if_equation(cond_blocks, else_block.as_deref()),
        Equation::FunctionCall { comp, args, .. } => {
            visitor.visit_equation_function_call(comp, args)
        }
        Equation::Assert {
            condition,
            message,
            level,
        } => visitor.visit_equation_assert(condition, message, level.as_ref()),
    }
}

/// Default recursion for a statement node.
pub fn walk_statement_default<V: Visitor + ?Sized>(
    visitor: &mut V,
    stmt: &Statement,
) -> ControlFlow<()> {
    match stmt {
        Statement::Empty | Statement::Return { .. } | Statement::Break { .. } => Continue(()),
        Statement::Assignment { comp, value } => visitor.visit_assignment(comp, value),
        Statement::For { indices, equations } => visitor.visit_for_statement(indices, equations),
        Statement::While(block) => visitor.visit_statement_block(block),
        Statement::If {
            cond_blocks,
            else_block,
        } => visitor.visit_if_statement(cond_blocks, else_block.as_deref()),
        Statement::When(blocks) => visitor.visit_when_statement(blocks),
        Statement::FunctionCall {
            comp,
            args,
            outputs,
        } => visitor.visit_statement_function_call(comp, args, outputs),
        Statement::Reinit { variable, value } => visitor.visit_reinit(variable, value),
        Statement::Assert {
            condition,
            message,
            level,
        } => visitor.visit_statement_assert(condition, message, level.as_deref()),
    }
}

/// Default recursion for a component declaration.
pub fn walk_component_default<V: Visitor + ?Sized>(
    visitor: &mut V,
    comp: &Component,
) -> ControlFlow<()> {
    visitor.enter_component(comp)?;
    visitor.visit_type_name(&comp.type_name, TypeNameContext::ComponentType)?;
    if let Some(constrainedby) = &comp.constrainedby {
        visitor.visit_type_name(constrainedby, TypeNameContext::ComponentConstrainedBy)?;
    }
    for subscript in &comp.shape_expr {
        visitor.visit_subscript_ctx(subscript, SubscriptContext::ComponentShape)?;
    }
    if !matches!(comp.start, Expression::Empty { .. }) {
        visitor.visit_expression_ctx(&comp.start, ExpressionContext::ComponentStart)?;
    }
    if let Some(binding) = &comp.binding {
        visitor.visit_expression_ctx(binding, ExpressionContext::ComponentBinding)?;
    }
    if comp.source_modifications.is_empty() {
        for (_, mod_expr) in &comp.modifications {
            visitor.visit_expression_ctx(mod_expr, ExpressionContext::ComponentModification)?;
        }
    } else {
        for source_modification in &comp.source_modifications {
            visitor.visit_expression_ctx(
                source_modification,
                ExpressionContext::ComponentModification,
            )?;
        }
        for modification in &comp.constraining_modifications {
            visitor.visit_expression_ctx(
                &modification.expr,
                ExpressionContext::ComponentModification,
            )?;
        }
    }
    if let Some(cond) = &comp.condition {
        visitor.visit_expression_ctx(cond, ExpressionContext::ComponentCondition)?;
    }
    for annotation in &comp.annotation {
        visitor.visit_expression_ctx(annotation, ExpressionContext::ComponentAnnotation)?;
    }
    Continue(())
}

/// Default recursion for an extends clause.
pub fn walk_extend_default<V: Visitor + ?Sized>(visitor: &mut V, ext: &Extend) -> ControlFlow<()> {
    visitor.enter_extend(ext)?;
    visitor.visit_type_name(&ext.base_name, TypeNameContext::ExtendsBase)?;
    for modification in &ext.modifications {
        visitor.visit_expression_ctx(&modification.expr, ExpressionContext::ExtendModification)?;
    }
    for annotation in &ext.annotation {
        visitor.visit_expression_ctx(annotation, ExpressionContext::ExtendAnnotation)?;
    }
    Continue(())
}

/// Default recursion for a class definition.
pub fn walk_class_def_default<V: Visitor + ?Sized>(
    visitor: &mut V,
    class: &ClassDef,
) -> ControlFlow<()> {
    visitor.enter_class_def(class)?;
    visitor.enter_scope(VisitScope::Class(class))?;
    let result = (|| {
        if let Some(constrainedby) = &class.constrainedby {
            visitor.visit_type_name(constrainedby, TypeNameContext::ClassConstrainedBy)?;
        }
        for ext in &class.extends {
            visitor.visit_extend(ext)?;
        }
        for modification in &class.constraining_modifications {
            visitor
                .visit_expression_ctx(&modification.expr, ExpressionContext::ExtendModification)?;
        }
        visitor.visit_each(&class.imports, V::visit_import)?;
        for subscript in &class.array_subscripts {
            visitor.visit_subscript_ctx(subscript, SubscriptContext::ClassArraySubscript)?;
        }
        for (_, nested) in &class.classes {
            visitor.visit_class_def(nested)?;
        }
        for (_, comp) in &class.components {
            visitor.visit_component(comp)?;
        }
        visitor.visit_each(&class.equations, V::visit_equation)?;
        visitor.visit_each(&class.initial_equations, V::visit_equation)?;
        for section in &class.algorithms {
            visitor.visit_each(section, V::visit_statement)?;
        }
        for section in &class.initial_algorithms {
            visitor.visit_each(section, V::visit_statement)?;
        }
        for annotation in &class.annotation {
            visitor.visit_expression_ctx(annotation, ExpressionContext::ClassAnnotation)?;
        }
        if let Some(external) = &class.external {
            visitor.visit_external_function(external)?;
        }
        Continue(())
    })();
    finish_scope(result, visitor.exit_scope(VisitScope::Class(class)))
}

/// Trait for visiting AST nodes without modification.
///
/// All methods return `ControlFlow<()>`:
/// - `Continue(())` = continue traversal
/// - `Break(())` = stop traversal early
///
/// Override methods to add custom behavior. Call child visitors with `?` operator.
pub trait Visitor {
    /// Visit each item in a slice, stopping on Break.
    fn visit_each<T, F>(&mut self, items: &[T], mut f: F) -> ControlFlow<()>
    where
        F: FnMut(&mut Self, &T) -> ControlFlow<()>,
    {
        for item in items {
            f(self, item)?;
        }
        Continue(())
    }

    /// Visit an expression with contextual metadata.
    ///
    /// Default behavior defers to [`Visitor::visit_expression`].
    fn visit_expression_ctx(
        &mut self,
        expr: &Expression,
        _ctx: ExpressionContext,
    ) -> ControlFlow<()> {
        self.visit_expression(expr)
    }

    /// Visit a component reference with contextual metadata.
    ///
    /// Default behavior defers to [`Visitor::visit_component_reference`].
    fn visit_component_reference_ctx(
        &mut self,
        cr: &ComponentReference,
        _ctx: ComponentReferenceContext,
    ) -> ControlFlow<()> {
        self.visit_component_reference(cr)
    }

    /// Visit a function-call target with contextual metadata.
    ///
    /// Default behavior defers to [`Visitor::visit_expr_function_call`].
    fn visit_expr_function_call_ctx(
        &mut self,
        comp: &ComponentReference,
        args: &[Expression],
        ctx: FunctionCallContext,
    ) -> ControlFlow<()> {
        walk_expr_function_call_ctx_default(self, comp, args, ctx)
    }

    /// Visit a type name in declaration context.
    ///
    /// Default behavior is no-op to preserve existing traversal behavior.
    fn visit_type_name(&mut self, _name: &Name, _ctx: TypeNameContext) -> ControlFlow<()> {
        Continue(())
    }

    /// Visit a non-type name with contextual metadata.
    ///
    /// Default behavior is no-op.
    fn visit_name_ctx(&mut self, _name: &Name, _ctx: NameContext) -> ControlFlow<()> {
        Continue(())
    }

    /// Visit a subscript with contextual metadata.
    ///
    /// Default behavior defers to [`Visitor::visit_subscript`].
    fn visit_subscript_ctx(&mut self, sub: &Subscript, _ctx: SubscriptContext) -> ControlFlow<()> {
        self.visit_subscript(sub)
    }

    fn enter_scope(&mut self, _scope: VisitScope<'_>) -> ControlFlow<()> {
        Continue(())
    }

    fn exit_scope(&mut self, _scope: VisitScope<'_>) -> ControlFlow<()> {
        Continue(())
    }

    fn enter_class_def(&mut self, _class: &ClassDef) -> ControlFlow<()> {
        Continue(())
    }

    fn enter_import(&mut self, _import: &Import) -> ControlFlow<()> {
        Continue(())
    }

    fn enter_extend(&mut self, _ext: &Extend) -> ControlFlow<()> {
        Continue(())
    }

    fn enter_component(&mut self, _comp: &Component) -> ControlFlow<()> {
        Continue(())
    }

    fn enter_expression(&mut self, _expr: &Expression) -> ControlFlow<()> {
        Continue(())
    }

    fn enter_component_reference(&mut self, _cr: &ComponentReference) -> ControlFlow<()> {
        Continue(())
    }

    fn enter_expr_function_call(
        &mut self,
        _comp: &ComponentReference,
        _args: &[Expression],
        _ctx: FunctionCallContext,
    ) -> ControlFlow<()> {
        Continue(())
    }

    fn enter_simple_equation(&mut self, _lhs: &Expression, _rhs: &Expression) -> ControlFlow<()> {
        Continue(())
    }

    fn enter_connect(
        &mut self,
        _lhs: &ComponentReference,
        _rhs: &ComponentReference,
    ) -> ControlFlow<()> {
        Continue(())
    }

    fn enter_for_index(&mut self, _idx: &ForIndex) -> ControlFlow<()> {
        Continue(())
    }

    fn enter_assignment(
        &mut self,
        _comp: &ComponentReference,
        _value: &Expression,
    ) -> ControlFlow<()> {
        Continue(())
    }

    fn enter_statement_function_call(
        &mut self,
        _comp: &ComponentReference,
        _args: &[Expression],
        _outputs: &[Expression],
    ) -> ControlFlow<()> {
        Continue(())
    }

    fn enter_external_function(&mut self, _external: &ExternalFunction) -> ControlFlow<()> {
        Continue(())
    }

    fn enter_equation_assert(
        &mut self,
        _condition: &Expression,
        _message: &Expression,
        _level: Option<&Expression>,
    ) -> ControlFlow<()> {
        Continue(())
    }

    fn enter_statement_assert(
        &mut self,
        _condition: &Expression,
        _message: &Expression,
        _level: Option<&Expression>,
    ) -> ControlFlow<()> {
        Continue(())
    }

    /// Visit any expression.
    fn visit_expression(&mut self, expr: &Expression) -> ControlFlow<()> {
        walk_expression_default(self, expr)
    }

    /// Visit a component reference.
    fn visit_component_reference(&mut self, cr: &ComponentReference) -> ControlFlow<()> {
        walk_component_reference_default(self, cr)
    }

    /// Visit a function call in expression context.
    fn visit_expr_function_call(
        &mut self,
        _comp: &ComponentReference,
        args: &[Expression],
    ) -> ControlFlow<()> {
        self.visit_each(args, Self::visit_expression)
    }

    /// Visit a subscript.
    fn visit_subscript(&mut self, sub: &Subscript) -> ControlFlow<()> {
        if let Subscript::Expression(expr) = sub {
            return self.visit_expression(expr);
        }
        Continue(())
    }

    /// Visit a for-loop index.
    fn visit_for_index(&mut self, idx: &ForIndex) -> ControlFlow<()> {
        self.enter_for_index(idx)?;
        self.visit_expression(&idx.range)
    }

    /// Visit any equation.
    fn visit_equation(&mut self, eq: &Equation) -> ControlFlow<()> {
        walk_equation_default(self, eq)
    }

    /// Visit a simple equation: lhs = rhs
    fn visit_simple_equation(&mut self, lhs: &Expression, rhs: &Expression) -> ControlFlow<()> {
        self.enter_simple_equation(lhs, rhs)?;
        self.visit_expression(lhs)?;
        self.visit_expression(rhs)
    }

    /// Visit a connect equation: connect(lhs, rhs)
    fn visit_connect(
        &mut self,
        lhs: &ComponentReference,
        rhs: &ComponentReference,
    ) -> ControlFlow<()> {
        self.enter_connect(lhs, rhs)?;
        self.visit_component_reference_ctx(lhs, ComponentReferenceContext::EquationConnectLhs)?;
        self.visit_component_reference_ctx(rhs, ComponentReferenceContext::EquationConnectRhs)
    }

    /// Visit a for-equation.
    fn visit_for_equation(
        &mut self,
        indices: &[ForIndex],
        equations: &[Equation],
    ) -> ControlFlow<()> {
        self.visit_each(indices, Self::visit_for_index)?;
        self.enter_scope(VisitScope::ForEquation(indices))?;
        let result = self.visit_each(equations, Self::visit_equation);
        finish_scope(result, self.exit_scope(VisitScope::ForEquation(indices)))
    }

    /// Visit a when-equation.
    fn visit_when_equation(&mut self, blocks: &[EquationBlock]) -> ControlFlow<()> {
        self.visit_each(blocks, Self::visit_equation_block)
    }

    /// Visit an if-equation.
    fn visit_if_equation(
        &mut self,
        cond_blocks: &[EquationBlock],
        else_block: Option<&[Equation]>,
    ) -> ControlFlow<()> {
        self.visit_each(cond_blocks, Self::visit_equation_block)?;
        if let Some(else_eqs) = else_block {
            self.visit_each(else_eqs, Self::visit_equation)?;
        }
        Continue(())
    }

    /// Visit a function call equation.
    fn visit_equation_function_call(
        &mut self,
        comp: &ComponentReference,
        args: &[Expression],
    ) -> ControlFlow<()> {
        self.visit_component_reference_ctx(
            comp,
            ComponentReferenceContext::EquationFunctionCallTarget,
        )?;
        self.visit_expr_function_call_ctx(comp, args, FunctionCallContext::Equation)
    }

    /// Visit an assert equation.
    fn visit_equation_assert(
        &mut self,
        condition: &Expression,
        message: &Expression,
        level: Option<&Expression>,
    ) -> ControlFlow<()> {
        self.enter_equation_assert(condition, message, level)?;
        self.visit_expression_ctx(condition, ExpressionContext::EquationAssertCondition)?;
        self.visit_expression_ctx(message, ExpressionContext::EquationAssertMessage)?;
        if let Some(lvl) = level {
            self.visit_expression_ctx(lvl, ExpressionContext::EquationAssertLevel)?;
        }
        Continue(())
    }

    /// Visit an equation block (condition + equations).
    fn visit_equation_block(&mut self, block: &EquationBlock) -> ControlFlow<()> {
        self.visit_expression(&block.cond)?;
        self.visit_each(&block.eqs, Self::visit_equation)
    }

    /// Visit any statement.
    fn visit_statement(&mut self, stmt: &Statement) -> ControlFlow<()> {
        walk_statement_default(self, stmt)
    }

    /// Visit an assignment statement.
    fn visit_assignment(
        &mut self,
        comp: &ComponentReference,
        value: &Expression,
    ) -> ControlFlow<()> {
        self.enter_assignment(comp, value)?;
        self.visit_component_reference_ctx(comp, ComponentReferenceContext::AssignmentTarget)?;
        self.visit_expression(value)
    }

    /// Visit a for-statement.
    fn visit_for_statement(
        &mut self,
        indices: &[ForIndex],
        statements: &[Statement],
    ) -> ControlFlow<()> {
        self.visit_each(indices, Self::visit_for_index)?;
        self.enter_scope(VisitScope::ForStatement(indices))?;
        let result = self.visit_each(statements, Self::visit_statement);
        finish_scope(result, self.exit_scope(VisitScope::ForStatement(indices)))
    }

    /// Visit an if-statement.
    fn visit_if_statement(
        &mut self,
        cond_blocks: &[StatementBlock],
        else_block: Option<&[Statement]>,
    ) -> ControlFlow<()> {
        self.visit_each(cond_blocks, Self::visit_statement_block)?;
        if let Some(else_stmts) = else_block {
            self.visit_each(else_stmts, Self::visit_statement)?;
        }
        Continue(())
    }

    /// Visit a when-statement.
    fn visit_when_statement(&mut self, blocks: &[StatementBlock]) -> ControlFlow<()> {
        self.visit_each(blocks, Self::visit_statement_block)
    }

    /// Visit a function call statement.
    fn visit_statement_function_call(
        &mut self,
        comp: &ComponentReference,
        args: &[Expression],
        outputs: &[Expression],
    ) -> ControlFlow<()> {
        self.enter_statement_function_call(comp, args, outputs)?;
        self.visit_component_reference_ctx(
            comp,
            ComponentReferenceContext::StatementFunctionCallTarget,
        )?;
        self.visit_expr_function_call_ctx(comp, args, FunctionCallContext::Statement)?;
        for output in outputs {
            self.visit_expression_ctx(output, ExpressionContext::StatementFunctionOutput)?;
        }
        Continue(())
    }

    /// Visit a reinit statement.
    fn visit_reinit(
        &mut self,
        variable: &ComponentReference,
        value: &Expression,
    ) -> ControlFlow<()> {
        self.visit_component_reference_ctx(variable, ComponentReferenceContext::ReinitTarget)?;
        self.visit_expression(value)
    }

    /// Visit an assert statement.
    fn visit_statement_assert(
        &mut self,
        condition: &Expression,
        message: &Expression,
        level: Option<&Expression>,
    ) -> ControlFlow<()> {
        self.enter_statement_assert(condition, message, level)?;
        self.visit_expression_ctx(condition, ExpressionContext::StatementAssertCondition)?;
        self.visit_expression_ctx(message, ExpressionContext::StatementAssertMessage)?;
        if let Some(lvl) = level {
            self.visit_expression_ctx(lvl, ExpressionContext::StatementAssertLevel)?;
        }
        Continue(())
    }

    /// Visit a statement block (condition + statements).
    fn visit_statement_block(&mut self, block: &StatementBlock) -> ControlFlow<()> {
        self.visit_expression(&block.cond)?;
        self.visit_each(&block.stmts, Self::visit_statement)
    }

    /// Visit a stored definition (root of class tree).
    fn visit_stored_definition(&mut self, def: &StoredDefinition) -> ControlFlow<()> {
        if let Some(within) = &def.within {
            self.visit_name_ctx(within, NameContext::WithinClause)?;
        }
        for (_, class) in &def.classes {
            self.visit_class_def(class)?;
        }
        Continue(())
    }

    /// Visit a class definition.
    fn visit_class_def(&mut self, class: &ClassDef) -> ControlFlow<()> {
        walk_class_def_default(self, class)
    }

    /// Visit an import clause.
    fn visit_import(&mut self, import: &Import) -> ControlFlow<()> {
        self.enter_import(import)?;
        self.visit_name_ctx(import.base_path(), NameContext::ImportPath)
    }

    /// Visit an extends clause.
    fn visit_extend(&mut self, ext: &Extend) -> ControlFlow<()> {
        walk_extend_default(self, ext)
    }

    /// Visit a component declaration.
    fn visit_component(&mut self, comp: &Component) -> ControlFlow<()> {
        walk_component_default(self, comp)
    }

    /// Visit an external function declaration.
    fn visit_external_function(&mut self, external: &ExternalFunction) -> ControlFlow<()> {
        self.enter_external_function(external)?;
        if let Some(output) = &external.output {
            self.visit_component_reference_ctx(output, ComponentReferenceContext::ExternalOutput)?;
        }
        for arg in &external.args {
            self.visit_expression_ctx(arg, ExpressionContext::ExternalArgument)?;
        }
        for annotation in &external.annotation {
            self.visit_expression_ctx(annotation, ExpressionContext::ExternalAnnotation)?;
        }
        Continue(())
    }
}

fn finish_scope(result: ControlFlow<()>, exit: ControlFlow<()>) -> ControlFlow<()> {
    match result {
        Break(()) => Break(()),
        Continue(()) => exit,
    }
}
