use std::ops::ControlFlow;

use rumoca_core::TypeId;
use rumoca_ir_ast as ast;
use rumoca_ir_ast::Visitor;

type ComponentReference = ast::ComponentReference;
type Equation = ast::Equation;
type Expression = ast::Expression;
type Statement = ast::Statement;
type TypeTable = ast::TypeTable;

/// Callback contract for typecheck traversal.
///
/// AST recursion is delegated to `rumoca-ir-ast`; this adapter only injects
/// typecheck-specific semantic callbacks at the points the type checker needs.
pub(crate) trait TypeCheckTraversalCallbacks {
    /// Return the declared domain of each subscript in source order.
    fn on_component_reference(
        &mut self,
        _comp: &ComponentReference,
        _context: ast::ComponentReferenceContext,
        _value_required: bool,
        _type_table: &TypeTable,
    ) -> Vec<TypeId> {
        Vec::new()
    }

    fn on_array_index(
        &mut self,
        _base: &Expression,
        _subscripts: &[ast::Subscript],
        _value_required: bool,
        _types: &TypeTable,
    ) -> Vec<TypeId> {
        Vec::new()
    }

    fn replace_index_domain(&mut self, _domain: Option<TypeId>) -> Option<TypeId> {
        None
    }

    fn on_subscript(&mut self, _expr: &Expression, _domain: TypeId, _types: &TypeTable) {}

    /// Called after the base of a field access has been traversed.
    fn on_field_access(&mut self, _base: &Expression, _field: &str, _type_table: &TypeTable) {}

    /// Called after both sides of a simple equation are traversed.
    fn on_simple_equation(&mut self, lhs: &Expression, rhs: &Expression, type_table: &TypeTable);

    /// Called after an algorithm assignment target and value are traversed.
    fn on_assignment(
        &mut self,
        _target: &ComponentReference,
        _value: &Expression,
        _type_table: &TypeTable,
    ) {
    }

    /// Called after an expression and all of its children are traversed.
    fn on_expression(&mut self, _expression: &Expression, _type_table: &TypeTable) {}

    /// Make a `for` iterator visible as an Integer while visiting its body.
    fn push_iterator(&mut self, index: &ast::ForIndex, types: &TypeTable);

    /// Leave one or more nested `for` iterator scopes.
    fn pop_iterators(&mut self, count: usize);

    /// Called after an expression-form function call and all arguments are traversed.
    fn on_expression_function_call(
        &mut self,
        _comp: &ComponentReference,
        _args: &[Expression],
        _type_table: &TypeTable,
        _value_required: bool,
    ) {
    }

    /// Called for every when-equation branch condition.
    fn on_when_condition(&mut self, _condition: &Expression, _type_table: &TypeTable) {}

    /// Optional source-target variability checker for model when-equations.
    /// Function-call discovery supplies no equation-target checker.
    const WHEN_ASSIGNMENT: Option<fn(&mut Self, &Expression)> = None;

    /// Only a proven nonempty iteration makes a value in the body required.
    fn iteration_nonempty(&self, _range: &Expression, _types: &TypeTable) -> Option<bool> {
        None
    }

    fn translation_condition(&self, _condition: &Expression, _types: &TypeTable) -> Option<bool> {
        None
    }

    /// MLS §8.3.4: report which branch of an if-equation is selected at
    /// translation time.
    ///
    /// `Some(index)` selects `cond_blocks[index]`, `Some(cond_blocks.len())`
    /// selects the `else` branch, and `None` means the conditions are not
    /// translation-time evaluable, so every branch is part of the model and
    /// must be checked.
    fn select_if_equation_branch(
        &mut self,
        _cond_blocks: &[ast::EquationBlock],
        _type_table: &TypeTable,
    ) -> Option<usize> {
        None
    }
}

struct TypeCheckTraversal<'a, C> {
    callbacks: &'a mut C,
    type_table: &'a TypeTable,
    when_depth: usize,
    value_required: bool,
}

impl<C: TypeCheckTraversalCallbacks> TypeCheckTraversal<'_, C> {
    fn new<'a>(callbacks: &'a mut C, type_table: &'a TypeTable) -> TypeCheckTraversal<'a, C> {
        TypeCheckTraversal {
            callbacks,
            type_table,
            when_depth: 0,
            value_required: true,
        }
    }

    /// Bind end while checking the entire index expression. A nested read
    /// installs its own axis and restores this binding before the next operand.
    fn visit_indices<'b>(
        &mut self,
        subscripts: impl Iterator<Item = &'b ast::Subscript>,
        domains: &[TypeId],
    ) -> ControlFlow<()> {
        for (axis, subscript) in subscripts.enumerate() {
            let ast::Subscript::Expression(expr) = subscript else {
                continue;
            };
            let domain = domains
                .get(axis)
                .copied()
                .unwrap_or(self.type_table.integer());
            let outer = self.callbacks.replace_index_domain(Some(domain));
            let result = self.visit_expression(expr);
            self.callbacks.on_subscript(expr, domain, self.type_table);
            self.callbacks.replace_index_domain(outer);
            result?;
        }
        ControlFlow::Continue(())
    }

    /// MLS §3.3: every branch is typed, but its indices are only evaluated
    /// if selected. A dynamic condition cannot prove either value is needed.
    fn visit_conditional<'b, T>(
        &mut self,
        branches: impl Iterator<Item = (&'b Expression, T)>,
        otherwise: T,
        visit: impl Fn(&mut Self, T) -> ControlFlow<()>,
    ) -> ControlFlow<()> {
        let outer = self.value_required;
        for (condition, body) in branches {
            self.visit_expression(condition)?;
            let decision = self
                .value_required
                .then(|| {
                    self.callbacks
                        .translation_condition(condition, self.type_table)
                })
                .flatten();
            self.value_required = decision == Some(true);
            visit(self, body)?;
            self.value_required = decision == Some(false);
        }
        let result = visit(self, otherwise);
        self.value_required = outer;
        result
    }

    /// MLS §§8.3.5 and 11.2.7: checking an event condition does not
    /// establish that a triggering edge occurs. Type every body, but do
    /// not require its values while visiting the event declaration.
    fn visit_event_body<T>(
        &mut self,
        condition: &Expression,
        body: &[T],
        visit: fn(&mut Self, &T) -> ControlFlow<()>,
    ) -> ControlFlow<()> {
        self.visit_expression(condition)?;
        let outer = std::mem::replace(&mut self.value_required, false);
        let result = self.visit_each(body, visit);
        self.value_required = outer;
        result
    }

    /// MLS §§8.3.2.1, 10.4.1.1, 11.2.2. Each range is evaluated before
    /// its binder enters scope, and only if every enclosing iteration runs.
    /// A body with no proven iteration still needs ordinary type checks.
    fn visit_iterations<'b>(
        &mut self,
        indices: impl Iterator<Item = &'b ast::ForIndex>,
        body: impl FnOnce(&mut Self) -> ControlFlow<()>,
    ) -> ControlFlow<()> {
        let outer = self.value_required;
        let mut pushed = 0;
        let result = (|| {
            for index in indices {
                self.visit_expression(&index.range)?;
                self.value_required = self.value_required
                    && self
                        .callbacks
                        .iteration_nonempty(&index.range, self.type_table)
                        == Some(true);
                self.callbacks.push_iterator(index, self.type_table);
                pushed += 1;
            }
            body(self)
        })();
        self.callbacks.pop_iterators(pushed);
        self.value_required = outer;
        result
    }

    /// MLS §8.3.4: walk the conditions up to and including the selected one,
    /// then only the equations the selected branch contributes to the model.
    fn visit_selected_if_branch(
        &mut self,
        cond_blocks: &[ast::EquationBlock],
        else_block: Option<&[Equation]>,
        selected: usize,
    ) -> ControlFlow<()> {
        for block in cond_blocks.iter().take(selected.saturating_add(1)) {
            self.visit_expression(&block.cond)?;
        }
        match cond_blocks.get(selected) {
            Some(block) => self.visit_each(&block.eqs, Self::visit_equation),
            None => match else_block {
                Some(equations) => self.visit_each(equations, Self::visit_equation),
                None => ControlFlow::Continue(()),
            },
        }
    }

    fn visit_array_comprehension_body(
        &mut self,
        expr: &Expression,
        filter: Option<&Expression>,
    ) -> ControlFlow<()> {
        if let Some(filter) = filter {
            self.visit_expression(filter)?;
            self.value_required = self.value_required
                && self
                    .callbacks
                    .translation_condition(filter, self.type_table)
                    == Some(true);
        }
        self.visit_expression(expr)
    }
}

impl<C: TypeCheckTraversalCallbacks> Visitor for TypeCheckTraversal<'_, C> {
    fn visit_component_reference_ctx(
        &mut self,
        comp: &ComponentReference,
        context: ast::ComponentReferenceContext,
    ) -> ControlFlow<()> {
        let domains = self.callbacks.on_component_reference(
            comp,
            context,
            self.value_required,
            self.type_table,
        );
        self.visit_indices(
            comp.parts
                .iter()
                .flat_map(|part| part.subs.iter().flatten()),
            &domains,
        )
    }

    fn visit_equation(&mut self, equation: &ast::Equation) -> ControlFlow<()> {
        match equation {
            ast::Equation::When(blocks) => {
                self.when_depth += 1;
                for block in blocks {
                    self.callbacks
                        .on_when_condition(&block.cond, self.type_table);
                }
                let result = ast::visitor::walk_equation_default(self, equation);
                self.when_depth -= 1;
                return result;
            }
            ast::Equation::If {
                cond_blocks,
                else_block,
            } => {
                if let Some(selected) = self
                    .callbacks
                    .select_if_equation_branch(cond_blocks, self.type_table)
                {
                    return self.visit_selected_if_branch(
                        cond_blocks,
                        else_block.as_deref(),
                        selected,
                    );
                }
            }
            _ => {}
        }
        ast::visitor::walk_equation_default(self, equation)
    }

    fn visit_when_equation(&mut self, blocks: &[ast::EquationBlock]) -> ControlFlow<()> {
        for block in blocks {
            self.visit_event_body(&block.cond, &block.eqs, Self::visit_equation)?;
        }
        ControlFlow::Continue(())
    }

    fn visit_when_statement(&mut self, blocks: &[ast::StatementBlock]) -> ControlFlow<()> {
        for block in blocks {
            self.visit_event_body(&block.cond, &block.stmts, Self::visit_statement)?;
        }
        ControlFlow::Continue(())
    }

    // Statically selected equations were handled in visit_equation. For
    // runtime selection, keep both bodies and type them without forcing reads.
    fn visit_if_equation(
        &mut self,
        blocks: &[ast::EquationBlock],
        otherwise: Option<&[Equation]>,
    ) -> ControlFlow<()> {
        self.visit_conditional(
            blocks
                .iter()
                .map(|block| (&block.cond, block.eqs.as_slice())),
            otherwise.unwrap_or_default(),
            |visitor, body| visitor.visit_each(body, Self::visit_equation),
        )
    }

    fn visit_statement(&mut self, statement: &Statement) -> ControlFlow<()> {
        if let Statement::While(block) = statement {
            return self.visit_if_statement(std::slice::from_ref(block), None);
        }
        ast::visitor::walk_statement_default(self, statement)
    }

    fn visit_simple_equation(&mut self, lhs: &Expression, rhs: &Expression) -> ControlFlow<()> {
        self.visit_expression(lhs)?;
        self.visit_expression(rhs)?;
        self.callbacks.on_simple_equation(lhs, rhs, self.type_table);
        if self.when_depth != 0
            && let Some(check) = C::WHEN_ASSIGNMENT
        {
            check(self.callbacks, lhs);
        }
        ControlFlow::Continue(())
    }

    fn visit_assignment(
        &mut self,
        comp: &ComponentReference,
        value: &Expression,
    ) -> ControlFlow<()> {
        self.visit_component_reference_ctx(comp, ast::ComponentReferenceContext::AssignmentTarget)?;
        self.visit_expression(value)?;
        self.callbacks.on_assignment(comp, value, self.type_table);
        ControlFlow::Continue(())
    }

    fn visit_for_equation(
        &mut self,
        indices: &[ast::ForIndex],
        equations: &[Equation],
    ) -> ControlFlow<()> {
        self.visit_iterations(indices.iter(), |visitor| {
            visitor.visit_each(equations, Self::visit_equation)
        })
    }

    fn visit_if_statement(
        &mut self,
        blocks: &[ast::StatementBlock],
        otherwise: Option<&[Statement]>,
    ) -> ControlFlow<()> {
        self.visit_conditional(
            blocks
                .iter()
                .map(|block| (&block.cond, block.stmts.as_slice())),
            otherwise.unwrap_or_default(),
            |visitor, body| visitor.visit_each(body, Self::visit_statement),
        )
    }

    fn visit_for_statement(
        &mut self,
        indices: &[ast::ForIndex],
        statements: &[Statement],
    ) -> ControlFlow<()> {
        self.visit_iterations(indices.iter(), |visitor| {
            visitor.visit_each(statements, Self::visit_statement)
        })
    }

    fn visit_expr_function_call_ctx(
        &mut self,
        comp: &ComponentReference,
        args: &[Expression],
        ctx: ast::FunctionCallContext,
    ) -> ControlFlow<()> {
        // Equation/statement-form calls (`reinit(x, e)`, `assert(...)`) get
        // the same argument checks as expression-form calls.
        if matches!(
            ctx,
            ast::FunctionCallContext::Expression
                | ast::FunctionCallContext::Equation
                | ast::FunctionCallContext::Statement
        ) {
            self.visit_each(args, Self::visit_expression)?;
            self.callbacks.on_expression_function_call(
                comp,
                args,
                self.type_table,
                self.value_required,
            );
            return ControlFlow::Continue(());
        }
        ast::visitor::walk_expr_function_call_ctx_default(self, comp, args, ctx)
    }

    fn visit_expression(&mut self, expression: &Expression) -> ControlFlow<()> {
        if let Expression::ArrayIndex {
            base, subscripts, ..
        } = expression
        {
            self.visit_expression(base)?;
            let domains = self.callbacks.on_array_index(
                base,
                subscripts,
                self.value_required,
                self.type_table,
            );
            self.visit_indices(subscripts.iter(), &domains)?;
            self.callbacks.on_expression(expression, self.type_table);
            return ControlFlow::Continue(());
        }
        if let Expression::If {
            branches,
            else_branch,
            ..
        } = expression
        {
            self.visit_conditional(
                branches.iter().map(|(condition, body)| (condition, body)),
                else_branch.as_ref(),
                Self::visit_expression,
            )?;
            self.callbacks.on_expression(expression, self.type_table);
            return ControlFlow::Continue(());
        }
        if let Expression::FieldAccess { base, field, .. } = expression {
            self.visit_expression(base)?;
            self.callbacks.on_field_access(base, field, self.type_table);
            self.callbacks.on_expression(expression, self.type_table);
            return ControlFlow::Continue(());
        }
        if let Expression::ArrayComprehension {
            expr,
            indices,
            filter,
            ..
        } = expression
        {
            self.visit_iterations(indices.iter().rev(), |visitor| {
                visitor.visit_array_comprehension_body(expr, filter.as_deref())
            })?;
            self.callbacks.on_expression(expression, self.type_table);
            return ControlFlow::Continue(());
        }
        ast::visitor::walk_expression_default(self, expression)?;
        self.callbacks.on_expression(expression, self.type_table);
        ControlFlow::Continue(())
    }
}

pub(crate) fn walk_equations<C: TypeCheckTraversalCallbacks>(
    callbacks: &mut C,
    equations: &[Equation],
    type_table: &TypeTable,
) {
    let mut visitor = TypeCheckTraversal::new(callbacks, type_table);
    let _ = visitor.visit_each(equations, TypeCheckTraversal::visit_equation);
}

pub(crate) fn walk_equation<C: TypeCheckTraversalCallbacks>(
    callbacks: &mut C,
    equation: &Equation,
    type_table: &TypeTable,
) {
    let mut visitor = TypeCheckTraversal::new(callbacks, type_table);
    let _ = visitor.visit_equation(equation);
}

pub(crate) fn walk_statements<C: TypeCheckTraversalCallbacks>(
    callbacks: &mut C,
    statements: &[Statement],
    type_table: &TypeTable,
) {
    let mut visitor = TypeCheckTraversal::new(callbacks, type_table);
    let _ = visitor.visit_each(statements, TypeCheckTraversal::visit_statement);
}

pub(crate) fn walk_statement<C: TypeCheckTraversalCallbacks>(
    callbacks: &mut C,
    statement: &Statement,
    type_table: &TypeTable,
) {
    let mut visitor = TypeCheckTraversal::new(callbacks, type_table);
    let _ = visitor.visit_statement(statement);
}

pub(crate) fn walk_expression<C: TypeCheckTraversalCallbacks>(
    callbacks: &mut C,
    expression: &Expression,
    type_table: &TypeTable,
) {
    let mut visitor = TypeCheckTraversal::new(callbacks, type_table);
    let _ = visitor.visit_expression(expression);
}

/// Connection selections carry the original subscripts outside the body.
pub(crate) fn walk_endpoint_subscripts<C: TypeCheckTraversalCallbacks>(
    callbacks: &mut C,
    endpoint: &ComponentReference,
    domains: &[TypeId],
    types: &TypeTable,
) {
    let mut visitor = TypeCheckTraversal::new(callbacks, types);
    let _ = visitor.visit_indices(
        endpoint
            .parts
            .iter()
            .flat_map(|part| part.subs.iter().flatten()),
        domains,
    );
}
