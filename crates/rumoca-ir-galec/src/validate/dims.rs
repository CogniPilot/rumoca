//! Dimensionality analysis (S-2.13/S-2.14, S-3.1, trap T11): array
//! subscripts, declared dimensions, `size()` dimension arguments, and loop
//! bounds are constant scalar Integer expressions — references inside them
//! must be loop iterators (or the array operand of `size()`), calls must be
//! builtins, and signaling builtins are excluded (§3.2.6 L-2: statically
//! evaluated positions are applied at Production-Code-generation time,
//! where error signaling is not permitted); subscript counts must match the
//! declared dimensionality; literal subscripts must lie within literal
//! declared dimensions (the trivially decidable slice of §3.2.1(a) bounds
//! safety); block-level dimensions are Integer literals >= 1 (GAL-020);
//! derived dimensions `:` are legal only on function input parameters.
//!
//! Integer-typedness of these positions is the type analysis' job; this
//! module owns only the structural staticness rules, so no defect is
//! reported twice.

use crate::ast::{
    Condition, Dimension, Direction, Expression, ForLoop, FunctionCall, Reference, Spanned,
    Statement, VariableDeclaration,
};
use crate::diagnostic::{GalecError, PathSegment, TypeMismatchDetail};

use super::context::{
    BlockContext, BodyView, Callee, Cursor, FunctionScope, PartDims, lexeme, reference_parts,
    resolve, resolve_call,
};

pub(super) fn check(ctx: &BlockContext<'_>, diags: &mut Vec<GalecError>) {
    check_block_declarations(ctx, diags);
    for body in ctx.bodies() {
        let mut checker = DimChecker {
            ctx,
            scope: FunctionScope::new(&body),
            cursor: Cursor::for_body(ctx, &body),
            diags,
        };
        checker.declarations(&body);
        checker.statements(body.statements);
    }
}

/// Block-level (state entity and compartment entity) dimensions must be
/// Integer literals >= 1: no derived dimensions, no `size()`, no structural
/// parameters (S-2.13, GAL-020).
fn check_block_declarations(ctx: &BlockContext<'_>, diags: &mut Vec<GalecError>) {
    let block = PathSegment::Block(lexeme(&ctx.block.name));
    // Interface + protected entities: [Block, Variable].
    let flat = ctx
        .block
        .interface
        .iter()
        .map(|v| &v.decl)
        .chain(ctx.block.protected.iter().map(|e| &e.decl));
    for decl in flat {
        let location = crate::diagnostic::Location::at(vec![
            block.clone(),
            PathSegment::Variable(lexeme(&decl.name)),
        ]);
        check_declaration_dims(decl, &location, diags);
    }
    // Compartment entities are qualified `[Block, Compartment, Variable]`
    // (matching the name analysis) so `span_of` resolves the entity — a
    // `[Block, Variable]` path would mis-resolve to a same-named block
    // interface variable or fall back to the whole-block span (D11).
    for compartment in &ctx.block.compartments {
        let compartment_segment = PathSegment::Compartment(lexeme(&compartment.name));
        for entity in &compartment.entities {
            let location = crate::diagnostic::Location::at(vec![
                block.clone(),
                compartment_segment.clone(),
                PathSegment::Variable(lexeme(&entity.decl.name)),
            ]);
            check_declaration_dims(&entity.decl, &location, diags);
        }
    }
}

/// One block/compartment declaration's dimension checks against its resolved
/// `location`: block-level dims must be Integer literals >= 1 — no derived
/// dimensions, no `size()`, no structural parameters (S-2.13, GAL-020).
fn check_declaration_dims(
    decl: &VariableDeclaration,
    location: &crate::diagnostic::Location,
    diags: &mut Vec<GalecError>,
) {
    for dimension in &decl.dimensions {
        match dimension {
            Dimension::Derived => diags.push(GalecError::DerivedDimensionOutsideInput {
                location: location.clone(),
                name: lexeme(&decl.name),
            }),
            Dimension::Expr(Expression::Integer(size)) if *size >= 1 => {}
            Dimension::Expr(_) => diags.push(GalecError::BlockDimensionNotLiteral {
                location: location.clone(),
                name: lexeme(&decl.name),
            }),
        }
    }
}

/// An unknown rank differs from a known rank with one or more unknown
/// axes. For example, `[2, :]` still constrains the first dimension.
type Shape = Option<Vec<Option<i64>>>;

fn literal_shape(dimensions: &[Dimension]) -> Vec<Option<i64>> {
    dimensions
        .iter()
        .map(|dimension| match dimension {
            Dimension::Expr(Expression::Integer(n)) => Some(*n),
            _ => None,
        })
        .collect()
}

fn describe_shape(shape: &[Option<i64>]) -> String {
    let axes = shape
        .iter()
        .map(|n| n.map_or_else(|| ":".to_owned(), |size| size.to_string()))
        .collect::<Vec<_>>();
    format!("[{}]", axes.join(", "))
}

struct DimChecker<'a, 'd> {
    ctx: &'a BlockContext<'a>,
    scope: FunctionScope<'a>,
    cursor: Cursor,
    diags: &'d mut Vec<GalecError>,
}

impl<'a> DimChecker<'a, '_> {
    /// Function declarations: derived dimensions only on inputs (S-2.14);
    /// output/local dimension expressions must be static (`size()` of other
    /// parameters is the intended idiom).
    fn declarations(&mut self, body: &BodyView<'a>) {
        for parameter in body.parameters {
            let allow_derived = parameter.direction == Direction::Input;
            self.declaration_dims(&parameter.decl, allow_derived);
        }
        for local in body.locals {
            self.declaration_dims(local, false);
        }
    }

    fn declaration_dims(&mut self, decl: &'a VariableDeclaration, allow_derived: bool) {
        self.cursor.push(PathSegment::Local(lexeme(&decl.name)));
        for dimension in &decl.dimensions {
            match dimension {
                Dimension::Derived if allow_derived => {}
                Dimension::Derived => self.diags.push(GalecError::DerivedDimensionOutsideInput {
                    location: self.cursor.here(),
                    name: lexeme(&decl.name),
                }),
                Dimension::Expr(Expression::Integer(n)) if *n <= 0 => {
                    self.diags.push(GalecError::TypeMismatch {
                        location: self.cursor.here(),
                        detail: Box::new(TypeMismatchDetail {
                            context: format!("dimension of `{}`", lexeme(&decl.name)),
                            expected: "positive Integer".to_owned(),
                            found: n.to_string(),
                        }),
                    });
                }
                Dimension::Expr(expression) => {
                    self.check_static(expression, "declared dimension");
                }
            }
        }
        self.cursor.pop();
    }

    fn statements(&mut self, statements: &'a [Spanned<Statement>]) {
        for (index, statement) in statements.iter().enumerate() {
            self.cursor.push(PathSegment::Statement(index));
            self.statement(&statement.node);
            self.cursor.pop();
        }
    }

    fn statement(&mut self, statement: &'a Statement) {
        match statement {
            Statement::Assignment { target, value } => {
                self.reference(target);
                let given = self.expression(value);
                self.compare("assignment extents", self.reference_shape(target), given);
            }
            Statement::MultiAssignment { targets, call } => {
                for target in targets {
                    self.reference(target);
                }
                let outputs = self.call_shapes(call);
                for (target, shape) in targets.iter().zip(outputs) {
                    self.compare(
                        "multi-assignment extents",
                        self.reference_shape(target),
                        shape,
                    );
                }
            }
            Statement::Call(call) => {
                self.call_shapes(call);
            }
            Statement::If(if_statement) => self.if_statement(if_statement),
            Statement::For(for_loop) => self.for_loop(for_loop),
            Statement::Limit(targets) => self.limit(targets),
            Statement::Signal(_) => {}
        }
    }

    fn limit(&mut self, targets: &'a [crate::ast::LimitTarget]) {
        for target in targets {
            if let crate::ast::LimitTarget::Reference(reference) = target {
                self.reference(reference);
            }
        }
    }

    fn if_statement(&mut self, if_statement: &'a crate::ast::IfStatement) {
        if !if_statement.correlation_is_exact() {
            self.diags.push(GalecError::InvalidBoundedStoreCorrelation {
                location: self.cursor.here(),
            });
        }
        for (index, branch) in if_statement.branches.iter().enumerate() {
            self.cursor.push(PathSegment::Branch(index));
            self.condition(&branch.condition);
            self.statements(&branch.body);
            self.cursor.pop();
        }
        if let Some(else_body) = &if_statement.else_body {
            self.cursor.push(PathSegment::Else);
            self.statements(else_body);
            self.cursor.pop();
        }
    }

    fn condition(&mut self, condition: &'a Condition) {
        match condition {
            Condition::Expression(expression) => {
                self.expression(expression);
            }
            Condition::SignalCheck(check) => {
                if let Some(fallback) = &check.fallback {
                    self.expression(fallback);
                }
            }
        }
    }

    /// Prove direction only from an integer literal or a known extent.
    /// Derived dimensions, out-of-rank axes and unknown expressions fail closed.
    fn loop_bound(&self, expression: &'a Expression) -> Option<i64> {
        match expression {
            Expression::Integer(value) => Some(*value),
            Expression::Size { array, dimension } => {
                let Expression::Integer(axis) = dimension.as_ref() else {
                    return None;
                };
                let index = usize::try_from(*axis).ok()?.checked_sub(1)?;
                self.reference_shape(array)?.get(index).copied().flatten()
            }
            _ => None,
        }
    }

    /// Loop bounds are static; the loop's own iterator is not in scope for
    /// its bounds (outer iterators are).
    fn for_loop(&mut self, for_loop: &'a ForLoop) {
        self.check_static(&for_loop.start, "for-loop bound");
        if let Some(step) = &for_loop.step {
            self.check_static(step, "for-loop bound");
            // An implicit step always agrees with the bounds. For an
            // explicit step the checked subset requires a proof of direction.
            // Literal direction errors have the dedicated Beta 2 diagnostic.
            // A computed zero is also invalid in a static expression.
            if !matches!(step, Expression::Integer(_))
                && crate::static_integer::evaluate(step, &|_, _| None) == Some(0)
            {
                self.diags.push(GalecError::NonStaticExpression {
                    location: self.cursor.here(),
                    context: "for-loop step",
                    reason: "a zero step does not define an iteration range",
                });
            } else if !matches!((self.loop_bound(&for_loop.start), self.loop_bound(&for_loop.stop), step),
                (Some(a), Some(b), Expression::Integer(s))
                if ForLoop::iteration_step(a, b, Some(*s)).is_some())
            {
                self.diags.push(GalecError::InvalidLoopDirection {
                    location: self.cursor.here(),
                });
            }
        }
        self.check_static(&for_loop.stop, "for-loop bound");
        self.scope.push_iterator(for_loop.iterator.as_ref());
        self.statements(&for_loop.body);
        self.scope.pop_iterator();
    }

    // The type pass already reports rank errors. Compare only known
    // same-rank lengths here, preserving scalar arithmetic broadcasting.
    fn compare(&mut self, context: &str, expected: Shape, found: Shape) -> Shape {
        match (expected, found) {
            (Some(mut a), Some(b)) if a.len() == b.len() => {
                if a.iter()
                    .zip(&b)
                    .any(|(lhs, rhs)| matches!((lhs, rhs), (Some(x), Some(y)) if x != y))
                {
                    self.diags.push(GalecError::TypeMismatch {
                        location: self.cursor.here(),
                        detail: Box::new(TypeMismatchDetail {
                            context: context.to_owned(),
                            expected: describe_shape(&a),
                            found: describe_shape(&b),
                        }),
                    });
                    return None;
                }
                for (axis, other) in a.iter_mut().zip(b) {
                    *axis = axis.or(other);
                }
                Some(a)
            }
            (Some(a), Some(b)) if a.len() < b.len() => Some(b),
            (a, b) => a.or(b),
        }
    }

    fn reference_shape(&self, reference: &'a Reference) -> Shape {
        let resolved = resolve(self.ctx, &self.scope, reference).ok()?;
        let Some(part) = resolved.parts.last() else {
            return Some(Vec::new());
        };
        if part.part.subscripts.is_empty() {
            Some(literal_shape(part.dimensions))
        } else {
            Some(Vec::new())
        }
    }

    fn expression(&mut self, expression: &'a Expression) -> Shape {
        match expression {
            Expression::Bool(_) | Expression::Integer(_) | Expression::Real(_) => Some(Vec::new()),
            Expression::Ref(reference) | Expression::Neg(reference) => {
                self.reference(reference);
                self.reference_shape(reference)
            }
            Expression::Size { array, dimension } => {
                self.reference(array);
                self.check_static(dimension, "size() dimension argument");
                Some(Vec::new())
            }
            Expression::Call(call) => self.call_shapes(call).into_iter().next().flatten(),
            Expression::Paren(inner) | Expression::Not(inner) => self.expression(inner),
            Expression::If(if_expression) => {
                if !if_expression.correlation_is_exact() {
                    self.diags
                        .push(GalecError::InvalidBoundedSelectionCorrelation {
                            location: self.cursor.here(),
                        });
                }
                let mut shape = None;
                for (condition, value) in &if_expression.branches {
                    self.expression(condition);
                    let next = self.expression(value);
                    shape = self.compare("branch extents", shape, next);
                }
                let other = self.expression(&if_expression.else_value);
                self.compare("branch extents", shape, other)
            }
            Expression::Array(elements) => {
                let mut shape = None;
                for element in elements {
                    let next = self.expression(element);
                    shape = self.compare("array element extents", shape, next);
                }
                let mut shape = shape?;
                shape.insert(0, i64::try_from(elements.len()).ok());
                Some(shape)
            }
            Expression::Binary { lhs, rhs, .. } => {
                let left = self.expression(lhs);
                let right = self.expression(rhs);
                self.compare("operand extents", left, right)
            }
        }
    }

    fn call_shapes(&mut self, call: &'a FunctionCall) -> Vec<Shape> {
        let arguments = call
            .arguments
            .iter()
            .map(|arg| self.expression(arg))
            .collect::<Vec<_>>();
        match resolve_call(self.ctx, &call.function) {
            Some(Callee::User(function)) => self.user_call_shapes(&function.parameters, arguments),
            Some(Callee::Lifted { .. }) => {
                vec![arguments.into_iter().fold(None, |shape, next| {
                    self.compare("lifted argument extents", shape, next)
                })]
            }
            Some(Callee::Builtin(builtin)) => builtin
                .outputs
                .iter()
                .map(|output| output.ty.is_scalar().then(Vec::new))
                .collect(),
            None => vec![],
        }
    }

    fn user_call_shapes(
        &mut self,
        parameters: &[crate::ast::Parameter],
        arguments: Vec<Shape>,
    ) -> Vec<Shape> {
        let mut actual = arguments.into_iter();
        let mut outputs = Vec::new();
        for parameter in parameters {
            let shape = Some(literal_shape(&parameter.decl.dimensions));
            match parameter.direction {
                Direction::Input => {
                    self.compare("argument extents", shape, actual.next().flatten());
                }
                Direction::Output => outputs.push(shape),
            }
        }
        outputs
    }

    /// Check a reference's subscripts: each is static, their count is zero
    /// (whole entity) or exactly the declared dimensionality, and literal
    /// subscripts lie within literal declared dimensions.
    fn reference(&mut self, reference: &'a Reference) {
        for part in reference_parts(reference) {
            for subscript in &part.subscripts {
                self.check_static(subscript, "array subscript");
            }
        }
        // Resolution failures are reported by the type analysis.
        let Ok(resolved) = resolve(self.ctx, &self.scope, reference) else {
            return;
        };
        for part_dims in &resolved.parts {
            let found = part_dims.part.subscripts.len();
            if found != 0 && found != part_dims.dimensions.len() {
                self.diags.push(GalecError::SubscriptArity {
                    location: self.cursor.here(),
                    name: lexeme(&part_dims.part.name),
                    declared: part_dims.dimensions.len(),
                    found,
                });
                continue;
            }
            self.literal_bounds(part_dims);
        }
    }

    /// Bounds safety for statically proved literal arithmetic (1-based).
    /// General iterator- and function-dependent bounds still need refinement.
    fn literal_bounds(&mut self, part_dims: &PartDims<'a>) {
        let pairs = part_dims
            .part
            .subscripts
            .iter()
            .zip(part_dims.dimensions)
            .enumerate();
        for (position, (subscript, dimension)) in pairs {
            let Dimension::Expr(dimension) = dimension else {
                continue;
            };
            let (Some(index), Some(size)) = (
                crate::static_integer::evaluate(subscript, &|_, _| None),
                crate::static_integer::evaluate(dimension, &|_, _| None),
            ) else {
                continue;
            };
            if index < 1 || index > size {
                self.diags.push(GalecError::SubscriptOutOfBounds {
                    location: self.cursor.here(),
                    name: lexeme(&part_dims.part.name),
                    dimension: position + 1,
                    index,
                    size,
                });
            }
        }
    }

    /// References must be loop iterators (or live inside `size()`); calls
    /// must be builtins. Typing of the position is the type analysis' job.
    fn check_static(&mut self, expression: &'a Expression, context: &'static str) {
        match expression {
            Expression::Bool(_) | Expression::Integer(_) | Expression::Real(_) => {}
            Expression::Ref(reference) => self.static_reference(reference, context),
            Expression::Neg(reference) => self.static_reference(reference, context),
            Expression::Size { array, dimension } => {
                self.reference(array);
                self.check_static(dimension, context);
            }
            Expression::Call(call) => self.static_call(call, context),
            Expression::Paren(inner) | Expression::Not(inner) => {
                self.check_static(inner, context);
            }
            Expression::If(if_expression) => {
                for (condition, value) in &if_expression.branches {
                    self.check_static(condition, context);
                    self.check_static(value, context);
                }
                self.check_static(&if_expression.else_value, context);
            }
            Expression::Array(elements) => {
                for element in elements {
                    self.check_static(element, context);
                }
            }
            Expression::Binary { lhs, rhs, .. } => {
                self.check_static(lhs, context);
                self.check_static(rhs, context);
            }
        }
    }

    fn static_reference(&mut self, reference: &'a Reference, context: &'static str) {
        let is_iterator = match reference {
            Reference::Local(part) if part.subscripts.is_empty() => {
                self.scope.is_iterator(&lexeme(&part.name))
            }
            _ => false,
        };
        if !is_iterator {
            self.diags.push(GalecError::NonStaticExpression {
                location: self.cursor.here(),
                context,
                reason: "references must be loop iterators or the array operand of size()",
            });
        }
    }

    fn static_call(&mut self, call: &'a crate::ast::FunctionCall, context: &'static str) {
        match resolve_call(self.ctx, &call.function) {
            Some(Callee::User(_)) => self.diags.push(GalecError::NonStaticExpression {
                location: self.cursor.here(),
                context,
                reason: "calls must be builtins",
            }),
            // §3.2.6 L-2: statically-evaluated expressions are applied at
            // Production-Code-generation time, where error signaling is not
            // permitted — signaling builtins (`integer`, the linear
            // solvers) are excluded.
            Some(Callee::Builtin(builtin) | Callee::Lifted { base: builtin, .. })
                if !builtin.signals.is_empty() =>
            {
                self.diags.push(GalecError::NonStaticExpression {
                    location: self.cursor.here(),
                    context,
                    reason: "error-signaling builtins are not permitted in \
                             statically-evaluated expressions",
                });
            }
            // Unknown callees are reported by the type analysis.
            Some(Callee::Builtin(_) | Callee::Lifted { .. }) | None => {}
        }
        for argument in &call.arguments {
            self.check_static(argument, context);
        }
    }
}
