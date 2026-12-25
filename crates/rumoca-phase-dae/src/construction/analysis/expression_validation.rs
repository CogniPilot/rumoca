use super::super::function_shapes::ProvenValue;
use super::*;

#[derive(Clone, Copy)]
struct ExpressionValidator<'a> {
    /// Model-level shared calls: a read is validated as its call, in the
    /// read's own context.
    calls: &'a dyn rumoca_core::CallResultTable,
    roles: &'a HashMap<VarName, PlannedRole>,
    states: &'a HashSet<VarName>,
    binders: &'a HashSet<VarName>,
    source_comprehension_binders: Option<&'a HashSet<rumoca_core::DefId>>,
    generated_comprehension_binders: Option<&'a HashSet<VarName>>,
    record_array_fields: Option<&'a RecordArrayFieldPlans>,
    /// Exact literal-name and enumeration-declaration evidence for scopes that
    /// validate expressions retained outside the ordinary Flat equation rows.
    /// A catalog spelling alone is never enough to admit such a reference.
    enumeration_literals: Option<&'a ShapeEnvironment>,
    /// Translation-time values this scope proves. Model scope carries settled
    /// evaluable parameters; a value-proven function specialization additionally
    /// carries the input values that identify that specialization. Only the
    /// compact-range rule of MLS §10.4.1 reads this, and only to decide whether a
    /// non-literal bound is nevertheless settled at translation time.
    values: Option<&'a ShapeEnvironment>,
    /// Which event context, if any, evaluates this expression.
    when_clause: PreContext,
}

/// The contexts that decide whether `pre()` may name a continuous coordinate.
///
/// MLS §3.7.5 lets `pre(v)` name a continuous-time `v` only where the read is
/// itself a discrete-time expression. An unclocked when-clause body is that
/// context: it runs at an event instant, where the left limit `v(t^pre)`
/// exists. Nothing else is — see the per-variant notes.
#[derive(Clone, Copy, PartialEq, Eq)]
pub(super) enum PreContext {
    /// A continuous equation, or a when-clause's own activation condition.
    ///
    /// The activation condition decides whether the event happens, so it is not
    /// yet inside the event it guards and has no left limit to read.
    Continuous,
    /// The body of an unclocked (event-driven) when-clause.
    WhenBody,
    /// The body of a clocked when-clause (MLS §16 clock partition).
    ///
    /// A clock partition has no continuous-time left limit of its own: MLS
    /// §16.5/§16.8.1 give it `previous()` over its own clocked coordinates, and
    /// a continuous value enters the partition only through `sample()`. OMC
    /// rejects `pre()` of a continuous coordinate here for the same reason.
    ClockedWhenBody,
}

impl PreContext {
    /// Whether this context defines the left limit of a continuous coordinate.
    const fn admits_continuous_pre(self) -> bool {
        matches!(self, Self::WhenBody)
    }
}

pub(super) fn validate_expression(
    calls: &dyn rumoca_core::CallResultTable,
    expression: &Expression,
    roles: &HashMap<VarName, PlannedRole>,
    states: &HashSet<VarName>,
) -> Result<(), ToDaeError> {
    validate_expression_in_context(calls, expression, roles, states, PreContext::Continuous)
}

/// Validate an expression a when-clause body evaluates.
///
/// `clocked` selects the MLS §16 partition rule: a clocked body keeps the
/// continuous `pre()` rejection because its coordinates have no continuous-time
/// left limit.
///
/// A when-clause body is retained outside the ordinary Flat equation rows, so
/// it is one of the scopes that must carry `enumeration_literals`: MLS §4.9.5
/// makes `E.lit` an ordinary value expression, and the roles this scope reads
/// must be the *expression* roles that catalog those literals. Passing the
/// coordinate-only roles instead is what made `mode = Mode.Armed` inside a
/// `when` fail with `ED008` while the same literal in a plain equation
/// resolved.
pub(super) fn validate_when_expression(
    calls: &dyn rumoca_core::CallResultTable,
    expression: &Expression,
    roles: &HashMap<VarName, PlannedRole>,
    states: &HashSet<VarName>,
    clocked: bool,
    model_values: &ShapeEnvironment,
) -> Result<(), ToDaeError> {
    // The body reads the same model scope as a plain equation, so a range
    // bound such as `1:n` over a settled parameter is proven the same way.
    let binders = HashSet::new();
    ExpressionValidator {
        calls,
        source_comprehension_binders: None,
        generated_comprehension_binders: None,
        roles,
        states,
        binders: &binders,
        record_array_fields: None,
        enumeration_literals: Some(model_values),
        values: Some(model_values),
        when_clause: when_body_context(clocked),
    }
    .validate(expression)
}

/// The `pre()` context of a when-clause body with the given clock ownership.
pub(super) const fn when_body_context(clocked: bool) -> PreContext {
    if clocked {
        PreContext::ClockedWhenBody
    } else {
        PreContext::WhenBody
    }
}

fn validate_expression_in_context(
    calls: &dyn rumoca_core::CallResultTable,
    expression: &Expression,
    roles: &HashMap<VarName, PlannedRole>,
    states: &HashSet<VarName>,
    when_clause: PreContext,
) -> Result<(), ToDaeError> {
    validate_expression_in_context_with_literals(
        calls,
        expression,
        roles,
        states,
        when_clause,
        None,
    )
}

pub(super) fn validate_expression_in_context_with_literals(
    calls: &dyn rumoca_core::CallResultTable,
    expression: &Expression,
    roles: &HashMap<VarName, PlannedRole>,
    states: &HashSet<VarName>,
    when_clause: PreContext,
    enumeration_literals: Option<&ShapeEnvironment>,
) -> Result<(), ToDaeError> {
    let binders = HashSet::new();
    ExpressionValidator {
        calls,
        source_comprehension_binders: None,
        generated_comprehension_binders: None,
        roles,
        states,
        binders: &binders,
        record_array_fields: None,
        enumeration_literals,
        values: None,
        when_clause,
    }
    .validate(expression)
}

/// Validate an expression inside a value-proven function specialization.
///
/// The specialization's environment is what lets MLS §10.4.1's compact-range
/// rule accept `1:integer(m/2)`: the bound is not a literal token, but this
/// scope settles it at translation time.
pub(super) fn validate_specialized_expression(
    calls: &dyn rumoca_core::CallResultTable,
    expression: &Expression,
    roles: &HashMap<VarName, PlannedRole>,
    values: &ShapeEnvironment,
) -> Result<(), ToDaeError> {
    let binders = HashSet::new();
    let states = HashSet::new();
    ExpressionValidator {
        calls,
        source_comprehension_binders: None,
        generated_comprehension_binders: None,
        roles,
        states: &states,
        binders: &binders,
        record_array_fields: values.record_array_fields(),
        enumeration_literals: Some(values),
        values: Some(values),
        when_clause: PreContext::Continuous,
    }
    .validate(expression)
}

/// Validate an expression a model algorithm statement evaluates: a field of an
/// array-of-records element reads the coordinate or member projection its
/// record-array field plan proves, exactly as in a model equation.
pub(super) fn validate_model_algorithm_expression(
    calls: &dyn rumoca_core::CallResultTable,
    expression: &Expression,
    roles: &HashMap<VarName, PlannedRole>,
    states: &HashSet<VarName>,
    model_values: &ShapeEnvironment,
) -> Result<(), ToDaeError> {
    let binders = HashSet::new();
    ExpressionValidator {
        calls,
        source_comprehension_binders: None,
        generated_comprehension_binders: None,
        roles,
        states,
        binders: &binders,
        record_array_fields: model_values.record_array_fields(),
        enumeration_literals: None,
        values: None,
        when_clause: PreContext::Continuous,
    }
    .validate(expression)
}

/// Validate a model-algorithm range with the same translation-time value proof
/// used by model equation ranges.
///
/// Model algorithms remain structured in Flat IR, so an evaluable parameter can
/// still spell a bound such as `1:n` here. The model shape environment contains
/// only parameter values settled during DAE construction; an initialization-owned
/// parameter therefore remains unproved and reaches the ordinary range rejection.
pub(super) fn validate_model_algorithm_range(
    calls: &dyn rumoca_core::CallResultTable,
    expression: &Expression,
    roles: &HashMap<VarName, PlannedRole>,
    states: &HashSet<VarName>,
    model_values: &ShapeEnvironment,
) -> Result<(), ToDaeError> {
    let binders = HashSet::new();
    ExpressionValidator {
        calls,
        source_comprehension_binders: None,
        generated_comprehension_binders: None,
        roles,
        states,
        binders: &binders,
        record_array_fields: None,
        enumeration_literals: Some(model_values),
        values: Some(model_values),
        when_clause: PreContext::Continuous,
    }
    .validate(expression)
}

/// Validate subscripts inside a value-proven function specialization.
pub(super) fn validate_specialized_subscripts(
    calls: &dyn rumoca_core::CallResultTable,
    subscripts: &[Subscript],
    roles: &HashMap<VarName, PlannedRole>,
    values: &ShapeEnvironment,
) -> Result<(), ToDaeError> {
    let binders = HashSet::new();
    let states = HashSet::new();
    ExpressionValidator {
        calls,
        source_comprehension_binders: None,
        generated_comprehension_binders: None,
        roles,
        states: &states,
        binders: &binders,
        record_array_fields: None,
        enumeration_literals: Some(values),
        values: Some(values),
        when_clause: PreContext::Continuous,
    }
    .validate_subscripts(subscripts)
}

#[cfg(test)]
pub(super) fn validate_expression_with_record_array_fields(
    calls: &dyn rumoca_core::CallResultTable,
    expression: &Expression,
    roles: &HashMap<VarName, PlannedRole>,
    states: &HashSet<VarName>,
    fields: &RecordArrayFieldPlans,
) -> Result<(), ToDaeError> {
    let binders = HashSet::new();
    ExpressionValidator {
        calls,
        source_comprehension_binders: None,
        generated_comprehension_binders: None,
        roles,
        states,
        binders: &binders,
        record_array_fields: Some(fields),
        enumeration_literals: None,
        values: None,
        when_clause: PreContext::Continuous,
    }
    .validate(expression)
}

pub(super) fn validate_model_expression_with_record_array_fields(
    calls: &dyn rumoca_core::CallResultTable,
    expression: &Expression,
    roles: &HashMap<VarName, PlannedRole>,
    states: &HashSet<VarName>,
    fields: &RecordArrayFieldPlans,
    model_values: &ShapeEnvironment,
) -> Result<(), ToDaeError> {
    let binders = HashSet::new();
    ExpressionValidator {
        calls,
        source_comprehension_binders: None,
        generated_comprehension_binders: None,
        roles,
        states,
        binders: &binders,
        record_array_fields: Some(fields),
        enumeration_literals: Some(model_values),
        values: Some(model_values),
        when_clause: PreContext::Continuous,
    }
    .validate(expression)
}

pub(super) fn validate_expression_scoped_with_record_array_fields(
    calls: &dyn rumoca_core::CallResultTable,
    expression: &Expression,
    roles: &HashMap<VarName, PlannedRole>,
    states: &HashSet<VarName>,
    binders: &HashSet<VarName>,
    fields: &RecordArrayFieldPlans,
    model_values: &ShapeEnvironment,
) -> Result<(), ToDaeError> {
    ExpressionValidator {
        calls,
        source_comprehension_binders: None,
        generated_comprehension_binders: None,
        roles,
        states,
        binders,
        record_array_fields: Some(fields),
        enumeration_literals: Some(model_values),
        values: Some(model_values),
        when_clause: PreContext::Continuous,
    }
    .validate(expression)
}

impl<'a> ExpressionValidator<'a> {
    fn validate(self, expression: &Expression) -> Result<(), ToDaeError> {
        let span = expression_span(expression)?;
        match expression {
            Expression::Binary { op, lhs, rhs, .. } => {
                validate_binary_operator(op, span)?;
                self.validate(lhs)?;
                self.validate(rhs)
            }
            Expression::Unary { op, rhs, .. } => {
                validate_unary_operator(op, span)?;
                self.validate(rhs)
            }
            Expression::VarRef {
                name, subscripts, ..
            } => self.validate_reference(name, subscripts, span),
            // MLS §10.3.1 and §12.9: the extent of an external output is known
            // before the callee writes its elements. Use the same specialization
            // proof as lowering; every ordinary value read still needs a role.
            Expression::BuiltinCall {
                function: BuiltinFunction::Size,
                args,
                ..
            } if matches!(args.as_slice(), [Expression::VarRef { subscripts, .. }, _] if subscripts.is_empty())
                && self.values.is_some_and(|scope| {
                    scope.is_specialization() && scope.proven_extent(expression).is_some()
                }) =>
            {
                self.validate(&args[1])
            }
            Expression::BuiltinCall { function, args, .. } => {
                self.validate_builtin(*function, args, span)
            }
            Expression::Literal { .. } => Ok(()),
            Expression::If {
                branches,
                else_branch,
                ..
            } => self.validate_conditional(branches, else_branch, span),
            Expression::FunctionCall { args, .. } => self.validate_call_arguments(args),
            Expression::StringConversion { value, format, .. } => {
                self.validate(value)?;
                for operand in format.operands() {
                    self.validate(operand)?;
                }
                Ok(())
            }
            Expression::Array { elements, .. } => self.validate_array(elements, span),
            Expression::Range {
                start, step, end, ..
            } => self.validate_range(expression, start, step.as_deref(), end, span),
            Expression::Index {
                base, subscripts, ..
            } => {
                self.validate(base)?;
                self.validate_subscripts(subscripts)
            }
            Expression::ArrayComprehension {
                expr,
                indices,
                filter,
                ..
            } => self.validate_array_comprehension(expr, indices, filter.as_deref(), span),
            Expression::FieldAccess { .. } => self.validate_field_access(expression, span),
            Expression::Tuple { .. } => Err(ToDaeError::unsupported_flat(
                "aggregate expression",
                "tuple lowering requires its typed semantic owner",
                span,
            )),
            Expression::Empty { .. } => Err(ToDaeError::unsupported_flat(
                "empty expression",
                "an absent semantic value cannot enter canonical DAE",
                span,
            )),
            Expression::CallResult { id, span } => match self.calls.call_result(*id) {
                Some(call) => self.validate(call),
                None => Err(ToDaeError::internal(format!(
                    "a shared-call read names no entry ({id:?} at {span:?})"
                ))),
            },
        }
    }

    fn validate_reference(
        self,
        name: &rumoca_core::Reference,
        subscripts: &[Subscript],
        span: Span,
    ) -> Result<(), ToDaeError> {
        let is_source_binder = name.target_def_id().is_some_and(|id| {
            self.source_comprehension_binders
                .is_some_and(|scope| scope.contains(&id))
        });
        let is_generated_binder = name.is_generated()
            && self
                .generated_comprehension_binders
                .is_some_and(|scope| scope.contains(name.var_name()));
        let is_binder =
            is_source_binder || is_generated_binder || self.binders.contains(name.var_name());
        let role = self.roles.get(name.var_name());
        let unresolved = name.as_str() != "time" && role.is_none() && !is_binder;
        let forged_enumeration_literal = matches!(role, Some(PlannedRole::EnumerationLiteral))
            && self
                .enumeration_literals
                .is_some_and(|catalog| !catalog.is_enumeration_literal(name));
        if unresolved || forged_enumeration_literal {
            return Err(ToDaeError::unresolved_reference(name.as_str(), span));
        }
        if is_binder && !subscripts.is_empty() {
            return Err(ToDaeError::unsupported_flat(
                "structured-domain binder",
                "a domain binder is a scalar Integer coordinate and cannot be subscripted",
                span,
            ));
        }
        self.validate_subscripts(subscripts)
    }

    /// MLS §10.4.1 / §10.4.3: a compact range is either a numeric range whose
    /// bounds are settled at translation time or an enumeration range whose two
    /// bounds are literals of one enumeration type. Planned roles carry "is an
    /// enumeration literal" and the reference identities carry "declared by the
    /// same enumeration type", so neither answer comes from a rendered name.
    ///
    /// "Settled" is either a literal or a bound the current translation-time
    /// value environment folds. For an Integer range each bound is proven as an
    /// exact extent; in model scope that includes evaluable parameters and MLS
    /// §12.2 additionally lets a function specialization settle a bound such as
    /// `1:integer(m/2)` from its input `m`. When the range type promotes to Real
    /// (`0 + d:d:1`), MLS §10.4.3 makes the cardinality a floating-point
    /// quotient the Integer extent rules do not decompose, so the whole range is
    /// admitted exactly when the same evaluator the lowering uses folds it to a
    /// settled array; the colon-local shape proof sizes from that identical fold.
    fn validate_range(
        self,
        range: &Expression,
        start: &Expression,
        step: Option<&Expression>,
        end: &Expression,
        span: Span,
    ) -> Result<(), ToDaeError> {
        let is_enumeration_literal = |name: &rumoca_core::Reference| {
            matches!(
                self.roles.get(name.var_name()),
                Some(PlannedRole::EnumerationLiteral)
            )
        };
        if enumeration_range_type(start, step, end, &is_enumeration_literal).is_some() {
            return Ok(());
        }
        if has_enumeration_range_bound(start, end, &is_enumeration_literal) {
            return Err(ToDaeError::unsupported_flat(
                "enumeration range",
                "an enumeration compact range requires both bounds to be literals of the same \
                 enumeration type and no step",
                span,
            ));
        }
        let integer_bounds = self.require_static_integer_range_bounds(start, step, end);
        if integer_bounds.is_ok() {
            return Ok(());
        }
        if self
            .values
            .is_some_and(|values| values.folds_to_settled_array(range))
        {
            return Ok(());
        }
        integer_bounds
    }

    fn require_static_integer_range_bounds(
        self,
        start: &Expression,
        step: Option<&Expression>,
        end: &Expression,
    ) -> Result<(), ToDaeError> {
        self.require_static_bound(start, "range start")?;
        if let Some(step) = step {
            self.require_static_bound(step, "range step")?;
        }
        self.require_static_bound(end, "range end")
    }

    fn require_static_bound(self, bound: &Expression, owner: &str) -> Result<(), ToDaeError> {
        if self
            .values
            .is_some_and(|values| values.proven_extent(bound).is_some())
        {
            return Ok(());
        }
        require_integer_literal(self.calls, bound, owner).map(|_| ())
    }

    fn validate_field_access(self, expression: &Expression, span: Span) -> Result<(), ToDaeError> {
        let Some(fields) = self.record_array_fields else {
            return Err(unsupported_record_field(expression, span));
        };
        if fields.function_result(expression).is_some() {
            let Expression::FieldAccess { base, .. } = expression else {
                unreachable!("function-result plans are keyed only by field access")
            };
            return self.validate(base);
        }
        if let Some(plan) = fields.get(expression) {
            return match plan {
                RecordArrayFieldPlan::MaterializedCoordinate { .. } => Ok(()),
                RecordArrayFieldPlan::Projection { subscripts, .. } => {
                    self.validate_subscripts(subscripts)
                }
            };
        }
        if fields.structural(expression).is_some() {
            let Expression::FieldAccess { base, .. } = expression else {
                unreachable!("structural field plans are keyed only by field access")
            };
            self.validate(base)
        } else {
            Err(unsupported_record_field(expression, span))
        }
    }
}

fn unsupported_record_field(expression: &Expression, span: Span) -> ToDaeError {
    let detail = match expression {
        Expression::FieldAccess { field, .. } => format!(
            "record field `{field}` read here selects no record-array coordinate, member \
             projection or declared record field of its base"
        ),
        _ => "record-field lowering requires its typed semantic owner".to_string(),
    };
    ToDaeError::unsupported_flat("aggregate expression", detail, span)
}

pub(super) fn validate_binary_operator(op: &OpBinary, span: Span) -> Result<(), ToDaeError> {
    if matches!(
        op,
        OpBinary::Add
            | OpBinary::Sub
            | OpBinary::Mul
            | OpBinary::Div
            | OpBinary::Eq
            | OpBinary::Neq
            | OpBinary::Lt
            | OpBinary::Le
            | OpBinary::Gt
            | OpBinary::Ge
            | OpBinary::And
            | OpBinary::Or
            | OpBinary::Exp
            | OpBinary::ExpElem
            | OpBinary::AddElem
            | OpBinary::SubElem
            | OpBinary::MulElem
            | OpBinary::DivElem
    ) {
        return Ok(());
    }
    Err(ToDaeError::unsupported_flat(
        "binary operator",
        format!("operator `{op}` has no scalar canonical DAE operation"),
        span,
    ))
}

pub(super) fn validate_unary_operator(op: &OpUnary, span: Span) -> Result<(), ToDaeError> {
    if matches!(
        op,
        OpUnary::Minus | OpUnary::Plus | OpUnary::Not | OpUnary::DotMinus | OpUnary::DotPlus
    ) {
        return Ok(());
    }
    Err(ToDaeError::unsupported_flat(
        "unary operator",
        format!("operator `{op}` has no scalar canonical DAE operation"),
        span,
    ))
}

impl ExpressionValidator<'_> {
    fn validate_conditional(
        self,
        branches: &[(Expression, Expression)],
        else_branch: &Expression,
        span: Span,
    ) -> Result<(), ToDaeError> {
        if branches.is_empty() {
            return Err(ToDaeError::unsupported_flat(
                "if expression",
                "a conditional expression requires at least one condition branch",
                span,
            ));
        }
        // A structural selection (SPEC_0040 DAE-C22) is folded at translation:
        // the arms it never selects are not part of the canonical DAE, so only
        // the arms lowering can reach are validated.
        let selection = self
            .values
            .filter(|values| values.is_structural_selection(span));
        for (condition, value) in branches {
            self.validate(condition)?;
            match selection.and_then(|values| values.proven_value(condition)) {
                Some(ProvenValue::Boolean(false)) => {}
                Some(ProvenValue::Boolean(true)) => return self.validate(value),
                _ => self.validate(value)?,
            }
        }
        self.validate(else_branch)
    }

    fn validate_call_arguments(self, arguments: &[Expression]) -> Result<(), ToDaeError> {
        for argument in arguments {
            if matches!(
                argument,
                Expression::Array {
                    elements,
                    ..
                } if elements.is_empty()
            ) {
                require_span(expression_span(argument)?, "empty function argument")?;
            } else {
                self.validate(argument)?;
            }
        }
        Ok(())
    }

    fn validate_array(self, elements: &[Expression], span: Span) -> Result<(), ToDaeError> {
        if elements.is_empty() {
            return Err(ToDaeError::unsupported_flat(
                "empty array",
                "an empty array needs an explicit checked element type",
                span,
            ));
        }
        for element in elements {
            self.validate(element)?;
        }
        Ok(())
    }

    fn validate_builtin(
        self,
        function: BuiltinFunction,
        arguments: &[Expression],
        span: Span,
    ) -> Result<(), ToDaeError> {
        if function == BuiltinFunction::Der {
            return self.validate_derivative(arguments, span);
        }
        if function == BuiltinFunction::Pre {
            return self.validate_pre(arguments, span);
        }
        if matches!(function, BuiltinFunction::Edge | BuiltinFunction::Change) {
            return self.validate_history_operator(function, arguments, span);
        }
        if function == BuiltinFunction::Initial {
            return if arguments.is_empty() {
                Ok(())
            } else {
                Err(ToDaeError::unsupported_runtime_operator(
                    function.name(),
                    "initial() takes no arguments",
                    span,
                ))
            };
        }
        if function == BuiltinFunction::Terminal {
            return if arguments.is_empty() {
                Ok(())
            } else {
                Err(ToDaeError::unsupported_runtime_operator(
                    function.name(),
                    "terminal() takes no arguments",
                    span,
                ))
            };
        }
        if matches!(
            function,
            BuiltinFunction::Interval | BuiltinFunction::FirstTick
        ) {
            if arguments.len() > 1 {
                return Err(ToDaeError::unsupported_runtime_operator(
                    function.name(),
                    "interval accepts at most one inference operand",
                    span,
                ));
            }
            return arguments
                .first()
                .map_or(Ok(()), |argument| self.validate(argument));
        }
        if matches!(function, BuiltinFunction::Hold | BuiltinFunction::Previous) {
            return self.validate_clocked_unary(function, arguments, span);
        }
        if function == BuiltinFunction::SemiLinear {
            return self.validate_semi_linear(arguments, span);
        }
        if !is_supported_builtin(function) {
            return Err(ToDaeError::unsupported_runtime_operator(
                function.name(),
                "no checked canonical owner exists for this operator in the active lowering slice",
                span,
            ));
        }
        for argument in arguments {
            self.validate(argument)?;
        }
        Ok(())
    }

    /// MLS §3.7.4.5 `semiLinear(x, positiveSlope, negativeSlope)`.
    ///
    /// The operator has a fixed three-operand contract; construction turns it
    /// into the checked conditional `if x >= 0 then positiveSlope*x else
    /// negativeSlope*x`, so every operand must itself be a lowerable
    /// expression.
    fn validate_semi_linear(self, arguments: &[Expression], span: Span) -> Result<(), ToDaeError> {
        let [x, positive_slope, negative_slope] = arguments else {
            return Err(ToDaeError::unsupported_runtime_operator(
                BuiltinFunction::SemiLinear.name(),
                "semiLinear takes exactly an operand and its positive and negative slopes",
                span,
            ));
        };
        self.validate(x)?;
        self.validate(positive_slope)?;
        self.validate(negative_slope)
    }

    fn validate_clocked_unary(
        self,
        function: BuiltinFunction,
        arguments: &[Expression],
        span: Span,
    ) -> Result<(), ToDaeError> {
        let [argument] = arguments else {
            return Err(ToDaeError::unsupported_runtime_operator(
                function.name(),
                "the checked clocked operator requires exactly one operand",
                span,
            ));
        };
        if function == BuiltinFunction::Previous {
            let Some((name, subscripts)) = derivative_reference(argument) else {
                return Err(invalid_reference_builtin("previous", function.name(), span));
            };
            if !matches!(
                self.roles.get(name.var_name()),
                Some(PlannedRole::DiscreteReal | PlannedRole::DiscreteValue)
            ) {
                return Err(ToDaeError::unsupported_flat(
                    "previous expression",
                    "previous(...) must name a discrete coordinate",
                    span,
                ));
            }
            return self.validate_subscripts(subscripts);
        }
        self.validate(argument)
    }

    fn validate_derivative(self, arguments: &[Expression], span: Span) -> Result<(), ToDaeError> {
        let [argument] = arguments else {
            return Err(invalid_reference_builtin("derivative", "der", span));
        };
        let Some((name, subscripts)) = derivative_reference(argument) else {
            return Err(invalid_reference_builtin("derivative", "der", span));
        };
        if !self.states.contains(name.var_name()) {
            return Err(ToDaeError::unsupported_flat(
                "derivative expression",
                "der(...) target is not a state coordinate",
                span,
            ));
        }
        self.validate_subscripts(subscripts)
    }

    /// Validate the reference grammar shared by MLS §3.7.5 `edge`/`change`.
    ///
    /// [`analyze_history_operators`] issues the exact runtime/type certificate
    /// consumed by construction. This local boundary additionally keeps every
    /// expression-validation scope fail-closed and validates subscript bodies.
    fn validate_history_operator(
        self,
        function: BuiltinFunction,
        arguments: &[Expression],
        span: Span,
    ) -> Result<(), ToDaeError> {
        let [argument] = arguments else {
            return Err(invalid_reference_builtin(
                "history operator",
                function.name(),
                span,
            ));
        };
        let Some((name, subscripts)) = derivative_reference(argument) else {
            return Err(invalid_reference_builtin(
                "history operator",
                function.name(),
                span,
            ));
        };
        if !matches!(
            self.roles.get(name.var_name()),
            Some(PlannedRole::DiscreteReal | PlannedRole::DiscreteValue)
        ) {
            return Err(ToDaeError::unsupported_flat(
                format!("{} expression", function.name()),
                format!("{}(...) must name a discrete coordinate", function.name()),
                span,
            ));
        }
        self.validate_subscripts(subscripts)
    }

    /// MLS §3.7.5 `pre(y)`: the left limit `y(t^pre)`.
    ///
    /// A discrete coordinate carries its event history everywhere, so `pre()`
    /// of one is accepted in any context. A continuous-time coordinate has a
    /// left limit only at an event instant, and MLS §3.7.5 correspondingly
    /// requires the `pre()` read to be a discrete-time expression: inside a
    /// when-clause body the read is one, outside it there is no event to take
    /// the limit at. `Modelica.Blocks.Math.Mean` is the canonical shape — its
    /// `when sample(...) then y_last = f*pre(x); reinit(x, 0); end when;` reads
    /// the integrator state accumulated up to the tick.
    ///
    /// Two forms are rejected at this typed boundary rather than accepted
    /// without the event-entry semantics they require:
    ///
    /// * `pre()` of a continuous `input` — OMC accepts it; rumoca has no
    ///   event-entry lane for an externally driven coordinate.
    /// * `pre()` of a continuous coordinate in a when-*statement* of an
    ///   algorithm section — OMC accepts it;
    ///   `model_algorithm_statements.rs` still validates statement values with
    ///   the continuous-context validator, so the read is rejected there.
    fn validate_pre(self, arguments: &[Expression], span: Span) -> Result<(), ToDaeError> {
        let [argument] = arguments else {
            return Err(invalid_reference_builtin("pre", "pre", span));
        };
        let Some((name, subscripts)) = derivative_reference(argument) else {
            return Err(invalid_reference_builtin("pre", "pre", span));
        };
        match self.roles.get(name.var_name()) {
            Some(PlannedRole::DiscreteReal | PlannedRole::DiscreteValue) => {}
            Some(PlannedRole::State | PlannedRole::Algebraic | PlannedRole::Output)
                if self.when_clause.admits_continuous_pre() => {}
            Some(PlannedRole::State | PlannedRole::Algebraic | PlannedRole::Output)
                if self.when_clause == PreContext::ClockedWhenBody =>
            {
                return Err(ToDaeError::unsupported_flat(
                    "pre expression",
                    format!(
                        "pre(`{name}`) names a continuous coordinate inside a clocked \
                         when-clause; MLS §16.5 gives a clock partition `previous()` over its \
                         own clocked coordinates and admits a continuous value only through \
                         `sample()`"
                    ),
                    span,
                ));
            }
            Some(PlannedRole::State | PlannedRole::Algebraic | PlannedRole::Output) => {
                return Err(ToDaeError::unsupported_flat(
                    "pre expression",
                    format!(
                        "pre(`{name}`) names a continuous coordinate where the read is not a \
                         discrete-time expression; MLS §3.7.5 defines its left limit only \
                         inside a when-clause body"
                    ),
                    span,
                ));
            }
            Some(PlannedRole::Input) => {
                return Err(ToDaeError::unsupported_flat(
                    "pre expression",
                    format!(
                        "pre(`{name}`) names an external input coordinate; the canonical DAE \
                         has no event-entry history lane for a value the host drives"
                    ),
                    span,
                ));
            }
            _ => {
                return Err(ToDaeError::unsupported_flat(
                    "pre expression",
                    "pre(...) must name a discrete coordinate",
                    span,
                ));
            }
        }
        self.validate_subscripts(subscripts)
    }
}

fn invalid_reference_builtin(section: &str, name: &str, span: Span) -> ToDaeError {
    ToDaeError::unsupported_flat(
        format!("{section} expression"),
        format!("{name}(...) must have exactly one resolved variable-reference operand"),
        span,
    )
}

fn is_supported_builtin(function: BuiltinFunction) -> bool {
    matches!(
        function,
        BuiltinFunction::Abs
            | BuiltinFunction::Sign
            | BuiltinFunction::Sqrt
            | BuiltinFunction::Div
            | BuiltinFunction::Mod
            | BuiltinFunction::Rem
            | BuiltinFunction::Floor
            | BuiltinFunction::Ceil
            | BuiltinFunction::Integer
            | BuiltinFunction::Sin
            | BuiltinFunction::Cos
            | BuiltinFunction::Tan
            | BuiltinFunction::Asin
            | BuiltinFunction::Acos
            | BuiltinFunction::Atan
            | BuiltinFunction::Atan2
            | BuiltinFunction::Sinh
            | BuiltinFunction::Cosh
            | BuiltinFunction::Tanh
            | BuiltinFunction::Exp
            | BuiltinFunction::Log
            | BuiltinFunction::Log10
            | BuiltinFunction::Smooth
            | BuiltinFunction::NoEvent
            | BuiltinFunction::Homotopy
            | BuiltinFunction::Min
            | BuiltinFunction::Max
            | BuiltinFunction::Sum
            | BuiltinFunction::Product
            | BuiltinFunction::Size
            | BuiltinFunction::Zeros
            | BuiltinFunction::Ones
            | BuiltinFunction::Fill
            | BuiltinFunction::Linspace
            | BuiltinFunction::Identity
            | BuiltinFunction::Vector
            | BuiltinFunction::Cat
            | BuiltinFunction::Transpose
            | BuiltinFunction::Diagonal
            | BuiltinFunction::OuterProduct
            | BuiltinFunction::Skew
            | BuiltinFunction::Cross
            | BuiltinFunction::Sample
            | BuiltinFunction::Clock
            | BuiltinFunction::Hold
            | BuiltinFunction::Previous
            | BuiltinFunction::Interval
            | BuiltinFunction::FirstTick
            | BuiltinFunction::SubSample
            | BuiltinFunction::SuperSample
            | BuiltinFunction::ShiftSample
            | BuiltinFunction::BackSample
            | BuiltinFunction::NoClock
            | BuiltinFunction::Delay
    )
}

pub(super) fn validate_subscripts_scoped(
    calls: &dyn rumoca_core::CallResultTable,
    subscripts: &[Subscript],
    roles: &HashMap<VarName, PlannedRole>,
    states: &HashSet<VarName>,
    binders: &HashSet<VarName>,
) -> Result<(), ToDaeError> {
    ExpressionValidator {
        calls,
        source_comprehension_binders: None,
        generated_comprehension_binders: None,
        roles,
        states,
        binders,
        record_array_fields: None,
        enumeration_literals: None,
        values: None,
        when_clause: PreContext::Continuous,
    }
    .validate_subscripts(subscripts)
}

impl ExpressionValidator<'_> {
    fn validate_subscripts(self, subscripts: &[Subscript]) -> Result<(), ToDaeError> {
        for subscript in subscripts {
            require_span(subscript.span(), "array subscript")?;
            match subscript {
                Subscript::Index { value, span } if *value < 1 => {
                    return Err(ToDaeError::unsupported_flat(
                        "array subscript",
                        "Modelica array indices are one-based positive integers",
                        *span,
                    ));
                }
                Subscript::Expr { expr, .. } => self.validate_subscript_expression(expr)?,
                Subscript::Index { .. } | Subscript::Colon { .. } => {}
            }
        }
        Ok(())
    }

    fn validate_subscript_expression(self, expression: &Expression) -> Result<(), ToDaeError> {
        let eligible = self
            .values
            .is_some_and(|values| super::super::affine_slices::plan(expression, values).is_some());
        if !eligible {
            return self.validate(expression);
        }
        // The shared proof validates complete original Integer prefixes;
        // normal validation still checks every operand's provenance and
        // lexical/reference ownership in the original source order.
        for operand in expression_children(self.calls, expression) {
            self.validate(operand)?;
        }
        Ok(())
    }

    fn validate_comprehension_range(self, expression: &Expression) -> Result<(), ToDaeError> {
        let Expression::Range {
            start, step, end, ..
        } = expression
        else {
            return Err(ToDaeError::unsupported_flat(
                "array comprehension domain",
                "a checked comprehension index requires an explicit range",
                expression_span(expression)?,
            ));
        };
        self.validate(start)?;
        if let Some(step) = step {
            self.validate(step)?;
        }
        self.validate(end)
    }

    fn validate_array_comprehension(
        self,
        body: &Expression,
        indices: &[rumoca_core::ComprehensionIndex],
        filter: Option<&Expression>,
        span: Span,
    ) -> Result<(), ToDaeError> {
        if filter.is_some() {
            return Err(ToDaeError::unsupported_flat(
                "filtered array comprehension",
                "canonical DAE requires an unfiltered rectangular domain",
                span,
            ));
        }
        // Inside a value-proven function specialization the comprehension owns
        // its own compact domain: MLS §12.2 lets the range be written over the
        // function's inputs, so `{... for k in 1:m}` is a rectangular domain
        // exactly when this specialization settles `m`. Proving it here is what
        // lets the lowering fold the same domain without a second rule.
        if let Some(values) = self.values {
            specialized_comprehension_plan(indices, filter, values, span)?;
        }
        // MLS §10.4.1 opens a comprehension index as a fresh scalar of the
        // comprehension, so it shadows any enclosing coordinate of the same flat
        // name. The proven-value scope is narrowed with the binder set, or a
        // bound written over an index would fold the shadowed coordinate's value.
        let binders = (*self.binders).clone();
        let mut values = self.values.cloned();
        let mut generated_binders = self
            .generated_comprehension_binders
            .cloned()
            .unwrap_or_default();
        let mut source_binders = self
            .source_comprehension_binders
            .cloned()
            .unwrap_or_default();
        for index in indices.iter().rev() {
            ExpressionValidator {
                calls: self.calls,
                source_comprehension_binders: Some(&source_binders),
                generated_comprehension_binders: Some(&generated_binders),
                binders: &binders,
                values: values.as_ref(),
                ..self
            }
            .validate_comprehension_range(&index.range)?;
            match index.binder {
                rumoca_core::IndexBinderProvenance::Source(id) => {
                    source_binders.insert(id);
                }
                rumoca_core::IndexBinderProvenance::Generated => {
                    generated_binders.insert(VarName::new(&index.name));
                }
            }
            if let Some(values) = values.as_mut() {
                values.bind_comprehension_index(index);
            }
        }
        ExpressionValidator {
            calls: self.calls,
            source_comprehension_binders: Some(&source_binders),
            generated_comprehension_binders: Some(&generated_binders),
            binders: &binders,
            values: values.as_ref(),
            ..self
        }
        .validate(body)
    }
}

pub(super) fn require_integer_literal(
    calls: &dyn rumoca_core::CallResultTable,
    expression: &Expression,
    owner: &str,
) -> Result<i64, ToDaeError> {
    if let Expression::Literal {
        value: Literal::Integer(value),
        ..
    } = expression
    {
        return Ok(*value);
    }
    let mut reads = Vec::new();
    expression.collect_var_refs(calls, &mut reads);
    let reads = if reads.is_empty() {
        "no named value".to_string()
    } else {
        reads
            .iter()
            .map(|name| format!("`{}`", name.as_str()))
            .collect::<Vec<_>>()
            .join(", ")
    };
    Err(ToDaeError::unsupported_flat(
        owner,
        format!(
            "the canonical compact range requires an integer literal bound or one settled at \
             translation time; this bound reads {reads}; a run-time value or a tunable \
             parameter stays settable and is never folded, so declare the parameter final \
             or Evaluate = true"
        ),
        expression_span(expression)?,
    ))
}

#[cfg(test)]
mod tests {
    use super::*;

    fn enumeration_reference(
        name: &str,
        declaration: rumoca_core::DefId,
        span: Span,
    ) -> Expression {
        let component_ref = rumoca_core::ComponentReference::construct(
            false,
            span,
            vec![rumoca_core::ComponentRefPart {
                ident: "Choice".to_string(),
                span,
                subs: Vec::new(),
                def_id: declaration,
            }],
        )
        .expect("fixture enumeration reference has exact identity");
        Expression::VarRef {
            name: rumoca_core::Reference::with_component_reference(name, component_ref),
            subscripts: Vec::new(),
            span,
        }
    }

    #[test]
    fn a_refused_range_bound_names_the_values_it_reads_and_its_function() {
        let mut sources = SourceMap::new();
        let source = sources.add("range.mo", "1:problem.nodeCount");
        let span = Span::from_offsets(source, 2, 19);
        let bound = Expression::VarRef {
            name: rumoca_core::Reference::generated("problem.nodeCount"),
            subscripts: Vec::new(),
            span,
        };
        let error = require_integer_literal(&rumoca_core::WithoutCallResults, &bound, "range end")
            .expect_err("a run-time value is no literal bound")
            .within_function("Pkg.Correct");
        let ToDaeError::UnsupportedFlatSemantics {
            feature,
            detail,
            span: reported,
        } = error
        else {
            panic!("a refused bound is an unsupported semantic owner");
        };
        assert_eq!(feature, "range end");
        assert!(
            detail.starts_with("in function `Pkg.Correct`: "),
            "{detail}"
        );
        assert!(
            detail.contains("this bound reads `problem.nodeCount`"),
            "{detail}"
        );
        assert_eq!(reported, span);
    }

    #[test]
    fn structured_enum_literal_requires_catalog_and_enumeration_type_identity() {
        let mut sources = SourceMap::new();
        let source = sources.add("structured_enum.mo", "Choice.active");
        let span = Span::from_offsets(source, 0, 13);
        let enum_declaration = rumoca_core::DefId::new(81);
        let other_declaration = rumoca_core::DefId::new(82);
        let enum_type = rumoca_core::TypeId::new(91);
        let literal_name = "Pkg.Choice.active";
        let mut model = flat::Model::new();
        model.type_ids_by_def_id.insert(enum_declaration, enum_type);
        model.enumeration_type_roots.insert(enum_type);
        model
            .enum_literal_ordinals
            .insert(literal_name.to_string(), 1);
        let shape_analysis = FunctionShapeAnalysis::analyze(&model, &EvalContext::new())
            .expect("fixture model has an exact enumeration catalog");
        let roles = HashMap::from([(VarName::new(literal_name), PlannedRole::EnumerationLiteral)]);
        let states = HashSet::new();
        let binders = HashSet::new();
        let fields = RecordArrayFieldPlans::default();

        validate_expression_scoped_with_record_array_fields(
            &rumoca_core::WithoutCallResults,
            &enumeration_reference(literal_name, enum_declaration, span),
            &roles,
            &states,
            &binders,
            &fields,
            shape_analysis.model_values(),
        )
        .expect("cataloged literal with its enumeration declaration is resolved");

        let error = validate_expression_scoped_with_record_array_fields(
            &rumoca_core::WithoutCallResults,
            &enumeration_reference(literal_name, other_declaration, span),
            &roles,
            &states,
            &binders,
            &fields,
            shape_analysis.model_values(),
        )
        .expect_err("catalog spelling without enumeration identity stays unresolved");
        assert!(matches!(
            error,
            ToDaeError::UnresolvedReference {
                name,
                span: error_span,
            } if name == literal_name && error_span == span
        ));
    }

    #[test]
    fn model_compact_range_accepts_a_settled_parameter_bound() {
        let mut sources = SourceMap::new();
        let source = sources.add("model_range.mo", "1:n");
        let span = Span::from_offsets(source, 0, 3);
        let parameter = VarName::new("n");
        let mut model = flat::Model::new();
        model.add_variable(
            parameter.clone(),
            flat::Variable {
                name: parameter.clone(),
                variability: Variability::Parameter(Default::default()),
                type_id: rumoca_core::TypeId::new(1),
                is_primitive: true,
                ..flat::Variable::empty_with_span(span)
            },
        );
        let mut constants = EvalContext::new();
        constants.add_parameter("n", EvalValue::Integer(3));
        let shapes = FunctionShapeAnalysis::analyze(&model, &constants)
            .expect("the model parameter has one settled scalar value");
        let range = Expression::Range {
            start: Box::new(Expression::Literal {
                value: Literal::Integer(1),
                span,
            }),
            step: None,
            end: Box::new(Expression::VarRef {
                name: rumoca_core::Reference::new("n"),
                subscripts: Vec::new(),
                span,
            }),
            span,
        };

        validate_model_expression_with_record_array_fields(
            &rumoca_core::WithoutCallResults,
            &range,
            &HashMap::from([(parameter, PlannedRole::Parameter)]),
            &HashSet::new(),
            &RecordArrayFieldPlans::default(),
            shapes.model_values(),
        )
        .expect("a settled model parameter owns a static compact range extent");
    }

    #[test]
    fn model_compact_range_rejects_a_fixed_false_parameter_default() {
        let mut sources = SourceMap::new();
        let source = sources.add("non_evaluable_model_range.mo", "1:n");
        let span = Span::from_offsets(source, 0, 3);
        let parameter = VarName::new("n");
        let mut model = flat::Model::new();
        model.add_variable(
            parameter.clone(),
            flat::Variable {
                instance_id: rumoca_core::InstanceId::new(1),
                name: parameter.clone(),
                variability: Variability::Parameter(Default::default()),
                type_id: rumoca_core::TypeId::new(1),
                fixed: Some(vec![false]),
                binding: Some(Expression::Literal {
                    value: Literal::Integer(3),
                    span,
                }),
                is_primitive: true,
                ..flat::Variable::empty_with_span(span)
            },
        );
        let constants = fold_parameter_bindings(&model)
            .expect("an initialization-owned parameter is valid but not translation-settled");
        let shapes = FunctionShapeAnalysis::analyze(&model, &constants)
            .expect("the model still has a scalar parameter shape");
        let range = Expression::Range {
            start: Box::new(Expression::Literal {
                value: Literal::Integer(1),
                span,
            }),
            step: None,
            end: Box::new(Expression::VarRef {
                name: rumoca_core::Reference::new("n"),
                subscripts: Vec::new(),
                span,
            }),
            span,
        };

        let error = validate_model_expression_with_record_array_fields(
            &rumoca_core::WithoutCallResults,
            &range,
            &HashMap::from([(parameter, PlannedRole::Parameter)]),
            &HashSet::new(),
            &RecordArrayFieldPlans::default(),
            shapes.model_values(),
        )
        .expect_err("a fixed=false default is an initialization seed, not a static range proof");
        assert!(
            format!("{error:?}").contains("range end"),
            "the rejection must remain at the unproved bound: {error:?}"
        );
    }

    // MLS §10.4.3 also admits a Real range `j:d:k` whose bounds are settled at
    // translation time, where the cardinality is a floating-point quotient
    // rather than an Integer one. A settled Real step `d = 0.5` sizes `d:d:1.0`
    // to two elements; OMC folds the same range to `{0.5, 1.0}` (verified with
    // omc on the ColorMaps.jet-shaped fixture RealRangeLocal.mo, which yields
    // `m = {0.5, 1.0}`). Before the range validator folded the whole range the
    // Real bounds were rejected as ED019 `range start`.
    #[test]
    fn model_compact_real_range_accepts_settled_real_bounds() {
        let mut sources = SourceMap::new();
        let source = sources.add("real_range.mo", "d:d:1.0");
        let span = Span::from_offsets(source, 0, 7);
        let parameter = VarName::new("d");
        let mut model = flat::Model::new();
        model.add_variable(
            parameter.clone(),
            flat::Variable {
                name: parameter.clone(),
                variability: Variability::Parameter(Default::default()),
                type_id: rumoca_core::TypeId::new(1),
                is_primitive: true,
                ..flat::Variable::empty_with_span(span)
            },
        );
        let mut constants = EvalContext::new();
        constants.add_parameter("d", EvalValue::Real(0.5));
        let shapes = FunctionShapeAnalysis::analyze(&model, &constants)
            .expect("the model parameter has one settled scalar value");
        let real_bound = || {
            Box::new(Expression::VarRef {
                name: rumoca_core::Reference::new("d"),
                subscripts: Vec::new(),
                span,
            })
        };
        let range = Expression::Range {
            start: real_bound(),
            step: Some(real_bound()),
            end: Box::new(Expression::Literal {
                value: Literal::Real(1.0),
                span,
            }),
            span,
        };

        validate_model_expression_with_record_array_fields(
            &rumoca_core::WithoutCallResults,
            &range,
            &HashMap::from([(parameter, PlannedRole::Parameter)]),
            &HashSet::new(),
            &RecordArrayFieldPlans::default(),
            shapes.model_values(),
        )
        .expect("a settled Real compact range owns a static MLS §10.4.3 extent");
    }

    // The boundary must still reject a Real range whose bound is not settled at
    // translation time: a continuous coordinate carries no folded value, so
    // `w:0.5:1.0` has no static cardinality and stays ED019 at `range start`.
    #[test]
    fn model_compact_real_range_rejects_an_unsettled_real_bound() {
        let mut sources = SourceMap::new();
        let source = sources.add("unsettled_real_range.mo", "w:0.5:1.0");
        let span = Span::from_offsets(source, 0, 9);
        let coordinate = VarName::new("w");
        let mut model = flat::Model::new();
        model.add_variable(
            coordinate.clone(),
            flat::Variable {
                name: coordinate.clone(),
                variability: Variability::Continuous(Default::default()),
                type_id: rumoca_core::TypeId::new(1),
                is_primitive: true,
                ..flat::Variable::empty_with_span(span)
            },
        );
        let shapes = FunctionShapeAnalysis::analyze(&model, &EvalContext::new())
            .expect("the model still has a scalar continuous shape");
        let range = Expression::Range {
            start: Box::new(Expression::VarRef {
                name: rumoca_core::Reference::new("w"),
                subscripts: Vec::new(),
                span,
            }),
            step: Some(Box::new(Expression::Literal {
                value: Literal::Real(0.5),
                span,
            })),
            end: Box::new(Expression::Literal {
                value: Literal::Real(1.0),
                span,
            }),
            span,
        };

        let error = validate_model_expression_with_record_array_fields(
            &rumoca_core::WithoutCallResults,
            &range,
            &HashMap::from([(coordinate, PlannedRole::State)]),
            &HashSet::new(),
            &RecordArrayFieldPlans::default(),
            shapes.model_values(),
        )
        .expect_err("a continuous coordinate is not a translation-settled range bound");
        assert!(
            format!("{error:?}").contains("range start"),
            "the rejection must name the unproved Real bound: {error:?}"
        );
    }
}
