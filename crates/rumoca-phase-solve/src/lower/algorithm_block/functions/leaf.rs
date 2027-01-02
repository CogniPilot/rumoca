//! A small stateless function can build its result in Solve registers. The
//! normal path must publish intermediate stores and carry status through
//! loops. Here every retained RHS reads only inputs, every result coordinate
//! is defined exactly once after any initial fills, and no evaluation can
//! fault or signal. Hence the fills and unread local stores are unobservable.
//! In particular a dead primal local may disappear, but no term of a retained
//! tangent disappears, even when multiplied by zero.

use super::*;

pub(super) struct DirectResult<'a> {
    result: VarId,
    writes: Vec<&'a Spanned<Statement>>,
}

impl<'a> DirectResult<'a> {
    pub(super) fn derive(scope: &MethodScope<'_>, function: &'a UserFunction) -> Option<Self> {
        if function.kind != FunctionKind::Stateless
            || !function.signals.is_empty()
            || scope
                .scope
                .functions
                .summaries
                .borrow()
                .get(function.name.lexeme())
                != Some(&Summary::default())
            || !scope.locals.iter().all(|var| small_vector(scope, var))
        {
            return None;
        }
        let mut results = scope
            .locals
            .iter()
            .enumerate()
            .filter(|(_, var)| var.storage == SolveStorageClass::Output);
        let (index, output) = results.next()?;
        if results.next().is_some() {
            return None;
        }
        let result = VarId::Local(index);
        let mut writes = Vec::new();
        let mut coordinates = BTreeSet::new();
        let mut prefix = true;
        for statement in &function.statements {
            if statement.span.is_dummy() {
                return None;
            }
            if let Statement::For(fill) = &statement.node {
                (prefix && zero_fill(scope, fill)).then_some(())?;
                continue;
            }
            prefix = false;
            let Statement::Assignment { target, value } = &statement.node else {
                return None;
            };
            let (id, index) = coordinate(scope, target)?;
            if !input_expression(scope, value) {
                return None;
            }
            if id == result && coordinates.insert(index) {
                writes.push(statement);
            } else if scope.variable(id).storage != SolveStorageClass::MethodLocal {
                return None;
            }
        }
        (writes.len() == output.dims[0] as usize).then_some(Self { result, writes })
    }

    pub(super) fn lower<'p>(
        self,
        builder: &mut TypedProgramBuilder<'p>,
        scope: &MethodScope<'_>,
        inputs: &[ProgramSlot<'p>],
        outputs: &[ProgramSlot<'p>],
        statuses: &[ProgramSlot<'p>],
        span: Span,
    ) -> Result<(), SolveProgramConstructionError> {
        let invalid = SolveProgramConstructionError::InvalidCallInterface { provenance: span };
        let Some((&result, bits)) = outputs.split_first() else {
            return Err(invalid);
        };
        if bits.len() != statuses.len() {
            return Err(invalid);
        }
        // Retain the owner's bound status slots and trailing outputs. No
        // additional method-local array slots are needed for this leaf.
        let clear = builder.constant(SolveValue::boolean(false), span)?;
        for &slot in statuses {
            builder.store(slot, clear, span)?;
        }
        let mut env = Env {
            values: BTreeMap::new(),
            slots: None,
        };
        let mut inputs = inputs.iter();
        for (index, variable) in scope.locals.iter().enumerate() {
            if variable.storage == SolveStorageClass::Input {
                let &slot = inputs.next().ok_or_else(|| invalid.clone())?;
                env.values
                    .insert(VarId::Local(index), builder.load(slot, variable.span)?);
            }
        }
        if inputs.next().is_some() {
            return Err(invalid);
        }
        // Use the same typed fill, element updates and arithmetic as the
        // ordinary path, in source order. Storage planning stays upstream of C.
        zero_initialize(builder, scope, &mut env, [self.result], span)?;
        for statement in self.writes {
            lower_statement(builder, scope, &mut env, &statement.node, statement.span)?;
        }
        let value = env.read(builder, scope, self.result, span)?;
        builder.store(result, value, span)?;
        for &bit in bits {
            builder.store(bit, clear, span)?;
        }
        Ok(())
    }
}

fn small_vector(scope: &MethodScope<'_>, variable: &Variable) -> bool {
    let [extent @ 1..=8] = variable.dims.as_slice() else {
        return false;
    };
    !variable.span.is_dummy()
        && !is_ranged(variable)
        && matches!(
            variable.value_type.element_type(),
            SolveScalarType::Real { .. }
        )
        && SolveValue::integer(scope.scope.arithmetic, 1).is_ok()
        && SolveValue::integer(scope.scope.arithmetic, i64::from(*extent)).is_ok()
}

fn coordinate(scope: &MethodScope<'_>, reference: &Reference) -> Option<(VarId, i64)> {
    let (id @ VarId::Local(_), [Expression::Integer(index)]) =
        scope.resolve_place(reference).ok()?
    else {
        return None;
    };
    (1..=i64::from(scope.variable(id).dims[0]))
        .contains(index)
        .then_some((id, *index))
}

fn input_expression(scope: &MethodScope<'_>, expression: &Expression) -> bool {
    match expression {
        Expression::Ref(reference) => coordinate(scope, reference)
            .is_some_and(|(id, _)| scope.variable(id).storage == SolveStorageClass::Input),
        Expression::Real(value) => value.is_finite(),
        Expression::Paren(inner) => input_expression(scope, inner),
        Expression::Binary {
            op: BinaryOp::Add | BinaryOp::Sub | BinaryOp::Mul,
            lhs,
            rhs,
        } => input_expression(scope, lhs) && input_expression(scope, rhs),
        _ => false,
    }
}

fn zero_fill(scope: &MethodScope<'_>, fill: &ForLoop) -> bool {
    let (Some(iterator), [statement]) = (&fill.iterator, fill.body.as_slice()) else {
        return false;
    };
    let Statement::Assignment {
        target,
        value: Expression::Real(value),
    } = &statement.node
    else {
        return false;
    };
    let Ok((id @ VarId::Local(_), [Expression::Ref(Reference::Local(index))])) =
        scope.resolve_place(target)
    else {
        return false;
    };
    let variable = scope.variable(id);
    !statement.span.is_dummy()
        && fill.row_contraction().is_none()
        && !scope.local_names.contains_key(iterator.lexeme())
        && matches!(fill.start, Expression::Integer(1))
        && matches!(fill.stop, Expression::Integer(end) if end == i64::from(variable.dims[0]))
        && fill.step.is_none()
        && variable.storage != SolveStorageClass::Input
        && value.to_bits() == 0
        && index.name.lexeme() == iterator.lexeme()
        && index.subscripts.is_empty()
}
