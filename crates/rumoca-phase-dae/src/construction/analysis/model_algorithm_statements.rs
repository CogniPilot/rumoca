use super::*;
use crate::construction::terminal_print::terminal_print_message;

pub(super) fn validate_model_algorithm(
    algorithm: &flat::Algorithm,
    flat: &flat::Model,
    roles: &HashMap<VarName, PlannedRole>,
    states: &HashSet<VarName>,
    model_values: &ShapeEnvironment,
    constants: &EvalContext,
    sample_lattices: &mut Vec<(Span, PeriodicClockSchedule)>,
) -> Result<(), ToDaeError> {
    require_span(algorithm.span, "model algorithm")?;
    validate_algorithm_statements(
        &algorithm.statements,
        AlgorithmScope {
            flat,
            roles,
            states,
            model_values,
            constants,
            when_clause: PreContext::Continuous,
        },
        sample_lattices,
    )?;
    reject_unrepresented_sequential_reads(
        flat,
        &algorithm.statements,
        &mut HashSet::new(),
        &mut HashSet::new(),
        SequentialScope {
            parent: None,
            later_writes: &HashSet::new(),
            earlier_when_writes: &HashSet::new(),
        },
    )
}

/// A nested Boolean guard reads the reaching definitions of its parent
/// branch. At section level the guard reads the event coordinates instead.
#[derive(Clone, Copy)]
enum SequentialParent<'scope> {
    If,
    When(&'scope WhenWrites),
}

/// Where one statement sequence of a model algorithm stands.
#[derive(Clone, Copy)]
struct SequentialScope<'scope> {
    /// Keep an enclosing `when` through any nested `if` branches.
    parent: Option<SequentialParent<'scope>>,
    /// Values some statement after this sequence, in an enclosing sequence,
    /// may still write.
    later_writes: &'scope HashSet<VarName>,
    earlier_when_writes: &'scope HashSet<VarName>,
}

fn reject_unrepresented_sequential_reads(
    flat: &flat::Model,
    statements: &[rumoca_core::Statement],
    written: &mut HashSet<VarName>,
    unrepresented: &mut HashSet<VarName>,
    scope: SequentialScope<'_>,
) -> Result<(), ToDaeError> {
    let mut earlier_when_writes = scope.earlier_when_writes.clone();
    for (index, statement) in statements.iter().enumerate() {
        let suffix_writes = |start: usize| {
            let mut later = scope.later_writes.clone();
            collect_algorithm_writes(&statements[start..], &mut later);
            later
        };
        // Include the current statement when checking history. Its assignment
        // can replace the value read by its own right-hand side or guard.
        let pending = || suffix_writes(index);
        let check_history = |expression: &Expression, guard: bool| {
            if scope.parent.is_some() && !written.is_empty() {
                reject_intermediate_history_reads(flat, expression, guard, written, pending)?;
            }
            Ok::<_, ToDaeError>(())
        };
        match statement {
            rumoca_core::Statement::Assignment { comp, value, span } => {
                check_history(value, false)?;
                reject_sequential_assignment(
                    flat,
                    comp,
                    value,
                    *span,
                    written,
                    unrepresented,
                    scope,
                )?;
            }
            rumoca_core::Statement::FunctionCall {
                args,
                outputs,
                span,
                ..
            } => {
                for argument in args {
                    check_history(argument, false)?;
                }
                reject_sequential_call(flat, args, outputs, *span, written, unrepresented)?;
            }
            rumoca_core::Statement::If {
                cond_blocks,
                else_block,
                ..
            } => {
                for block in cond_blocks {
                    check_history(&block.cond, true)?;
                }
                reject_sequential_if(
                    flat,
                    cond_blocks,
                    else_block.as_deref(),
                    written,
                    unrepresented,
                    SequentialScope {
                        later_writes: &suffix_writes(index + 1),
                        earlier_when_writes: &earlier_when_writes,
                        ..scope
                    },
                )?;
            }
            rumoca_core::Statement::When { blocks, .. } => {
                reject_sequential_when(
                    flat,
                    blocks,
                    written,
                    unrepresented,
                    suffix_writes(index + 1),
                    &earlier_when_writes,
                )?;
                collect_algorithm_writes(std::slice::from_ref(statement), &mut earlier_when_writes);
            }
            rumoca_core::Statement::For {
                indices, equations, ..
            } => {
                reject_sequential_tensor_loop(flat, indices, equations, written, unrepresented)?;
            }
            rumoca_core::Statement::Assert {
                condition,
                message,
                level,
                ..
            } => {
                let later = match scope.parent {
                    Some(SequentialParent::When(writes)) => Some((writes, pending())),
                    _ => None,
                };
                for operand in [condition, message].into_iter().chain(level.as_deref()) {
                    reject_assertion_reads(flat, operand, written, later.as_ref())?;
                }
            }
            _ => {}
        }
    }
    Ok(())
}

/// A `when` action can read the final assignment (MLS §11.1.2). A later
/// write can hide it. A `pre` of a sampled target can read the value held at
/// tick entry. An ordinary event pass has no such retained snapshot.
fn reject_assertion_reads(
    flat: &flat::Model,
    operand: &Expression,
    written: &HashSet<VarName>,
    event_suffix: Option<&(&WhenWrites, HashSet<VarName>)>,
) -> Result<(), ToDaeError> {
    let Some((writes, later)) = event_suffix else {
        return reject_reads_of_written(flat, operand, written);
    };
    for target in coordinate_reads(flat, operand, CoordinateView::Current) {
        reject_sequential_read(&target, later, expression_span(operand)?)?;
    }
    for target in coordinate_reads(flat, operand, CoordinateView::History) {
        if !writes.retains(&target) {
            reject_sequential_read(&target, later, expression_span(operand)?)?;
        }
        if written.iter().any(|name| names_overlap(name, &target)) {
            return Err(ToDaeError::unsupported_algorithm(
                "model",
                format!("assertion needs the activating pass's history of `{target}`"),
                expression_span(operand)?,
            ));
        }
    }
    Ok(())
}

/// `edge` and `change` read the coordinate after the algorithm. An event-only
/// guard also evaluates its ordinary operands outside the SSA environment.
/// Neither can observe an intermediate write, even indirectly via a temporary.
fn reject_intermediate_history_reads(
    flat: &flat::Model,
    expression: &Expression,
    guard: bool,
    written: &HashSet<VarName>,
    pending: impl FnOnce() -> HashSet<VarName>,
) -> Result<(), ToDaeError> {
    let view = if guard && is_event_condition(expression) {
        CoordinateView::Current
    } else {
        CoordinateView::Transitions
    };
    let reads = coordinate_reads(flat, expression, view);
    if reads.is_empty() {
        return Ok(());
    }
    let intermediate = overlapping_names(written, &pending());
    for target in reads {
        reject_sequential_read(&target, &intermediate, expression_span(expression)?)?;
    }
    Ok(())
}

/// `edge` and `change` require both the current and the previous coordinate.
enum CoordinateView {
    Current,
    History,
    Transitions,
}

struct CoordinateReads<'a> {
    calls: rumoca_core::CallResultWalk<'a>,
    view: CoordinateView,
    names: Vec<VarName>,
}

impl rumoca_core::ExpressionVisitor for CoordinateReads<'_> {
    fn visit_call_result(&mut self, id: rumoca_core::CallResultId) {
        if let Some(call) = self.calls.first_visit(id) {
            self.visit_expression(call);
        }
    }

    fn visit_var_ref(&mut self, name: &rumoca_core::Reference, subscripts: &[Subscript]) {
        if matches!(self.view, CoordinateView::Current) {
            self.names.push(name.var_name().clone());
        }
        self.walk_var_ref(name, subscripts);
    }

    fn visit_builtin_call(&mut self, function: &BuiltinFunction, args: &[Expression]) {
        if matches!(
            function,
            BuiltinFunction::Pre | BuiltinFunction::Edge | BuiltinFunction::Change
        ) && let Some((name, subscripts)) = args.first().and_then(derivative_reference)
        {
            if *function != BuiltinFunction::Pre || matches!(self.view, CoordinateView::History) {
                self.names.push(name.var_name().clone());
            }
            // In pre(a[i]) only a is a previous coordinate.
            self.walk_var_ref(name, subscripts);
            return;
        }
        self.walk_builtin_call(function, args);
    }
}

/// The coordinate view is fixed for the entire walk, including indices
/// of history operands, so each shared call is visited once.
fn coordinate_reads(
    flat: &flat::Model,
    expression: &Expression,
    view: CoordinateView,
) -> Vec<VarName> {
    let mut reads = CoordinateReads {
        calls: rumoca_core::CallResultWalk::new(flat),
        view,
        names: Vec::new(),
    };
    rumoca_core::ExpressionVisitor::visit_expression(&mut reads, expression);
    reads.names
}

fn reject_sequential_assignment(
    flat: &flat::Model,
    component: &rumoca_core::ComponentReference,
    value: &Expression,
    span: Span,
    written: &mut HashSet<VarName>,
    unrepresented: &HashSet<VarName>,
    scope: SequentialScope<'_>,
) -> Result<(), ToDaeError> {
    reject_reads_of_written(flat, value, unrepresented)?;
    let target = rumoca_core::component_ref_to_base_reference(component)
        .var_name()
        .clone();
    // Updating one element also reads the current aggregate for every
    // untouched element. A missing join cannot supply that base.
    if component.parts().iter().any(|part| !part.subs.is_empty()) {
        reject_sequential_read(&target, unrepresented, span)?;
    }
    // The event ArrayUpdate lowers its subscript through the same reaching
    // definitions as the right-hand side (MLS §11.1.2).
    for expression in component
        .parts()
        .iter()
        .flat_map(|part| &part.subs)
        .filter_map(|subscript| match subscript {
            Subscript::Expr { expr, .. } => Some(expr.as_ref()),
            _ => None,
        })
    {
        let unavailable: &HashSet<_> = if scope.parent.is_some()
            && super::model_algorithms::uses_sequential_values(flat, expression)
        {
            unrepresented
        } else {
            written
        };
        reject_reads_of_written(flat, expression, unavailable)?;
        // A prior when releases its definitions to current coordinates,
        // but subscript reads do not order discrete target owners.
        if !scope.earlier_when_writes.is_empty() {
            for read in coordinate_reads(flat, expression, CoordinateView::Current) {
                reject_sequential_read(&read, scope.earlier_when_writes, span)?;
            }
        }
    }
    written.insert(target);
    require_span(span, "sequential algorithm assignment")
}

fn reject_sequential_call(
    flat: &flat::Model,
    arguments: &[Expression],
    outputs: &[Option<rumoca_core::ComponentReference>],
    span: Span,
    written: &mut HashSet<VarName>,
    unrepresented: &HashSet<VarName>,
) -> Result<(), ToDaeError> {
    for argument in arguments {
        reject_reads_of_written(flat, argument, unrepresented)?;
    }
    written.extend(outputs.iter().flatten().map(|output| output.to_var_name()));
    require_span(span, "sequential algorithm function call")
}

fn reject_sequential_if(
    flat: &flat::Model,
    blocks: &[rumoca_core::StatementBlock],
    fallback: Option<&[rumoca_core::Statement]>,
    written: &mut HashSet<VarName>,
    unrepresented: &mut HashSet<VarName>,
    scope: SequentialScope<'_>,
) -> Result<(), ToDaeError> {
    let incoming = written.clone();
    let incoming_unrepresented = unrepresented.clone();
    let mut exits = Vec::with_capacity(blocks.len() + usize::from(fallback.is_some()));
    let mut unsupported_exits = Vec::with_capacity(exits.capacity());
    let nested = SequentialScope {
        parent: scope.parent.or(Some(SequentialParent::If)),
        ..scope
    };
    for block in blocks {
        let unavailable = match scope.parent {
            Some(SequentialParent::When(_)) => &incoming_unrepresented,
            Some(SequentialParent::If)
                if super::model_algorithms::uses_sequential_values(flat, &block.cond) =>
            {
                &incoming_unrepresented
            }
            _ => &incoming,
        };
        reject_reads_of_written(flat, &block.cond, unavailable)?;
        let mut branch = incoming.clone();
        let mut unsupported = incoming_unrepresented.clone();
        reject_unrepresented_sequential_reads(
            flat,
            &block.stmts,
            &mut branch,
            &mut unsupported,
            nested,
        )?;
        exits.push(branch);
        unsupported_exits.push(unsupported);
    }
    if let Some(fallback) = fallback {
        let mut branch = incoming;
        let mut unsupported = incoming_unrepresented;
        reject_unrepresented_sequential_reads(
            flat,
            fallback,
            &mut branch,
            &mut unsupported,
            nested,
        )?;
        exits.push(branch);
        unsupported_exits.push(unsupported);
    }
    merge_sequential_exits(written, unrepresented, exits, unsupported_exits);
    // An event-only guard has no Boolean SSA expression for an if-join.
    if blocks.iter().any(|block| is_event_condition(&block.cond)) {
        for block in blocks {
            collect_algorithm_writes(&block.stmts, unrepresented);
        }
        if let Some(fallback) = fallback {
            collect_algorithm_writes(fallback, unrepresented);
        }
    }
    Ok(())
}

/// A `when` condition reads the algorithm's values where the statement
/// stands (MLS §11.1.2), and the checked condition reads each variable's
/// current value. Those agree for a variable no later statement writes: an
/// earlier write is then its final one, and a variable the algorithm never
/// writes is its own value. A value a later statement writes, or an earlier
/// value the `when` body itself writes again, lacks a checked owner for the
/// condition. A value only the `when` body writes is read the way the
/// equation form of the same `when` reads it, through event iteration.
///
/// A statement after the `when` reads a value its body writes the same way:
/// when no later statement writes it, the value after the `when` is the
/// value after the algorithm, which is the variable's current value. A value
/// a later statement writes again has no such owner where it is read.
fn reject_sequential_when(
    flat: &flat::Model,
    blocks: &[rumoca_core::StatementBlock],
    written: &mut HashSet<VarName>,
    unrepresented: &mut HashSet<VarName>,
    later_writes: HashSet<VarName>,
    earlier_when_writes: &HashSet<VarName>,
) -> Result<(), ToDaeError> {
    let incoming = written.clone();
    let incoming_unrepresented = unrepresented.clone();
    let writes = WhenWrites::new(blocks, later_writes);
    let unavailable = writes
        .later
        .iter()
        .chain(&overlapping_names(&incoming, &writes.targets))
        .chain(&incoming_unrepresented)
        .cloned()
        .collect::<HashSet<_>>();
    let mut exits = Vec::with_capacity(blocks.len());
    let mut unsupported_exits = Vec::with_capacity(blocks.len());
    for block in blocks {
        reject_reads_of_written(flat, &block.cond, &unavailable)?;
        let mut branch = incoming.clone();
        let mut unsupported = incoming_unrepresented.clone();
        reject_unrepresented_sequential_reads(
            flat,
            &block.stmts,
            &mut branch,
            &mut unsupported,
            SequentialScope {
                parent: Some(SequentialParent::When(&writes)),
                later_writes: &writes.later,
                earlier_when_writes,
            },
        )?;
        let mut block_writes = HashSet::new();
        collect_algorithm_writes(&block.stmts, &mut block_writes);
        unsupported.extend(overlapping_names(&block_writes, &writes.later));
        exits.push(branch);
        unsupported_exits.push(unsupported);
    }
    merge_sequential_exits(written, unrepresented, exits, unsupported_exits);
    Ok(())
}

/// A direct time sample owns one periodic update. Only that update's own
/// targets can use its retained tick history. Lowering must also establish
/// the exact clock ownership of each requested coordinate.
pub(in crate::construction) struct WhenWrites {
    targets: HashSet<VarName>,
    later: HashSet<VarName>,
    sampled: bool,
}

impl WhenWrites {
    pub(in crate::construction) fn new(
        blocks: &[rumoca_core::StatementBlock],
        later: HashSet<VarName>,
    ) -> Self {
        let mut targets = HashSet::new();
        for block in blocks {
            collect_algorithm_writes(&block.stmts, &mut targets);
        }
        let sampled = matches!(
            blocks,
            [rumoca_core::StatementBlock {
                cond: Expression::BuiltinCall { function: BuiltinFunction::Sample, args, .. },
                ..
            }] if args.len() == 2
        );
        Self {
            targets,
            later,
            sampled,
        }
    }

    pub(in crate::construction) fn retains(&self, name: &VarName) -> bool {
        self.sampled && self.targets.contains(name) && !self.overwritten(name)
    }

    fn overwritten(&self, key: &VarName) -> bool {
        self.later.iter().any(|name| names_overlap(name, key))
    }

    /// MLS §11.1.2, §11.2.7. A read after a top-level `when` can use the
    /// model coordinate for a final write. Releasing a record must release
    /// each seeded leaf unless a later write also covers that leaf.
    pub(in crate::construction) fn releases(&self, key: &VarName) -> bool {
        self.targets.iter().any(|name| names_overlap(name, key)) && !self.overwritten(key)
    }

    pub(in crate::construction) fn sampled(&self) -> Option<&Self> {
        self.sampled.then_some(self)
    }
}

/// Whether two variable names share storage: they are equal, or one names a
/// field (or element) of the record (or array) the other names, as a whole
/// record write `r := R(1, 2)` writes `r.a` and `r.b`.
pub(in crate::construction) fn names_overlap(lhs: &VarName, rhs: &VarName) -> bool {
    let (lhs, rhs) = (lhs.as_str(), rhs.as_str());
    lhs == rhs || is_component_of(lhs, rhs) || is_component_of(rhs, lhs)
}

fn is_component_of(name: &str, whole: &str) -> bool {
    name.strip_prefix(whole)
        .is_some_and(|rest| rest.starts_with('.') || rest.starts_with('['))
}

/// The storage two name sets share, as the more specific name of each
/// overlapping pair.
fn overlapping_names(lhs: &HashSet<VarName>, rhs: &HashSet<VarName>) -> HashSet<VarName> {
    let mut shared = HashSet::new();
    for left in lhs {
        for right in rhs.iter().filter(|right| names_overlap(left, right)) {
            let specific = if left.as_str().len() >= right.as_str().len() {
                left
            } else {
                right
            };
            shared.insert(specific.clone());
        }
    }
    shared
}

/// Every variable a statement sequence may write, at any nesting depth.
pub(in crate::construction) fn collect_algorithm_writes(
    statements: &[rumoca_core::Statement],
    writes: &mut HashSet<VarName>,
) {
    for statement in statements {
        match statement {
            rumoca_core::Statement::Assignment { comp, .. } => {
                writes.insert(
                    rumoca_core::component_ref_to_base_reference(comp)
                        .var_name()
                        .clone(),
                );
            }
            rumoca_core::Statement::FunctionCall { outputs, .. } => {
                writes.extend(outputs.iter().flatten().map(|output| output.to_var_name()));
            }
            rumoca_core::Statement::If {
                cond_blocks,
                else_block,
                ..
            } => {
                for block in cond_blocks {
                    collect_algorithm_writes(&block.stmts, writes);
                }
                if let Some(block) = else_block {
                    collect_algorithm_writes(block, writes);
                }
            }
            rumoca_core::Statement::When { blocks, .. } => {
                for block in blocks {
                    collect_algorithm_writes(&block.stmts, writes);
                }
            }
            rumoca_core::Statement::For { equations, .. } => {
                collect_algorithm_writes(equations, writes);
            }
            rumoca_core::Statement::While { block, .. } => {
                collect_algorithm_writes(&block.stmts, writes);
            }
            _ => {}
        }
    }
}

fn merge_sequential_exits(
    written: &mut HashSet<VarName>,
    unrepresented: &mut HashSet<VarName>,
    exits: Vec<HashSet<VarName>>,
    unsupported_exits: Vec<HashSet<VarName>>,
) {
    written.extend(exits.into_iter().flatten());
    unrepresented.extend(unsupported_exits.into_iter().flatten());
}

fn reject_sequential_tensor_loop(
    flat: &flat::Model,
    indices: &[rumoca_core::ForIndex],
    statements: &[rumoca_core::Statement],
    written: &mut HashSet<VarName>,
    unrepresented: &HashSet<VarName>,
) -> Result<(), ToDaeError> {
    for index in indices {
        reject_reads_of_written(flat, &index.range, written)?;
    }
    for statement in statements {
        let rumoca_core::Statement::Assignment { comp, value, .. } = statement else {
            continue;
        };
        reject_reads_of_written(flat, value, unrepresented)?;
        written.insert(
            rumoca_core::component_ref_to_base_reference(comp)
                .var_name()
                .clone(),
        );
    }
    Ok(())
}

fn reject_reads_of_written(
    flat: &flat::Model,
    expression: &Expression,
    written: &HashSet<VarName>,
) -> Result<(), ToDaeError> {
    let mut references = Vec::new();
    expression.collect_var_refs(flat, &mut references);
    for target in references {
        reject_sequential_read(&target, written, expression_span(expression)?)?;
    }
    Ok(())
}

fn reject_sequential_read(
    target: &VarName,
    written: &HashSet<VarName>,
    span: Span,
) -> Result<(), ToDaeError> {
    if !written.iter().any(|name| names_overlap(name, target)) {
        return Ok(());
    }
    Err(ToDaeError::unsupported_algorithm(
        "model",
        format!(
            "sequential read of `{target}`, whose value where it is read differs from its value after the algorithm, requires an SSA event transition"
        ),
        span,
    ))
}

#[derive(Clone, Copy)]
struct AlgorithmScope<'a> {
    flat: &'a flat::Model,
    roles: &'a HashMap<VarName, PlannedRole>,
    states: &'a HashSet<VarName>,
    model_values: &'a ShapeEnvironment,
    constants: &'a EvalContext,
    when_clause: PreContext,
}

impl AlgorithmScope<'_> {
    fn validator<'a>(&'a self, binders: &'a HashSet<VarName>) -> ExpressionValidator<'a> {
        ExpressionValidator::model_algorithm(
            self.flat,
            self.roles,
            self.states,
            self.model_values,
            binders,
            self.when_clause,
        )
    }

    fn expression(self, value: &Expression) -> Result<(), ToDaeError> {
        self.validator(&HashSet::new()).validate(value)
    }

    fn condition(
        self,
        value: &Expression,
        lattices: &mut Vec<(Span, PeriodicClockSchedule)>,
    ) -> Result<(), ToDaeError> {
        validate_condition_in_scope(
            ConditionScope {
                calls: self.flat,
                roles: self.roles,
                states: self.states,
                constants: self.constants,
                when_clause: self.when_clause,
                enumeration_literals: Some(self.model_values),
            },
            value,
            lattices,
        )
    }

    fn when_body(self, condition: &Expression) -> Self {
        let clocked = clocks::is_whole_clock_coordinate(self.flat, condition)
            || clocks::is_inferred_clock_condition(condition);
        Self {
            when_clause: when_body_context(clocked),
            ..self
        }
    }
    fn assignment(
        self,
        comp: &rumoca_core::ComponentReference,
        value: &Expression,
        span: Span,
    ) -> Result<(), ToDaeError> {
        let roles = self.roles;
        require_span(span, "algorithm assignment")?;
        if comp.parts().is_empty() {
            return Err(ToDaeError::unsupported_algorithm(
                "model",
                "empty assignment target",
                span,
            ));
        }
        let target = rumoca_core::component_ref_to_base_reference(comp)
            .var_name()
            .clone();
        let target_role = roles.get(&target);
        let binders = HashSet::new();
        let validator = self.validator(&binders);
        for part in comp.parts() {
            validator.validate_subscripts(&part.subs)?;
        }
        if matches!(
            target_role,
            Some(
                PlannedRole::Algebraic
                    | PlannedRole::Output
                    | PlannedRole::DiscreteReal
                    | PlannedRole::DiscreteValue
            )
        ) || (matches!(target_role, Some(PlannedRole::Aggregate))
            && is_direct_record_call_assignment(comp, value))
        {
            self.expression(value)?;
        } else if structured_assignment_pairs(&target, value, roles).is_none() {
            return Err(ToDaeError::unsupported_algorithm(
                "model",
                format!(
                    "algorithm assignment target `{target}` is not a whole writable \
                             coordinate (resolved role: {target_role:?})"
                ),
                span,
            ));
        }
        Ok(())
    }

    fn for_loop(
        self,
        indices: &[rumoca_core::ForIndex],
        equations: &[rumoca_core::Statement],
        span: Span,
        sample_lattices: &mut Vec<(Span, PeriodicClockSchedule)>,
    ) -> Result<(), ToDaeError> {
        require_span(span, "algorithm for statement")?;
        if indices.is_empty() {
            return Err(ToDaeError::unsupported_algorithm(
                "model",
                "for statement must declare at least one index",
                span,
            ));
        }
        let mut loop_roles = self.roles.clone();
        let mut loop_values = self.model_values.clone();
        for index in indices {
            AlgorithmScope {
                roles: &loop_roles,
                model_values: &loop_values,
                ..self
            }
            .expression(&index.range)?;
            let name = VarName::new(&index.ident);
            loop_roles.insert(name.clone(), PlannedRole::Parameter);
            loop_values.bind_range_binder(name, &index.range);
        }
        validate_algorithm_statements(
            equations,
            AlgorithmScope {
                roles: &loop_roles,
                model_values: &loop_values,
                ..self
            },
            sample_lattices,
        )?;
        Ok(())
    }

    fn call(
        self,
        comp: &rumoca_core::Reference,
        args: &[Expression],
        outputs: &[Option<rumoca_core::ComponentReference>],
        span: Span,
    ) -> Result<(), ToDaeError> {
        let Self { flat, roles, .. } = self;
        validate_function_call_callee(comp, span)?;
        if (outputs.is_empty() || outputs.iter().all(Option::is_none))
            && terminal_print_message(flat, comp, args).is_none()
        {
            return Err(ToDaeError::unsupported_algorithm(
                "model",
                "function-call assignment must retain at least one output",
                span,
            ));
        }
        for argument in args {
            self.expression(argument)?;
        }
        for output in outputs.iter().flatten() {
            validate_function_call_output(output, roles)?;
        }
        Ok(())
    }
}

fn validate_algorithm_statements(
    statements: &[rumoca_core::Statement],
    scope: AlgorithmScope<'_>,
    sample_lattices: &mut Vec<(Span, PeriodicClockSchedule)>,
) -> Result<(), ToDaeError> {
    for statement in statements {
        match statement {
            rumoca_core::Statement::Assignment { comp, value, span } => {
                scope.assignment(comp, value, *span)?;
            }
            rumoca_core::Statement::If {
                cond_blocks,
                else_block,
                span,
            } => {
                require_span(*span, "algorithm if statement")?;
                for block in cond_blocks {
                    scope.condition(&block.cond, sample_lattices)?;
                    validate_algorithm_statements(&block.stmts, scope, sample_lattices)?;
                }
                if let Some(statements) = else_block {
                    validate_algorithm_statements(statements, scope, sample_lattices)?;
                }
            }
            rumoca_core::Statement::For {
                indices,
                equations,
                span,
            } => {
                scope.for_loop(indices, equations, *span, sample_lattices)?;
            }
            rumoca_core::Statement::When { blocks, span } => {
                require_span(*span, "algorithm when statement")?;
                if blocks.is_empty() {
                    return Err(ToDaeError::unsupported_algorithm(
                        "model",
                        "when statement must contain at least one guarded block",
                        *span,
                    ));
                }
                for block in blocks {
                    scope.condition(&block.cond, sample_lattices)?;
                    validate_algorithm_statements(
                        &block.stmts,
                        scope.when_body(&block.cond),
                        sample_lattices,
                    )?;
                }
            }
            rumoca_core::Statement::FunctionCall {
                comp,
                args,
                outputs,
                span,
            } => {
                scope.call(comp, args, outputs, *span)?;
            }
            rumoca_core::Statement::Assert {
                condition,
                message,
                level,
                span,
            } => {
                require_span(*span, "algorithm assertion")?;
                scope.expression(condition)?;
                scope.expression(message)?;
                if let Some(level) = level {
                    scope.expression(level)?;
                }
            }
            _ => {
                let span =
                    required_statement_span(statement, "unsupported model algorithm statement")?;
                return Err(ToDaeError::unsupported_algorithm(
                    "model",
                    "statement must be an assignment, assertion, function-call assignment, or \
                     conditional discrete update",
                    span,
                ));
            }
        }
    }
    Ok(())
}

fn is_direct_record_call_assignment(
    target: &rumoca_core::ComponentReference,
    value: &Expression,
) -> bool {
    target.parts().iter().all(|part| part.subs.is_empty())
        && matches!(
            value,
            Expression::FunctionCall {
                is_constructor: false,
                ..
            }
        )
}

pub(super) fn validate_function_call_callee(
    comp: &rumoca_core::Reference,
    span: Span,
) -> Result<(), ToDaeError> {
    require_span(span, "algorithm function-call assignment")?;
    if comp.parts().is_empty() || comp.parts().iter().any(|part| !part.subs.is_empty()) {
        return Err(ToDaeError::unsupported_algorithm(
            "model",
            "function-call assignment requires one resolved, unsubscripted function",
            span,
        ));
    }
    Ok(())
}

fn validate_function_call_output(
    output: &rumoca_core::ComponentReference,
    roles: &HashMap<VarName, PlannedRole>,
) -> Result<(), ToDaeError> {
    let target = output.to_var_name();
    let is_whole_coordinate =
        !output.parts().is_empty() && output.parts().iter().all(|part| part.subs.is_empty());
    let is_writable = matches!(
        roles.get(&target),
        Some(PlannedRole::DiscreteReal | PlannedRole::DiscreteValue | PlannedRole::Aggregate)
    );
    if is_whole_coordinate && is_writable {
        return Ok(());
    }
    Err(ToDaeError::unsupported_algorithm(
        "model",
        format!("function-call output `{target}` is not a whole discrete coordinate or record"),
        output.span(),
    ))
}

fn structured_assignment_pairs(
    target: &VarName,
    value: &Expression,
    roles: &HashMap<VarName, PlannedRole>,
) -> Option<Vec<VarName>> {
    let pairs = structured_assignment_names(target, value, roles.keys())?;
    let pairs = pairs
        .into_iter()
        .map(|(target_leaf, _)| target_leaf)
        .collect::<Vec<_>>();
    pairs
        .iter()
        .all(|target_leaf| {
            matches!(
                roles.get(target_leaf),
                Some(PlannedRole::DiscreteReal | PlannedRole::DiscreteValue)
            )
        })
        .then_some(pairs)
}
