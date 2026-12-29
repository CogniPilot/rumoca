//! Which function inputs a specialization must key on by *value*.
//!
//! MLS §12.2 lets a function's declared array dimensions be written over its
//! inputs, and MLS §4.4.2 restricts a dimension to a scalar evaluable
//! Integer/enumeration/Boolean expression. Only an input whose *value* one of
//! those translation-time constructs actually reads can change a
//! specialization's shapes. A function assertion is a checked call-scoped
//! action when the shape key does not independently prove it; assertion-only
//! values therefore do not multiply shape specializations. Only shape-driving
//! inputs belong in
//! [`FunctionSpecializationKey::input_values`].
//!
//! Keying on any more than that is not merely wasteful. `g(1) … g(10)` would
//! mint ten byte-identical DAE functions that later stages resolve by name, and
//! `f(n) = if n <= 0 then 0 else 1 + f(n - 1)` would never reach the memoized
//! fixed point that makes the analysis terminate, because every activation
//! would carry a new key.
//!
//! Reading too *many* names is safe; reading too few is also safe, in the sense
//! that matters: an input whose value a dimension reads but whose value the key
//! drops leaves that dimension unproven, and `evaluate_shape_integer` rejects it
//! by name (`ED019`) instead of guessing an extent. Both errors are therefore
//! bounded, and this analysis errs toward reading more.

use super::*;

/// Input positions each callable must key a specialization on by value.
pub(super) struct ValueReadInputs {
    masks: HashMap<VarName, Vec<bool>>,
    /// The keyed positions a declared input or output dimension reads: the
    /// call's argument and result shapes fix their values at translation
    /// (MLS §10.1, §12.2). Every other keyed position is read only by the
    /// run-time body: a range, a `while` condition, a local dimension or a
    /// `fill` extent (MLS §11.2.2, §11.2.3).
    structural: HashMap<VarName, Vec<bool>>,
}

impl ValueReadInputs {
    pub(super) fn analyze(
        flat: &flat::Model,
        dimension_typed: &HashMap<VarName, Vec<bool>>,
    ) -> Self {
        let mut reads: HashMap<VarName, HashSet<VarName>> = flat
            .functions
            .iter()
            .map(|(name, function)| (name.clone(), declared_value_reads(function)))
            .collect();
        let mut masks = build_masks(flat, dimension_typed, &reads);
        // A call argument is a value read exactly when the callee keys on that
        // position, so the relation is closed under the static call graph. Each
        // round can only add names, and the name set of one function is finite,
        // so the loop terminates; the function count bounds the rounds because
        // one round propagates at least one edge of any chain that is still
        // growing.
        for _ in 0..=flat.functions.len() {
            let mut grew = false;
            for (name, function) in &flat.functions {
                let mut added = keyed_call_argument_names(function, &masks);
                added.extend(keyed_derivative_input_names(flat, function, &masks));
                let owned = reads.get_mut(name).expect("every function seeds its reads");
                grew |= added
                    .into_iter()
                    .fold(false, |grew, read| grew | owned.insert(read));
            }
            if !grew {
                break;
            }
            masks = build_masks(flat, dimension_typed, &reads);
        }
        let interface = flat
            .functions
            .iter()
            .map(|(name, function)| (name.clone(), interface_dimension_reads(function)))
            .collect();
        let structural = build_masks(flat, dimension_typed, &interface);
        Self { masks, structural }
    }

    /// Whether keyed input `ordinal` is read by a declared input or output
    /// dimension of the callee.
    pub(super) fn is_structural(&self, function: &VarName, ordinal: usize) -> bool {
        self.structural
            .get(function)
            .and_then(|mask| mask.get(ordinal))
            .copied()
            .unwrap_or(false)
    }

    /// Whether the specialization key carries input `ordinal` by value.
    pub(super) fn reads_value(&self, function: &VarName, ordinal: usize) -> bool {
        self.masks
            .get(function)
            .and_then(|mask| mask.get(ordinal))
            .copied()
            .unwrap_or(false)
    }
}

fn keyed_derivative_input_names(
    flat: &flat::Model,
    function: &rumoca_core::Function,
    masks: &HashMap<VarName, Vec<bool>>,
) -> Vec<VarName> {
    let mut names = Vec::new();
    for annotation in &function.derivatives {
        let Some(target) = annotation
            .derivative_function
            .resolved_function()
            .and_then(|reference| flat.get_function_instance(reference.instance_id))
        else {
            continue;
        };
        let Some(mask) = masks.get(&target.name) else {
            continue;
        };
        for (input, read) in function.inputs.iter().zip(mask) {
            if *read {
                names.push(VarName::new(&input.name));
            }
        }
    }
    names
}

/// Names `function` passes to a call position the callee keys on by value.
fn keyed_call_argument_names(
    function: &rumoca_core::Function,
    masks: &HashMap<VarName, Vec<bool>>,
) -> HashSet<VarName> {
    let mut names = HashSet::new();
    for_each_call(function, &mut |callee, arguments| {
        let Some(mask) = masks.get(callee) else {
            return;
        };
        for (argument, _) in arguments.iter().zip(mask).filter(|(_, keyed)| **keyed) {
            collect_read_names(argument, &mut names);
        }
    });
    names
}

fn build_masks(
    flat: &flat::Model,
    dimension_typed: &HashMap<VarName, Vec<bool>>,
    reads: &HashMap<VarName, HashSet<VarName>>,
) -> HashMap<VarName, Vec<bool>> {
    flat.functions
        .iter()
        .map(|(name, function)| {
            let typed = dimension_typed.get(name);
            let read = reads.get(name);
            let mask = function
                .inputs
                .iter()
                .enumerate()
                .map(|(ordinal, input)| {
                    typed.is_some_and(|typed| typed.get(ordinal).copied().unwrap_or(false))
                        && read.is_some_and(|read| read.contains(&VarName::new(&input.name)))
                })
                .collect();
            (name.clone(), mask)
        })
        .collect()
}

/// Names whose value a translation-time construct of `function` reads.
///
/// The translation-time constructs are the ones that reach
/// `evaluate_shape_integer` / `ShapeEnvironment::proven_extent`: a declared
/// dimension (MLS §12.2), a compact range bound (MLS §10.4.1, §11.2.2), a
/// `zeros`/`ones`/`fill` extent (MLS §10.3), and a `while` condition, which
/// bounds the pass domain of its compact fold the way a range bounds a `for`
/// (MLS §11.2.3). A read of a local or output is a read of every value it is
/// defined from: its declaration equation (MLS §12.4.4) and every whole
/// assignment to it.
fn declared_value_reads(function: &rumoca_core::Function) -> HashSet<VarName> {
    let mut reads = dimension_reads(
        function
            .inputs
            .iter()
            .chain(&function.outputs)
            .chain(&function.locals),
    );
    for_each_expression(function, &mut |expression| match expression {
        Expression::Range {
            start, step, end, ..
        } => {
            collect_read_names(start, &mut reads);
            if let Some(step) = step {
                collect_read_names(step, &mut reads);
            }
            collect_read_names(end, &mut reads);
        }
        Expression::BuiltinCall {
            function: BuiltinFunction::Zeros | BuiltinFunction::Ones | BuiltinFunction::Fill,
            args,
            ..
        } => {
            for argument in args {
                collect_read_names(argument, &mut reads);
            }
        }
        _ => {}
    });
    for_each_statement(&function.body, &mut |statement| {
        if let rumoca_core::Statement::While { block, .. } = statement {
            collect_read_names(&block.cond, &mut reads);
        }
    });
    for variable in function.outputs.iter().chain(&function.locals) {
        if super::record_fields::has_colon(variable) {
            collect_source_guards(&function.body, &variable.name, &mut reads);
        }
    }
    close_over_definitions(function, &mut reads);
    reads
}

/// A whole assignment can size a colon axis (MLS §12.4.5). In an if-chain
/// each condition selects its own arm and can exclude every later source.
/// A condition after the last such assignment cannot affect its shape.
fn collect_source_guards(
    body: &[rumoca_core::Statement],
    target: &str,
    reads: &mut HashSet<VarName>,
) -> bool {
    let mut writes = false;
    for statement in body {
        let rumoca_core::Statement::If {
            cond_blocks,
            else_block,
            ..
        } = statement
        else {
            writes |= super::expression_rules::whole_array_assignment(statement, target).is_some();
            continue;
        };
        let mut selected = else_block
            .as_deref()
            .is_some_and(|arm| collect_source_guards(arm, target, reads));
        for arm in cond_blocks.iter().rev() {
            selected |= collect_source_guards(&arm.stmts, target, reads);
            if selected {
                collect_read_names(&arm.cond, reads);
            }
        }
        writes |= selected;
    }
    writes
}

/// Names a declared input or output dimension of `function` reads.
fn interface_dimension_reads(function: &rumoca_core::Function) -> HashSet<VarName> {
    let mut reads = dimension_reads(function.inputs.iter().chain(&function.outputs));
    close_over_definitions(function, &mut reads);
    reads
}

pub(in crate::construction) fn dimension_reads<'a>(
    declarations: impl IntoIterator<Item = &'a rumoca_core::FunctionParam>,
) -> HashSet<VarName> {
    let mut reads = HashSet::new();
    for value in declarations {
        for subscript in &value.shape_expr {
            if let Subscript::Expr { expr, .. } = subscript {
                collect_read_names(expr, &mut reads);
            }
        }
    }
    reads
}

/// Extend `reads` with every name the definitions of a read local or output
/// read, to a fixed point.
fn close_over_definitions(function: &rumoca_core::Function, reads: &mut HashSet<VarName>) {
    let definitions = value_definitions(function);
    for _ in 0..=definitions.len() {
        let mut added = HashSet::new();
        for name in reads.iter() {
            for definition in definitions.get(name).into_iter().flatten() {
                collect_read_names(definition, &mut added);
            }
        }
        let before = reads.len();
        reads.extend(added);
        if reads.len() == before {
            break;
        }
    }
}

/// The values each local and output is defined from: its declaration
/// equation and the value of every whole assignment to it.
fn value_definitions(function: &rumoca_core::Function) -> HashMap<VarName, Vec<&Expression>> {
    let mut definitions: HashMap<VarName, Vec<&Expression>> = HashMap::new();
    for value in function.locals.iter().chain(&function.outputs) {
        if let Some(default) = &value.default {
            definitions
                .entry(VarName::new(&value.name))
                .or_default()
                .push(default);
        }
    }
    for_each_statement(&function.body, &mut |statement| {
        if let rumoca_core::Statement::Assignment { comp, value, .. } = statement
            && let [part] = comp.parts()
            && part.subs.is_empty()
        {
            definitions
                .entry(VarName::new(&part.ident))
                .or_default()
                .push(value);
        }
    });
    definitions
}

/// Every free reference name in `expression`.
///
/// This deliberately does not model which operand position an extent rule
/// would actually fold: `evaluate_shape_integer` ends in a whole-expression
/// `proven_extent` fold, so any name the expression mentions can decide the
/// result.
fn collect_read_names(expression: &Expression, reads: &mut HashSet<VarName>) {
    if let Expression::VarRef { name, .. } = expression {
        reads.insert(name.var_name().clone());
        if let Some(reference) = name.component_ref()
            && let [receiver, _, ..] = reference.parts()
        {
            reads.insert(VarName::new(&receiver.ident));
        }
    }
    for child in expression_children(crate::construction::FUNCTION_BODY_CALLS, expression) {
        collect_read_names(child, reads);
    }
}

pub(in crate::construction) fn for_each_call(
    function: &rumoca_core::Function,
    visit: &mut impl FnMut(&VarName, &[Expression]),
) {
    for_each_expression(function, &mut |expression| {
        if let Expression::FunctionCall { name, args, .. } = expression {
            visit(name.var_name(), args);
        }
    });
    for_each_statement(&function.body, &mut |statement| {
        if let rumoca_core::Statement::FunctionCall { comp, args, .. } = statement {
            visit(comp.var_name(), args);
        }
    });
}

/// Visit every expression of `function`, including nested sub-expressions.
fn for_each_expression(function: &rumoca_core::Function, visit: &mut impl FnMut(&Expression)) {
    for value in function
        .inputs
        .iter()
        .chain(&function.outputs)
        .chain(&function.locals)
    {
        if let Some(default) = &value.default {
            visit_expression_tree(default, visit);
        }
    }
    for_each_statement(&function.body, &mut |statement| {
        for expression in statement_expressions(statement) {
            visit_expression_tree(expression, visit);
        }
    });
}

/// Root expressions owned by a Flat function declaration and all nested flow
/// statements. Expression-tree recursion remains the responsibility of the
/// consuming analysis, matching `all_model_expressions`.
pub(in crate::construction) fn function_expressions(
    function: &rumoca_core::Function,
) -> Vec<&Expression> {
    let mut expressions = Vec::new();
    for parameter in function
        .inputs
        .iter()
        .chain(&function.outputs)
        .chain(&function.locals)
    {
        expressions.extend(parameter_expressions(parameter));
    }
    collect_statement_expression_roots(&function.body, &mut expressions);
    expressions
}

pub(super) fn parameter_expressions(
    parameter: &rumoca_core::FunctionParam,
) -> impl Iterator<Item = &Expression> {
    let axes = parameter
        .shape_expr
        .iter()
        .filter_map(|subscript| match subscript {
            rumoca_core::Subscript::Expr { expr, .. } => Some(expr.as_ref()),
            _ => None,
        });
    parameter
        .default
        .iter()
        .chain(&parameter.min)
        .chain(&parameter.max)
        .chain(axes)
}

/// Root expressions owned by `statements` and all nested flow statements.
pub(in crate::construction) fn statement_expression_roots(
    statements: &[rumoca_core::Statement],
) -> Vec<&Expression> {
    let mut expressions = Vec::new();
    collect_statement_expression_roots(statements, &mut expressions);
    expressions
}

fn collect_statement_expression_roots<'function>(
    statements: &'function [rumoca_core::Statement],
    expressions: &mut Vec<&'function Expression>,
) {
    for statement in statements {
        expressions.extend(statement_expressions(statement));
        match statement {
            rumoca_core::Statement::For { equations, .. } => {
                collect_statement_expression_roots(equations, expressions);
            }
            rumoca_core::Statement::While { block, .. } => {
                collect_statement_expression_roots(&block.stmts, expressions);
            }
            rumoca_core::Statement::If {
                cond_blocks,
                else_block,
                ..
            } => {
                for block in cond_blocks {
                    collect_statement_expression_roots(&block.stmts, expressions);
                }
                collect_statement_expression_roots(
                    else_block.as_deref().unwrap_or_default(),
                    expressions,
                );
            }
            rumoca_core::Statement::When { blocks, .. } => {
                for block in blocks {
                    collect_statement_expression_roots(&block.stmts, expressions);
                }
            }
            rumoca_core::Statement::Assignment { .. }
            | rumoca_core::Statement::FunctionCall { .. }
            | rumoca_core::Statement::Reinit { .. }
            | rumoca_core::Statement::Assert { .. }
            | rumoca_core::Statement::Empty { .. }
            | rumoca_core::Statement::Return { .. }
            | rumoca_core::Statement::Break { .. } => {}
        }
    }
}

fn visit_expression_tree(expression: &Expression, visit: &mut impl FnMut(&Expression)) {
    visit(expression);
    for child in expression_children(crate::construction::FUNCTION_BODY_CALLS, expression) {
        visit_expression_tree(child, visit);
    }
}

/// Visit every statement of `statements`, including nested bodies.
pub(in crate::construction) fn for_each_statement<'a>(
    statements: &'a [rumoca_core::Statement],
    visit: &mut impl FnMut(&'a rumoca_core::Statement),
) {
    for statement in statements {
        visit(statement);
        match statement {
            rumoca_core::Statement::For { equations, .. } => for_each_statement(equations, visit),
            rumoca_core::Statement::While { block, .. } => for_each_statement(&block.stmts, visit),
            rumoca_core::Statement::If {
                cond_blocks,
                else_block,
                ..
            } => {
                for block in cond_blocks {
                    for_each_statement(&block.stmts, visit);
                }
                for_each_statement(else_block.as_deref().unwrap_or_default(), visit);
            }
            rumoca_core::Statement::When { blocks, .. } => {
                for block in blocks {
                    for_each_statement(&block.stmts, visit);
                }
            }
            rumoca_core::Statement::Assignment { .. }
            | rumoca_core::Statement::FunctionCall { .. }
            | rumoca_core::Statement::Reinit { .. }
            | rumoca_core::Statement::Assert { .. }
            | rumoca_core::Statement::Empty { .. }
            | rumoca_core::Statement::Return { .. }
            | rumoca_core::Statement::Break { .. } => {}
        }
    }
}

/// The expressions one statement owns directly, excluding nested bodies.
fn statement_expressions(statement: &rumoca_core::Statement) -> Vec<&Expression> {
    let mut expressions = Vec::new();
    match statement {
        rumoca_core::Statement::Assignment { comp, value, .. } => {
            expressions.extend(component_subscript_expressions(comp));
            expressions.push(value);
        }
        rumoca_core::Statement::Reinit {
            variable, value, ..
        } => {
            expressions.extend(component_subscript_expressions(variable));
            expressions.push(value);
        }
        rumoca_core::Statement::For { indices, .. } => {
            expressions.extend(indices.iter().map(|index| &index.range));
        }
        rumoca_core::Statement::While { block, .. } => expressions.push(&block.cond),
        rumoca_core::Statement::If { cond_blocks, .. } => {
            expressions.extend(cond_blocks.iter().map(|block| &block.cond))
        }
        rumoca_core::Statement::When { blocks, .. } => {
            expressions.extend(blocks.iter().map(|block| &block.cond));
        }
        rumoca_core::Statement::FunctionCall { comp, args, .. } => {
            if let Some(component) = comp.component_ref() {
                expressions.extend(component_subscript_expressions(component));
            }
            expressions.extend(args);
        }
        rumoca_core::Statement::Assert {
            condition,
            message,
            level,
            ..
        } => {
            expressions.push(condition);
            expressions.push(message);
            expressions.extend(level.as_deref());
        }
        rumoca_core::Statement::Empty { .. }
        | rumoca_core::Statement::Return { .. }
        | rumoca_core::Statement::Break { .. } => {}
    }
    expressions
}

fn component_subscript_expressions(
    component: &rumoca_core::ComponentReference,
) -> Vec<&Expression> {
    component
        .parts()
        .iter()
        .flat_map(|part| part.subs.iter())
        .filter_map(|subscript| match subscript {
            Subscript::Expr { expr, .. } => Some(expr.as_ref()),
            Subscript::Index { .. } | Subscript::Colon { .. } => None,
        })
        .collect()
}
