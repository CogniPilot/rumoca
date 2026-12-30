use super::*;

#[derive(Debug)]
pub(super) struct WireFunctionComponent {
    pub(super) functions: Box<[usize]>,
    pub(super) recursive: bool,
    pub(super) construction_start: usize,
    pub(super) expression_end: usize,
}

pub(super) fn function_components(
    wire: &StorageWire,
) -> Result<Vec<WireFunctionComponent>, DaeConstructionError> {
    let children = ExpressionChildren::new(&wire.expressions)?;
    let expression_scopes = expression_scopes(&wire.expressions, &children)?;
    let mut dependencies = Vec::with_capacity(wire.functions.len());
    let mut expression_ends = Vec::with_capacity(wire.functions.len());
    for function in &wire.functions {
        let (function_dependencies, expression_end) =
            function_dependencies(wire, function, &children)?;
        dependencies.push(function_dependencies);
        expression_ends.push(expression_end);
    }
    for (expression, scope) in expression_scopes.into_iter().enumerate() {
        if let Some(function) = scope {
            let end = expression_ends
                .get_mut(function)
                .ok_or_else(|| malformed("expressions.nodes.function_scope"))?;
            *end = (*end).max(expression + 1);
        }
    }
    let mut components = rumoca_core::dependency_first_sccs(&dependencies)
        .map_err(|_| malformed("functions.dependencies"))?
        .into_iter()
        .map(|component| WireFunctionComponent {
            construction_start: component
                .members
                .iter()
                .map(|&function| wire.functions[function].construction_start as usize)
                .min()
                .unwrap_or(0),
            expression_end: component
                .members
                .iter()
                .map(|&function| expression_ends[function])
                .max()
                .unwrap_or(0),
            functions: component.members,
            recursive: component.recursive,
        })
        .collect::<Vec<_>>();
    let mut expected = 0;
    for component in &components {
        for &function in &component.functions {
            if function != expected {
                return Err(malformed("functions.dependency_order"));
            }
            expected += 1;
        }
    }
    if expected != wire.functions.len() {
        return Err(malformed("functions.dependency_order"));
    }
    let mut previous_end = 0;
    for component in &mut components {
        if component.functions.iter().any(|&function| {
            wire.functions[function].construction_start as usize != component.construction_start
        }) || component.construction_start < previous_end
        {
            return Err(malformed("function construction order"));
        }
        let issued_end = wire.functions[component.functions[0]].construction_end as usize;
        if component
            .functions
            .iter()
            .any(|&function| wire.functions[function].construction_end as usize != issued_end)
            || issued_end < component.construction_start
            || component.expression_end > issued_end
        {
            return Err(malformed("function construction extent"));
        }
        component.expression_end = issued_end;
        if component.expression_end < previous_end {
            return Err(malformed("functions.expression_order"));
        }
        component.expression_end = component.expression_end.max(previous_end);
        previous_end = component.expression_end;
    }
    Ok(components)
}

struct ExpressionChildren {
    operand_starts: Vec<usize>,
    subscript_starts: Vec<usize>,
    /// Source ordinal each emitted record occupies; a model quotient owner
    /// record spans seven source ordinals, everything else one.
    source_starts: Vec<u32>,
    source_count: usize,
}

impl ExpressionChildren {
    fn new(arena: &ExpressionArenaWire) -> Result<Self, DaeConstructionError> {
        let mut operand_starts = Vec::with_capacity(arena.nodes.len());
        let mut subscript_starts = Vec::with_capacity(arena.nodes.len());
        let mut source_starts = Vec::with_capacity(arena.nodes.len());
        let mut operand = 0_usize;
        let mut subscript = 0_usize;
        let mut source = 0_usize;
        for node in &arena.nodes {
            operand_starts.push(operand);
            subscript_starts.push(subscript);
            source_starts.push(u32::try_from(source).map_err(|_| malformed("expressions.nodes"))?);
            operand = operand
                .checked_add(operand_count(node) as usize)
                .ok_or_else(|| malformed("expressions.operands"))?;
            subscript = subscript
                .checked_add(subscript_count(node) as usize)
                .ok_or_else(|| malformed("expressions.subscripts"))?;
            source = source
                .checked_add(source_width(node) as usize)
                .ok_or_else(|| malformed("expressions.nodes"))?;
        }
        if operand != arena.operands.len() || subscript != arena.subscripts.len() {
            return Err(malformed("expressions.packed_buffers"));
        }
        Ok(Self {
            operand_starts,
            subscript_starts,
            source_starts,
            source_count: source,
        })
    }

    /// The emitted record occupying one exact source ordinal.
    ///
    /// A reference into the interior of an owner batch names an
    /// operation-produced identity the wire never carries; walking it is a
    /// malformed wire, not a lookup miss.
    fn record_of_source(&self, source: u32) -> Result<usize, DaeConstructionError> {
        self.source_starts
            .binary_search(&source)
            .map_err(|_| malformed("expressions.nodes.dependency_order"))
    }

    fn push(
        &self,
        arena: &ExpressionArenaWire,
        expression: usize,
        pending: &mut Vec<u32>,
    ) -> Result<(), DaeConstructionError> {
        let node = arena
            .nodes
            .get(expression)
            .ok_or_else(|| malformed("expressions.nodes"))?;
        match node {
            ExprNodeWire::Unary { operand, .. }
            | ExprNodeWire::Field { base: operand, .. }
            | ExprNodeWire::PassAssigned { operand }
            | ExprNodeWire::Comprehension { body: operand, .. } => pending.push(*operand),
            ExprNodeWire::Binary { lhs, rhs, .. }
            | ExprNodeWire::RuntimeQuotientOwner { lhs, rhs, .. } => pending.extend([*lhs, *rhs]),
            ExprNodeWire::Index { base, .. } => pending.push(*base),
            ExprNodeWire::ArrayUpdate { base, value, .. } => pending.extend([*base, *value]),
            _ => {}
        }
        let operand_start = self.operand_starts[expression];
        let operand_end = operand_start + operand_count(node) as usize;
        pending.extend(arena.operands[operand_start..operand_end].iter().copied());
        let subscript_start = self.subscript_starts[expression];
        let subscript_end = subscript_start + subscript_count(node) as usize;
        for subscript in &arena.subscripts[subscript_start..subscript_end] {
            match subscript.kind {
                PackedSubscriptKindWire::Index(value) | PackedSubscriptKindWire::Slice(value) => {
                    pending.push(value)
                }
                PackedSubscriptKindWire::Whole => {}
            }
        }
        Ok(())
    }
}

fn operand_count(node: &ExprNodeWire) -> u32 {
    match node {
        ExprNodeWire::Conditional { operand_count }
        | ExprNodeWire::Array { operand_count, .. }
        | ExprNodeWire::Record { operand_count, .. }
        | ExprNodeWire::Builtin { operand_count, .. }
        | ExprNodeWire::Call { operand_count, .. } => *operand_count,
        _ => 0,
    }
}

fn source_width(node: &ExprNodeWire) -> u32 {
    match node {
        ExprNodeWire::RuntimeQuotientOwner {
            kind:
                QuotientOwnerKindWire::Model { .. } | QuotientOwnerKindWire::StructuredModel { .. },
            ..
        } => 7,
        _ => 1,
    }
}

fn subscript_count(node: &ExprNodeWire) -> u32 {
    match node {
        ExprNodeWire::Index {
            subscript_count, ..
        }
        | ExprNodeWire::ArrayUpdate {
            subscript_count, ..
        } => *subscript_count,
        _ => 0,
    }
}

fn function_dependencies(
    wire: &StorageWire,
    function: &FunctionEntryWire,
    children: &ExpressionChildren,
) -> Result<(Vec<usize>, usize), DaeConstructionError> {
    let mut pending = Vec::new();
    let mut dependencies = Vec::new();
    push_statement_roots(&function.statements, &mut pending, &mut dependencies);
    // An external interface roots its own argument expressions, so they are
    // replayed inside the owning component exactly like body assignments.
    if let Some(external) = &function.external {
        for argument in &external.arguments {
            if let ExternalArgumentEntry::Input(expression) = argument {
                pending.push(*expression);
            }
        }
    }
    let mut seen = vec![false; children.source_count];
    let mut expression_end = 0;
    while let Some(raw) = pending.pop() {
        let expression = raw as usize;
        expression_end = expression_end.max(expression + 1);
        let visited = seen
            .get_mut(expression)
            .ok_or_else(|| malformed("functions.statements.rhs"))?;
        if std::mem::replace(visited, true) {
            continue;
        }
        let record = children.record_of_source(raw)?;
        if let ExprNodeWire::Call {
            function: callee, ..
        } = wire.expressions.nodes[record]
        {
            dependencies.push(callee as usize);
        }
        children.push(&wire.expressions, record, &mut pending)?;
    }
    dependencies.sort_unstable();
    dependencies.dedup();
    if dependencies
        .last()
        .is_some_and(|&index| index >= wire.functions.len())
    {
        return Err(malformed("functions.call.function"));
    }
    Ok((dependencies, expression_end))
}

/// Function scope per SOURCE expression ordinal.
///
/// Owner records widen the source stream: a model owner contributes seven
/// model-scope ordinals and requires model-scope operands; a function owner
/// contributes one ordinal in exactly its recorded function scope.
fn expression_scopes(
    arena: &ExpressionArenaWire,
    children: &ExpressionChildren,
) -> Result<Vec<Option<usize>>, DaeConstructionError> {
    let mut scopes = Vec::with_capacity(children.source_count);
    for (index, node) in arena.nodes.iter().enumerate() {
        let leaf = match node {
            ExprNodeWire::Coordinate(CoordinateWire::FunctionParameter { function, .. })
            | ExprNodeWire::FunctionValue { function, .. }
            | ExprNodeWire::FunctionFoldParameter { function, .. }
            | ExprNodeWire::FunctionFoldOutput { function, .. }
            | ExprNodeWire::AssignedParameter { function, .. }
            | ExprNodeWire::FunctionConditionalOutput { function } => Some(*function as usize),
            _ => None,
        };
        let mut scope = leaf;
        let mut operands = Vec::new();
        children.push(arena, index, &mut operands)?;
        for operand in operands {
            let operand = operand as usize;
            if operand >= scopes.len() {
                return Err(malformed("expressions.nodes.dependency_order"));
            }
            let child = scopes[operand];
            scope = match (scope, child) {
                (None, child) => child,
                (scope, None) => scope,
                (Some(lhs), Some(rhs)) if lhs == rhs => Some(lhs),
                (Some(_), Some(_)) => {
                    return Err(malformed("expressions.nodes.function_scope"));
                }
            };
        }
        match node {
            ExprNodeWire::RuntimeQuotientOwner {
                kind:
                    QuotientOwnerKindWire::Model { .. } | QuotientOwnerKindWire::StructuredModel { .. },
                ..
            } => {
                if scope.is_some() {
                    return Err(malformed("expressions.nodes.function_scope"));
                }
                scopes.extend([None; 7]);
            }
            ExprNodeWire::RuntimeQuotientOwner {
                kind: QuotientOwnerKindWire::Function { function },
                ..
            } => {
                let function = *function as usize;
                if scope.is_some_and(|found| found != function) {
                    return Err(malformed("expressions.nodes.function_scope"));
                }
                scopes.push(Some(function));
            }
            _ => scopes.push(scope),
        }
    }
    Ok(scopes)
}

fn push_statement_roots(
    statements: &[FunctionStatementInput],
    pending: &mut Vec<u32>,
    dependencies: &mut Vec<usize>,
) {
    for statement in statements {
        match statement {
            FunctionStatementInput::Assignment { rhs, .. } => pending.push(*rhs),
            FunctionStatementInput::RequireAssigned { .. } => {}
            FunctionStatementInput::Procedure {
                function,
                arguments,
                ..
            } => {
                dependencies.push(*function as usize);
                pending.extend(arguments);
            }
            FunctionStatementInput::AssignmentGroup { assignments } => {
                pending.extend(assignments.iter().map(|assignment| assignment.rhs));
            }
            FunctionStatementInput::Assertion {
                condition, message, ..
            } => {
                pending.push(*condition);
                pending.push(*message);
            }
            FunctionStatementInput::For {
                statements,
                continuation,
                ..
            } => {
                pending.extend(continuation.iter().copied());
                push_statement_roots(statements, pending, dependencies);
            }
            FunctionStatementInput::Conditional {
                conditions,
                branches,
                fallback,
                ..
            } => {
                pending.extend(conditions.iter().copied());
                for branch in branches.iter().chain(std::iter::once(fallback)) {
                    push_statement_roots(&branch.statements, pending, dependencies);
                }
            }
        }
    }
}
