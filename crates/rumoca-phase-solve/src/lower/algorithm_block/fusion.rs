//! Bounded static specialization of already checked, total Real helpers.
//! Retain the call-bearing logical block. The alternative schedule only
//! substitutes immutable coordinate values, never arithmetic identities.
//! In particular 0*x, x*1 and the order of both operands survive.
mod finite;
mod resources;
mod terminal;

pub use terminal::{Action, TerminalPlan};

use super::*;

const NODE_LIMIT: usize = 256;

type Calls = Vec<(String, Span, usize)>;

#[derive(Clone, Debug)]
pub(super) struct Witness {
    pub(super) logical: SolveAlgorithmBlock,
    pub(super) calls: Calls,
}

#[derive(Clone, Debug, PartialEq, Eq, PartialOrd, Ord)]
struct Value {
    shape: Vec<u32>,
    cells: Vec<usize>,
}

impl Value {
    fn scalar(id: usize) -> Self {
        Self {
            shape: Vec::new(),
            cells: vec![id],
        }
    }

    fn single(&self) -> Option<usize> {
        self.shape.is_empty().then(|| self.cells[0])
    }
}

#[derive(Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
enum Node {
    Input(usize, usize),
    Literal(u64),
    Add(usize, usize),
    Sub(usize, usize),
    Mul(usize, usize),
}

#[derive(Default)]
struct Graph {
    nodes: Vec<(Node, Span)>,
    ids: BTreeMap<Node, usize>,
    // Owner identity is scoped to this one checked block. Versions include
    // the shape and every ordered cell, including signed-zero literal bits.
    cache: BTreeMap<(String, Vec<Value>), (usize, Value)>,
    calls: Calls,
    outputs: Vec<(usize, Value, Span)>,
    fuel: usize,
    remaining_output_cells: usize,
}

#[derive(Default)]
struct Frame {
    values: BTreeMap<VarId, Value>,
    indices: BTreeMap<String, i64>,
}

fn extent(variable: &Variable) -> Option<usize> {
    let shape = &variable.dims;
    if is_ranged(variable)
        || !matches!(
            variable.value_type.element_type(),
            SolveScalarType::Real { .. }
        )
        || shape.len() > 2
        || shape.iter().any(|n| !(1..=8).contains(n))
    {
        return None;
    }
    Some(shape.iter().product::<u32>() as usize)
}

impl Frame {
    fn offset(&self, shape: &[u32], subs: &[Expression]) -> Option<usize> {
        if subs.len() != shape.len() {
            return None;
        }
        let mut offset = 0;
        for (&size, sub) in shape.iter().zip(subs) {
            let i = match sub {
                Expression::Integer(i) => *i,
                Expression::Ref(Reference::Local(p)) if p.subscripts.is_empty() => {
                    *self.indices.get(p.name.lexeme())?
                }
                _ => return None,
            };
            if !(1..=i64::from(size)).contains(&i) {
                return None;
            }
            offset = offset * size as usize + usize::try_from(i - 1).ok()?;
        }
        Some(offset)
    }

    fn read(&self, scope: &MethodScope<'_>, reference: &Reference) -> Option<Value> {
        let (id, subs) = scope.resolve_place(reference).ok()?;
        let value = self.values.get(&id)?;
        if subs.is_empty() {
            return Some(value.clone());
        }
        Some(Value::scalar(value.cells[self.offset(&value.shape, subs)?]))
    }
}

// Only coordinate scaffolding: fills, copies, or a temporary basis cell
// restored after a whole-result call. Never admit a carried reduction.
fn coordinate_body(scope: &MethodScope<'_>, f: &ForLoop) -> Option<()> {
    let index = f.iterator.as_ref()?.lexeme();
    let cell = |r: &Reference| -> Option<VarId> {
        let (id, subs) = scope.resolve_place(r).ok()?;
        (matches!(id,VarId::Local(_)) && subs.iter().any(|s| matches!(s,
            Expression::Ref(Reference::Local(p)) if p.name.lexeme()==index && p.subscripts.is_empty()
        ))).then_some(id)
    };
    let mut body = f.body.as_slice();
    while let [s] = body
        && let Statement::For(inner) = &s.node
    {
        body = inner.body.as_slice();
    }
    match body {
        [s] => {
            let Statement::Assignment { target, value } = &s.node else {
                return None;
            };
            let out = cell(target)?;
            match value {
                Expression::Real(_) => Some(()),
                Expression::Call(c)
                    if !scope.scope.functions.is_user(c)
                        && matches!(Builtin::of(c), Some(Builtin::ToReal))
                        && matches!(c.arguments.as_slice(), [Expression::Integer(0)]) =>
                {
                    Some(())
                }
                Expression::Ref(r) if scope.resolve_place(r).ok()?.0 != out => Some(()),
                _ => None,
            }
        }
        [set, invoke, store, reset] => {
            let Statement::Assignment {
                target,
                value: Expression::Real(one),
            } = &set.node
            else {
                return None;
            };
            let Statement::Assignment {
                target: restored,
                value: Expression::Real(zero),
            } = &reset.node
            else {
                return None;
            };
            let seed = cell(target)?;
            if one.to_bits() != 1.0_f64.to_bits()
                || zero.to_bits() != 0
                || seed != cell(restored)?
                || scope.variable(seed).dims.len() != 1
            {
                return None;
            }
            let (result, call) = match &invoke.node {
                Statement::MultiAssignment { targets, call } if targets.len() == 1 => {
                    (&targets[0], call)
                }
                Statement::Assignment {
                    target,
                    value: Expression::Call(call),
                } => (target, call),
                _ => return None,
            };
            let (temp, subs) = scope.resolve_place(result).ok()?;
            let Statement::Assignment { target, value } = &store.node else {
                return None;
            };
            let out = cell(target)?;
            if !matches!(temp, VarId::Local(_))
                || !subs.is_empty()
                || temp == seed
                || temp == out
                || seed == out
            {
                return None;
            }
            let mut read = BTreeSet::new();
            for arg in &call.arguments {
                expression_reads(scope, arg, &mut read);
            }
            if read.contains(&temp) {
                return None;
            }
            expression_reads(scope, value, &mut read);
            (!read.contains(&out)).then_some(())
        }
        _ => None,
    }
}

impl Graph {
    fn intern(&mut self, node: Node, span: Span) -> Option<usize> {
        if let Some(id) = self.ids.get(&node) {
            return Some(*id);
        }
        let id = self.nodes.len();
        if id >= NODE_LIMIT {
            return None;
        }
        self.nodes.push((node, span));
        self.ids.insert(node, id);
        Some(id)
    }

    fn expression(
        &mut self,
        scope: &MethodScope<'_>,
        frame: &Frame,
        expr: &Expression,
        span: Span,
        depth: usize,
    ) -> Option<Value> {
        if depth > 32 {
            return None;
        }
        self.fuel = self.fuel.checked_sub(1)?;
        // The ordinary classifier treats unresolved calls as opaque. Only
        // exact owner calls enter the body walk, where all operands and every
        // executed statement are checked again, even on a cache hit.
        if !matches!(expr,Expression::Call(c) if scope.scope.functions.is_user(c)) {
            rumoca_ir_galec::RepeatableSignalEffect::prove(expr)?;
        }
        let mut eval = |e| self.expression(scope, frame, e, span, depth + 1);
        let node = match expr {
            Expression::Paren(inner) => return eval(inner),
            Expression::Ref(r) => return frame.read(scope, r),
            Expression::Real(x) if x.is_finite() => Node::Literal(x.to_bits()),
            Expression::Array(items) if (1..=8).contains(&items.len()) => {
                let cells = items
                    .iter()
                    .map(|x| eval(x)?.single())
                    .collect::<Option<_>>()?;
                return Some(Value {
                    shape: vec![u32::try_from(items.len()).ok()?],
                    cells,
                });
            }
            Expression::Binary { op, lhs, rhs } => {
                let a = eval(lhs)?.single()?;
                let b = eval(rhs)?.single()?;
                match op {
                    BinaryOp::Add => Node::Add(a, b),
                    BinaryOp::Sub => Node::Sub(a, b),
                    BinaryOp::Mul => Node::Mul(a, b),
                    _ => return None,
                }
            }
            Expression::Call(call) if scope.scope.functions.is_user(call) => {
                let args = call.arguments.iter().map(eval).collect::<Option<_>>()?;
                return self.call(scope, call, args, span, depth + 1);
            }
            Expression::Call(call)
                if matches!(Builtin::of(call), Some(Builtin::ToReal))
                    && matches!(call.arguments.as_slice(), [Expression::Integer(0)]) =>
            {
                Node::Literal(0)
            }
            _ => return None,
        };
        Some(Value::scalar(self.intern(node, span)?))
    }

    fn call(
        &mut self,
        parent: &MethodScope<'_>,
        call: &FunctionCall,
        args: Vec<Value>,
        span: Span,
        depth: usize,
    ) -> Option<Value> {
        let name = call.function.lexeme();
        let key = (name.to_owned(), args);
        let ordinal = self.calls.len();
        let representative = self.cache.get(&key).map_or(ordinal, |(first, _)| *first);
        self.calls.push((name.to_owned(), span, representative));
        let function = parent
            .scope
            .functions
            .source()
            .protected_functions
            .iter()
            .find(|f| f.name.lexeme() == name)?;
        let block = functions::function_block_scope(parent.scope);
        let scope = functions::function_scope(&block, function).ok()?;
        let mut frame = Frame::default();
        let mut inputs = key.1.iter();
        let mut output = None;
        for (i, v) in scope.locals.iter().enumerate() {
            extent(v)?;
            match v.storage {
                SolveStorageClass::Input => {
                    let value = inputs.next()?;
                    if value.shape != v.dims {
                        return None;
                    }
                    frame.values.insert(VarId::Local(i), value.clone());
                }
                SolveStorageClass::Output if output.is_none() => output = Some(VarId::Local(i)),
                SolveStorageClass::MethodLocal => {}
                _ => return None,
            }
        }
        if inputs.next().is_some() {
            return None;
        }
        self.run(&scope, &mut frame, &function.statements, depth)?;
        let value = frame.values.remove(&output?)?;
        // Compile-time replay charges all nested visits to the same fuel
        // budget and checks equality before sharing their runtime registers.
        if let Some((_, prior)) = self.cache.get(&key) {
            return (prior == &value).then_some(value);
        }
        self.cache.insert(key, (ordinal, value.clone()));
        Some(value)
    }

    fn run(
        &mut self,
        scope: &MethodScope<'_>,
        frame: &mut Frame,
        body: &[Spanned<Statement>],
        depth: usize,
    ) -> Option<()> {
        if depth > 32 {
            return None;
        }
        for s in body {
            self.fuel = self.fuel.checked_sub(1)?;
            match &s.node {
                Statement::MultiAssignment { targets, call } => {
                    let [target] = targets.as_slice() else {
                        return None;
                    };
                    let (id, subs) = scope.resolve_place(target).ok()?;
                    if !matches!(id, VarId::Local(_)) || !subs.is_empty() {
                        return None;
                    }
                    let args = call
                        .arguments
                        .iter()
                        .map(|arg| self.expression(scope, frame, arg, s.span, depth + 1))
                        .collect::<Option<_>>()?;
                    let value = self.call(scope, call, args, s.span, depth + 1)?;
                    let v = scope.variable(id);
                    extent(v)?;
                    if value.shape != v.dims {
                        return None;
                    }
                    frame.values.insert(id, value);
                }
                Statement::Assignment { target, value } => {
                    let value = self.expression(scope, frame, value, s.span, depth + 1)?;
                    let (id, subs) = scope.resolve_place(target).ok()?;
                    let v = scope.variable(id);
                    let count = extent(v)?;
                    if let VarId::Block(i) = id {
                        if v.storage != SolveStorageClass::Output
                            || !subs.is_empty()
                            || value.shape != v.dims
                        {
                            return None;
                        }
                        self.remaining_output_cells =
                            self.remaining_output_cells.checked_sub(count)?;
                        self.outputs.push((i, value, s.span));
                    } else if subs.is_empty() {
                        if value.shape != v.dims {
                            return None;
                        }
                        frame.values.insert(id, value);
                    } else {
                        let index = frame.offset(&v.dims, subs)?;
                        // Same zero initialization as the checked logical method.
                        let zero = self.intern(Node::Literal(0), s.span)?;
                        let dest = frame.values.entry(id).or_insert_with(|| Value {
                            shape: v.dims.clone(),
                            cells: vec![zero; count],
                        });
                        dest.cells[index] = value.single()?;
                    }
                }
                Statement::For(f) if f.row_contraction().is_none() && f.step.is_none() => {
                    coordinate_body(scope, f)?;
                    let name = f.iterator.as_ref()?.lexeme();
                    let (1, stop, 1) = loop_range(scope, f)? else {
                        return None;
                    };
                    if !(1..=8).contains(&stop)
                        || scope.local_names.contains_key(name)
                        || frame.indices.contains_key(name)
                    {
                        return None;
                    }
                    for i in 1..=stop {
                        frame.indices.insert(name.to_owned(), i);
                        self.run(scope, frame, &f.body, depth + 1)?;
                    }
                    frame.indices.remove(name);
                }
                _ => return None,
            }
        }
        Some(())
    }
}

fn coordinates<'p>(
    builder: &mut TypedProgramBuilder<'p>,
    arithmetic: SolveArithmeticProfile,
    variable: &Variable,
    offset: usize,
    span: Span,
) -> Result<Vec<ProgramRegister<'p>>, SolveProgramConstructionError> {
    let mut stride = 1;
    let mut indices = Vec::new();
    for &size in variable.dims.iter().rev() {
        let i = (offset / stride) % size as usize + 1;
        let index = SolveValue::integer(arithmetic, i as i64)
            .map_err(|_| SolveProgramConstructionError::TypeMismatch { provenance: span })?;
        indices.push(builder.constant(index, span)?);
        stride *= size as usize;
    }
    indices.reverse();
    Ok(indices)
}

impl Graph {
    fn emit<'p>(
        &self,
        scope: &BlockScope,
        builder: &mut TypedProgramBuilder<'p>,
        slots: &[ProgramSlot<'p>],
    ) -> Result<(), SolveProgramConstructionError> {
        let clear = builder.constant(SolveValue::boolean(false), scope.provenance)?;
        for &id in &scope.status {
            builder.store(slots[id], clear, scope.provenance)?;
        }
        // Demand driven liveness removes dead local initializers and overwritten
        // primal cells. Topological iteration preserves operand order.
        let mut live = vec![false; self.nodes.len()];
        for (_, output, _) in &self.outputs {
            for &cell in &output.cells {
                live[cell] = true;
            }
        }
        for (i, (node, _)) in self.nodes.iter().enumerate().rev() {
            if live[i]
                && let Node::Add(a, b) | Node::Sub(a, b) | Node::Mul(a, b) = node
            {
                live[*a] = true;
                live[*b] = true;
            }
        }
        let mut values = vec![clear; self.nodes.len()];
        let arithmetic = scope.arithmetic;
        for (i, &(node, span)) in self.nodes.iter().enumerate() {
            if !live[i] {
                continue;
            }
            values[i] = match node {
                Node::Input(slot, offset) => {
                    let x = builder.load(slots[slot], span)?;
                    let indices =
                        coordinates(builder, arithmetic, &scope.block[slot], offset, span)?;
                    if indices.is_empty() {
                        x
                    } else {
                        builder.project_element_dynamic(x, &indices, span)?
                    }
                }
                Node::Literal(bits) => {
                    builder.constant(SolveValue::real(arithmetic, f64::from_bits(bits)), span)?
                }
                Node::Add(a, b) => {
                    builder.binary(SolveBinaryOperator::Add, values[a], values[b], span)?
                }
                Node::Sub(a, b) => {
                    builder.binary(SolveBinaryOperator::Subtract, values[a], values[b], span)?
                }
                Node::Mul(a, b) => {
                    builder.binary(SolveBinaryOperator::Multiply, values[a], values[b], span)?
                }
            };
        }
        for (slot, output, span) in &self.outputs {
            let var = &scope.block[*slot];
            let mut x = values[output.cells[0]];
            if !output.shape.is_empty() {
                x = zero_filled(builder, arithmetic, &var.value_type, *span)?;
                for (offset, &cell) in output.cells.iter().enumerate() {
                    let indices = coordinates(builder, arithmetic, var, offset, *span)?;
                    x = builder.update_element(x, values[cell], &indices, *span)?;
                }
            }
            builder.store(slots[*slot], x, *span)?;
        }
        Ok(())
    }
}

fn sharing_graph(block: &Block, methods: &[(MethodScope<'_>, &BlockMethod)]) -> Option<Graph> {
    let step = SolveBlockMethodKind::DoStep;
    let (scope, body) = &methods[step as usize];
    let mut graph = Graph {
        fuel: 4096,
        remaining_output_cells: 256,
        ..Graph::default()
    };
    let mut frame = Frame::default();
    if !block.public_functions.is_empty() || scope.locals.iter().any(is_ranged) {
        return None;
    }
    for (i, v) in scope.scope.block.iter().enumerate() {
        if is_ranged(v) {
            return None;
        }
        if v.storage == SolveStorageClass::Input {
            let cells = (0..extent(v)?)
                .map(|j| graph.intern(Node::Input(i, j), v.span))
                .collect::<Option<_>>()?;
            frame.values.insert(
                VarId::Block(i),
                Value {
                    shape: v.dims.clone(),
                    cells,
                },
            );
        }
    }
    for kind in SolveBlockMethodKind::ALL {
        if kind != step && functions::calls_owner(scope.scope, methods[kind as usize].1) {
            return None;
        }
    }
    graph.run(scope, &mut frame, &body.statements, 0)?;
    if graph.calls.len() <= graph.cache.len() || graph.outputs.is_empty() {
        return None;
    }
    Some(graph)
}

pub(super) fn deploy(
    logical: &SolveAlgorithmBlock,
    block: &Block,
    methods: &[(MethodScope<'_>, &BlockMethod)],
) -> Option<(SolveAlgorithmBlock, Calls)> {
    let step = SolveBlockMethodKind::DoStep;
    let graph = sharing_graph(block, methods)?;
    let mut program = SolveAlgorithmBlock::construct(
        logical.arithmetic(),
        logical.slots().to_vec(),
        |kind, builder, slots| {
            let (scope, body) = &methods[kind as usize];
            if kind == step {
                graph.emit(scope.scope, builder, slots)?;
                Ok(Vec::new())
            } else {
                lower_method(builder, slots, scope, body)
            }
        },
    )
    .ok()?;
    for (kind, (scope, body)) in SolveBlockMethodKind::ALL.into_iter().zip(methods) {
        let declared = declared_signals(scope, body).ok()?;
        program = program
            .with_method_escapes(kind, declared.iter().map(|&s| scope.scope.status[s]))
            .ok()?;
    }
    program.workspace_layout(false).ok()?;
    Some((program, graph.calls))
}
