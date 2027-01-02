//! eFMI Beta 2 §§3.4 and 3.9. The checked subset uses pure helpers and
//! whole-variable initialization. A partial write cannot establish a whole
//! array definition. Each conditional branch, including
//! a missing fallback, contributes to the intersection of definite writes.
use std::collections::{BTreeMap, BTreeSet};

use crate::ast::{
    BlockMethodKind as Method, Condition, Dimension, Direction, Expression, ForLoop, FunctionCall,
    FunctionKind, IfStatement, LimitTarget, Reference, Spanned, Statement,
};
use crate::diagnostic::{GalecError, PathSegment};

use super::context::{BlockContext, Cursor, EntityKind, lexeme};

fn initializer(kind: EntityKind) -> Method {
    match kind {
        EntityKind::Constant => Method::InitializeConstants,
        EntityKind::TunableParameter => Method::InitializeTunableParameters,
        EntityKind::DependentParameter => Method::InitializeDependentParameters,
        EntityKind::Input => Method::InitializeInputs,
        EntityKind::Output | EntityKind::State => Method::InitializeStatesAndOutputs,
    }
}

pub(super) fn check(ctx: &BlockContext<'_>, diags: &mut Vec<GalecError>) {
    let block = ctx.block;
    let mut checker = Proof {
        ctx,
        diags,
        cursor: Cursor::for_block(ctx),
        method: None,
        assigned: BTreeSet::new(),
        locals: BTreeMap::new(),
        iterator_bounds: BTreeMap::new(),
    };
    for compartment in &block.compartments {
        checker.reject(
            "Beta 2 excludes record definitions",
            lexeme(&compartment.name),
        );
    }
    for function in &block.public_functions {
        checker.reject("unexpected public function", lexeme(&function.name));
    }
    for body in ctx.bodies() {
        checker.cursor = Cursor::for_body(ctx, &body);
        checker.method = body.method;
        checker.assigned.clear();
        checker.locals = body
            .locals
            .iter()
            .chain(
                body.parameters
                    .iter()
                    .filter(|p| p.direction == Direction::Output)
                    .map(|p| &p.decl),
            )
            .map(|decl| {
                (
                    lexeme(&decl.name),
                    decl.dimensions.iter().map(extent).collect(),
                )
            })
            .collect();
        if body.method.is_none() && body.kind == FunctionKind::Stateful {
            checker.reject(
                "procedural helpers are outside the checked subset",
                body.name.clone(),
            );
        }
        if body.parameters.windows(2).any(|pair| {
            pair[0].direction == Direction::Output && pair[1].direction == Direction::Input
        }) {
            checker.reject("inputs must precede outputs in", body.name.clone());
        }
        checker.statements(body.statements);
        for parameter in body.parameters {
            let name = lexeme(&parameter.decl.name);
            if parameter.direction == Direction::Output
                && !checker
                    .assigned
                    .contains(&Variable::Local(name.clone(), Vec::new()))
            {
                checker.reject("missing definite assignment to local output", name);
            }
        }
        for (name, entity) in &ctx.entities {
            if body.method == Some(initializer(entity.kind))
                && !checker.assigned.contains(&Variable::Block(name.clone()))
            {
                checker.reject("missing definite initialization of", name.clone());
            }
        }
    }
}

#[derive(Clone, Eq, PartialEq, Ord, PartialOrd)]
enum Variable {
    Block(String),
    Local(String, Vec<Index>),
}

/// A local definition is either whole (no coordinates), an element, or
/// a slice with one or more axes proven fully covered by bounded loops.
/// Iterator names cannot alias their ancestors, by the name analysis.
#[derive(Clone, Eq, PartialEq, Ord, PartialOrd)]
enum Index {
    Literal(i64),
    Iterator(String),
    All,
}

fn extent(d: &Dimension) -> Option<i64> {
    if let Dimension::Expr(Expression::Integer(n)) = d {
        Some(*n)
    } else {
        None
    }
}

fn coordinate(e: &Expression) -> Option<Index> {
    match e {
        Expression::Integer(n) => Some(Index::Literal(*n)),
        Expression::Ref(Reference::Local(index)) if index.subscripts.is_empty() => {
            Some(Index::Iterator(lexeme(&index.name)))
        }
        Expression::Paren(value) => coordinate(value),
        _ => None,
    }
}

struct Proof<'a, 'd> {
    ctx: &'a BlockContext<'a>,
    diags: &'d mut Vec<GalecError>,
    cursor: Cursor,
    method: Option<Method>,
    locals: BTreeMap<String, Vec<Option<i64>>>,
    assigned: BTreeSet<Variable>,
    iterator_bounds: BTreeMap<String, (i64, i64)>,
}

impl Proof<'_, '_> {
    fn reject(&mut self, reason: &'static str, name: String) {
        self.diags.push(GalecError::InterfaceEffect {
            location: self.cursor.here(),
            reason,
            name,
        });
    }

    fn access(&mut self, reference: &Reference, write: bool) {
        let parts = match reference {
            Reference::State(parts) => parts,
            Reference::Local(part) => {
                let name = lexeme(&part.name);
                if self.locals.contains_key(&name) {
                    self.local(name, &part.subscripts, write);
                }
                return;
            }
        };
        let Some(part) = parts.first() else { return };
        let name = lexeme(&part.name);
        let Some(entity) = self.ctx.entities.get(&name) else {
            return;
        };
        let owner = initializer(entity.kind);
        let Some(method) = self.method else {
            self.reject("pass block variables explicitly to pure helpers", name);
            return;
        };
        if write {
            if method != owner
                && !(method == Method::DoStep && owner == Method::InitializeStatesAndOutputs)
            {
                self.reject("forbidden write to", name);
            } else if part.subscripts.is_empty() {
                self.assigned.insert(Variable::Block(name));
            }
        } else if !method.initialized_on_entry(owner)
            && !self.assigned.contains(&Variable::Block(name.clone()))
        {
            self.reject("read before initialization of", name);
        }
    }

    fn local(&mut self, name: String, subscripts: &[Expression], write: bool) {
        let whole = Variable::Local(name.clone(), Vec::new());
        if self.assigned.contains(&whole) {
            return;
        }
        let coords = subscripts
            .iter()
            .map(coordinate)
            .collect::<Option<Vec<_>>>();
        if write {
            let Some(coords) = coords else { return };
            let literal =
                !coords.is_empty() && coords.iter().all(|c| matches!(c, Index::Literal(_)));
            self.assigned.insert(Variable::Local(name.clone(), coords));
            if literal && self.complete_literal_writes(&name) {
                self.assigned.insert(whole);
            }
            return;
        }
        if coords.is_none_or(|indices| !self.defined_element(&name, indices)) {
            self.reject("read before assignment to local", name);
        }
    }

    fn defined_element(&self, name: &str, indices: Vec<Index>) -> bool {
        let shape = &self.locals[name];
        let mut candidate = Variable::Local(name.to_owned(), indices);
        loop {
            if self.assigned.contains(&candidate) {
                return true;
            }
            // GALEC has no partial subscripting. A shorter definition only
            // comes from fully covered trailing axes in for_loop. Drop an
            // axis from the read only after proving it lies within that axis.
            let Variable::Local(_, coords) = &mut candidate else {
                return false;
            };
            let Some(index) = coords.pop() else {
                return false;
            };
            let Some(limit) = shape[coords.len()] else {
                return false;
            };
            let inside = match index {
                Index::Literal(i) => (1..=limit).contains(&i),
                Index::Iterator(name) => self
                    .iterator_bounds
                    .get(&name)
                    .is_some_and(|&(min, max)| min >= 1 && max <= limit),
                Index::All => false,
            };
            if !inside {
                return false;
            }
        }
    }

    // Distinct, in-bounds literal points can cover a fixed-size array.
    // Count the writes without ever allocating an extent-sized bitmap.
    fn complete_literal_writes(&self, name: &str) -> bool {
        let dimensions = &self.locals[name];
        let Some(count) = dimensions.iter().try_fold(1usize, |product, extent| {
            product.checked_mul(usize::try_from((*extent)?).ok()?)
        }) else {
            return false;
        };
        if count > self.assigned.len() {
            return false;
        }
        self.assigned
            .iter()
            .filter(|place| {
                matches!(place, Variable::Local(variable, coords) if variable == name
                && coords.len() == dimensions.len()
                && coords.iter().zip(dimensions).all(|(index, limit)|
                    matches!(index, Index::Literal(i) if *i >= 1 && Some(*i) <= *limit)))
            })
            .count()
            == count
    }

    fn for_loop(&mut self, loop_: &ForLoop) {
        let entry = self.assigned.clone();
        // An unknown endpoint cannot prove coverage of a literal axis.
        let (Expression::Integer(start), Expression::Integer(stop)) = (&loop_.start, &loop_.stop)
        else {
            self.statements(&loop_.body);
            self.assigned = entry;
            return;
        };
        let iterator = loop_.iterator.as_ref().map(lexeme);
        if let Some(name) = &iterator {
            self.iterator_bounds
                .insert(name.clone(), (*start.min(stop), *start.max(stop)));
        }
        self.statements(&loop_.body);
        if let Some(name) = &iterator {
            self.iterator_bounds.remove(name);
        }
        // Direction and nonzero stride were proved by dimensionality.
        // Only a unit stride can establish contiguous element coverage.
        if let Some(Expression::Integer(step)) = &loop_.step
            && step.unsigned_abs() != 1
        {
            self.assigned = entry;
            return;
        }
        let Some(iterator) = iterator else {
            return;
        };
        let position = Index::Iterator(iterator);
        let definitions = std::mem::replace(&mut self.assigned, entry);
        for definition in definitions {
            self.finish_loop_definition(definition, &position, *start.min(stop), *start.max(stop));
        }
    }

    fn finish_loop_definition(
        &mut self,
        mut definition: Variable,
        position: &Index,
        low: i64,
        high: i64,
    ) {
        if let Variable::Local(name, indices) = &mut definition
            && let Some(axis) = indices.iter().position(|i| i == position)
        {
            // Reusing one iterator on multiple axes covers a diagonal,
            // never the whole rectangle.
            if indices[axis + 1..].contains(position)
                || low != 1
                || self.locals[name].get(axis) != Some(&Some(high))
            {
                return;
            }
            indices[axis] = Index::All;
            while indices.last() == Some(&Index::All) {
                indices.pop();
            }
        }
        self.assigned.insert(definition);
    }

    fn statements(&mut self, statements: &[Spanned<Statement>]) {
        for (index, statement) in statements.iter().enumerate() {
            self.cursor.push(PathSegment::Statement(index));
            self.statement(&statement.node);
            self.cursor.pop();
        }
    }

    fn statement(&mut self, statement: &Statement) {
        match statement {
            Statement::Assignment { target, value } => {
                self.expression(value);
                self.access(target, true);
            }
            Statement::MultiAssignment { targets, call } => self.multi_assignment(targets, call),
            Statement::Call(call) => self.reject("bare function call", lexeme(&call.function)),
            Statement::If(branches) => self.branches(branches),
            Statement::For(loop_) => self.for_loop(loop_),
            Statement::Limit(targets) => self.limit(targets),
            Statement::Signal(_) => {}
        }
    }

    fn multi_assignment(&mut self, targets: &[Reference], call: &FunctionCall) {
        self.arguments(call);
        let mut seen = BTreeSet::new();
        if targets.is_empty() {
            self.reject(
                "empty non-procedural assignment from",
                lexeme(&call.function),
            );
        }
        for target in targets {
            let name = super::context::reference_lexeme(target);
            if !seen.insert(name.clone()) {
                self.reject("not proved disjoint in multi-assignment", name);
            }
            self.access(target, true);
        }
    }

    fn limit(&mut self, targets: &[LimitTarget]) {
        for target in targets {
            match target {
                LimitTarget::SelfState => {
                    self.reject("unrestricted block write via", "limit block".into())
                }
                LimitTarget::Reference(r) => {
                    self.access(r, false);
                    self.access(r, true);
                }
            }
        }
    }

    fn branches(&mut self, branches: &IfStatement) {
        let entry = self.assigned.clone();
        if let Some(fallback) = &branches.else_body {
            self.cursor.push(PathSegment::Else);
            self.statements(fallback);
            self.cursor.pop();
        }
        let mut common = self.assigned.clone();
        for (index, branch) in branches.branches.iter().enumerate() {
            self.cursor.push(PathSegment::Branch(index));
            self.assigned.clone_from(&entry);
            let guard = match &branch.condition {
                Condition::Expression(e) => Some(e),
                Condition::SignalCheck(check) => check.fallback.as_ref(),
            };
            if let Some(expression) = guard {
                self.expression(expression);
            }
            self.statements(&branch.body);
            common.retain(|name| self.assigned.contains(name));
            self.cursor.pop();
        }
        self.assigned = common;
    }

    fn arguments(&mut self, call: &FunctionCall) {
        for arg in &call.arguments {
            self.expression(arg);
        }
    }

    fn expression(&mut self, expression: &Expression) {
        match expression {
            Expression::Ref(r) | Expression::Neg(r) => self.access(r, false),
            Expression::Paren(e) | Expression::Not(e) => self.expression(e),
            Expression::Binary { lhs, rhs, .. } => {
                self.expression(lhs);
                self.expression(rhs);
            }
            Expression::Call(call) => self.arguments(call),
            Expression::If(branches) => {
                for (guard, value) in &branches.branches {
                    self.expression(guard);
                    self.expression(value);
                }
                self.expression(&branches.else_value);
            }
            Expression::Array(items) => {
                for item in items {
                    self.expression(item);
                }
            }
            // A static dimension query does not read the array value.
            Expression::Size { .. }
            | Expression::Integer(_)
            | Expression::Real(_)
            | Expression::Bool(_) => {}
        }
    }
}
