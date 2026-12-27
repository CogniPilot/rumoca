//! An iterator passed as a callee's local dimension (MLS §§11.2.2, 12.2).
//!
//! Specialize the call, keeping the surrounding loop, the order of its
//! updates and its exit edges intact. A lazy selection invokes exactly one
//! checked specialization. Its last arm is exhaustive because it uses the
//! actual loop's closed range and the reference is to that very declaration.

use super::*;
use function_definitions::ComprehensionValues;
use rumoca_core::{DefId, ExpressionRewriter, IndexBinderProvenance, Statement, StatementRewriter};

// Bound the number of new call sites at a source occurrence. Wider or open
// domains keep the ordinary compact shape proof and its diagnostics.
const CASE_LIMIT: usize = 64;

type Range = (i64, i64, i64);

pub(super) fn specialize(flat: &flat::Model) -> Cow<'_, flat::Model> {
    let mut prepared = Cow::Borrowed(flat);
    let dependent = dimension_arguments(flat);
    if dependent.is_empty() {
        return prepared;
    }
    for (name, function) in &flat.functions {
        let mut calls = Calls {
            dependent: &dependent,
            ranges: Vec::new(),
            changed: false,
        };
        let mut needed = false;
        function_shapes::for_each_call(function, &mut |callee, args| {
            needed |= calls.index_argument(callee, args).is_some();
        });
        if needed {
            let body = calls.rewrite_statements(&function.body);
            if calls.changed {
                prepared.to_mut().functions[name].body = body;
            }
        }
    }
    prepared
}

fn dimension_arguments(flat: &flat::Model) -> HashMap<&VarName, Vec<usize>> {
    let mut dependent = HashMap::new();
    for (name, function) in &flat.functions {
        let reads = function_shapes::dimension_reads(&function.locals);
        let positions = function
            .inputs
            .iter()
            .enumerate()
            .filter_map(|(position, input)| {
                (input.dimensions().is_empty() && reads.contains(&VarName::new(&input.name)))
                    .then_some(position)
            })
            .collect::<Vec<_>>();
        if !positions.is_empty() {
            dependent.insert(name, positions);
        }
    }
    dependent
}

struct Calls<'a> {
    dependent: &'a HashMap<&'a VarName, Vec<usize>>,
    ranges: Vec<(DefId, Range)>,
    changed: bool,
}

impl Calls<'_> {
    fn index_argument(&self, callee: &VarName, args: &[Expression]) -> Option<(usize, DefId)> {
        self.dependent.get(callee)?.iter().find_map(|&position| {
            let Expression::VarRef {
                name, subscripts, ..
            } = args.get(position)?
            else {
                return None;
            };
            subscripts
                .is_empty()
                .then_some((position, name.target_def_id()?))
        })
    }
}

impl StatementRewriter for Calls<'_> {
    fn rewrite_statement(&mut self, statement: &Statement) -> Statement {
        let Statement::For {
            indices,
            equations,
            span,
        } = statement
        else {
            return self.walk_statement(statement);
        };
        let outer = self.ranges.len();
        for index in indices {
            if let IndexBinderProvenance::Source(id) = index.binder
                && let Ok(Some(range)) = static_function_range(
                    &index.range,
                    &HashMap::new(),
                    &ShapeEnvironment::default(),
                )
            {
                self.ranges.push((id, range));
            }
        }
        let equations = self.rewrite_statements(equations);
        self.ranges.truncate(outer);
        Statement::For {
            indices: indices.clone(),
            equations,
            span: *span,
        }
    }
}

impl ExpressionRewriter for Calls<'_> {
    fn rewrite_call_result(&mut self, id: rumoca_core::CallResultId, span: Span) -> Expression {
        Expression::CallResult { id, span }
    }

    fn rewrite_expression(&mut self, expression: &Expression) -> Expression {
        if let Expression::FunctionCall {
            name,
            args,
            is_constructor: false,
            span,
        } = expression
            && let Some((position, id)) = self.index_argument(name.var_name(), args)
            && let Some((_, range)) = self.ranges.iter().rev().find(|(binder, _)| *binder == id)
            && let Some(selected) = select_call(expression, &args[position], id, *range, *span)
        {
            self.changed = true;
            return selected;
        }
        self.walk_expression(expression)
    }
}

fn select_call(
    expression: &Expression,
    argument: &Expression,
    id: DefId,
    range: Range,
    span: Span,
) -> Option<Expression> {
    let mut cases = range_values(range).take(CASE_LIMIT + 1).collect::<Vec<_>>();
    if cases.len() > CASE_LIMIT {
        return None;
    }
    let last = cases.pop()?;
    let call = |value| ComprehensionValues::at_source_index(id, value, expression);
    if cases.is_empty() {
        return call(last);
    }
    let mut branches = Vec::with_capacity(cases.len());
    for value in cases {
        let condition = Expression::Binary {
            op: OpBinary::Eq,
            lhs: Box::new(argument.clone()),
            rhs: Box::new(Expression::Literal {
                value: Literal::Integer(value),
                span,
            }),
            span,
        };
        branches.push((condition, call(value)?));
    }
    Some(Expression::If {
        branches,
        else_branch: Box::new(call(last)?),
        span,
    })
}
