//! Beta 2 §3.6. The IR's arithmetic operators already mean element-wise
//! application. Verify the corresponding source dots before discarding them.
//! This proof only needs scalar vs array status. The checked IR still owns
//! type, rank agreement, index and name resolution diagnostics.
use std::collections::BTreeMap;

use rumoca_ir_galec::ast::{Block, Direction, Expression, Name, Reference, VariableDeclaration};
use rumoca_ir_galec::builtins::{find_builtin, find_lifted_base};

use super::GalecSyntaxError;
use super::generated::galec_grammar_trait as g;

#[derive(Debug, Default)]
pub(super) struct Operators {
    block: BTreeMap<String, usize>,
    local: BTreeMap<String, usize>,
    calls: Vec<(Vec<String>, bool)>,
}

type Dots = (bool, bool);

fn key(name: &Name) -> String {
    match name {
        Name::Ident(id, _) => id.as_str().to_owned(),
        Name::Quoted(text, _) => format!("'{text}'"),
    }
}

fn check(array: bool, dotted: bool) -> parol_runtime::Result<()> {
    if array == dotted {
        return Ok(());
    }
    Err(parol_runtime::ParolError::UserError(
        GalecSyntaxError::syntax("arithmetic operator dots must match the array operands")
            .into_anyhow(),
    ))
}

impl Operators {
    pub(super) fn declare(&mut self, decl: &VariableDeclaration, local: bool) {
        let scope = if local {
            &mut self.local
        } else {
            &mut self.block
        };
        scope.insert(key(&decl.name), decl.dimensions.len());
    }

    pub(super) fn end_function(&mut self) {
        self.local.clear();
    }

    pub(super) fn finish(&self, block: &Block) -> parol_runtime::Result<()> {
        // Protected functions can be declared after their callers.
        let outputs: BTreeMap<_, _> = block
            .protected_functions
            .iter()
            .filter_map(|function| {
                let output = function
                    .parameters
                    .iter()
                    .find(|p| p.direction == Direction::Output)?;
                Some((key(&function.name), !output.decl.dimensions.is_empty()))
            })
            .collect();
        for (names, dotted) in &self.calls {
            if names.iter().all(|name| outputs.contains_key(name)) {
                check(names.iter().any(|name| outputs[name]), *dotted)?;
            }
        }
        Ok(())
    }

    fn reference(&self, reference: &Reference) -> bool {
        let (scope, part) = match reference {
            Reference::Local(part) => (&self.local, part),
            Reference::State(parts) => (&self.block, &parts[0]),
        };
        // Unbound loop iterators are scalar. Resolution diagnoses unknowns.
        scope
            .get(&key(&part.name))
            .is_some_and(|rank| *rank > part.subscripts.len())
    }

    fn array(&self, value: &Expression, calls: &mut Vec<String>) -> bool {
        match value {
            Expression::Ref(r) | Expression::Neg(r) => self.reference(r),
            Expression::Array(_) => true,
            Expression::Paren(e) => self.array(e, calls),
            Expression::If(branches) => self.array(&branches.else_value, calls),
            Expression::Binary { lhs, rhs, .. } => self.array(lhs, calls) || self.array(rhs, calls),
            Expression::Call(call) => {
                let name = key(&call.function);
                if let Some(builtin) = find_builtin(&name) {
                    return builtin
                        .outputs
                        .first()
                        .is_some_and(|output| !output.ty.is_scalar());
                }
                if find_lifted_base(&name).is_some() {
                    return true;
                }
                calls.push(name);
                false
            }
            Expression::Integer(_)
            | Expression::Real(_)
            | Expression::Bool(_)
            | Expression::Size { .. }
            | Expression::Not(_) => false,
        }
    }

    fn operand(&mut self, value: &Expression, dotted: bool) -> parol_runtime::Result<()> {
        let mut calls = Vec::new();
        if self.array(value, &mut calls) {
            check(true, dotted)
        } else if calls.is_empty() {
            check(false, dotted)
        } else {
            self.calls.push((calls, dotted));
            Ok(())
        }
    }

    pub(super) fn neg(&self, neg: &g::Neg) -> parol_runtime::Result<()> {
        check(
            self.reference(&neg.reference),
            matches!(neg.neg_operator, g::NegOperator::MinusDot(_)),
        )
    }

    pub(super) fn chain<'a>(
        &mut self,
        first: &Expression,
        tails: impl Iterator<Item = (Dots, &'a Expression)>,
    ) -> parol_runtime::Result<()> {
        let mut previous = None;
        for ((left, right), value) in tails {
            if let Some(array) = previous {
                check(array, left)?;
            } else {
                self.operand(first, left)?;
            }
            self.operand(value, right)?;
            previous = Some(left || right);
        }
        Ok(())
    }

    pub(super) fn power(&mut self, power: &g::PowerExpr) -> parol_runtime::Result<()> {
        // Fold powers right-to-left. The right operand of each earlier
        // operator is the entire expression that follows it.
        let mut previous = None;
        let tails = &power.power_expr_list;
        let operands =
            std::iter::once(&power.unary_expr).chain(tails.iter().map(|item| &item.unary_expr));
        for (tail, lhs) in tails.iter().rev().zip(operands.rev().skip(1)) {
            let (left, right) = match tail.power_operator {
                g::PowerOperator::Circumflex(_) => (false, false),
                g::PowerOperator::DotCircumflex(_) => (true, false),
                g::PowerOperator::CircumflexDot(_) => (false, true),
                g::PowerOperator::DotCircumflexDot(_) => (true, true),
            };
            self.operand(lhs, left)?;
            if let Some(array) = previous {
                check(array, right)?;
            } else {
                self.operand(&tail.unary_expr, right)?;
            }
            previous = Some(left || right);
        }
        Ok(())
    }
}

pub(super) fn additive(item: &g::AdditiveExprList) -> (Dots, &Expression) {
    let dots = match &item.add_operator {
        g::AddOperator::AddPlus(plus) => match plus.add_plus {
            g::AddPlus::Plus(_) => (false, false),
            g::AddPlus::DotPlus(_) => (true, false),
            g::AddPlus::PlusDot(_) => (false, true),
            g::AddPlus::DotPlusDot(_) => (true, true),
        },
        g::AddOperator::AddMinus(minus) => match minus.add_minus {
            g::AddMinus::Minus(_) => (false, false),
            g::AddMinus::DotMinus(_) => (true, false),
            g::AddMinus::MinusDot(_) => (false, true),
            g::AddMinus::DotMinusDot(_) => (true, true),
        },
    };
    (dots, &item.multiplicative_expr)
}

pub(super) fn multiplicative(item: &g::MultiplicativeExprList) -> (Dots, &Expression) {
    let dots = match &item.mul_operator {
        g::MulOperator::MulTimes(times) => match times.mul_times {
            g::MulTimes::Star(_) => (false, false),
            g::MulTimes::DotStar(_) => (true, false),
            g::MulTimes::StarDot(_) => (false, true),
            g::MulTimes::DotStarDot(_) => (true, true),
        },
        g::MulOperator::MulDivide(divide) => match divide.mul_divide {
            g::MulDivide::Slash(_) => (false, false),
            g::MulDivide::DotSlash(_) => (true, false),
            g::MulDivide::SlashDot(_) => (false, true),
            g::MulDivide::DotSlashDot(_) => (true, true),
        },
    };
    (dots, &item.power_expr)
}
