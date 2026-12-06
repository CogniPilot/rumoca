//! Scalar arithmetic shared by the offset and slope of a one-coordinate affine form.
use rumoca_ir_solve::{BinaryOp, LinearOp, Reg, UnaryOp};
use std::collections::{BTreeSet, HashMap};

#[derive(Clone, Copy, PartialEq, Eq, Hash)]
pub(super) enum Expr {
    Number(u64),
    Y(usize),
    P(usize),
    Time,
    Unary(UnaryOp, Reg),
    Binary(BinaryOp, Reg, Reg),
}

#[derive(Default)]
pub(super) struct Arithmetic {
    nodes: Vec<Expr>,
    memo: HashMap<Expr, Reg>,
}

impl Arithmetic {
    pub(super) fn push(&mut self, expr: Expr) -> Option<Reg> {
        if let Some(&id) = self.memo.get(&expr) {
            return Some(id);
        }
        let id = Reg::try_from(self.nodes.len()).ok()?;
        self.nodes.push(expr);
        self.memo.insert(expr, id);
        Some(id)
    }
    pub(super) fn number(&mut self, x: f64) -> Option<Reg> {
        x.is_finite().then_some(())?;
        self.push(Expr::Number(x.to_bits()))
    }
    pub(super) fn literal(&self, id: Reg) -> Option<f64> {
        match self.nodes[id as usize] {
            Expr::Number(bits) => Some(f64::from_bits(bits)),
            _ => None,
        }
    }
    pub(super) fn binary(&mut self, op: BinaryOp, a: Reg, b: Reg) -> Option<Reg> {
        use BinaryOp::*;
        let (x, y) = (self.literal(a), self.literal(b));
        if let (Some(x), Some(y)) = (x, y) {
            let v = match op {
                Add => x + y,
                Sub => x - y,
                Mul => x * y,
                Div => x / y,
                Max => x.max(y),
                _ => return None,
            };
            return self.number(v);
        }
        match (op, x, y) {
            (Add, Some(0.), _) | (Mul, Some(1.), _) => Some(b),
            (Add | Sub, _, Some(0.)) | (Mul | Div, _, Some(1.)) => Some(a),
            (Mul, Some(0.), _) => Some(a),
            (Mul, _, Some(0.)) => Some(b),
            (Div, Some(0.), _) => Some(a),
            _ => self.push(Expr::Binary(op, a, b)),
        }
    }
    pub(super) fn emit(self, result: Reg, target: usize) -> Option<Vec<LinearOp>> {
        // Only materialize nodes reachable from the certified result.
        let mut live = BTreeSet::from([result]);
        for (index, expr) in self.nodes.iter().enumerate().rev() {
            if !live.contains(&(index as Reg)) {
                continue;
            }
            match *expr {
                Expr::Unary(_, a) => {
                    live.insert(a);
                }
                Expr::Binary(_, a, b) => {
                    live.extend([a, b]);
                }
                _ => {}
            }
        }
        let mut regs = HashMap::new();
        let mut program = Vec::new();
        for old in live {
            let dst = Reg::try_from(program.len()).ok()?;
            program.push(match self.nodes[old as usize] {
                Expr::Y(index) => LinearOp::LoadY { dst, index },
                Expr::P(index) => LinearOp::LoadP { dst, index },
                Expr::Time => LinearOp::LoadTime { dst },
                Expr::Number(bits) => LinearOp::Const {
                    dst,
                    value: f64::from_bits(bits),
                },
                Expr::Unary(op, a) => LinearOp::Unary {
                    dst,
                    op,
                    arg: regs[&a],
                },
                Expr::Binary(op, a, b) => LinearOp::Binary {
                    dst,
                    op,
                    lhs: regs[&a],
                    rhs: regs[&b],
                },
            });
            regs.insert(old, dst);
        }
        let lhs = Reg::try_from(program.len()).ok()?;
        let dst = lhs.checked_add(1)?;
        program.extend([
            LinearOp::LoadY {
                dst: lhs,
                index: target,
            },
            LinearOp::Binary {
                dst,
                op: BinaryOp::Sub,
                lhs,
                rhs: regs[&result],
            },
            LinearOp::StoreOutput { src: dst },
        ]);
        Some(program)
    }

    pub(super) fn sign(&self, root: Reg, bounds: &impl Fn(Expr) -> Option<(bool, bool)>) -> Sign {
        // Every operand comes before its node, so the signs of the nodes below
        // the root are all that the root's own sign reads.
        let root = root as usize;
        let mut signs: Vec<Sign> = Vec::with_capacity(root);
        for n in 0..root {
            let sign = self.node_sign(n, &signs, bounds);
            signs.push(sign);
        }
        self.node_sign(root, &signs, bounds)
    }

    fn node_sign(
        &self,
        n: usize,
        signs: &[Sign],
        bounds: &impl Fn(Expr) -> Option<(bool, bool)>,
    ) -> Sign {
        let unknown = || Sign {
            negative: false,
            strict: false,
            odd: BTreeSet::from([n as Reg]),
        };
        match self.nodes[n] {
            Expr::Number(bits) => {
                let x = f64::from_bits(bits);
                Sign::known(x < 0., x != 0.)
            }
            expr @ (Expr::Y(_) | Expr::P(_)) => bounds(expr)
                .map(|(neg, strict)| Sign::known(neg, strict))
                .unwrap_or_else(unknown),
            Expr::Unary(UnaryOp::Neg, a) => signs[a as usize].clone().negate(),
            Expr::Binary(op, a, b) => {
                let (x, y) = (&signs[a as usize], &signs[b as usize]);
                Sign::binary(op, x, y, self.literal(a) == Some(0.), unknown)
            }
            _ => unknown(),
        }
    }
}

// A term's sign is its known orientation times the signs of its odd factors.
// The same unknown factor occurring twice disappears from this set.
#[derive(Clone)]
pub(super) struct Sign {
    negative: bool,
    strict: bool,
    odd: BTreeSet<Reg>,
}
impl Sign {
    fn binary(
        op: BinaryOp,
        x: &Self,
        y: &Self,
        zero_left: bool,
        unknown: impl FnOnce() -> Self,
    ) -> Self {
        match op {
            BinaryOp::Mul | BinaryOp::Div => Sign {
                negative: x.negative != y.negative,
                strict: x.strict && y.strict,
                odd: x.odd.symmetric_difference(&y.odd).copied().collect(),
            },
            BinaryOp::Sub if zero_left => y.clone().negate(),
            BinaryOp::Add | BinaryOp::Sub
                if x.odd == y.odd && x.negative == (y.negative ^ (op == BinaryOp::Sub)) =>
            {
                Sign {
                    negative: x.negative,
                    strict: x.strict || y.strict,
                    odd: x.odd.clone(),
                }
            }
            _ => unknown(),
        }
    }
    fn known(negative: bool, strict: bool) -> Self {
        Self {
            negative,
            strict,
            odd: BTreeSet::new(),
        }
    }
    fn negate(mut self) -> Self {
        self.negative = !self.negative;
        self
    }
    pub(super) fn nonpositive(&self) -> bool {
        self.negative && self.odd.is_empty()
    }
    pub(super) fn nonzero(&self) -> bool {
        self.strict && self.odd.is_empty()
    }
}
