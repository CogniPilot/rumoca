//! Project an ordered floating-point graph from the same terms the proof checks.

use serde::Serialize;

use super::{Binary, Cell, Compare, Expressions, Term};

#[derive(Debug, Serialize)]
pub(in crate::packed_substitution) struct HostArithmetic {
    instructions: Vec<Instruction>,
    results: Vec<Operand>,
}

#[derive(Clone, Copy, Debug, Serialize)]
#[serde(tag = "kind", content = "value", rename_all = "snake_case")]
enum Operand {
    Input(usize, usize),
    Literal(f64),
    Local(usize),
}

#[derive(Debug, Serialize)]
#[serde(tag = "operation", rename_all = "snake_case")]
enum Instruction {
    Add {
        left: Operand,
        right: Operand,
    },
    Subtract {
        left: Operand,
        right: Operand,
    },
    Multiply {
        left: Operand,
        right: Operand,
    },
    Divide {
        left: Operand,
        right: Operand,
    },
    Less {
        left: Operand,
        right: Operand,
    },
    GreaterEqual {
        left: Operand,
        right: Operand,
    },
    NotEqual {
        left: Operand,
        right: Operand,
    },
    Or {
        left: Operand,
        right: Operand,
    },
    Negate {
        operand: Operand,
    },
    Sqrt {
        operand: Operand,
    },
    Select {
        condition: Operand,
        yes: Operand,
        no: Operand,
    },
}

impl HostArithmetic {
    pub(in crate::packed_substitution) fn of(
        arena: &Expressions,
        results: &[Cell],
    ) -> Option<Self> {
        let mut graph = Graph {
            terms: &arena.terms,
            operands: vec![None; arena.terms.len()],
            instructions: Vec::new(),
        };
        let results = results
            .iter()
            .map(|&cell| graph.lower(cell))
            .collect::<Option<_>>()?;
        Some(Self {
            instructions: graph.instructions,
            results,
        })
    }
}

struct Graph<'a> {
    terms: &'a [Term],
    operands: Vec<Option<Operand>>,
    instructions: Vec<Instruction>,
}

impl Graph<'_> {
    fn lower(&mut self, cell: Cell) -> Option<Operand> {
        if let Some(operand) = self.operands[cell] {
            return Some(operand);
        }
        let term = self.terms[cell];
        let operand = match term {
            Term::Input(input, index) => Operand::Input(input, index),
            Term::Real(bits) => {
                let value = f64::from_bits(bits);
                value.is_finite().then_some(Operand::Literal(value))?
            }
            _ => {
                let instruction = self.instruction(term)?;
                let operand = Operand::Local(self.instructions.len());
                self.instructions.push(instruction);
                operand
            }
        };
        self.operands[cell] = Some(operand);
        Some(operand)
    }

    fn instruction(&mut self, term: Term) -> Option<Instruction> {
        match term {
            Term::Binary(operator, left, right) => {
                let left = self.lower(left)?;
                let right = self.lower(right)?;
                match operator {
                    Binary::Add => Some(Instruction::Add { left, right }),
                    Binary::Subtract => Some(Instruction::Subtract { left, right }),
                    Binary::Multiply => Some(Instruction::Multiply { left, right }),
                    Binary::Divide => Some(Instruction::Divide { left, right }),
                    _ => None,
                }
            }
            Term::Compare(Compare::Less, left, right) => Some(Instruction::Less {
                left: self.lower(left)?,
                right: self.lower(right)?,
            }),
            Term::Compare(Compare::GreaterEqual, left, right) => Some(Instruction::GreaterEqual {
                left: self.lower(left)?,
                right: self.lower(right)?,
            }),
            Term::Compare(Compare::NotEqual, left, right) => Some(Instruction::NotEqual {
                left: self.lower(left)?,
                right: self.lower(right)?,
            }),
            Term::Negate(operand) => Some(Instruction::Negate {
                operand: self.lower(operand)?,
            }),
            Term::Sqrt(operand) => Some(Instruction::Sqrt {
                operand: self.lower(operand)?,
            }),
            Term::Select(condition, yes, no) if self.terms[yes] == Term::Boolean(true) => {
                Some(Instruction::Or {
                    left: self.lower(condition)?,
                    right: self.lower(no)?,
                })
            }
            Term::Select(condition, yes, no) => Some(Instruction::Select {
                condition: self.lower(condition)?,
                yes: self.lower(yes)?,
                no: self.lower(no)?,
            }),
            _ => None,
        }
    }
}
