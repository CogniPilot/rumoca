//! What each column of a row's solver-Y gradient reads.
//!
//! The parameter-static certificate (`dependency::parameter_static_y_gradient`)
//! says a row's whole gradient reads parameters only. A block that solves a
//! subset of Y needs less: only the columns of its own unknowns, and those may
//! read solver coordinates the block does not solve. `v - R*i` with `R` a
//! coordinate has the columns `dv: {}`, `di: {R}`, `dR: {i}`; a block solving
//! `v` and `i` reads `R` alone, which is fixed while the block is solved.
use std::collections::{BTreeMap, BTreeSet};

use rumoca_ir_solve::{BinaryOp, LinearOp, UnaryOp};

/// Each column's value, where a block's Jacobian entries are stored values.
pub mod stored;

/// The largest input set tracked for one value or one column; a row beyond
/// it is declined rather than carried.
const INPUT_BOUND: usize = 64;

/// One nonzero column of a row's solver-Y gradient: the coordinate it
/// differentiates by, and what the entry's value reads besides parameters.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct YGradientColumn {
    /// The solver coordinate the row is differentiated by.
    pub column: usize,
    /// The solver coordinates the entry's value reads, ascending.
    pub y_inputs: Box<[usize]>,
    /// Whether the entry's value reads time.
    pub reads_time: bool,
}

#[derive(Clone, Default, PartialEq, Eq)]
struct Inputs {
    y: BTreeSet<usize>,
    time: bool,
}

impl Inputs {
    fn union(&self, other: &Self) -> Self {
        Self {
            y: self.y.union(&other.y).copied().collect(),
            time: self.time || other.time,
        }
    }
}

/// A register: what its value reads, and per differentiated coordinate what
/// that derivative reads. A coordinate absent from `columns` has derivative 0.
#[derive(Clone, Default)]
struct Register {
    value: Inputs,
    columns: BTreeMap<usize, Inputs>,
}

impl Register {
    /// Every column of either operand, each widened by `extra`.
    fn columns_with(lhs: &Self, lhs_extra: &Inputs, rhs: &Self, rhs_extra: &Inputs) -> Self {
        let mut columns: BTreeMap<usize, Inputs> = BTreeMap::new();
        for (source, extra) in [(lhs, lhs_extra), (rhs, rhs_extra)] {
            for (&column, inputs) in &source.columns {
                let widened = inputs.union(extra);
                columns
                    .entry(column)
                    .and_modify(|held| *held = held.union(&widened))
                    .or_insert(widened);
            }
        }
        Self {
            value: lhs.value.union(&rhs.value),
            columns,
        }
    }

    /// Time: a value with no solver-Y derivative.
    fn time() -> Self {
        Self {
            value: Inputs {
                y: BTreeSet::new(),
                time: true,
            },
            columns: BTreeMap::new(),
        }
    }

    /// The solver coordinate `index`: its one column is the constant 1.
    fn coordinate(index: usize) -> Self {
        Self {
            value: Inputs {
                y: BTreeSet::from([index]),
                time: false,
            },
            columns: BTreeMap::from([(index, Inputs::default())]),
        }
    }

    fn within_bound(&self) -> bool {
        self.value.y.len() <= INPUT_BOUND
            && self
                .columns
                .values()
                .all(|inputs| inputs.y.len() <= INPUT_BOUND)
    }
}

/// The register a binary operation writes from its operands.
fn binary(op: BinaryOp, lhs: &Register, rhs: &Register) -> Register {
    let none = Inputs::default();
    let both = lhs.value.union(&rhs.value);
    match op {
        BinaryOp::Add | BinaryOp::Sub => Register::columns_with(lhs, &none, rhs, &none),
        // d(a*b) = da*b + a*db
        BinaryOp::Mul => Register::columns_with(lhs, &rhs.value, rhs, &lhs.value),
        // d(a/b) = da/b - a*db/b^2
        BinaryOp::Div => Register::columns_with(lhs, &rhs.value, rhs, &both),
        BinaryOp::Pow
        | BinaryOp::And
        | BinaryOp::Or
        | BinaryOp::Atan2
        | BinaryOp::Min
        | BinaryOp::Max => Register::columns_with(lhs, &both, rhs, &both),
    }
}

/// The registers of one program, by number.
#[derive(Default)]
struct Registers(BTreeMap<u32, Register>);

impl Registers {
    fn get(&self, register: u32) -> Option<&Register> {
        self.0.get(&register)
    }

    /// Hold `register` at `dst`, or decline one past the bound.
    fn set(&mut self, dst: u32, register: Register) -> Option<()> {
        register.within_bound().then(|| {
            self.0.insert(dst, register);
        })
    }

    /// The `count` registers from `start`, `stride` apart.
    fn range(
        &self,
        start: u32,
        count: usize,
        stride: usize,
    ) -> impl Iterator<Item = Option<&Register>> + '_ {
        (0..count).map(move |ordinal| {
            let offset = u32::try_from(ordinal.checked_mul(stride)?).ok()?;
            self.get(start.checked_add(offset)?)
        })
    }

    /// One register that reads what any of `registers` reads and holds every
    /// column any of them holds.
    fn union<'a>(mut registers: impl Iterator<Item = Option<&'a Register>>) -> Option<Register> {
        let none = Inputs::default();
        registers.try_fold(Register::default(), |held, register| {
            Some(Register::columns_with(&held, &none, register?, &none))
        })
    }

    /// Write `count` registers from `dst_start`, the `ordinal`th from `value`.
    fn fill(
        &mut self,
        dst_start: u32,
        count: usize,
        mut value: impl FnMut(&Self, usize) -> Option<Register>,
    ) -> Option<()> {
        for ordinal in 0..count {
            let dst = dst_start.checked_add(u32::try_from(ordinal).ok()?)?;
            let register = value(self, ordinal)?;
            self.set(dst, register)?;
        }
        Some(())
    }

    /// A pure call's results: each may read every input value, so each holds
    /// every input column widened by all of them.
    fn pure_call(
        &mut self,
        dst_start: u32,
        input_starts: &[u32],
        site: &rumoca_ir_solve::SolvePureCallSite,
    ) -> Option<()> {
        if input_starts.len() != site.inputs().len() {
            return None;
        }
        let inputs = input_starts
            .iter()
            .zip(site.inputs())
            .flat_map(|(&start, input)| self.range(start, input.scalar_count() as usize, 1));
        let inputs = Self::union(inputs)?;
        let result = Register::columns_with(
            &inputs,
            &inputs.value,
            &Register::default(),
            &Inputs::default(),
        );
        self.fill(dst_start, site.output_scalar_count()?, |_, _| {
            Some(result.clone())
        })
    }

    /// The scalars of one-dimensional sources, in order.
    fn concatenate(
        &mut self,
        dst_start: u32,
        sources: &[rumoca_ir_solve::TensorConcatenateSource],
    ) -> Option<()> {
        let mut dst = dst_start;
        for source in sources {
            let count = match *source.dimensions {
                [] => 1,
                [count] => usize::try_from(count).ok()?,
                _ => return None,
            };
            for ordinal in 0..count {
                let src = source.start.checked_add(u32::try_from(ordinal).ok()?)?;
                let register = self.get(src)?.clone();
                self.set(dst, register)?;
                dst = dst.checked_add(1)?;
            }
        }
        Some(())
    }

    /// Hold what `op` writes, `Some(None)`; or the registers it stores as
    /// program outputs, `Some(Some(_))`. `None` declines the program.
    fn apply(&mut self, op: &LinearOp) -> Option<Option<Register>> {
        let none = Inputs::default();
        match op {
            LinearOp::Const { dst, .. } | LinearOp::LoadP { dst, .. } => {
                self.set(*dst, Register::default())?;
            }
            LinearOp::LoadTime { dst } => self.set(*dst, Register::time())?,
            LinearOp::LoadY { dst, index } => self.set(*dst, Register::coordinate(*index))?,
            LinearOp::Move { dst, src } => self.set(*dst, self.get(*src)?.clone())?,
            LinearOp::Unary { dst, op, arg } => {
                let arg = self.get(*arg)?;
                // `-a` keeps `a`'s columns; any other function scales each
                // column by a factor that reads `a`'s value.
                let extra = if matches!(op, UnaryOp::Neg) {
                    &none
                } else {
                    &arg.value
                };
                let register = Register::columns_with(arg, extra, &Register::default(), &none);
                self.set(*dst, register)?;
            }
            LinearOp::Binary { dst, op, lhs, rhs } => {
                let register = binary(*op, self.get(*lhs)?, self.get(*rhs)?);
                self.set(*dst, register)?;
            }
            // A relation has no gradient; its value reads both sides.
            LinearOp::Compare { dst, lhs, rhs, .. } => {
                let value = self.get(*lhs)?.value.union(&self.get(*rhs)?.value);
                self.set(
                    *dst,
                    Register {
                        value,
                        columns: BTreeMap::new(),
                    },
                )?;
            }
            LinearOp::Select {
                dst,
                cond,
                if_true,
                if_false,
            } => {
                let cond = &self.get(*cond)?.value;
                let (if_true, if_false) = (self.get(*if_true)?, self.get(*if_false)?);
                // which branch's column is taken reads the condition
                let mut register = Register::columns_with(if_true, cond, if_false, cond);
                register.value = register.value.union(cond);
                self.set(*dst, register)?;
            }
            LinearOp::StoreOutput { src } => return Some(Some(self.get(*src)?.clone())),
            _ => return self.apply_aggregate(op),
        }
        Some(None)
    }

    /// [`Self::apply`] for an operation over a register range.
    fn apply_aggregate(&mut self, op: &LinearOp) -> Option<Option<Register>> {
        match op {
            LinearOp::TensorLoad {
                dst_start,
                input,
                input_start,
                count,
                seed_start: None,
                lanes: 1,
            } => self.fill(*dst_start, *count, |_, ordinal| {
                Some(match input {
                    rumoca_ir_solve::TensorInputKind::Y => {
                        Register::coordinate(input_start.checked_add(ordinal)?)
                    }
                    rumoca_ir_solve::TensorInputKind::P => Register::default(),
                })
            })?,
            LinearOp::TensorFill {
                dst_start,
                value_start,
                count,
                lanes: 1,
            } => self.fill(*dst_start, *count, |held, _| {
                held.get(*value_start).cloned()
            })?,
            LinearOp::TensorBinary {
                dst_start,
                op,
                lhs_start,
                rhs_start,
                count,
                lhs_stride,
                rhs_stride,
                lanes: 1,
            } => self.fill(*dst_start, *count, |held, ordinal| {
                let operand = |start: u32, stride: usize| {
                    let offset = u32::try_from(ordinal.checked_mul(stride)?).ok()?;
                    held.get(start.checked_add(offset)?)
                };
                Some(binary(
                    *op,
                    operand(*lhs_start, *lhs_stride)?,
                    operand(*rhs_start, *rhs_stride)?,
                ))
            })?,
            LinearOp::TensorConcatenate {
                dst_start,
                sources,
                axis: 0,
                lanes: 1,
                ..
            } => self.concatenate(*dst_start, sources)?,
            LinearOp::PureCall {
                dst_start,
                input_starts,
                site,
            } => self.pure_call(*dst_start, input_starts, site)?,
            LinearOp::StoreOutputRange {
                start,
                count,
                stride,
            } => return Some(Some(Self::union(self.range(*start, *count, *stride))?)),
            _ => return None,
        }
        Some(None)
    }
}

/// The nonzero columns of `program`'s solver-Y gradient with what each reads,
/// ascending by column; `None` when the program has an operation outside the
/// arithmetic modelled here or an input set past the bound.
///
/// A program with several outputs answers for all of them at once: a column
/// is listed when any output has it, with everything it reads in any of
/// them. That is what each of its rows reads, or more.
#[must_use]
pub fn y_gradient_inputs(program: &[LinearOp]) -> Option<Vec<YGradientColumn>> {
    let mut registers = Registers::default();
    let mut output: Option<Register> = None;
    for op in program {
        let Some(stored) = registers.apply(op)? else {
            continue;
        };
        output = Some(match output {
            Some(held) => Registers::union([Some(&held), Some(&stored)].into_iter())?,
            None => stored,
        });
    }
    let output = output?;
    output.within_bound().then(|| {
        output
            .columns
            .into_iter()
            .map(|(column, inputs)| YGradientColumn {
                column,
                y_inputs: inputs.y.into_iter().collect(),
                reads_time: inputs.time,
            })
            .collect()
    })
}

/// Whether a column reads nothing but parameters.
impl YGradientColumn {
    #[must_use]
    pub fn is_parameter_only(&self) -> bool {
        self.y_inputs.is_empty() && !self.reads_time
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn load_y(dst: u32, index: usize) -> LinearOp {
        LinearOp::LoadY { dst, index }
    }

    fn binary(dst: u32, op: BinaryOp, lhs: u32, rhs: u32) -> LinearOp {
        LinearOp::Binary { dst, op, lhs, rhs }
    }

    fn column(column: usize, y_inputs: &[usize], reads_time: bool) -> YGradientColumn {
        YGradientColumn {
            column,
            y_inputs: y_inputs.into(),
            reads_time,
        }
    }

    /// `v - R*i` with `v`, `i`, `R` the coordinates 0, 1, 2.
    fn resistor() -> Vec<LinearOp> {
        vec![
            load_y(0, 0),
            load_y(1, 1),
            load_y(2, 2),
            binary(3, BinaryOp::Mul, 2, 1),
            binary(4, BinaryOp::Sub, 0, 3),
            LinearOp::StoreOutput { src: 4 },
        ]
    }

    #[test]
    fn a_coordinate_coefficient_is_read_by_the_column_it_scales() {
        assert_eq!(
            y_gradient_inputs(&resistor()).unwrap(),
            vec![
                column(0, &[], false),
                column(1, &[2], false),
                column(2, &[1], false)
            ]
        );
    }

    #[test]
    fn a_parameter_coefficient_leaves_every_column_parameter_only() {
        let program = vec![
            load_y(0, 0),
            load_y(1, 1),
            LinearOp::LoadP { dst: 2, index: 5 },
            binary(3, BinaryOp::Mul, 2, 1),
            binary(4, BinaryOp::Sub, 0, 3),
            LinearOp::StoreOutput { src: 4 },
        ];
        let columns = y_gradient_inputs(&program).unwrap();
        assert_eq!(columns, vec![column(0, &[], false), column(1, &[], false)]);
        assert!(columns.iter().all(YGradientColumn::is_parameter_only));
    }

    #[test]
    fn a_time_dependent_coefficient_marks_its_column() {
        let program = vec![
            load_y(0, 0),
            LinearOp::LoadTime { dst: 1 },
            binary(2, BinaryOp::Mul, 1, 0),
            LinearOp::StoreOutput { src: 2 },
        ];
        assert_eq!(
            y_gradient_inputs(&program).unwrap(),
            vec![column(0, &[], true)]
        );
    }

    #[test]
    fn a_quotient_s_columns_read_the_divisor_and_the_divisor_s_column_both() {
        // y0 / y1
        let program = vec![
            load_y(0, 0),
            load_y(1, 1),
            binary(2, BinaryOp::Div, 0, 1),
            LinearOp::StoreOutput { src: 2 },
        ];
        assert_eq!(
            y_gradient_inputs(&program).unwrap(),
            vec![column(0, &[1], false), column(1, &[0, 1], false)]
        );
    }

    #[test]
    fn a_function_of_a_coordinate_reads_that_coordinate_in_its_column() {
        let program = vec![
            load_y(0, 0),
            LinearOp::Unary {
                dst: 1,
                op: UnaryOp::Sin,
                arg: 0,
            },
            LinearOp::Unary {
                dst: 2,
                op: UnaryOp::Neg,
                arg: 1,
            },
            LinearOp::StoreOutput { src: 2 },
        ];
        assert_eq!(
            y_gradient_inputs(&program).unwrap(),
            vec![column(0, &[0], false)]
        );
    }

    #[test]
    fn a_selected_column_reads_the_condition() {
        // if y2 > 0 then y0 else y1
        let program = vec![
            load_y(0, 0),
            load_y(1, 1),
            load_y(2, 2),
            LinearOp::Const { dst: 3, value: 0.0 },
            LinearOp::Compare {
                dst: 4,
                op: rumoca_ir_solve::CompareOp::Gt,
                lhs: 2,
                rhs: 3,
            },
            LinearOp::Select {
                dst: 5,
                cond: 4,
                if_true: 0,
                if_false: 1,
            },
            LinearOp::StoreOutput { src: 5 },
        ];
        assert_eq!(
            y_gradient_inputs(&program).unwrap(),
            vec![column(0, &[2], false), column(1, &[2], false)]
        );
    }

    #[test]
    fn an_unmodelled_operation_declines_the_row() {
        let seeded = vec![
            LinearOp::LoadSeed { dst: 0, index: 0 },
            LinearOp::StoreOutput { src: 0 },
        ];
        assert_eq!(y_gradient_inputs(&seeded), None);
        let seeded_tensor = vec![
            LinearOp::TensorLoad {
                dst_start: 0,
                input: rumoca_ir_solve::TensorInputKind::Y,
                input_start: 0,
                count: 2,
                seed_start: Some(0),
                lanes: 2,
            },
            LinearOp::StoreOutput { src: 0 },
        ];
        assert_eq!(y_gradient_inputs(&seeded_tensor), None);
    }

    fn concatenate(dst_start: u32, sources: &[(u32, &[u32])]) -> LinearOp {
        let count = sources
            .iter()
            .map(|(_, dimensions)| dimensions.iter().product::<u32>())
            .sum();
        LinearOp::TensorConcatenate {
            dst_start,
            sources: sources
                .iter()
                .map(
                    |&(start, dimensions)| rumoca_ir_solve::TensorConcatenateSource {
                        start,
                        dimensions: dimensions.into(),
                    },
                )
                .collect(),
            dimensions: [count].into(),
            axis: 0,
            lanes: 1,
        }
    }

    #[test]
    fn a_row_with_several_outputs_lists_what_any_of_them_reads() {
        // The pair `(y0 - p*y2, y1 - y3*y4)`, as a complex equation is lowered.
        let program = vec![
            load_y(0, 0),
            load_y(1, 1),
            load_y(2, 2),
            load_y(3, 3),
            load_y(4, 4),
            LinearOp::LoadP { dst: 5, index: 0 },
            binary(6, BinaryOp::Mul, 5, 2),
            binary(7, BinaryOp::Sub, 0, 6),
            binary(8, BinaryOp::Mul, 3, 4),
            binary(9, BinaryOp::Sub, 1, 8),
            concatenate(10, &[(7, &[]), (9, &[])]),
            LinearOp::StoreOutputRange {
                start: 10,
                count: 2,
                stride: 1,
            },
        ];
        let pair = vec![
            column(0, &[], false),
            column(1, &[], false),
            column(2, &[], false),
            column(3, &[4], false),
            column(4, &[3], false),
        ];
        assert_eq!(y_gradient_inputs(&program).unwrap(), pair);

        // The same two values stored one at a time.
        let mut stored_singly = program[..10].to_vec();
        stored_singly.push(LinearOp::StoreOutput { src: 7 });
        stored_singly.push(LinearOp::StoreOutput { src: 9 });
        assert_eq!(y_gradient_inputs(&stored_singly).unwrap(), pair);
    }

    #[test]
    fn a_concatenated_matrix_declines_the_row() {
        let program = vec![
            load_y(0, 0),
            load_y(1, 1),
            load_y(2, 2),
            load_y(3, 3),
            concatenate(4, &[(0, &[2, 2])]),
            LinearOp::StoreOutputRange {
                start: 4,
                count: 4,
                stride: 1,
            },
        ];
        assert_eq!(y_gradient_inputs(&program), None);
    }

    #[test]
    fn elementwise_tensor_arithmetic_is_read_element_by_element() {
        // `{y0, y1} * fill(y5)`, the second output through a stride of zero.
        let program = vec![
            LinearOp::TensorLoad {
                dst_start: 0,
                input: rumoca_ir_solve::TensorInputKind::Y,
                input_start: 0,
                count: 2,
                seed_start: None,
                lanes: 1,
            },
            load_y(2, 5),
            LinearOp::TensorFill {
                dst_start: 3,
                value_start: 2,
                count: 2,
                lanes: 1,
            },
            LinearOp::TensorBinary {
                dst_start: 5,
                op: BinaryOp::Mul,
                lhs_start: 0,
                rhs_start: 3,
                count: 2,
                lhs_stride: 1,
                rhs_stride: 1,
                lanes: 1,
            },
            LinearOp::TensorBinary {
                dst_start: 7,
                op: BinaryOp::Add,
                lhs_start: 5,
                rhs_start: 2,
                count: 2,
                lhs_stride: 1,
                rhs_stride: 0,
                lanes: 1,
            },
            LinearOp::StoreOutputRange {
                start: 7,
                count: 2,
                stride: 1,
            },
        ];
        assert_eq!(
            y_gradient_inputs(&program).unwrap(),
            vec![
                column(0, &[5], false),
                column(1, &[5], false),
                column(5, &[0, 1], false)
            ]
        );
        // One element alone reads only its own factor.
        let mut first = program[..5].to_vec();
        first.push(LinearOp::StoreOutput { src: 7 });
        assert_eq!(
            y_gradient_inputs(&first).unwrap(),
            vec![column(0, &[5], false), column(5, &[0], false)]
        );
    }

    #[test]
    fn a_pure_call_s_result_reads_every_input_in_every_column() {
        // f(1, y3) - y0
        let mut program =
            crate::execution_read_tests::guarded_program(LinearOp::LoadY { dst: 1, index: 3 });
        program.pop();
        program.extend([
            load_y(3, 0),
            binary(4, BinaryOp::Sub, 2, 3),
            LinearOp::StoreOutput { src: 4 },
        ]);
        assert_eq!(
            y_gradient_inputs(&program).unwrap(),
            vec![column(0, &[], false), column(3, &[3], false)]
        );
    }
}
