//! Proven rounding-error bounds of a directional evaluation.
//!
//! The evaluation runs on `Binary64` numbers, so every Real result is off its
//! exact value by some rounding. This pass repeats the scalar arithmetic of a
//! directional owner and carries, beside each Real element, a bound on that
//! distance: what the operands bring plus the rounding of the operation itself
//! (Higham, *Accuracy and Stability of Numerical Algorithms*, §3.3, running
//! error analysis).
//!
//! An argument brings the error its caller knows of it. A constant is the
//! rounding of the number it stands for, so it starts with one rounding unit; a
//! zero is exact. An operation without a rule here, or a branch its operands'
//! bounds do not decide, has no bound, and neither has anything computed from
//! it, except that exactly zero times a number is zero whatever the number. The
//! pass never guesses a bound.

use rumoca_core::Span;
use rumoca_ir_solve::{
    SolveBinaryOperator, SolveCompareOperator, SolveConversionOperator, SolveOperation,
    SolvePureCallOwner, SolvePureCallOwnerId, SolvePureCallTable, SolveRegisterId,
    SolveUnaryOperator, SolveValueKind, TypedProgram,
};

use super::{
    RecursionChain, TypedValue, eval_binary_typed, eval_compare_typed, eval_convert_typed,
    eval_unary_typed, scalar_boolean,
};

/// The unit roundoff of `Binary64`: a rounded result is within this fraction of
/// the exact one.
pub(crate) const ROUNDING_UNIT: f64 = f64::EPSILON / 2.0;

/// The smallest positive `Binary64`, which bounds the error of a product or a
/// quotient that underflows.
const UNDERFLOW: f64 = f64::from_bits(1);

/// A bound on the error of an elementary function of the math library, in
/// rounding units of its result: four units in the last place, where the
/// libraries in use state one or two.
const LIBRARY_ROUNDINGS: f64 = 8.0;

/// Integers up to here convert to `Binary64` without rounding.
const EXACT_INTEGER: u64 = 1 << f64::MANTISSA_DIGITS;

/// How far each Real element of each output of
/// [`super::eval_pure_call_directional`] can be from its exact value, in the
/// order of the outputs and of their elements, with `f64::INFINITY` where no
/// bound is proven. `errors` bounds the elements of each argument likewise.
/// `None` when `owner` has no directional form.
#[must_use]
pub fn directional_error_bounds(
    table: &SolvePureCallTable,
    owner: SolvePureCallOwnerId,
    arguments: &[TypedValue],
    errors: &[Vec<f64>],
) -> Option<Vec<Vec<f64>>> {
    let owner = table.owner(owner)?;
    let declared = owner.directional()?.outputs();
    let arguments = arguments
        .iter()
        .zip(errors)
        .map(|(argument, errors)| Bounded::known(argument.clone(), errors))
        .collect();
    let outputs = invoke(table, owner, arguments, RecursionChain::ROOT)
        .unwrap_or_else(|| vec![None; declared.len()]);
    let bounds = declared.iter().zip(outputs).map(|(declared, output)| {
        output.map_or_else(
            || vec![f64::INFINITY; declared.value_type().scalar_count() as usize],
            |output| output.error,
        )
    });
    Some(bounds.collect())
}

/// One value and the bound of each of its elements, `f64::INFINITY` where none
/// is proven. A Boolean or an Integer is exact, with bound zero, or unproven.
#[derive(Clone)]
struct Bounded {
    value: TypedValue,
    error: Vec<f64>,
}

impl Bounded {
    /// A value with the bound its owner states for each element.
    fn known(value: TypedValue, error: &[f64]) -> Option<Self> {
        let error = error.to_vec();
        (error.len() == value.elements().len()).then_some(Self { value, error })
    }

    /// A constant of the program, off by the rounding of each number.
    fn given(value: TypedValue) -> Self {
        let error = value
            .elements()
            .iter()
            .map(|element| match element {
                SolveValueKind::Real64(bits) => Some(rounding(f64::from_bits(*bits))),
                SolveValueKind::Real32(_) => None,
                _ => Some(0.0),
            })
            .collect();
        Self::new(value, error)
    }

    /// The Real elements with their bounds; `None` for any other type.
    fn reals(&self) -> Option<Vec<(f64, f64)>> {
        self.value
            .elements()
            .iter()
            .zip(&self.error)
            .map(|(element, error)| Some((real(*element)?, *error)))
            .collect()
    }

    fn is_exact(&self) -> bool {
        self.error.iter().all(|error| *error == 0.0)
    }

    /// `value` with a bound per element, where one is proven.
    fn new(value: TypedValue, error: Vec<Option<f64>>) -> Self {
        let error = error
            .into_iter()
            .map(|error| error.filter(|error| error.is_finite()))
            .map(|error| error.unwrap_or(f64::INFINITY))
            .collect();
        Self { value, error }
    }

    /// `value` with no bound proven.
    fn unproven(value: TypedValue) -> Self {
        let error = vec![f64::INFINITY; value.elements().len()];
        Self { value, error }
    }
}

fn real(element: SolveValueKind) -> Option<f64> {
    match element {
        SolveValueKind::Real64(bits) => Some(f64::from_bits(bits)),
        _ => None,
    }
}

/// The error of rounding to `result`, which is that of a number as written.
#[must_use]
pub fn rounding(result: f64) -> f64 {
    ROUNDING_UNIT * result.abs()
}

/// A bound no smaller than the exact value of the expression that computed
/// `bound`, which took at most eight rounded operations on nonnegative terms.
fn outward(bound: f64) -> f64 {
    bound * (1.0 + 8.0 * f64::EPSILON)
}

struct BoundFrame<'model> {
    table: &'model SolvePureCallTable,
    program: &'model TypedProgram,
    chain: RecursionChain,
    registers: Vec<Option<Bounded>>,
    slots: Vec<Option<Bounded>>,
}

/// The outputs of one directional invocation, or `None` when it has none here.
fn invoke(
    table: &SolvePureCallTable,
    owner: &SolvePureCallOwner,
    arguments: Vec<Option<Bounded>>,
    caller: RecursionChain,
) -> Option<Vec<Option<Bounded>>> {
    let form = owner.directional()?;
    let chain = caller.enter(table, owner.id(), owner.provenance()).ok()?;
    if arguments.len() != form.inputs().len() {
        return None;
    }
    let program = form.body();
    let first_output = arguments.len();
    let mut frame = BoundFrame {
        table,
        program,
        chain,
        registers: vec![None; program.register_types().len()],
        slots: arguments,
    };
    frame.slots.resize(program.slots().len(), None);
    for operation in program.operations() {
        frame.apply(operation.operation(), operation.provenance());
    }
    let outputs = first_output..first_output + form.outputs().len();
    frame.slots.get(outputs).map(<[_]>::to_vec)
}

impl BoundFrame<'_> {
    /// Every register is written once, so the destinations of an operation that
    /// is not repeated here stay empty, and so does what is computed from them.
    fn apply(&mut self, operation: &SolveOperation, at: Span) {
        match operation {
            SolveOperation::Constant { destination, value } => {
                let value = Bounded::given(TypedValue::scalar(value));
                self.write(*destination, Some(value));
            }
            SolveOperation::Load { destination, slot } => {
                let value = self.slots.get(slot.index()).cloned().flatten();
                self.write(*destination, value);
            }
            SolveOperation::Store { slot, source } => {
                let value = self.read(*source).cloned();
                if let Some(slot) = self.slots.get_mut(slot.index()) {
                    *slot = value;
                }
            }
            SolveOperation::Unary {
                destination,
                operator,
                operand,
            } => {
                let result = self.unary(*operator, *operand, at);
                self.write(*destination, result);
            }
            SolveOperation::Binary {
                destination,
                operator,
                lhs,
                rhs,
            } => {
                let result = self.binary(*operator, (*lhs, *rhs), at);
                self.write(*destination, result);
            }
            SolveOperation::Compare {
                destination,
                operator,
                lhs,
                rhs,
            } => {
                let result = self.compare(*operator, (*lhs, *rhs), at);
                self.write(*destination, result);
            }
            SolveOperation::Convert {
                destination,
                operator: SolveConversionOperator::IntegerToReal,
                operand,
            } => {
                let result = self.integer_to_real(*destination, *operand, at);
                self.write(*destination, result);
            }
            SolveOperation::Select {
                destination,
                condition,
                if_true,
                if_false,
            } => {
                let value = self.select(*condition, (*if_true, *if_false), at);
                self.write(*destination, value);
            }
            SolveOperation::Call {
                owner,
                arguments,
                destinations,
                state_arguments,
                state_destinations,
                runtime_arguments,
                runtime_destinations,
                ..
            } if state_arguments.is_empty()
                && state_destinations.is_empty()
                && runtime_arguments.is_empty()
                && runtime_destinations.is_empty() =>
            {
                // A call that has no result proves nothing about what it returns.
                let mut results = self.call(*owner, arguments).into_iter().flatten();
                for destination in destinations {
                    self.write(*destination, results.next().flatten());
                }
            }
            _ => {}
        }
    }

    fn unary(
        &self,
        operator: SolveUnaryOperator,
        operand: SolveRegisterId,
        at: Span,
    ) -> Option<Bounded> {
        let operand = self.read(operand)?;
        let value = eval_unary_typed(operator, &operand.value, at).ok()?;
        let error = unary_error(operator, operand, &value);
        Some(Bounded::new(value, error))
    }

    fn binary(
        &self,
        operator: SolveBinaryOperator,
        (left, right): (SolveRegisterId, SolveRegisterId),
        at: Span,
    ) -> Option<Bounded> {
        let (lhs, rhs) = (self.read(left)?, self.read(right)?);
        let value = eval_binary_typed(operator, &lhs.value, &rhs.value, at).ok()?;
        // Derivative rules test for a finite value by `x - x == 0`: one number
        // minus itself is zero whatever its error.
        let error = if operator == SolveBinaryOperator::Subtract && left == right {
            // An infinite value has no such difference.
            let zero = |element: &SolveValueKind| real(*element) == Some(0.0);
            value
                .elements()
                .iter()
                .map(|element| zero(element).then_some(0.0))
                .collect()
        } else {
            binary_error(operator, lhs, rhs, &value)
        };
        Some(Bounded::new(value, error))
    }

    fn compare(
        &self,
        operator: SolveCompareOperator,
        (lhs, rhs): (SolveRegisterId, SolveRegisterId),
        at: Span,
    ) -> Option<Bounded> {
        let (lhs, rhs) = (self.read(lhs)?, self.read(rhs)?);
        let value = eval_compare_typed(operator, &lhs.value, &rhs.value, at).ok()?;
        Some(if decides(lhs, rhs) {
            Bounded::given(value)
        } else {
            Bounded::unproven(value)
        })
    }

    fn integer_to_real(
        &self,
        destination: SolveRegisterId,
        operand: SolveRegisterId,
        at: Span,
    ) -> Option<Bounded> {
        let integer = self.read(operand)?;
        let kind = self.program.register_types().get(destination.index())?;
        let operator = SolveConversionOperator::IntegerToReal;
        let value = eval_convert_typed(operator, &integer.value, kind.clone(), at).ok()?;
        let error = conversion_error(integer, &value);
        Some(Bounded::new(value, error))
    }

    fn select(
        &self,
        condition: SolveRegisterId,
        (if_true, if_false): (SolveRegisterId, SolveRegisterId),
        at: Span,
    ) -> Option<Bounded> {
        let condition = self.read(condition)?;
        let chosen = if scalar_boolean(&condition.value, at).ok()? {
            if_true
        } else {
            if_false
        };
        let chosen = self.read(chosen)?.clone();
        Some(if condition.is_exact() {
            chosen
        } else {
            Bounded::unproven(chosen.value)
        })
    }

    fn call(
        &self,
        owner: SolvePureCallOwnerId,
        arguments: &[SolveRegisterId],
    ) -> Option<Vec<Option<Bounded>>> {
        let arguments = arguments
            .iter()
            .map(|argument| self.read(*argument).cloned())
            .collect();
        invoke(self.table, self.table.owner(owner)?, arguments, self.chain)
    }

    fn read(&self, register: SolveRegisterId) -> Option<&Bounded> {
        self.registers.get(register.index())?.as_ref()
    }

    fn write(&mut self, register: SolveRegisterId, value: Option<Bounded>) {
        if let Some(register) = self.registers.get_mut(register.index()) {
            *register = value;
        }
    }
}

fn unary_error(
    operator: SolveUnaryOperator,
    operand: &Bounded,
    result: &TypedValue,
) -> Vec<Option<f64>> {
    let Some(terms) = operand.reals() else {
        return exact(operand.is_exact(), result);
    };
    let terms = terms.into_iter().zip(result.elements());
    match operator {
        SolveUnaryOperator::Negate => operand.error.iter().copied().map(Some).collect(),
        SolveUnaryOperator::Sqrt => terms
            .map(|((x, error), result)| {
                let root = real(*result)?;
                if x == 0.0 && error == 0.0 {
                    return Some(0.0);
                }
                // |√x - √y| = |x - y| / (√x + √y) ≤ |x - y| / √x for every
                // y ≥ 0 within `error` of x; below zero there is no root.
                (x > 0.0 && error <= x).then(|| outward(error / root + 2.0 * rounding(root)))
            })
            .collect(),
        _ => terms
            .map(|((x, error), result)| {
                let result = real(*result)?;
                let spread = function_spread(operator, x, error, result)?;
                Some(outward(spread + LIBRARY_ROUNDINGS * rounding(result)) + 4.0 * UNDERFLOW)
            })
            .collect(),
    }
}

/// How far `f(y)` can be from `f(x)`, which computed as `result`, for `y`
/// within `error` of `x`: `error` times the steepest slope between them. `None`
/// for a function without a rule, or where `y` may leave its domain.
fn function_spread(operator: SolveUnaryOperator, x: f64, error: f64, result: f64) -> Option<f64> {
    match operator {
        SolveUnaryOperator::Sin | SolveUnaryOperator::Cos | SolveUnaryOperator::Atan => Some(error),
        // `e^y - e^x = e^x (e^(y - x) - 1)`.
        SolveUnaryOperator::Exp => Some(2.0 * result * rumoca_core::real_math::expm1(error)),
        SolveUnaryOperator::Log | SolveUnaryOperator::Log10 => {
            // The exact argument is at least this.
            let least = (x - error) * (1.0 - f64::EPSILON);
            if least > 0.0 {
                Some(error / least)
            } else {
                None
            }
        }
        SolveUnaryOperator::Asin => Some(arcsine_spread(x, error)),
        _ => None,
    }
}

/// How far `asin y` can be from `asin x` for `y` within `error` of `x`, both in
/// `[-1, 1]`.
fn arcsine_spread(x: f64, error: f64) -> f64 {
    // The slope is steepest at the ends. A stretch `d` that reaches one spans
    // `acos(1 - d) = 2 asin √(d/2) ≤ (π/2) √(2d)`, and no other spans more.
    let anywhere = std::f64::consts::FRAC_PI_2 * (2.0 * error).sqrt();
    // The true distance to the nearer end is at least this.
    let inside = (1.0 - x.abs() - error) * (1.0 - 2.0 * f64::EPSILON) - f64::EPSILON;
    if inside <= 0.0 {
        return outward(anywhere);
    }
    // There the slope is at most `1/√(1 - (1 - inside)²) ≤ 1/√inside`.
    outward(anywhere.min(error / inside.sqrt()))
}

fn binary_error(
    operator: SolveBinaryOperator,
    lhs: &Bounded,
    rhs: &Bounded,
    result: &TypedValue,
) -> Vec<Option<f64>> {
    let (Some(lhs), Some(rhs)) = (lhs.reals(), rhs.reals()) else {
        return exact(lhs.is_exact() && rhs.is_exact(), result);
    };
    lhs.into_iter()
        .zip(rhs)
        .zip(result.elements())
        .map(|(((a, da), (b, db)), result)| {
            let result = real(*result).filter(|result| result.is_finite())?;
            let rounded = rounding(result);
            let zero = |x: f64, dx: f64| x == 0.0 && dx == 0.0;
            match operator {
                SolveBinaryOperator::Add | SolveBinaryOperator::Subtract => {
                    Some(outward(da + db + rounded))
                }
                SolveBinaryOperator::Multiply if zero(a, da) || zero(b, db) => Some(0.0),
                SolveBinaryOperator::Multiply => {
                    let carried = a.abs() * db + b.abs() * da + da * db;
                    Some(outward(carried + rounded) + 4.0 * UNDERFLOW)
                }
                SolveBinaryOperator::Divide => {
                    // The exact divisor is at least this far from zero.
                    let divisor = (b.abs() - db) * (1.0 - f64::EPSILON);
                    if divisor <= 0.0 {
                        return None;
                    }
                    if zero(a, da) {
                        return Some(0.0);
                    }
                    let carried = (da + (a / b).abs() * db) / divisor;
                    Some(outward(carried + rounded) + 4.0 * UNDERFLOW)
                }
                _ => None,
            }
        })
        .collect()
}

/// Integer and Boolean arithmetic on exact operands is exact, or the evaluation
/// fails.
fn exact(operands: bool, result: &TypedValue) -> Vec<Option<f64>> {
    vec![operands.then_some(0.0); result.elements().len()]
}

/// Whether every comparison of the two values comes out the same for all exact
/// values within the bounds.
fn decides(lhs: &Bounded, rhs: &Bounded) -> bool {
    match (lhs.reals(), rhs.reals()) {
        (Some(lhs), Some(rhs)) => lhs.into_iter().zip(rhs).all(|((a, da), (b, db))| {
            (da == 0.0 && db == 0.0) || (a - b).abs() > outward(da + db + rounding(a - b))
        }),
        _ => lhs.is_exact() && rhs.is_exact(),
    }
}

/// An exact Integer rounds where a Real cannot hold it. One that is not known
/// to be exact may stand for any other.
fn conversion_error(integer: &Bounded, result: &TypedValue) -> Vec<Option<f64>> {
    let integers = integer.value.elements().iter().zip(&integer.error);
    integers
        .zip(result.elements())
        .map(|((integer, error), result)| match integer {
            _ if *error != 0.0 => None,
            SolveValueKind::Integer(value) if value.unsigned_abs() <= EXACT_INTEGER => Some(0.0),
            SolveValueKind::Integer(_) => Some(rounding(real(*result)?)),
            _ => None,
        })
        .collect()
}
