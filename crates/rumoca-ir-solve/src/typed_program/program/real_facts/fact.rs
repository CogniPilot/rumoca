//! The value set of one Real element: a closed interval whose ends may be
//! infinite, and whether the element may be NaN.
//!
//! Every operation rounds in the target format, so each computed end is moved
//! outward by more than one rounding error of that format, and an end beyond
//! the format's largest finite value becomes infinite (the result may round
//! to an infinity). IEEE exceptional results set `nan`: `0 * inf`,
//! `inf - inf`, `0 / 0`, `inf / inf` and the square root of a negative value.

use crate::{SolveCompareOperator, SolveRealFormat};

#[derive(Debug, Clone, Copy, PartialEq)]
pub struct SolveRealFact {
    low: f64,
    high: f64,
    nan: bool,
}

impl SolveRealFact {
    /// Any value of the format, infinities and NaN included.
    pub const ANY: Self = Self {
        low: f64::NEG_INFINITY,
        high: f64::INFINITY,
        nan: true,
    };

    /// Exactly `value` (a zero of either sign is `[0, 0]`).
    #[must_use]
    pub fn exact(value: f64) -> Self {
        if value.is_nan() {
            return Self {
                low: f64::INFINITY,
                high: f64::NEG_INFINITY,
                nan: true,
            };
        }
        Self {
            low: value,
            high: value,
            nan: false,
        }
    }

    /// The values between `low` and `high`, never NaN.
    #[must_use]
    pub fn between(low: f64, high: f64) -> Self {
        Self {
            low,
            high,
            nan: false,
        }
    }

    #[must_use]
    pub const fn low(self) -> f64 {
        self.low
    }

    #[must_use]
    pub const fn high(self) -> f64 {
        self.high
    }

    #[must_use]
    pub const fn may_be_nan(self) -> bool {
        self.nan
    }

    /// Whether every value is a zero (of either sign), never NaN: the fact
    /// that lets a product term be left out of an ordered sum seeded with +0.
    #[must_use]
    pub fn is_zero(self) -> bool {
        !self.nan && self.low == 0.0 && self.high == 0.0
    }

    /// Whether every value is finite and never NaN.
    #[must_use]
    pub fn is_finite(self) -> bool {
        !self.nan && self.low.is_finite() && self.high.is_finite()
    }

    fn has_values(self) -> bool {
        self.low <= self.high
    }

    fn contains_zero(self) -> bool {
        self.has_values() && self.low <= 0.0 && self.high >= 0.0
    }

    fn may_be_infinite(self) -> bool {
        self.has_values() && (self.low == f64::NEG_INFINITY || self.high == f64::INFINITY)
    }

    /// Values in either fact (a join of alternative paths).
    #[must_use]
    pub fn hull(self, other: Self) -> Self {
        Self {
            low: self.low.min(other.low),
            high: self.high.max(other.high),
            nan: self.nan || other.nan,
        }
    }

    /// What this value can be where `self operator other` evaluated to
    /// `holds`. A comparison with NaN is false except `!=`, so only a true
    /// ordering (or a false `!=`) rules NaN out, and a false ordering bounds
    /// `self` only when `other` is not NaN. An unreachable branch keeps the
    /// fact unrefined, which is sound.
    #[must_use]
    pub(crate) fn refined(self, operator: SolveCompareOperator, other: Self, holds: bool) -> Self {
        use SolveCompareOperator as C;
        let ordered = Self { nan: false, ..self };
        let refined = match (operator, holds) {
            (C::Less | C::LessEqual, true) => Self {
                high: self.high.min(other.high),
                ..ordered
            },
            (C::Greater | C::GreaterEqual, true) => Self {
                low: self.low.max(other.low),
                ..ordered
            },
            (C::Less | C::LessEqual, false) if !other.nan => Self {
                low: self.low.max(other.low),
                ..self
            },
            (C::Greater | C::GreaterEqual, false) if !other.nan => Self {
                high: self.high.min(other.high),
                ..self
            },
            (C::Equal, true) | (C::NotEqual, false) => Self {
                low: self.low.max(other.low),
                high: self.high.min(other.high),
                nan: false,
            },
            _ => self,
        };
        if refined.low <= refined.high {
            refined
        } else {
            self
        }
    }

    /// The values that pass a finite check: NaN and the infinities fault.
    #[must_use]
    pub fn checked_finite(self, format: SolveRealFormat) -> Self {
        let largest = format.largest_finite();
        Self {
            low: self.low.max(-largest),
            high: self.high.min(largest),
            nan: false,
        }
    }

    #[must_use]
    pub fn negate(self) -> Self {
        Self {
            low: -self.high,
            high: -self.low,
            nan: self.nan,
        }
    }

    #[must_use]
    pub fn abs(self) -> Self {
        if !self.has_values() {
            return self;
        }
        let low = if self.contains_zero() {
            0.0
        } else {
            self.low.abs().min(self.high.abs())
        };
        Self {
            low,
            high: self.low.abs().max(self.high.abs()),
            nan: self.nan,
        }
    }

    #[must_use]
    pub fn sqrt(self, format: SolveRealFormat) -> Self {
        if !self.has_values() {
            return self;
        }
        let nan = self.nan || self.low < 0.0;
        if self.high < 0.0 {
            return Self::exact(f64::NAN);
        }
        let values = Self::between(self.low.max(0.0).sqrt(), self.high.sqrt());
        Self {
            nan,
            ..values.rounded(format)
        }
    }

    #[must_use]
    pub fn add(self, other: Self, format: SolveRealFormat) -> Self {
        let nan = self.nan
            || other.nan
            || (self.has_values()
                && other.has_values()
                && ((self.high == f64::INFINITY && other.low == f64::NEG_INFINITY)
                    || (self.low == f64::NEG_INFINITY && other.high == f64::INFINITY)));
        let ends = Self::ends(self, other, |a, b| a + b);
        Self {
            nan,
            ..ends.rounded(format)
        }
    }

    #[must_use]
    pub fn subtract(self, other: Self, format: SolveRealFormat) -> Self {
        self.add(other.negate(), format)
    }

    #[must_use]
    pub fn multiply(self, other: Self, format: SolveRealFormat) -> Self {
        let nan = self.nan
            || other.nan
            || (self.contains_zero() && other.may_be_infinite())
            || (other.contains_zero() && self.may_be_infinite());
        // `0 * inf` is NaN, set above; as an end it contributes 0.
        let ends = Self::ends(
            self,
            other,
            |a, b| {
                if a == 0.0 || b == 0.0 { 0.0 } else { a * b }
            },
        );
        Self {
            nan,
            ..ends.rounded(format)
        }
    }

    #[must_use]
    pub fn divide(self, other: Self, format: SolveRealFormat) -> Self {
        if other.contains_zero() {
            let nan = self.nan || other.nan || self.contains_zero();
            return Self { nan, ..Self::ANY };
        }
        let nan = self.nan || other.nan || (self.may_be_infinite() && other.may_be_infinite());
        // `inf / inf` is NaN, set above; as an end it contributes both signs.
        let ends = Self::ends(self, other, |a, b| {
            if a.is_infinite() && b.is_infinite() {
                f64::NAN
            } else {
                a / b
            }
        });
        Self {
            nan,
            ..ends.rounded(format)
        }
    }

    /// The hull of `operation` at the four pairs of ends; a NaN end (an
    /// undefined limit) widens the hull to every value.
    fn ends(self, other: Self, operation: impl Fn(f64, f64) -> f64) -> Self {
        if !self.has_values() || !other.has_values() {
            return Self::between(f64::INFINITY, f64::NEG_INFINITY);
        }
        let candidates = [
            operation(self.low, other.low),
            operation(self.low, other.high),
            operation(self.high, other.low),
            operation(self.high, other.high),
        ];
        if candidates.iter().any(|value| value.is_nan()) {
            return Self::between(f64::NEG_INFINITY, f64::INFINITY);
        }
        let low = candidates.iter().copied().fold(f64::INFINITY, f64::min);
        let high = candidates.iter().copied().fold(f64::NEG_INFINITY, f64::max);
        Self::between(low, high)
    }

    /// Move each finite end outward past one rounding of `format` (and of the
    /// f64 arithmetic that computed it); an end past the largest finite value
    /// becomes infinite. An exact zero end stays zero only when it is exact:
    /// an end that is already zero is the result of a zero operand.
    fn rounded(self, format: SolveRealFormat) -> Self {
        if !self.has_values() {
            return self;
        }
        let (relative, smallest) = match format {
            SolveRealFormat::Binary32 => (f64::from(f32::EPSILON), f64::from(f32::from_bits(1))),
            SolveRealFormat::Binary64 => (f64::EPSILON, f64::from_bits(1)),
        };
        let largest = format.largest_finite();
        let widen = |end: f64, down: bool| widen(end, down, relative, smallest, largest);
        Self {
            low: widen(self.low, true),
            high: widen(self.high, false),
            nan: self.nan,
        }
    }
}

/// `end` moved outward by `end * relative + smallest`; infinite when that
/// passes `largest`. Infinite and zero ends are exact and stay.
fn widen(end: f64, down: bool, relative: f64, smallest: f64, largest: f64) -> f64 {
    if !end.is_finite() || end == 0.0 {
        return end;
    }
    let step = end.abs() * relative + smallest;
    let moved = if down { end - step } else { end + step };
    if moved.abs() > largest {
        return f64::INFINITY.copysign(moved);
    }
    moved
}
