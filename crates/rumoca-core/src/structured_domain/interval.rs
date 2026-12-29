//! Integer intervals whose endpoints may each be unproven.
//!
//! A guard such as `radius <= 4` proves an upper bound of a value whose lower
//! bound nothing proves. Such a half-bounded fact still bounds the envelope of
//! the range `-radius:radius` (MLS §10.4.1: its elements lie between its
//! start and end), so interval arithmetic keeps each endpoint separately and a
//! finite interval is the special case where both endpoints are proven.

/// A set of Integer values `lower <= v <= upper`; `None` leaves that side
/// unconstrained. Every operation is checked: an overflowing endpoint becomes
/// unconstrained rather than wrapping.
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq, Hash)]
pub struct IntegerInterval {
    pub lower: Option<i64>,
    pub upper: Option<i64>,
}

impl IntegerInterval {
    pub const UNBOUNDED: Self = Self {
        lower: None,
        upper: None,
    };

    pub fn finite(lower: i64, upper: i64) -> Self {
        Self {
            lower: Some(lower.min(upper)),
            upper: Some(lower.max(upper)),
        }
    }

    pub fn exact(value: i64) -> Self {
        Self::finite(value, value)
    }

    /// Both endpoints, when both are proven.
    pub fn bounds(self) -> Option<(i64, i64)> {
        Some((self.lower?, self.upper?))
    }

    pub fn is_unbounded(self) -> bool {
        self.lower.is_none() && self.upper.is_none()
    }

    /// Whether no Integer satisfies both endpoints (a contradiction).
    pub fn is_empty(self) -> bool {
        matches!((self.lower, self.upper), (Some(lower), Some(upper)) if lower > upper)
    }

    /// Values in both intervals (a conjunction of facts).
    pub fn meet(self, other: Self) -> Self {
        Self {
            lower: max_endpoint(self.lower, other.lower),
            upper: min_endpoint(self.upper, other.upper),
        }
    }

    /// The smallest interval holding both (a join of alternative paths).
    pub fn hull(self, other: Self) -> Self {
        Self {
            lower: self.lower.zip(other.lower).map(|(a, b)| a.min(b)),
            upper: self.upper.zip(other.upper).map(|(a, b)| a.max(b)),
        }
    }

    pub fn negate(self) -> Self {
        Self {
            lower: self.upper.and_then(i64::checked_neg),
            upper: self.lower.and_then(i64::checked_neg),
        }
    }

    pub fn plus(self, other: Self) -> Self {
        Self {
            lower: checked(self.lower, other.lower, i64::checked_add),
            upper: checked(self.upper, other.upper, i64::checked_add),
        }
    }

    pub fn minus(self, other: Self) -> Self {
        self.plus(other.negate())
    }

    /// Products of finite intervals take the four corner products; a
    /// half-bounded factor is kept only when scaled by an exact constant.
    pub fn times(self, other: Self) -> Self {
        if let (Some(lhs), Some(rhs)) = (self.bounds(), other.bounds()) {
            return corner_products(lhs, rhs)
                .map_or(Self::UNBOUNDED, |(lower, upper)| Self::finite(lower, upper));
        }
        match (self.constant(), other.constant()) {
            (Some(factor), _) => other.scale(factor),
            (_, Some(factor)) => self.scale(factor),
            _ => Self::UNBOUNDED,
        }
    }

    /// `min(a, b)` lies below either operand's upper bound and above the
    /// lesser lower bound.
    pub fn minimum(self, other: Self) -> Self {
        Self {
            lower: self.lower.zip(other.lower).map(|(a, b)| a.min(b)),
            upper: min_endpoint(self.upper, other.upper),
        }
    }

    /// `max(a, b)` lies above either operand's lower bound and below the
    /// greater upper bound.
    pub fn maximum(self, other: Self) -> Self {
        Self {
            lower: max_endpoint(self.lower, other.lower),
            upper: self.upper.zip(other.upper).map(|(a, b)| a.max(b)),
        }
    }

    /// `div(a, divisor)` for a positive divisor (MLS §3.7.1.1: truncated
    /// toward zero), which never decreases as `a` grows.
    pub fn divided_by(self, divisor: i64) -> Self {
        if divisor <= 0 {
            return Self::UNBOUNDED;
        }
        Self {
            lower: self.lower.and_then(|value| value.checked_div(divisor)),
            upper: self.upper.and_then(|value| value.checked_div(divisor)),
        }
    }

    /// Hull of div(a, b) for a proven positive Integer interval b. With a
    /// fixed numerator the extrema lie at the endpoints of b, including
    /// when the numerator is negative (MLS §3.7.1.1).
    pub fn divided_by_positive_interval(self, divisor: Self) -> Self {
        let Some(minimum) = divisor.lower.filter(|value| *value > 0) else {
            return Self::UNBOUNDED;
        };
        self.divided_by(minimum).hull(match divisor.upper {
            Some(maximum) => self.divided_by(maximum),
            None => Self::exact(0),
        })
    }

    fn constant(self) -> Option<i64> {
        self.bounds()
            .and_then(|(lower, upper)| (lower == upper).then_some(lower))
    }

    fn scale(self, factor: i64) -> Self {
        let scaled = Self {
            lower: self.lower.and_then(|value| value.checked_mul(factor)),
            upper: self.upper.and_then(|value| value.checked_mul(factor)),
        };
        if factor < 0 {
            Self {
                lower: scaled.upper,
                upper: scaled.lower,
            }
        } else {
            scaled
        }
    }
}

fn checked(
    lhs: Option<i64>,
    rhs: Option<i64>,
    operation: fn(i64, i64) -> Option<i64>,
) -> Option<i64> {
    operation(lhs?, rhs?)
}

fn max_endpoint(lhs: Option<i64>, rhs: Option<i64>) -> Option<i64> {
    match (lhs, rhs) {
        (Some(a), Some(b)) => Some(a.max(b)),
        (value, None) | (None, value) => value,
    }
}

fn min_endpoint(lhs: Option<i64>, rhs: Option<i64>) -> Option<i64> {
    match (lhs, rhs) {
        (Some(a), Some(b)) => Some(a.min(b)),
        (value, None) | (None, value) => value,
    }
}

/// The least and greatest of the four corner products of two finite
/// intervals.
fn corner_products(lhs: (i64, i64), rhs: (i64, i64)) -> Option<(i64, i64)> {
    let products = [
        lhs.0.checked_mul(rhs.0)?,
        lhs.0.checked_mul(rhs.1)?,
        lhs.1.checked_mul(rhs.0)?,
        lhs.1.checked_mul(rhs.1)?,
    ];
    Some((*products.iter().min()?, *products.iter().max()?))
}

/// A set of Real values between `lower` and `upper`; `None` leaves that side
/// unconstrained, and an open endpoint excludes its own value.
///
/// Facts about a Real value come only from literal assignments and from
/// comparisons that hold (MLS §3.7.1), whose operands are never NaN. A strict
/// comparison proves an open endpoint and a non-strict one a closed endpoint,
/// so `v < c` contradicts `v >= c`. Every interval is a superset of the
/// values it describes: an empty one proves a contradiction, a nonempty one
/// proves nothing.
#[derive(Clone, Copy, Debug, Default, PartialEq)]
pub struct RealInterval {
    pub lower: Option<f64>,
    pub upper: Option<f64>,
    /// Whether `lower` itself is excluded; always false without a `lower`.
    pub lower_open: bool,
    /// Whether `upper` itself is excluded; always false without an `upper`.
    pub upper_open: bool,
}

impl RealInterval {
    pub const UNBOUNDED: Self = Self {
        lower: None,
        upper: None,
        lower_open: false,
        upper_open: false,
    };

    /// A closed interval.
    pub fn closed(lower: Option<f64>, upper: Option<f64>) -> Self {
        Self {
            lower,
            upper,
            lower_open: false,
            upper_open: false,
        }
    }

    /// The single value of a literal; `None` for a NaN, which no literal is.
    pub fn exact(value: f64) -> Option<Self> {
        (!value.is_nan()).then_some(Self::closed(Some(value), Some(value)))
    }

    pub fn is_unbounded(self) -> bool {
        self.lower.is_none() && self.upper.is_none()
    }

    /// Whether no Real satisfies both endpoints (a contradiction).
    pub fn is_empty(self) -> bool {
        match (self.lower, self.upper) {
            (Some(lower), Some(upper)) => {
                lower > upper || (lower == upper && (self.lower_open || self.upper_open))
            }
            _ => false,
        }
    }

    /// Values in both intervals (a conjunction of facts).
    pub fn meet(self, other: Self) -> Self {
        // The tighter endpoint; on a tie the open one.
        let pick =
            |lhs: (Option<f64>, bool), rhs: (Option<f64>, bool), larger: bool| match (lhs.0, rhs.0)
            {
                (Some(a), Some(b)) if a == b => (Some(a), lhs.1 || rhs.1),
                (Some(a), Some(b)) => {
                    if (a > b) == larger {
                        lhs
                    } else {
                        rhs
                    }
                }
                (Some(_), None) => lhs,
                (None, _) => rhs,
            };
        let (lower, lower_open) = pick(
            (self.lower, self.lower_open),
            (other.lower, other.lower_open),
            true,
        );
        let (upper, upper_open) = pick(
            (self.upper, self.upper_open),
            (other.upper, other.upper_open),
            false,
        );
        Self {
            lower,
            upper,
            lower_open: lower.is_some() && lower_open,
            upper_open: upper.is_some() && upper_open,
        }
    }

    /// The smallest interval holding both (a join of alternative paths).
    pub fn hull(self, other: Self) -> Self {
        // The looser endpoint; on a tie the closed one.
        let pick = |lhs: (Option<f64>, bool), rhs: (Option<f64>, bool), smaller: bool| match (
            lhs.0, rhs.0,
        ) {
            (Some(a), Some(b)) if a == b => (Some(a), lhs.1 && rhs.1),
            (Some(a), Some(b)) => {
                if (a < b) == smaller {
                    lhs
                } else {
                    rhs
                }
            }
            _ => (None, false),
        };
        let (lower, lower_open) = pick(
            (self.lower, self.lower_open),
            (other.lower, other.lower_open),
            true,
        );
        let (upper, upper_open) = pick(
            (self.upper, self.upper_open),
            (other.upper, other.upper_open),
            false,
        );
        Self {
            lower,
            upper,
            lower_open,
            upper_open,
        }
    }
}

#[cfg(test)]
mod tests {
    use super::IntegerInterval;

    fn half(lower: Option<i64>, upper: Option<i64>) -> IntegerInterval {
        IntegerInterval { lower, upper }
    }

    #[test]
    fn a_half_bounded_fact_bounds_a_symmetric_range() {
        // `radius <= 4` and `radius >= 0`: `-radius:radius` lies in -4..4.
        let radius = half(None, Some(4)).meet(half(Some(0), None));
        assert_eq!(radius, IntegerInterval::finite(0, 4));
        assert_eq!(radius.negate(), IntegerInterval::finite(-4, 0));
        assert_eq!(radius.negate().hull(radius), IntegerInterval::finite(-4, 4));
    }

    #[test]
    fn arithmetic_keeps_each_proven_endpoint() {
        let upper_only = half(None, Some(4));
        assert_eq!(
            upper_only.plus(IntegerInterval::exact(1)),
            half(None, Some(5))
        );
        assert_eq!(upper_only.negate(), half(Some(-4), None));
        assert_eq!(
            upper_only.times(IntegerInterval::exact(-2)),
            half(Some(-8), None)
        );
        assert!(upper_only.times(upper_only).is_unbounded());
        assert_eq!(
            IntegerInterval::finite(-2, 3).times(IntegerInterval::finite(-1, 4)),
            IntegerInterval::finite(-8, 12)
        );
        assert_eq!(
            upper_only.hull(IntegerInterval::exact(9)),
            half(None, Some(9))
        );
    }

    #[test]
    fn integer_division_over_positive_divisors_contains_all_quotients() {
        let divisors = IntegerInterval::finite(2, 7);
        for lo in -9..=9 {
            for hi in lo..=9 {
                let hull = IntegerInterval::finite(lo, hi).divided_by_positive_interval(divisors);
                let values = (lo..=hi).flat_map(|n| (2..=7).map(move |d| n / d));
                assert_eq!(
                    hull.bounds(),
                    Some((values.clone().min().unwrap(), values.max().unwrap()))
                );
            }
        }
        assert_eq!(
            IntegerInterval::exact(32)
                .divided_by_positive_interval(half(Some(2), None))
                .bounds(),
            Some((0, 16))
        );
        assert!(
            IntegerInterval::exact(32)
                .divided_by_positive_interval(IntegerInterval::finite(0, 2))
                .is_unbounded()
        );
    }

    #[test]
    fn an_overflowing_endpoint_becomes_unconstrained() {
        let near_max = IntegerInterval::finite(0, i64::MAX);
        assert_eq!(
            near_max.plus(IntegerInterval::exact(1)),
            half(Some(1), None)
        );
        assert_eq!(
            IntegerInterval::exact(i64::MIN).negate(),
            IntegerInterval::UNBOUNDED
        );
    }
}

#[cfg(test)]
mod real_tests {
    use super::{IntegerInterval, RealInterval};

    #[test]
    fn literal_facts_meet_to_a_contradiction_and_hull_to_a_superset() {
        let zero = RealInterval::exact(0.0).unwrap();
        let one = RealInterval::exact(1.0).unwrap();
        assert!(zero.meet(one).is_empty());
        assert!(!zero.meet(RealInterval::UNBOUNDED).is_empty());
        assert_eq!(zero.hull(one), RealInterval::closed(Some(0.0), Some(1.0)));
        assert!(zero.hull(RealInterval::UNBOUNDED).is_unbounded());
        assert_eq!(RealInterval::exact(f64::NAN), None);
        assert!(
            IntegerInterval::exact(0)
                .meet(IntegerInterval::exact(1))
                .is_empty()
        );
    }

    fn below(upper: f64, open: bool) -> RealInterval {
        RealInterval {
            upper: Some(upper),
            upper_open: open,
            ..RealInterval::UNBOUNDED
        }
    }

    fn above(lower: f64, open: bool) -> RealInterval {
        RealInterval {
            lower: Some(lower),
            lower_open: open,
            ..RealInterval::UNBOUNDED
        }
    }

    #[test]
    fn an_open_endpoint_contradicts_the_closed_one_it_meets() {
        // `v < 1` and `v >= 1` share no value; `v <= 1` and `v >= 1` share 1.
        assert!(below(1.0, true).meet(above(1.0, false)).is_empty());
        assert!(below(1.0, false).meet(above(1.0, true)).is_empty());
        assert!(!below(1.0, false).meet(above(1.0, false)).is_empty());
        assert!(below(0.5, false).meet(above(1.0, false)).is_empty());
        assert!(!below(1.0, true).meet(above(0.5, true)).is_empty());
    }

    #[test]
    fn a_meet_keeps_the_tighter_endpoint_and_a_hull_the_looser_one() {
        let meet = below(1.0, true).meet(below(1.0, false));
        assert_eq!(meet, below(1.0, true));
        assert_eq!(below(2.0, false).meet(below(1.0, true)), below(1.0, true));
        let hull = below(1.0, true).hull(below(1.0, false));
        assert_eq!(hull, below(1.0, false));
        assert_eq!(below(2.0, true).hull(below(1.0, false)), below(2.0, true));
        // A side only one interval bounds is unbounded in the hull.
        assert!(below(1.0, true).hull(above(0.0, true)).is_unbounded());
    }
}
