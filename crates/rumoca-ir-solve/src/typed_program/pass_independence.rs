//! The vocabulary of independent passes (SPEC_0040 SOLVE-C104).
//!
//! A loop has independent passes when no pass reads a value another pass
//! writes and no value is carried from one pass to the next except an array
//! whose passes write disjoint, binder-indexed elements. The program proves
//! this once during construction. Fault flow determines whether independent
//! scalar workers are legal. The exactness of the operations inside a pass
//! determines whether it also has a lane form.

use super::SolveBinaryOperator;

/// Whether evaluating several passes of a loop together computes, for every
/// pass, the bits that evaluating the passes one after the other computes.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum LaneExactness {
    /// Every operation of a pass is pure, cannot fault and is one of the
    /// operations whose result for a pass is a function of that pass's
    /// operands alone, under the lane forms the SOLVE-C104 table states
    /// (IEEE 754 `+ - * /`, `sqrt`, negation, absolute value, the
    /// comparisons, selection, the extrema of `real_extremum`, exact Integer
    /// arithmetic proven inside its domain, element access proven inside its
    /// extent). Passes may be evaluated in any order or in lanes.
    Exact,
    /// Some operation requires its scalar execution form. This includes
    /// operations that can fail or observe state and operations such as a
    /// nested loop whose own evaluation order must be preserved.
    PassOrdered,
}

impl LaneExactness {
    /// The exactness of operations evaluated together.
    #[must_use]
    pub const fn join(self, other: Self) -> Self {
        match (self, other) {
            (Self::Exact, Self::Exact) => Self::Exact,
            _ => Self::PassOrdered,
        }
    }
}

/// The independent-passes property of one loop (SOLVE-C104).
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct IndependentPasses {
    exactness: LaneExactness,
    scalar_workers: bool,
}

impl IndependentPasses {
    pub(super) const fn new(exactness: LaneExactness, scalar_workers: bool) -> Self {
        Self {
            exactness,
            scalar_workers,
        }
    }

    /// The exactness of the operations of one pass.
    #[must_use]
    pub const fn exactness(self) -> LaneExactness {
        self.exactness
    }

    /// Whether a backend may evaluate passes in lanes: every operation of a
    /// pass is lane-exact.
    #[must_use]
    pub const fn admits_lanes(self) -> bool {
        matches!(self.exactness, LaneExactness::Exact)
    }

    /// Whether each pass can run its original scalar program on a separate
    /// worker. The shared fault analysis proved that no pass can fault or
    /// observe the execution of another pass.
    #[must_use]
    pub const fn admits_scalar_workers(self) -> bool {
        self.scalar_workers
    }
}

/// What an Integer register holds across the passes of one loop.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum SolveIndexForm {
    /// The same value on every pass, when it is known.
    Invariant(Option<i64>),
    /// `scale * binder + offset` for the binder at `ordinal` of the loop's
    /// domain, `scale` not zero.
    Binder {
        ordinal: usize,
        scale: i64,
        offset: i64,
    },
    /// Any other value: it may differ from pass to pass in an unstated way.
    Varying,
}

impl SolveIndexForm {
    /// The form of a binder itself.
    #[must_use]
    pub const fn binder(ordinal: usize) -> Self {
        Self::Binder {
            ordinal,
            scale: 1,
            offset: 0,
        }
    }

    /// The form of `-self`.
    #[must_use]
    pub fn negate(self) -> Self {
        match self {
            Self::Invariant(value) => Self::Invariant(value.and_then(i64::checked_neg)),
            Self::Binder {
                ordinal,
                scale,
                offset,
            } => match (scale.checked_neg(), offset.checked_neg()) {
                (Some(scale), Some(offset)) => Self::Binder {
                    ordinal,
                    scale,
                    offset,
                },
                _ => Self::Varying,
            },
            Self::Varying => Self::Varying,
        }
    }

    /// The form of `lhs <operator> rhs` for the operators that keep a form
    /// affine. Any other operator of invariant operands is invariant, and any
    /// other operator of a varying operand is varying.
    #[must_use]
    pub fn binary(operator: SolveBinaryOperator, lhs: Self, rhs: Self) -> Self {
        use SolveBinaryOperator as B;
        match (operator, lhs, rhs) {
            (B::Add, ..) => Self::sum(lhs, rhs),
            (B::Subtract, ..) => Self::sum(lhs, rhs.negate()),
            (B::Multiply, ..) => Self::product(lhs, rhs),
            (_, Self::Invariant(_), Self::Invariant(_)) => Self::Invariant(None),
            _ => Self::Varying,
        }
    }

    fn sum(lhs: Self, rhs: Self) -> Self {
        match (lhs, rhs) {
            (Self::Invariant(a), Self::Invariant(b)) => {
                Self::Invariant(a.zip(b).and_then(|(a, b)| a.checked_add(b)))
            }
            (Self::Binder { .. }, Self::Invariant(None))
            | (Self::Invariant(None), Self::Binder { .. }) => Self::Varying,
            (
                Self::Binder {
                    ordinal,
                    scale,
                    offset,
                },
                Self::Invariant(Some(constant)),
            )
            | (
                Self::Invariant(Some(constant)),
                Self::Binder {
                    ordinal,
                    scale,
                    offset,
                },
            ) => offset
                .checked_add(constant)
                .map_or(Self::Varying, |offset| Self::Binder {
                    ordinal,
                    scale,
                    offset,
                }),
            (
                Self::Binder {
                    ordinal: first,
                    scale: a,
                    offset: x,
                },
                Self::Binder {
                    ordinal: second,
                    scale: b,
                    offset: y,
                },
            ) if first == second => match (a.checked_add(b), x.checked_add(y)) {
                (Some(0), Some(offset)) => Self::Invariant(Some(offset)),
                (Some(scale), Some(offset)) => Self::Binder {
                    ordinal: first,
                    scale,
                    offset,
                },
                _ => Self::Varying,
            },
            _ => Self::Varying,
        }
    }

    fn product(lhs: Self, rhs: Self) -> Self {
        match (lhs, rhs) {
            (Self::Invariant(a), Self::Invariant(b)) => {
                Self::Invariant(a.zip(b).and_then(|(a, b)| a.checked_mul(b)))
            }
            (
                Self::Binder {
                    ordinal,
                    scale,
                    offset,
                },
                Self::Invariant(Some(factor)),
            )
            | (
                Self::Invariant(Some(factor)),
                Self::Binder {
                    ordinal,
                    scale,
                    offset,
                },
            ) => match (scale.checked_mul(factor), offset.checked_mul(factor)) {
                (Some(0), Some(offset)) => Self::Invariant(Some(offset)),
                (Some(scale), Some(offset)) => Self::Binder {
                    ordinal,
                    scale,
                    offset,
                },
                _ => Self::Varying,
            },
            _ => Self::Varying,
        }
    }

    /// The form of a value that is `first` on some passes and `second` on the
    /// others.
    #[must_use]
    pub fn merge(first: Self, second: Self) -> Self {
        if first == second {
            first
        } else if matches!((first, second), (Self::Invariant(_), Self::Invariant(_))) {
            Self::Invariant(None)
        } else {
            Self::Varying
        }
    }
}
