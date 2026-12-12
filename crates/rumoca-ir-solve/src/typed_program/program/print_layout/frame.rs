//! The frame of one owner: the storage a C printer gives its registers.
//!
//! An owner is a program a printer gives one frame: a method program or a
//! function body, with every region nested in it. What that frame holds is a
//! storage decision about the owner as a whole, so it is issued here, for
//! the owner, and a printer reads it. Unlike the tables of a
//! [`super::PrintLayout`], it is not a fact about one program alone: a
//! nested program's registers are placed among those of every program of
//! the same owner.

use serde::Serialize;

use super::super::TypedProgram;
use crate::SolveScalarType;

mod members;
mod pools;

pub use members::{SolveFrameMember, SolveFrameMemberKind};

/// The place of a nested program in the operation that holds it.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum SolveRegionField {
    /// The true arm of a conditional.
    IfTrue,
    /// The false arm of a conditional.
    IfFalse,
    /// The body of a map.
    Body,
    /// The pass of a fold.
    Transition,
    /// The early-exit predicate of a fold.
    Continuation,
}

impl SolveRegionField {
    const ALL: [Self; 5] = [
        Self::IfTrue,
        Self::IfFalse,
        Self::Body,
        Self::Transition,
        Self::Continuation,
    ];

    /// The operation field that holds the region, as the operation
    /// serializes it.
    #[must_use]
    pub const fn field(self) -> &'static str {
        match self {
            Self::IfTrue => "if_true",
            Self::IfFalse => "if_false",
            Self::Body => "body",
            Self::Transition => "transition",
            Self::Continuation => "continuation",
        }
    }
}

/// One step from a program into a program nested in it: the region `region`
/// of the program's operation `operation`.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Serialize)]
pub struct SolveRegionStep {
    operation: usize,
    region: SolveRegionField,
}

impl SolveRegionStep {
    #[must_use]
    pub const fn operation(&self) -> usize {
        self.operation
    }

    #[must_use]
    pub const fn region(&self) -> SolveRegionField {
        self.region
    }
}

/// One shared frame array, a pool: `scalar_count` elements of `scalar`.
/// Array registers of one owner whose live intervals do not overlap share
/// one.
#[derive(Debug, Clone, PartialEq, Eq, Serialize)]
pub struct SolveFramePool {
    scalar: SolveScalarType,
    scalar_count: u32,
}

impl SolveFramePool {
    #[must_use]
    pub const fn scalar(&self) -> SolveScalarType {
        self.scalar
    }

    #[must_use]
    pub const fn scalar_count(&self) -> u32 {
        self.scalar_count
    }
}

/// One program of an owner and, per register, the pool it lives in.
#[derive(Debug, Clone, PartialEq, Eq, Serialize)]
pub struct SolvePooledProgram {
    path: Box<[SolveRegionStep]>,
    pool_of: Box<[Option<usize>]>,
}

impl SolvePooledProgram {
    /// The steps from the owner to this program; empty for the owner itself.
    #[must_use]
    pub const fn path(&self) -> &[SolveRegionStep] {
        &self.path
    }

    /// Per register of this program: its pool, if it lives in one.
    #[must_use]
    pub const fn pool_of(&self) -> &[Option<usize>] {
        &self.pool_of
    }
}

/// The frame of one owner: its pools, and where the registers of each of
/// its programs live.
#[derive(Debug, Clone, PartialEq, Eq, Serialize)]
pub struct SolveFrameLayout {
    pools: Box<[SolveFramePool]>,
    programs: Box<[SolvePooledProgram]>,
    members: Box<[SolveFrameMember]>,
}

impl SolveFrameLayout {
    /// The owner's pools, in the order a printer declares them.
    #[must_use]
    pub const fn pools(&self) -> &[SolveFramePool] {
        &self.pools
    }

    /// The owner and every program nested in it, each once.
    #[must_use]
    pub const fn programs(&self) -> &[SolvePooledProgram] {
        &self.programs
    }

    /// The members a printer declares in the frame, in declaration order.
    #[must_use]
    pub const fn members(&self) -> &[SolveFrameMember] {
        &self.members
    }
}

impl TypedProgram {
    /// The frame of this program as an owner: the storage of its registers
    /// and of those of every region nested in it.
    ///
    /// # Errors
    ///
    /// When a form the decision reads does not serialize, or a nested
    /// program sits where no region is known. It surfaces as the printer's
    /// error, never as a silently different decision.
    pub fn frame_layout(&self) -> Result<SolveFrameLayout, String> {
        let owner = serde_json::to_value(self).map_err(|error| format!("frame pools: {error}"))?;
        let pools::Allocation { pools, programs } = pools::allocate(&owner)?;
        let members = members::of(self, &programs)?;
        Ok(SolveFrameLayout {
            pools,
            programs,
            members,
        })
    }
}
