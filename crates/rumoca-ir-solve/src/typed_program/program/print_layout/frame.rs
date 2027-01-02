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

mod compact;
mod members;
mod pass_through;
mod pools;

pub use members::{SolveFrameMember, SolveFrameMemberKind};

/// The place of a nested program in the operation that holds it.
///
/// It serializes as an identifier-safe token a printer may put in a name:
/// `if_true`, `g{k}` and `b{k}` for the guard and body of `elseif` arm `k`,
/// `otherwise`, `body`, `transition` and `continuation`.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
pub enum SolveRegionField {
    /// The true arm of a conditional.
    IfTrue,
    /// The guard of a conditional's `elseif` arm.
    ElseIfGuard(u32),
    /// The body of a conditional's `elseif` arm.
    ElseIfBody(u32),
    /// The final `else` of a conditional.
    Otherwise,
    /// The body of a map.
    Body,
    /// The pass of a fold.
    Transition,
    /// The early-exit predicate of a fold.
    Continuation,
}

impl SolveRegionField {
    /// The path from the operation to the region, as the operation
    /// serializes it: a JSON pointer suffix without its leading `/`.
    #[must_use]
    pub fn field(self) -> String {
        match self {
            Self::IfTrue => "if_true".to_owned(),
            Self::ElseIfGuard(arm) => format!("else_ifs/{arm}/guard"),
            Self::ElseIfBody(arm) => format!("else_ifs/{arm}/body"),
            Self::Otherwise => "otherwise".to_owned(),
            Self::Body => "body".to_owned(),
            Self::Transition => "transition".to_owned(),
            Self::Continuation => "continuation".to_owned(),
        }
    }

    /// The identifier-safe token the field serializes as.
    #[must_use]
    pub fn token(self) -> String {
        match self {
            Self::ElseIfGuard(arm) => format!("g{arm}"),
            Self::ElseIfBody(arm) => format!("b{arm}"),
            other => other.field(),
        }
    }
}

impl Serialize for SolveRegionField {
    fn serialize<S: serde::Serializer>(&self, serializer: S) -> Result<S::Ok, S::Error> {
        serializer.serialize_str(&self.token())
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
    #[serde(skip)]
    pass: pass_through::PassThrough,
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
    #[serde(skip_serializing_if = "Option::is_none")]
    compact: Option<compact::Compact>,
}

impl SolveFrameLayout {
    /// Root storage decisions and the closed lifetimes witnessing pool reuse.
    pub fn workspace(&self) -> impl Serialize + '_ {
        &self.compact
    }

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
    /// When a program's print layout cannot be built, or an operation holds
    /// regions a frame cannot name. It surfaces as the printer's error, never
    /// as a silently different decision.
    pub fn frame_layout(&self) -> Result<SolveFrameLayout, String> {
        self.layout_with(None)
    }

    /// As [Self::frame_layout], allowing omission of unread Real array
    /// locals and uniform literal arrays used only to initialize folds.
    ///
    /// # Errors
    ///
    /// Returns the same construction errors as [Self::frame_layout].
    pub fn compact_frame_layout(&self) -> Result<SolveFrameLayout, String> {
        self.layout_with(Some(compact::Compact::of(self)?))
    }

    /// Every call must be at the root and every non-scalar return must
    /// own a pool. The recursive visit counts calls in nested regions too.
    fn private_root_calls(&self, mut calls: usize) -> Result<bool, String> {
        let regular = self.frame_layout()?;
        let root = regular.programs().last().ok_or("missing root program")?;
        for issued in self.operations() {
            let super::super::SolveOperation::Call { destinations, .. } = issued.operation() else {
                continue;
            };
            calls -= 1;
            if destinations.iter().any(|r| {
                self.register_types()[r.index()].scalar_count() > 1
                    && root.pool_of()[r.index()].is_none()
            }) {
                return Ok(false);
            }
        }
        Ok(calls == 0)
    }

    fn layout_with(
        &self,
        mut compact: Option<compact::Compact>,
    ) -> Result<SolveFrameLayout, String> {
        let pools::Allocation { pools, programs } = pools::allocate(self, compact.as_mut())?;
        let mut members = members::of(self, &programs)?;
        if let Some(plan) = &compact {
            members = members
                .into_vec()
                .into_iter()
                .filter(|member| plan.retains(member))
                .collect();
        }
        Ok(SolveFrameLayout {
            pools,
            programs,
            members,
            compact,
        })
    }
}

impl crate::SolveAlgorithmBlock {
    /// Issue private function frames in owner order. With only root calls,
    /// every array argument and result spans the whole call and a fresh
    /// result pool cannot alias any argument or sibling. A forwarded result
    /// inherits that property inductively down the strictly increasing call
    /// levels. Nested call sites conservatively retain all return copies.
    ///
    /// # Errors
    ///
    /// Propagates errors constructing the underlying typed frames.
    pub fn compact_function_frames(&self) -> Result<Vec<SolveFrameLayout>, String> {
        let levels = self.compact_call_levels();
        let methods = self.methods().into_iter().map(|m| (m.program(), 0));
        let functions = self
            .functions()
            .owners()
            .iter()
            .zip(levels.levels())
            .map(|(f, level)| (f.body(), *level));
        let mut private = true;
        for (program, level) in methods.chain(functions) {
            let mut calls = 0usize;
            crate::typed_program::call::visit_calls(program, &mut |owner| {
                calls += 1;
                private &= levels
                    .level(owner.index() as usize)
                    .is_some_and(|callee| callee > level);
            });
            private &= program.private_root_calls(calls)?;
        }
        self.functions()
            .owners()
            .iter()
            .map(|owner| {
                let program = owner.body();
                let mut plan = compact::Compact::of(program)?;
                if private {
                    plan.place_result(program);
                }
                program.layout_with(Some(plan))
            })
            .collect()
    }
}

impl compact::Compact {
    fn retains(&self, member: &SolveFrameMember) -> bool {
        !member.path().is_empty()
            || match member.kind() {
                SolveFrameMemberKind::Slot { slot } => !self.discard[slot],
                SolveFrameMemberKind::Register { register } => {
                    self.uniform[register].is_none() && self.result[register].is_none()
                }
                _ => true,
            }
    }
}
