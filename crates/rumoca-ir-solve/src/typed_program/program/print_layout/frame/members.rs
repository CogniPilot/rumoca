//! The members of an owner's frame, flat and in declaration order.
//!
//! A printer declares one frame member for each array a program of the owner
//! keeps in the frame under its own name: an array register no other
//! decision serves, a method-local array slot, and the working storage of a
//! fold (the staged next value of each carried register, its early-exit
//! flag, any binder not local to its scope and its continuation's answer).
//! The members of a program come first, then those of its operations in order, each fold's
//! own before its continuation's and its pass's.
//!
//! The list is flat: a printer declares the frame with one loop, however
//! deep the regions of the owner nest.

use std::collections::BTreeMap;

use serde::Serialize;

use super::super::super::{
    SolveConditionalArm, SolveElementToken, SolveOperation, SolveProgramRegion, SolveStorageClass,
    SolveValueType, TypedProgram,
};
use super::super::storage::{Homed, ReadState};
use super::{SolvePooledProgram, SolveRegionField, SolveRegionStep};

/// What a frame member holds, within its program.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Serialize)]
#[serde(tag = "kind", rename_all = "snake_case")]
pub enum SolveFrameMemberKind {
    /// The array register `register`.
    Register { register: usize },
    /// The method-local array slot `slot`.
    Slot { slot: usize },
    /// The staged next value of carried register `position` of the fold at
    /// `operation`.
    FoldStaged { operation: usize, position: usize },
    /// Whether the fold at `operation` has ended early.
    FoldDone { operation: usize },
    /// Binder `position` of the fold at `operation`.
    FoldBinder { operation: usize, position: usize },
    /// The answer of the continuation of the fold at `operation`.
    FoldMore { operation: usize },
    /// Output `output` of the guard of `elseif` arm `arm` of the conditional
    /// at `operation`: its Boolean (0), then the tuple the regions after it
    /// read.
    ConditionalGuard {
        operation: usize,
        arm: usize,
        output: usize,
    },
}

/// One member of an owner's frame.
#[derive(Debug, Clone, PartialEq, Eq, Serialize)]
pub struct SolveFrameMember {
    path: Box<[SolveRegionStep]>,
    #[serde(flatten)]
    kind: SolveFrameMemberKind,
    element: SolveElementToken,
    extent: Option<u32>,
}

impl SolveFrameMember {
    /// The steps from the owner to the program the member belongs to.
    #[must_use]
    pub const fn path(&self) -> &[SolveRegionStep] {
        &self.path
    }

    #[must_use]
    pub const fn kind(&self) -> SolveFrameMemberKind {
        self.kind
    }

    #[must_use]
    pub const fn element(&self) -> SolveElementToken {
        self.element
    }

    /// The element count of an array member; `None` for a plain scalar.
    #[must_use]
    pub const fn extent(&self) -> Option<u32> {
        self.extent
    }
}

/// The members of `owner`'s frame, given where its programs' registers are
/// pooled.
pub(super) fn of(
    owner: &TypedProgram,
    pooled: &[SolvePooledProgram],
) -> Result<Box<[SolveFrameMember]>, String> {
    let mut walk = Walk {
        pool_of: pooled
            .iter()
            .map(|program| (program.path(), program.pool_of()))
            .collect(),
        path: Vec::new(),
        members: Vec::new(),
        homed: Homed::default(),
    };
    walk.program(owner)?;
    Ok(walk.members.into_boxed_slice())
}

struct Walk<'a> {
    pool_of: BTreeMap<&'a [SolveRegionStep], &'a [Option<usize>]>,
    path: Vec<SolveRegionStep>,
    members: Vec<SolveFrameMember>,
    /// The registers of the program being walked that keep an enclosing
    /// fold's carry in its own storage (the fold's issued `fold_homes`), and
    /// those of its conditional links' arms.
    homed: Homed,
}

/// The element count a printer declares for a value of `value_type`: a
/// scalar, like an empty array, takes one element.
fn extent(value_type: &SolveValueType) -> u32 {
    value_type.scalar_count().max(1)
}

impl Walk<'_> {
    fn push(
        &mut self,
        kind: SolveFrameMemberKind,
        element: SolveElementToken,
        extent: Option<u32>,
    ) {
        self.members.push(SolveFrameMember {
            path: self.path.clone().into_boxed_slice(),
            kind,
            element,
            extent,
        });
    }

    fn program(&mut self, program: &TypedProgram) -> Result<(), String> {
        self.registers(program)?;
        for slot in program.slots() {
            let value_type = slot.value_type();
            if slot.storage() == SolveStorageClass::MethodLocal && extent(value_type) > 1 {
                self.push(
                    SolveFrameMemberKind::Slot {
                        slot: slot.id().index(),
                    },
                    SolveElementToken::of(value_type),
                    Some(extent(value_type)),
                );
            }
        }
        for (operation, spanned) in program.operations().iter().enumerate() {
            match spanned.operation() {
                SolveOperation::Conditional {
                    if_true,
                    else_ifs,
                    otherwise,
                    ..
                } => self.conditional(operation, if_true, else_ifs, otherwise)?,
                SolveOperation::Fold { .. } => {
                    self.fold(program, operation, spanned.operation())?
                }
                _ => {}
            }
        }
        Ok(())
    }

    fn conditional(
        &mut self,
        operation: usize,
        if_true: &SolveProgramRegion,
        else_ifs: &[SolveConditionalArm],
        otherwise: &SolveProgramRegion,
    ) -> Result<(), String> {
        // A scalar guard output, like a scalar register, is a
        // local of the program the chain is in; an array output
        // keeps a member.
        for (arm, branch) in else_ifs.iter().enumerate() {
            self.guard_outputs(operation, arm, branch.guard().outputs());
        }
        self.region(operation, SolveRegionField::IfTrue, if_true.body())?;
        for (arm, branch) in (0u32..).zip(else_ifs.iter()) {
            let guard = SolveRegionField::ElseIfGuard(arm);
            self.region(operation, guard, branch.guard().body())?;
            let body = SolveRegionField::ElseIfBody(arm);
            self.region(operation, body, branch.body().body())?;
        }
        self.region(operation, SolveRegionField::Otherwise, otherwise.body())?;
        Ok(())
    }

    fn guard_outputs(&mut self, operation: usize, arm: usize, values: &[SolveValueType]) {
        for (output, value_type) in values.iter().enumerate() {
            if extent(value_type) == 1 {
                continue;
            }
            self.push(
                SolveFrameMemberKind::ConditionalGuard {
                    operation,
                    arm,
                    output,
                },
                SolveElementToken::of(value_type),
                Some(extent(value_type)),
            );
        }
    }

    /// The array registers of `program` that keep storage under their own
    /// name: not pooled, not a constant nothing reads, not read in place,
    /// forwarded or updated in place.
    fn registers(&mut self, program: &TypedProgram) -> Result<(), String> {
        let layout = program.print_layout()?;
        let storage = &layout.storage_layout;
        let pool_of = self
            .pool_of
            .get(self.path.as_slice())
            .copied()
            .ok_or("frame members: a program of the owner has no pools")?;
        let unserved = |table: &[Option<usize>], register: usize| {
            table.get(register).is_none_or(Option::is_none)
        };
        for (register, value_type) in program.register_types().iter().enumerate() {
            let own = extent(value_type) > 1
                && unserved(pool_of, register)
                && storage.unread().get(register) != Some(&ReadState::Dead)
                && unserved(&layout.alias_of, register)
                && unserved(storage.forward_to(), register)
                && unserved(storage.same_as(), register)
                && !self.homed.registers().contains(&register);
            if own {
                self.push(
                    SolveFrameMemberKind::Register { register },
                    SolveElementToken::of(value_type),
                    Some(extent(value_type)),
                );
            }
        }
        Ok(())
    }

    fn region(
        &mut self,
        operation: usize,
        region: SolveRegionField,
        body: &TypedProgram,
    ) -> Result<(), String> {
        self.path.push(SolveRegionStep { operation, region });
        // Only a fold's own transition keeps its carries' homes, and the arms
        // of its conditional links theirs; any other nested program numbers
        // its own registers.
        let homed = match region {
            SolveRegionField::Transition => self.homed.clone(),
            SolveRegionField::IfTrue => self.homed.arm(operation, 0),
            SolveRegionField::Otherwise => self.homed.arm(operation, 1),
            _ => Homed::default(),
        };
        let outer = std::mem::replace(&mut self.homed, homed);
        let walked = self.program(body);
        self.homed = outer;
        self.path.pop();
        walked
    }

    /// The working storage of the fold at `operation` of `program`, then the
    /// members of its continuation and of its pass.
    fn fold(
        &mut self,
        program: &TypedProgram,
        operation: usize,
        fold: &SolveOperation,
    ) -> Result<(), String> {
        let SolveOperation::Fold {
            domain,
            destinations,
            transition,
            continuation,
            ..
        } = fold
        else {
            return Ok(());
        };
        let layout = program.print_layout()?;
        let in_place = layout
            .storage_layout
            .fold_in_place(operation)
            .unwrap_or(&[]);
        for (position, destination) in destinations.iter().enumerate() {
            // A carry written in place has no staged copy.
            if in_place.get(position) == Some(&true) {
                continue;
            }
            let value_type = program
                .register_types()
                .get(destination.index())
                .ok_or("frame members: a fold carries an unknown register")?;
            self.push(
                SolveFrameMemberKind::FoldStaged {
                    operation,
                    position,
                },
                SolveElementToken::of(value_type),
                Some(extent(value_type)),
            );
        }
        if continuation.is_some() {
            self.push(
                SolveFrameMemberKind::FoldDone { operation },
                SolveElementToken::Boolean,
                None,
            );
        }
        let local = layout
            .storage_layout
            .fold_binder_local(operation)
            .unwrap_or(&[]);
        for position in 0..domain.binders.len() {
            // A binder local to the fold's scope has no frame member.
            if local.get(position) == Some(&true) {
                continue;
            }
            self.push(
                SolveFrameMemberKind::FoldBinder {
                    operation,
                    position,
                },
                SolveElementToken::Int64,
                Some(1),
            );
        }
        if let Some(continuation) = continuation {
            self.push(
                SolveFrameMemberKind::FoldMore { operation },
                SolveElementToken::Boolean,
                Some(1),
            );
            self.region(
                operation,
                SolveRegionField::Continuation,
                continuation.body(),
            )?;
        }
        let homed = std::mem::replace(&mut self.homed, layout.storage_layout.fold_homed(operation));
        let walked = self.region(operation, SolveRegionField::Transition, transition.body());
        self.homed = homed;
        walked
    }
}
