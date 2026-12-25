//! Trial faults: which failed checks a value-form invocation records.
//!
//! A value form (the solver's trial evaluations) publishes the neutral value
//! of a read its presence check proved absent and continues; the scheduled
//! assertion owner raises the authored failure only at an accepted point. When
//! the integrator never reaches one because the absent read stalls it, the
//! host still reports the authored failure from the record a trial leaves.
//!
//! This module decides, in Solve IR, which checks write that record and what
//! they write. Backends only honour it:
//! - a check records exactly when it is a constructor-issued presence check
//!   of its owner (`CheckedAssertionFlow::assigned_read_predicates`). That set
//!   holds Error-level checks only, so a Warning-level check never turns a
//!   collapse into an assertion error, and an ordinary assertion never
//!   projects a missing value;
//! - a failed recording check writes its [`SolveTrialFaultCode`] into the
//!   invocation's trial-fault cell only while the cell is empty (the first
//!   fault wins);
//! - the host empties the cell at the points [`SolveTrialFaultClear`] names.
use super::*;

/// The nonzero code a failed recording check writes into the trial-fault
/// cell; zero means no fault. It names its owner and predicate output, so the
/// host recovers the check (and through the check its authored event action)
/// from the code alone.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct SolveTrialFaultCode(NonZeroU64);

impl SolveTrialFaultCode {
    /// The raw cell value a backend stores.
    #[must_use]
    pub const fn bits(self) -> u64 {
        self.0.get()
    }

    /// The code a cell holds, or `None` for an empty cell.
    #[must_use]
    pub const fn from_bits(bits: u64) -> Option<Self> {
        match NonZeroU64::new(bits) {
            Some(code) => Some(Self(code)),
            None => None,
        }
    }

    /// The part of every code `owner` records that names `owner`. A code is
    /// this part and its [`Self::check_part`], in separate bits, so a body
    /// several owners share holds the check parts and takes this one as an
    /// argument.
    #[must_use]
    pub fn owner_part(owner: SolvePureCallOwnerId) -> u64 {
        u64::from(owner.index()) << 32
    }

    /// The part of this code that names the check, equal for the same check
    /// of every owner sharing the body.
    #[must_use]
    pub const fn check_part(self) -> u64 {
        self.0.get() & u32::MAX as u64
    }

    fn encode(owner: SolvePureCallOwnerId, predicate_output: usize) -> Option<Self> {
        let predicate = u32::try_from(predicate_output).ok()?.checked_add(1)?;
        NonZeroU64::new(Self::owner_part(owner) | u64::from(predicate)).map(Self)
    }

    fn decode(self) -> (SolvePureCallOwnerId, usize) {
        (
            SolvePureCallOwnerId::from_index((self.0.get() >> 32) as u32),
            self.check_part() as usize - 1,
        )
    }
}

/// The points at which the host empties an instance's trial-fault cell: a
/// fault a later accepted state or an event supersedes is never reported.
/// Jacobian evaluations are bracketed as well, since their perturbed points
/// are never trial states.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum SolveTrialFaultClear {
    AcceptedStep,
    EventEntry,
    AroundJacobianEvaluation,
}

impl SolvePureCallTable {
    /// The code a value-form invocation of `owner` records when its check
    /// publishing `predicate_output` fails, or `None` when that check does not
    /// record (see the module rule).
    #[must_use]
    pub fn trial_fault_code(
        &self,
        owner: SolvePureCallOwnerId,
        predicate_output: usize,
    ) -> Option<SolveTrialFaultCode> {
        self.owner(owner)?
            .assertion_flow()?
            .assigned_read_predicates()
            .contains(&predicate_output)
            .then(|| SolveTrialFaultCode::encode(owner, predicate_output))
            .flatten()
    }

    /// The raw cell value each output of `owner` records when its check fails
    /// (`trial_fault_code`), indexed by output; `None` for an output whose
    /// check does not record. Every backend's value form prints exactly these.
    #[must_use]
    pub fn trial_fault_codes(&self, owner: &SolvePureCallOwner) -> Vec<Option<u64>> {
        (0..owner.outputs().len())
            .map(|output| {
                self.trial_fault_code(owner.id(), output)
                    .map(SolveTrialFaultCode::bits)
            })
            .collect()
    }

    /// [`Self::trial_fault_codes`] without the owner's part, for a body
    /// several owners share ([`SolveTrialFaultCode::owner_part`]).
    #[must_use]
    pub fn trial_fault_check_parts(&self, owner: &SolvePureCallOwner) -> Vec<Option<u64>> {
        (0..owner.outputs().len())
            .map(|output| {
                self.trial_fault_code(owner.id(), output)
                    .map(SolveTrialFaultCode::check_part)
            })
            .collect()
    }

    /// The owner and predicate output a recorded code names, when it is one
    /// this table issues.
    #[must_use]
    pub fn trial_fault_site(
        &self,
        code: SolveTrialFaultCode,
    ) -> Option<(SolvePureCallOwnerId, usize)> {
        let (owner, predicate_output) = code.decode();
        (self.trial_fault_code(owner, predicate_output) == Some(code))
            .then_some((owner, predicate_output))
    }
}

impl SolvePureCallTable {
    /// Every (owner, predicate output) that publishes the check `code` names:
    /// the check's own, and each caller predicate an assertion forwarding
    /// carries it to, transitively. An event action projects one of these, so
    /// a forwarded check still finds its authored message.
    #[must_use]
    pub fn trial_fault_publishers(
        &self,
        code: SolveTrialFaultCode,
    ) -> Vec<(SolvePureCallOwnerId, usize)> {
        let Some(site) = self.trial_fault_site(code) else {
            return Vec::new();
        };
        let mut publishers = vec![site];
        loop {
            let found = self.forwarded_publishers(&publishers);
            if found.is_empty() {
                return publishers;
            }
            publishers.extend(found);
        }
    }

    /// One round of [`Self::trial_fault_publishers`]: the caller predicates
    /// any owner's body forwards one of `publishers` to, not already known.
    fn forwarded_publishers(
        &self,
        publishers: &[(SolvePureCallOwnerId, usize)],
    ) -> Vec<(SolvePureCallOwnerId, usize)> {
        let mut found = Vec::new();
        for caller in self.owners() {
            super::recursion::visit_programs(caller.body(), &mut |program| {
                forwarded_parents(caller.id(), program, publishers, &mut found);
            });
        }
        found
    }
}

/// The caller predicates `program` (a body or region of `caller`) forwards
/// one of `publishers` to, not already known.
fn forwarded_parents(
    caller: SolvePureCallOwnerId,
    program: &TypedProgram,
    publishers: &[(SolvePureCallOwnerId, usize)],
    found: &mut Vec<(SolvePureCallOwnerId, usize)>,
) {
    for operation in program.operations() {
        let SolveOperation::Call {
            owner,
            assertion_forwarding,
            ..
        } = operation.operation()
        else {
            continue;
        };
        for forwarding in assertion_forwarding.iter() {
            let parent = (caller, forwarding.parent_predicate());
            if publishers.contains(&(*owner, forwarding.child_predicate()))
                && !publishers.contains(&parent)
                && !found.contains(&parent)
            {
                found.push(parent);
            }
        }
    }
}

impl crate::SolveProblem {
    /// The event action whose authored message a recorded `code` reports: an
    /// assertion action projecting that check or a predicate it is forwarded to. Several call
    /// sites of one function share the check, so the first such action is
    /// taken: its message is the same for every site (the function's own
    /// authored text), but its span may name another call site than the one
    /// whose trial failed. `None` when no action projects it; the host then keeps the
    /// solver's own error.
    #[must_use]
    pub fn trial_fault_action(
        &self,
        table: &SolvePureCallTable,
        code: SolveTrialFaultCode,
    ) -> Option<&crate::SolveEventAction> {
        let publishers = table.trial_fault_publishers(code);
        self.events.actions.iter().find(|action| {
            action
                .assertion_projection
                .as_ref()
                .is_some_and(|projection| {
                    publishers.contains(&(projection.site().owner(), projection.predicate_output()))
                })
        })
    }
}

impl crate::SolveEventMessage {
    /// The message when it is text only, as every constructor-issued presence
    /// check's ("`r.b` is used without a value") is.
    #[must_use]
    pub fn static_text(&self) -> Option<String> {
        self.parts
            .iter()
            .map(|part| match part {
                crate::SolveEventMessagePart::Text(text) => Some(text.as_str()),
                crate::SolveEventMessagePart::Conversion { .. } => None,
            })
            .collect()
    }
}
