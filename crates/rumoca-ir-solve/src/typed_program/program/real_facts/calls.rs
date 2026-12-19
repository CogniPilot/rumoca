//! Facts through pure calls: a call's results are its owner's body walked
//! with the facts of its arguments. One walk serves every call of the same
//! owner with the same argument facts. A recursive call is walked while its
//! argument facts differ from those of every walk it is nested in, at most
//! [`CALL_DEPTH`] deep; otherwise its results are unknown.
//!
//! Each new walk spends its owner's operation count from the work budget
//! before it starts, so the walks one analysis makes are bounded whatever
//! their argument facts: a recursion whose Integer argument differs at every
//! node runs out of budget instead of walking its whole call tree. A walk
//! made already is reused for free.

use std::collections::HashMap;
use std::rc::Rc;

use super::{Seed, Walk, Work};
use crate::typed_program::{SolvePureCallOwner, SolvePureCallOwnerId};

/// Walks one walk may nest.
const CALL_DEPTH: usize = 32;

/// An owner's index and the bits of its argument facts.
type CallKey = (u32, Box<[u64]>);

/// The owners a call may be walked into, the walks made already, and the
/// walks in progress.
pub(super) struct Calls<'t> {
    owners: &'t [SolvePureCallOwner],
    walked: HashMap<CallKey, Rc<[Seed]>>,
    active: Vec<CallKey>,
}

impl<'t> Calls<'t> {
    pub(super) fn new(owners: &'t [SolvePureCallOwner]) -> Self {
        Self {
            owners,
            walked: HashMap::new(),
            active: Vec::new(),
        }
    }
}

impl Work<'_> {
    /// The facts of `owner`'s outputs, in Output slot order, when its Input
    /// slots hold `arguments`; `None` when it cannot be walked: no such
    /// owner, too deep, already in progress with the same facts, or past the
    /// work budget.
    pub(super) fn call(
        &mut self,
        owner: SolvePureCallOwnerId,
        arguments: &[Seed],
    ) -> Option<Rc<[Seed]>> {
        let key: CallKey = (
            owner.index(),
            arguments.iter().flat_map(Seed::key).collect(),
        );
        if let Some(walked) = self.calls.walked.get(&key) {
            return Some(Rc::clone(walked));
        }
        let owners = self.calls.owners;
        let body = owners
            .get(owner.index() as usize)
            .filter(|candidate| candidate.id() == owner)?
            .body();
        if self.calls.active.len() >= CALL_DEPTH
            || self.calls.active.contains(&key)
            || !self.spend(body.operations().len() as u64)
        {
            return None;
        }
        self.calls.active.push(key.clone());
        let outputs: Rc<[Seed]> = Walk::run(body, arguments, self).outputs.into();
        self.calls.active.pop();
        self.calls.walked.insert(key, Rc::clone(&outputs));
        Some(outputs)
    }
}

impl Seed {
    /// The bits that tell this seed's facts apart.
    fn key(&self) -> Vec<u64> {
        let mut key = Vec::new();
        match &self.real {
            Some(facts) => {
                key.push(facts.len() as u64 + 1);
                for fact in facts.iter() {
                    key.extend([
                        fact.low().to_bits(),
                        fact.high().to_bits(),
                        u64::from(fact.may_be_nan()),
                    ]);
                }
            }
            None => key.push(0),
        }
        match self.integer {
            Some(interval) => key.extend([1, interval.low() as u64, interval.high() as u64]),
            None => key.push(0),
        }
        key.push(self.point.map_or(0, |point| point as u64));
        key.push(u64::from(self.point.is_some()));
        key.push(match self.boolean {
            None => 0,
            Some(false) => 1,
            Some(true) => 2,
        });
        key
    }
}
