//! A call's output dependencies: each callee summary relation composed with
//! the relations of the argument it reads.
//!
//! Wide calls repeat the same work many times over. Outputs read the same
//! argument through the same access, arguments share relations, and the
//! unions they feed mostly receive relations they already hold. Relations are
//! therefore interned once per call and handled by index: each distinct
//! composition is built once, and each output's union is formed over indices
//! before its relations are inserted, first occurrences only, in the original
//! order. Inserting a relation again adds nothing, so the result is the one
//! composing and inserting every pair in turn would give.

use std::cell::Cell;
use std::hash::{Hash, Hasher};
use std::num::NonZeroUsize;

use indexmap::{Equivalent, IndexMap, IndexSet};
use rumoca_core::Span;
use rustc_hash::{FxBuildHasher, FxHashMap, FxHashSet};

use super::{CoordinateRelation, Dependencies, SolveCallDependency, SolveProgramConstructionError};
use crate::SolveValueType;

/// A relation by index: input run start, run length and interned coordinates
/// (`None` for a whole-input dependency).
type Relation = (usize, NonZeroUsize, Option<u32>);

#[derive(Default)]
pub(super) struct Interned {
    coordinates: IndexSet<CoordinateRelation, FxBuildHasher>,
}

impl Interned {
    fn id(&mut self, coordinates: &CoordinateRelation) -> Option<u32> {
        if let Some(id) = self.coordinates.get_index_of(coordinates) {
            return u32::try_from(id).ok();
        }
        let id = u32::try_from(self.coordinates.len()).ok()?;
        self.coordinates.insert(coordinates.clone());
        Some(id)
    }

    fn relation(&mut self, dependency: &SolveCallDependency) -> Option<Relation> {
        let coordinates = match &dependency.coordinates {
            Some(coordinates) => Some(self.id(coordinates)?),
            None => None,
        };
        Some((dependency.input, dependency.count, coordinates))
    }

    fn dependency(&self, (input, count, coordinates): Relation) -> SolveCallDependency {
        SolveCallDependency {
            input,
            count,
            coordinates: coordinates.map(|id| self.coordinates[id as usize].clone()),
        }
    }
}

type OutputKey = (Vec<SolveCallDependency>, SolveValueType);
type Relations = IndexSet<Relation, FxBuildHasher>;

struct OutputRead<'a> {
    summary: &'a [SolveCallDependency],
    output: &'a SolveValueType,
}

impl Hash for OutputRead<'_> {
    fn hash<H: Hasher>(&self, state: &mut H) {
        (self.summary, self.output).hash(state);
    }
}

impl Equivalent<OutputKey> for OutputRead<'_> {
    fn equivalent(&self, (summary, output): &OutputKey) -> bool {
        self.summary == summary.as_slice() && self.output == output
    }
}

/// One call's substitution state. Entries keyed by a register are dropped
/// when the call assigns that register.
///
/// A substitution inside a derivation charges what it does to that
/// derivation's work budget: one unit per argument relation it walks and one
/// per composition it builds, the work that grows with element-exact
/// dependency sets. The followed passes of a loop stop once the budget cannot
/// pay for another, so the cost of following is bounded by the cost it
/// causes, not only by the operations it walks.
pub(super) struct Substitution<'m> {
    /// The derivation's work budget, `None` outside a derivation.
    meter: Option<&'m Cell<usize>>,
    interned: Interned,
    /// Each argument register's relations.
    arguments: FxHashMap<usize, Vec<Relation>>,
    /// Each (access, source) composition built so far.
    composed: FxHashMap<(u32, u32), ComposedRelation>,
    pass: usize,
    /// Composed relations per (argument register, access).
    reads: FxHashMap<(usize, Option<u32>), ReadRelations>,
    /// Finished outputs per (summary, output type), while no argument has
    /// been reassigned.
    finished: IndexMap<OutputKey, Vec<SolveCallDependency>, FxBuildHasher>,
}

/// What composing an access with a source relation gave.
#[derive(Clone, Copy)]
enum Composition {
    /// A dependency on the whole input.
    Whole,
    /// These interned coordinates.
    Exact(u32),
    /// No coordinates: the access never reaches the source's elements, so
    /// the read adds no dependency. Kept so it is not composed again, never
    /// interned and never read.
    Empty,
}

struct ComposedRelation {
    result: Composition,
    last_pass: usize,
}

/// One read's composed relations: its whole-input runs merged, and its
/// distinct exact relations in order.
struct ReadRelations {
    whole: Vec<(usize, usize)>,
    exact: Vec<Relation>,
}

impl ReadRelations {
    fn new(relations: Relations) -> Self {
        let mut whole: Vec<(usize, usize)> = Vec::new();
        let mut exact = Vec::new();
        for relation in relations {
            let (input, count, coordinates) = relation;
            if coordinates.is_some() {
                exact.push(relation);
            } else {
                whole.push((input, input + count.get()));
            }
        }
        whole.sort_unstable();
        let mut merged: Vec<(usize, usize)> = Vec::with_capacity(whole.len());
        for (start, end) in whole {
            match merged.last_mut() {
                Some(last) if last.1 >= start => last.1 = last.1.max(end),
                _ => merged.push((start, end)),
            }
        }
        Self {
            whole: merged,
            exact,
        }
    }
}

/// What one output reads: the argument register and the callee's access to
/// it, `None` when the callee reads the whole input.
pub(super) struct Read<'a> {
    pub register: usize,
    pub access: Option<&'a CoordinateRelation>,
}

impl<'m> Substitution<'m> {
    /// A substitution charging its work to `meter`, a derivation's budget.
    pub(super) fn metered(meter: &'m Cell<usize>) -> Self {
        Self::with_meter(Some(meter))
    }

    /// A substitution outside any derivation's budget, for unit tests.
    #[cfg(test)]
    pub(super) fn unmetered() -> Self {
        Self::with_meter(None)
    }

    fn with_meter(meter: Option<&'m Cell<usize>>) -> Self {
        Self {
            meter,
            interned: Interned::default(),
            arguments: FxHashMap::default(),
            composed: FxHashMap::default(),
            pass: 0,
            reads: FxHashMap::default(),
            finished: IndexMap::default(),
        }
    }

    /// Spend `units` of the derivation's budget; it never goes below zero.
    fn charge(&self, units: usize) {
        if let Some(meter) = self.meter {
            meter.set(meter.get().saturating_sub(units));
        }
    }

    pub(super) fn finished(
        &self,
        summary: &[SolveCallDependency],
        output: &SolveValueType,
    ) -> Option<&Vec<SolveCallDependency>> {
        self.finished.get(&OutputRead { summary, output })
    }

    pub(super) fn finish(
        &mut self,
        summary: &[SolveCallDependency],
        output: &SolveValueType,
        result: &[SolveCallDependency],
    ) {
        self.finished
            .insert((summary.to_vec(), output.clone()), result.to_vec());
    }

    /// The register now holds a new value: forget what was read from it.
    pub(super) fn assigned(&mut self, register: usize) {
        if self.arguments.remove(&register).is_some() {
            self.reads.retain(|(read, _), _| *read != register);
            self.finished.clear();
        }
    }

    /// A followed pass can have different argument values and output summaries.
    /// Coordinate composition depends only on its two interned relations.
    pub(super) fn advance_pass(&mut self) {
        self.pass += 1;
        self.arguments.clear();
        self.reads.clear();
        self.finished.clear();
    }

    /// The union of `reads`, each composed with the argument relations, in
    /// read order, as inserting every composed relation in turn would give.
    pub(super) fn output<'a>(
        &mut self,
        reads: impl IntoIterator<Item = Read<'a>>,
        registers: &[Vec<SolveCallDependency>],
        provenance: Span,
    ) -> Result<Vec<SolveCallDependency>, SolveProgramConstructionError> {
        let overflow = || SolveProgramConstructionError::InvalidCallInterface { provenance };
        let mut seen = FxHashSet::default();
        let mut keys = Vec::new();
        for read in reads {
            let access = match read.access {
                Some(access) => Some(self.interned.id(access).ok_or_else(&overflow)?),
                None => None,
            };
            let key = (read.register, access);
            if !seen.insert(key) {
                continue;
            }
            if !self.reads.contains_key(&key) {
                let composed = self.compose_read(read.register, access, registers, provenance)?;
                self.reads.insert(key, ReadRelations::new(composed));
            }
            keys.push(key);
        }
        // Whole-input runs first: which leaves end whole, and the order of the
        // exact relations kept on the others, do not depend on when a run is
        // inserted, and a relation on a covered leaf need not be built at all.
        let mut dependencies = Dependencies::default();
        for key in &keys {
            for &(start, end) in &self.reads[key].whole {
                dependencies.insert(SolveCallDependency::whole_run(start, end));
            }
        }
        let mut exact = FxHashSet::default();
        let relations = keys
            .iter()
            .flat_map(|key| self.reads[key].exact.iter().copied())
            .filter(|&relation| exact.insert(relation));
        for relation in relations {
            let (input, count, _) = relation;
            if !dependencies.covers(input..input + count.get()) {
                dependencies.insert(self.interned.dependency(relation));
            }
        }
        Ok(dependencies.finish())
    }

    /// Build, intern and keep one composition not built before.
    fn compose_new(
        &mut self,
        access: u32,
        source: u32,
        provenance: Span,
    ) -> Result<Composition, SolveProgramConstructionError> {
        self.charge(1);
        let source_coordinates = &self.interned.coordinates[source as usize];
        let access_coordinates = &self.interned.coordinates[access as usize];
        let overflow = || SolveProgramConstructionError::InvalidCallInterface { provenance };
        let composition = if source_coordinates.composition_exceeds_budget(access_coordinates) {
            Composition::Whole
        } else if source_coordinates.retained_by_identity_access(access_coordinates) {
            Composition::Exact(source)
        } else if source_coordinates.retains_access_as_identity(access_coordinates) {
            Composition::Exact(access)
        } else {
            let relation = source_coordinates
                .compose(access_coordinates)
                .ok_or_else(overflow)?;
            if relation.is_empty() {
                Composition::Empty
            } else {
                Composition::Exact(self.interned.id(&relation.into()).ok_or_else(overflow)?)
            }
        };
        self.composed.insert(
            (access, source),
            ComposedRelation {
                result: composition,
                last_pass: self.pass,
            },
        );
        Ok(composition)
    }

    fn composition(
        &mut self,
        access: u32,
        source: u32,
        provenance: Span,
    ) -> Result<Composition, SolveProgramConstructionError> {
        let Some(cached) = self.composed.get_mut(&(access, source)) else {
            return self.compose_new(access, source, provenance);
        };
        let result = cached.result;
        if cached.last_pass != self.pass {
            // Each pass still pays for the first use of a composition. Reusing
            // the geometry must not extend the original proof's work budget.
            cached.last_pass = self.pass;
            self.charge(1);
        }
        Ok(result)
    }

    fn compose_read(
        &mut self,
        register: usize,
        access: Option<u32>,
        registers: &[Vec<SolveCallDependency>],
        provenance: Span,
    ) -> Result<Relations, SolveProgramConstructionError> {
        let overflow = || SolveProgramConstructionError::InvalidCallInterface { provenance };
        if !self.arguments.contains_key(&register) {
            let relations = registers[register]
                .iter()
                .map(|dependency| self.interned.relation(dependency))
                .collect::<Option<Vec<_>>>()
                .ok_or_else(overflow)?;
            self.arguments.insert(register, relations);
        }
        self.charge(self.arguments[&register].len());
        let mut composed = Relations::default();
        for index in 0..self.arguments[&register].len() {
            let (input, count, source) = self.arguments[&register][index];
            let composition = match (access, source) {
                // The callee reads the whole input, or the argument already
                // depends on all of it.
                (None, _) | (_, None) => Composition::Whole,
                (Some(access), Some(source)) => self.composition(access, source, provenance)?,
            };
            match composition {
                Composition::Whole => {
                    composed.insert((input, count, None));
                }
                Composition::Exact(coordinates) => {
                    composed.insert((input, count, Some(coordinates)));
                }
                Composition::Empty => {}
            }
        }
        Ok(composed)
    }
}

#[cfg(test)]
mod tests;
