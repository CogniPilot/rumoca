//! MLS 3.7 §7.1 in-place order of a class's components: each component stands
//! at its own declaration or at the extends clause that brings it.

use rumoca_ir_ast as ast;
use rumoca_ir_ast::AstIndexMap as IndexMap;

/// MLS 3.7 §7.1: where a component stands among a class's elements. An own
/// component stands at its declaration; the `nth` component an extends clause
/// brings stands at the clause, in its base's order. Places are ordered by
/// `(at, nth)`.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(super) struct Place {
    pub(super) at: u32,
    pub(super) nth: usize,
    /// MLS 3.7 §7.3: a `redeclare` element replaces the declaration it names
    /// where the redeclare is written, so the redeclared component stands
    /// there whatever place the name has elsewhere.
    pub(super) fixed: bool,
}

impl Place {
    pub(super) fn own(component: &ast::Component) -> Self {
        Self {
            at: component.name_token.location.start,
            nth: 0,
            fixed: component.is_redeclare,
        }
    }

    fn key(self) -> (u32, usize) {
        (self.at, self.nth)
    }
}

/// The places of the components in the segment one class contributes to the
/// merged components. Each component is inserted at its place. A name met again
/// keeps the earlier of its places, unless one of them is a `redeclare`
/// element's, which it takes.
pub(super) struct InPlace {
    /// Index in the merged components where the segment starts.
    first: usize,
    /// The place of each component in the segment, ascending.
    places: Vec<Place>,
}

impl InPlace {
    pub(super) fn new(first: usize, places: Vec<Place>) -> Self {
        debug_assert!(places.is_sorted_by_key(|place| place.key()));
        Self { first, places }
    }

    /// Whether `name` stands in this segment: contributed by the class whose
    /// segment it is, not by an earlier extends clause.
    pub(super) fn in_segment(
        &self,
        components: &IndexMap<String, ast::Component>,
        name: &str,
    ) -> bool {
        components
            .get_index_of(name)
            .is_some_and(|index| index >= self.first)
    }

    /// Insert a component not yet merged at `place`.
    pub(super) fn insert(
        &mut self,
        components: &mut IndexMap<String, ast::Component>,
        name: String,
        component: ast::Component,
        place: Place,
    ) {
        let at = self
            .places
            .partition_point(|other| other.key() <= place.key());
        components.shift_insert(self.first + at, name, component);
        self.places.insert(at, place);
    }

    /// `name`, already merged, is met again at `place`: it keeps the earlier
    /// of its places, unless one of them is fixed by a `redeclare` element. A
    /// fixed place wins; a place met later never moves a fixed one.
    pub(super) fn meet_again(
        &mut self,
        components: &mut IndexMap<String, ast::Component>,
        name: &str,
        place: Place,
    ) {
        let Some(index) = components.get_index_of(name) else {
            return;
        };
        // A component from an earlier clause already stands earlier.
        let Some(current) = index.checked_sub(self.first) else {
            return;
        };
        let standing = self.places[current];
        if !place.fixed && (standing.fixed || standing.key() <= place.key()) {
            return;
        }
        self.places.remove(current);
        let at = self
            .places
            .partition_point(|other| other.key() <= place.key());
        components.move_index(index, self.first + at);
        self.places.insert(at, place);
    }
}
