//! Compact affine relations between output coordinates and input coordinates.

use std::{
    hash::{Hash, Hasher},
    ops::Deref,
    sync::Arc,
};

use rumoca_core::AffineForm;
use rustc_hash::FxHasher;
use serde::{Deserialize, Deserializer, Serialize, Serializer};

mod guards;
mod projection;
use guards::Guard;

#[derive(Clone, Debug, PartialEq, Eq, Hash, Serialize, Deserialize)]
pub(super) struct Coordinates {
    output_rank: usize,
    free_dimensions: Box<[u32]>,
    subscripts: Box<[AffineForm]>,
    guards: Box<[Guard]>,
}

/// An immutable relation shared by issued summaries and construction sets.
/// The cached hash only selects candidates. Their coordinates still decide
/// equality, including when two distinct relations have the same hash.
#[derive(Clone, Debug)]
pub(super) struct CoordinateRelation(Arc<SharedCoordinates>);

#[derive(Debug)]
struct SharedCoordinates {
    coordinates: Coordinates,
    fingerprint: u64,
}

impl From<Coordinates> for CoordinateRelation {
    fn from(coordinates: Coordinates) -> Self {
        let mut hasher = FxHasher::default();
        coordinates.hash(&mut hasher);
        Self(Arc::new(SharedCoordinates {
            coordinates,
            fingerprint: hasher.finish(),
        }))
    }
}

impl Deref for CoordinateRelation {
    type Target = Coordinates;

    fn deref(&self) -> &Self::Target {
        &self.0.coordinates
    }
}

impl Hash for CoordinateRelation {
    fn hash<H: Hasher>(&self, state: &mut H) {
        state.write_u64(self.0.fingerprint);
    }
}

impl PartialEq for CoordinateRelation {
    fn eq(&self, other: &Self) -> bool {
        Arc::ptr_eq(&self.0, &other.0)
            || (self.0.fingerprint == other.0.fingerprint && **self == **other)
    }
}

impl Eq for CoordinateRelation {}

impl Serialize for CoordinateRelation {
    fn serialize<S: Serializer>(&self, serializer: S) -> Result<S::Ok, S::Error> {
        self.deref().serialize(serializer)
    }
}

impl<'de> Deserialize<'de> for CoordinateRelation {
    fn deserialize<D: Deserializer<'de>>(deserializer: D) -> Result<Self, D::Error> {
        Coordinates::deserialize(deserializer).map(Self::from)
    }
}

/// Free axes plus guards a may-depend relation may carry. Composing an
/// access appends both, so a chain of static element updates or nested
/// region captures grows every relation it passes through; past this bound
/// the dependency is stated over the whole input instead, which only adds
/// dependencies. Exact value projections decline instead of widening.
pub(super) const RELATION_TERM_BUDGET: usize = 32;

/// Affine coefficients one composed relation may hold: every subscript and
/// guard is a form over the output axes plus the free axes, so this bounds
/// a relation's size relative to the ranks involved as well as its terms.
pub(super) const RELATION_COEFFICIENT_BUDGET: usize = 4096;

impl Coordinates {
    /// The terms composition accumulates: free axes and guards.
    pub(super) fn terms(&self) -> usize {
        self.free_dimensions.len() + self.guards.len()
    }

    /// Whether `self.compose(access)` could exceed either budget, decided
    /// from both operands before anything is allocated. Composition keeps
    /// `self`'s subscripts, collects both guard lists, and forms them over
    /// `access`'s output axes plus both operands' free axes.
    pub(super) fn composition_exceeds_budget(&self, access: &Self) -> bool {
        let terms = self.terms() + access.terms();
        let forms = self.subscripts.len() + self.guards.len() + access.guards.len();
        let width = access.output_rank + access.free_dimensions.len() + self.free_dimensions.len();
        terms > RELATION_TERM_BUDGET || forms.saturating_mul(width) > RELATION_COEFFICIENT_BUDGET
    }

    pub(super) fn is_identity(&self, dimensions: &[u32]) -> bool {
        self.is_identity_rank(dimensions.len())
    }

    fn is_identity_rank(&self, rank: usize) -> bool {
        self.output_rank == rank
            && self.free_dimensions.is_empty()
            && self.guards.is_empty()
            && self.subscripts.len() == rank
            && self.has_unit_subscripts(0, rank)
    }

    /// Exact equality with the unguarded access over every input coordinate.
    /// Compare the stored forms so callers need not build a second relation.
    pub(super) fn is_whole_access(&self, output_rank: usize, input: &[u32]) -> bool {
        self.guards.is_empty() && self.has_whole_axes(output_rank, input)
    }

    fn has_whole_axes(&self, output_rank: usize, input: &[u32]) -> bool {
        self.output_rank == output_rank
            && self.free_dimensions.as_ref() == input
            && self.subscripts.len() == input.len()
            && self.has_unit_subscripts(output_rank, output_rank + input.len())
    }

    fn has_unit_subscripts(&self, first: usize, width: usize) -> bool {
        self.subscripts.iter().enumerate().all(|(axis, subscript)| {
            subscript.constant == 0
                && subscript.coeffs.len() == width
                && subscript
                    .coeffs
                    .iter()
                    .enumerate()
                    .all(|(column, &coefficient)| coefficient == i64::from(column == first + axis))
        })
    }

    /// Proves every existing scalar mapping check over its complete box.
    pub(super) fn complete_domain(
        &self,
        output_dimensions: &[u32],
        input_dimensions: &[u32],
    ) -> Option<()> {
        if output_dimensions.len() != self.output_rank
            || input_dimensions.len() != self.subscripts.len()
        {
            return None;
        }
        let free_count = self
            .free_dimensions
            .iter()
            .try_fold(1usize, |count, &extent| count.checked_mul(extent as usize))?;
        if free_count == 0 {
            return Some(());
        }
        let dimensions: Vec<_> = output_dimensions
            .iter()
            .chain(&self.free_dimensions)
            .copied()
            .collect();
        self.check_guard_domain(&dimensions)?;
        for (form, &extent) in self.subscripts.iter().zip(input_dimensions) {
            if form.coeffs.len() != dimensions.len() {
                return None;
            }
            let (minimum, maximum) = checked_prefix_bounds(form, &dimensions)?;
            if minimum < 0 || maximum >= i64::from(extent) {
                return None;
            }
        }
        // flatten_subscripts uses checked row-major arithmetic in this order.
        input_dimensions
            .iter()
            .try_fold(1usize, |count, &extent| count.checked_mul(extent as usize))?;
        Some(())
    }

    pub(super) fn identity(rank: usize) -> Self {
        Self::access(
            rank,
            &[],
            (0..rank)
                .map(|axis| AffineForm::unit_binder(axis, rank))
                .collect(),
        )
    }

    pub(super) fn access(
        output_rank: usize,
        free_dimensions: &[u32],
        subscripts: Vec<AffineForm>,
    ) -> Self {
        Self {
            output_rank,
            free_dimensions: free_dimensions.into(),
            subscripts: subscripts.into(),
            guards: Box::default(),
        }
    }

    /// Substitute an operand access into a dependency on that operand.
    pub(super) fn compose(&self, access: &Self) -> Option<Self> {
        if self.output_rank != access.subscripts.len()
            || !self.valid_arity()
            || !access.valid_arity()
        {
            return None;
        }
        if self.retained_by_identity_access(access) {
            return Some(self.clone());
        }
        if self.retains_access_as_identity(access) {
            return Some(access.clone());
        }
        let free_dimensions: Box<[_]> = access
            .free_dimensions
            .iter()
            .chain(&self.free_dimensions)
            .copied()
            .collect();
        let count = access.output_rank.checked_add(free_dimensions.len())?;
        let substitute = |source: &AffineForm| {
            let mut result = AffineForm::constant(source.constant, count);
            for (&coefficient, substitution) in source
                .coeffs
                .iter()
                .take(self.output_rank)
                .zip(&access.subscripts)
            {
                add_scaled(&mut result, substitution, coefficient)?;
            }
            let free_start = access.output_rank + access.free_dimensions.len();
            for (index, coefficient) in source.coeffs.iter().skip(self.output_rank).enumerate() {
                *result.coeffs.get_mut(free_start + index)? = *coefficient;
            }
            Some(result)
        };
        let subscripts = self
            .subscripts
            .iter()
            .map(&substitute)
            .collect::<Option<Vec<_>>>()?;
        let mut guards = Vec::with_capacity(access.guards.len() + self.guards.len());
        for guard in &access.guards {
            let mut guard = guard.clone();
            guard.form.coeffs.resize(count, 0);
            guards.push(guard);
        }
        for guard in &self.guards {
            guards.push(Guard {
                form: substitute(&guard.form)?,
                lower: guard.lower,
                upper: guard.upper,
            });
        }
        let result = Self {
            output_rank: access.output_rank,
            free_dimensions,
            subscripts: subscripts.into(),
            guards: Self::canonical_guards(guards, Some(count)),
        };
        Some(result.without_unused_axes())
    }

    /// An unguarded source with no existential axes survives an identity access.
    pub(super) fn retained_by_identity_access(&self, access: &Self) -> bool {
        self.free_dimensions.is_empty()
            && self.guards.is_empty()
            && access.is_identity_rank(self.output_rank)
            && self.valid_arity()
    }

    /// An unguarded access with no existential axes survives an identity source.
    pub(super) fn retains_access_as_identity(&self, access: &Self) -> bool {
        access.free_dimensions.is_empty()
            && access.guards.is_empty()
            && self.is_identity_rank(access.subscripts.len())
            && access.valid_arity()
    }

    fn valid_arity(&self) -> bool {
        let Some(count) = self.output_rank.checked_add(self.free_dimensions.len()) else {
            return false;
        };
        self.subscripts
            .iter()
            .all(|form| form.coeffs.len() == count)
            && self
                .guards
                .iter()
                .all(|guard| guard.form.coeffs.len() == count)
    }

    /// Drop free axes that no subscript reads. An axis named only by its own
    /// one-axis guards is existential: it decides whether the relation holds,
    /// not which input coordinate it reaches, so it is projected out exactly
    /// (or the relation is empty). Composed call paths otherwise each keep a
    /// private copy of such axes and equal relations never deduplicate.
    fn without_unused_axes(mut self) -> Self {
        if self.free_dimensions.is_empty() {
            return self;
        }
        // A guard that is a checked flat index over its own existential axes
        // is decided by its image first; the axes it leaves unguarded then
        // project out below like any other unused axis.
        while self.free_dimensions.len() >= 2
            && let Some((index, feasible)) = self.isolated_flat_index_guard()
        {
            if !feasible {
                return self.empty();
            }
            let mut guards = self.guards.into_vec();
            guards.remove(index);
            self.guards = guards.into();
        }
        for axis in (0..self.free_dimensions.len()).rev() {
            let coefficient = self.output_rank + axis;
            if self
                .subscripts
                .iter()
                .any(|subscript| subscript.coeffs[coefficient] != 0)
            {
                continue;
            }
            let mentions = |guard: &Guard| guard.form.coeffs[coefficient] != 0;
            if !self.guards.iter().any(mentions) {
                self = self.without_free_axis(axis);
                continue;
            }
            let Some(feasible) = self.existential_axis_feasible(axis) else {
                continue;
            };
            if !feasible {
                return self.empty();
            }
            let mut guards = self.guards.into_vec();
            guards.retain(|guard| !mentions(guard));
            self.guards = guards.into();
            self = self.without_free_axis(axis);
        }
        self
    }

    /// A guard over two or more free axes that no subscript, no output axis
    /// and no other guard reads, whose coefficients are exactly the
    /// row-major (mixed-radix) strides of those axes' extents: `c + Σ s_i f_i`
    /// then takes every integer in `[c, c + Π n_i - 1]` exactly once over the
    /// axes' box, so the existential over them holds iff that interval meets
    /// the guard's bounds. Returns the guard's index and that answer; `None`
    /// when no guard has this form or its arithmetic does not check, which
    /// leaves the per-axis projection to decide.
    fn isolated_flat_index_guard(&self) -> Option<(usize, bool)> {
        self.guards.iter().enumerate().find_map(|(index, guard)| {
            let axes = self.isolated_free_axes(index)?;
            let size = self.mixed_radix_size(&guard.form, &axes)?;
            // An empty box (size 0) gives the empty image [c, c - 1], so it
            // has no witness either.
            let last = guard.form.constant.checked_add(size - 1)?;
            Some((
                index,
                guard.form.constant.max(guard.lower) <= last.min(guard.upper),
            ))
        })
    }

    /// The free axes guard `index` reads, when there are at least two and
    /// it reads no output axis, and no subscript or other guard reads them.
    fn isolated_free_axes(&self, index: usize) -> Option<Vec<usize>> {
        let rank = self.output_rank;
        let reads_axis = |form: &AffineForm, axis: usize| form.coeffs[rank + axis] != 0;
        let form = &self.guards[index].form;
        if form.coeffs[..rank].iter().any(|&c| c != 0) {
            return None;
        }
        let axes: Vec<usize> = (0..self.free_dimensions.len())
            .filter(|&axis| reads_axis(form, axis))
            .collect();
        let shared = |axis: usize| {
            self.subscripts
                .iter()
                .any(|subscript| reads_axis(subscript, axis))
                || self
                    .guards
                    .iter()
                    .enumerate()
                    .any(|(other, guard)| other != index && reads_axis(&guard.form, axis))
        };
        (axes.len() >= 2 && !axes.iter().any(|&axis| shared(axis))).then_some(axes)
    }

    /// The number of points in `axes`' box, when `form`'s coefficients on
    /// them are exactly their row-major strides (the last 1, each earlier one
    /// the next one times that axis's extent), all checked in 64 bits.
    fn mixed_radix_size(&self, form: &AffineForm, axes: &[usize]) -> Option<i64> {
        axes.iter().rev().try_fold(1i64, |stride, &axis| {
            (form.coeffs[self.output_rank + axis] == stride)
                .then(|| stride.checked_mul(i64::from(self.free_dimensions[axis])))?
        })
    }

    /// `None` when a guard on `axis` also reads another axis, so projection
    /// would not be exact; otherwise whether some value in the axis box
    /// satisfies every one-axis guard on it.
    fn existential_axis_feasible(&self, axis: usize) -> Option<bool> {
        let coefficient = self.output_rank + axis;
        let mut low = 0i128;
        let mut high = i128::from(*self.free_dimensions.get(axis)?) - 1;
        for guard in &self.guards {
            let c = i128::from(guard.form.coeffs[coefficient]);
            if c == 0 {
                continue;
            }
            if guard
                .form
                .coeffs
                .iter()
                .enumerate()
                .any(|(index, &other)| index != coefficient && other != 0)
            {
                return None;
            }
            let k = i128::from(guard.form.constant);
            let (lower, upper) = (i128::from(guard.lower), i128::from(guard.upper));
            // c * x + k in [lower, upper], solved for integer x.
            let (from, to, divisor) = if c > 0 {
                (lower - k, upper - k, c)
            } else {
                (k - upper, k - lower, -c)
            };
            low = low.max(-(-from).div_euclid(divisor));
            high = high.min(to.div_euclid(divisor));
        }
        Some(low <= high)
    }

    fn empty(self) -> Self {
        let rank = self.output_rank;
        Self {
            output_rank: rank,
            free_dimensions: Box::default(),
            subscripts: self
                .subscripts
                .iter()
                .map(|_| AffineForm::constant(0, rank))
                .collect(),
            guards: Box::new([Guard {
                form: AffineForm::constant(0, rank),
                lower: 1,
                upper: 0,
            }]),
        }
    }

    fn without_free_axis(mut self, axis: usize) -> Self {
        let mut dimensions = self.free_dimensions.into_vec();
        dimensions.remove(axis);
        self.free_dimensions = dimensions.into();
        for subscript in &mut self.subscripts {
            subscript.coeffs.remove(self.output_rank + axis);
        }
        for guard in &mut self.guards {
            guard.form.coeffs.remove(self.output_rank + axis);
        }
        self
    }

    /// Enumerated only by the scalar dependency view, never while issuing a call.
    pub(super) fn input_elements(
        &self,
        output_dimensions: &[u32],
        output_element: usize,
        input_dimensions: &[u32],
    ) -> Option<Vec<usize>> {
        if output_dimensions.len() != self.output_rank
            || input_dimensions.len() != self.subscripts.len()
        {
            return None;
        }
        if !self.guards.is_empty() {
            return self.guarded_input_elements(
                output_dimensions,
                output_element,
                input_dimensions,
            );
        }
        let output = coordinates(output_dimensions, output_element)?;
        let free_count = self
            .free_dimensions
            .iter()
            .try_fold(1usize, |count, &extent| count.checked_mul(extent as usize))?;
        let mut elements = Vec::new();
        for index in 0..free_count {
            let mut point = output.clone();
            point.extend(coordinates(&self.free_dimensions, index)?);
            if self.guards_match(&point)? {
                elements.push(flatten_subscripts(
                    &self.subscripts,
                    &point,
                    input_dimensions,
                )?);
            }
        }
        Some(elements)
    }
}

/// `result += coefficient * substitution`, in place: any overflow fails, as
/// adding a scaled copy of the substitution would.
fn add_scaled(result: &mut AffineForm, substitution: &AffineForm, coefficient: i64) -> Option<()> {
    if coefficient == 0 {
        return Some(());
    }
    result.constant = result
        .constant
        .checked_add(substitution.constant.checked_mul(coefficient)?)?;
    for (slot, value) in result.coeffs.iter_mut().zip(&substitution.coeffs) {
        *slot = slot.checked_add(value.checked_mul(coefficient)?)?;
    }
    Some(())
}

fn checked_prefix_bounds(form: &AffineForm, dimensions: &[u32]) -> Option<(i64, i64)> {
    let mut minimum = form.constant;
    let mut maximum = form.constant;
    for (&coefficient, &extent) in form.coeffs.iter().zip(dimensions) {
        let last = i64::from(extent.checked_sub(1)?);
        let product = coefficient.checked_mul(last)?;
        minimum = minimum.checked_add(product.min(0))?;
        maximum = maximum.checked_add(product.max(0))?;
    }
    Some((minimum, maximum))
}

fn coordinates(dimensions: &[u32], mut element: usize) -> Option<Vec<i64>> {
    let mut point = vec![0; dimensions.len()];
    for (coordinate, &extent) in point.iter_mut().zip(dimensions).rev() {
        if extent == 0 {
            return None;
        }
        *coordinate = i64::try_from(element % extent as usize).ok()?;
        element /= extent as usize;
    }
    (element == 0).then_some(point)
}

fn flatten_subscripts(
    subscripts: &[AffineForm],
    point: &[i64],
    dimensions: &[u32],
) -> Option<usize> {
    subscripts
        .iter()
        .zip(dimensions)
        .try_fold(0usize, |flat, (form, &extent)| {
            if form.coeffs.len() != point.len() {
                return None;
            }
            let coordinate = form
                .coeffs
                .iter()
                .zip(point)
                .try_fold(form.constant, |sum, (coefficient, value)| {
                    sum.checked_add(coefficient.checked_mul(*value)?)
                })?;
            let coordinate = usize::try_from(coordinate).ok()?;
            if coordinate >= extent as usize {
                return None;
            }
            flat.checked_mul(extent as usize)?.checked_add(coordinate)
        })
}

/// A relation of `output_rank` output axes and `free` free axes (extent 2)
/// onto `input_rank` input axes, carrying `guards` distinct guards, so that
/// `terms()` is `free + guards`. `seed` is every subscript's constant, which
/// keeps relations built with different seeds distinct.
#[cfg(test)]
impl Coordinates {
    pub(super) fn with_terms(
        seed: i64,
        output_rank: usize,
        input_rank: usize,
        free: usize,
        guards: usize,
    ) -> Self {
        let width = output_rank + free;
        assert!(
            width > 0 || guards == 0,
            "a guard needs an axis to stay a guard"
        );
        let mut coordinates = Self::access(
            output_rank,
            &vec![2; free],
            (0..input_rank)
                .map(|_| AffineForm::constant(seed, width))
                .collect(),
        );
        for guard in 0..guards {
            let mut form = AffineForm::constant(i64::try_from(guard).unwrap(), width);
            form.coeffs[0] = 1;
            coordinates = coordinates.restricted(form, i64::MIN, i64::MAX);
        }
        assert_eq!(coordinates.terms(), free + guards);
        coordinates
    }

    /// Affine coefficients the relation holds.
    fn coefficients(&self) -> usize {
        (self.subscripts.len() + self.guards.len())
            * (self.output_rank + self.free_dimensions.len())
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn whole_access_comparison_matches_the_explicit_relation() {
        use super::super::operations::whole_access;

        let cases = [&[][..], &[1][..], &[2, 0][..], &[3, 4][..]]
            .into_iter()
            .flat_map(|dimensions| (0..=3).map(move |rank| (dimensions, rank)));
        for (dimensions, rank) in cases {
            let expected = whole_access(rank, dimensions);
            let identity = Coordinates::identity(dimensions.len());
            for candidate in [&expected, &identity] {
                assert_eq!(
                    candidate.is_whole_access(rank, dimensions),
                    *candidate == expected,
                );
            }
        }

        let mut only_one_lane = whole_access(0, &[2]);
        only_one_lane.subscripts[0].coeffs[0] = 0;
        assert!(!only_one_lane.is_whole_access(0, &[2]));
    }

    #[test]
    fn the_term_budget_admits_thirty_two_terms_and_refuses_thirty_three() {
        let access = Coordinates::with_terms(0, 1, 1, 0, 0);
        for (guards, exceeds) in [(31, false), (32, false), (33, true)] {
            let relation = Coordinates::with_terms(0, 1, 1, 0, guards);
            assert_eq!(
                relation.composition_exceeds_budget(&access),
                exceeds,
                "{guards} terms"
            );
        }
        // Free axes count as terms, and both operands' terms add up.
        let relation = Coordinates::with_terms(0, 1, 1, 16, 0);
        for (guards, exceeds) in [(16, false), (17, true)] {
            let access = Coordinates::with_terms(0, 1, 1, 0, guards);
            assert_eq!(
                relation.composition_exceeds_budget(&access),
                exceeds,
                "16 free + {guards} guards"
            );
        }
    }

    #[test]
    fn the_coefficient_budget_admits_4096_and_refuses_4097() {
        // No terms: forms (the relation's subscripts) times width (the
        // access's output rank) alone decide.
        for (forms, width, exceeds) in [(63, 65, false), (64, 64, false), (17, 241, true)] {
            let relation = Coordinates::with_terms(0, 1, forms, 0, 0);
            let access = Coordinates::with_terms(0, width, 1, 0, 0);
            assert_eq!(
                relation.composition_exceeds_budget(&access),
                exceeds,
                "{forms} forms x width {width} = {}",
                forms * width
            );
        }
    }

    #[test]
    fn an_admitted_composition_stays_within_the_bound_it_was_admitted_under() {
        // The predicate is decided before composing; the composed relation
        // must not hold more terms or coefficients than it predicted.
        let relation = Coordinates::with_terms(3, 2, 3, 4, 5);
        let access = Coordinates::with_terms(7, 6, 2, 7, 8);
        assert!(!relation.composition_exceeds_budget(&access));
        let composed = relation.compose(&access).expect("the ranks agree");
        assert!(composed.terms() <= relation.terms() + access.terms());
        let forms = relation.subscripts.len() + relation.guards.len() + access.guards.len();
        let width =
            access.output_rank + access.free_dimensions.len() + relation.free_dimensions.len();
        assert!(composed.coefficients() <= forms * width);
    }

    #[test]
    fn complete_identity_domain_is_compact_and_matches_scalar_mapping() {
        let coordinates = Coordinates::identity(1);
        assert_eq!(
            coordinates.complete_domain(&[4_194_304], &[4_194_304]),
            Some(())
        );
        assert!(coordinates.is_identity(&[4_194_304]));
        for element in [0, 2_097_152, 4_194_303] {
            assert_eq!(
                coordinates.input_elements(&[4_194_304], element, &[4_194_304]),
                Some(vec![element])
            );
        }
    }

    #[test]
    fn certificate_checks_hidden_last_coordinate_and_each_overflow_prefix() {
        let shifted = Coordinates::access(
            1,
            &[],
            vec![AffineForm {
                constant: 1,
                coeffs: vec![1],
            }],
        );
        assert_eq!(shifted.input_elements(&[4], 0, &[4]), Some(vec![1]));
        assert_eq!(shifted.input_elements(&[4], 3, &[4]), None);
        assert_eq!(shifted.complete_domain(&[4], &[4]), None);
        let multiply = Coordinates::access(
            1,
            &[],
            vec![AffineForm {
                constant: 0,
                coeffs: vec![i64::MAX],
            }],
        );
        assert_eq!(multiply.complete_domain(&[3], &[u32::MAX]), None);
        let prefix = Coordinates::access(
            2,
            &[],
            vec![AffineForm {
                constant: i64::MAX,
                coeffs: vec![1, -1],
            }],
        );
        assert_eq!(prefix.complete_domain(&[2, 2], &[u32::MAX]), None);
    }

    fn form(constant: i64, coeffs: &[i64]) -> AffineForm {
        AffineForm {
            constant,
            coeffs: coeffs.to_vec(),
        }
    }

    /// The kite trace shape: an input coordinate reached under guards on
    /// free axes that no subscript reads.
    fn existential(guard_constant: i64) -> Coordinates {
        Coordinates::access(1, &[19, 3, 3], vec![form(3, &[0, 0, 0, 1])])
            .restricted(form(guard_constant, &[0, 0, 1, 0]), 0, 0)
            .restricted(form(0, &[0, 1, 0, 0]), 0, 5)
    }

    #[test]
    fn existential_axes_project_out_with_identical_scalar_mapping() {
        for guard_constant in [0, -1, -2] {
            let raw = existential(guard_constant);
            let projected = raw.clone().without_unused_axes();
            assert_eq!(
                projected,
                Coordinates::access(1, &[3], vec![form(3, &[0, 1])])
            );
            // Dependencies are sets: the raw form repeats each input once per
            // value of the existential axis, which is the multiplicity the
            // projection removes.
            for element in 0..4 {
                let mut expected = raw.input_elements(&[4], element, &[8]).unwrap();
                expected.sort_unstable();
                expected.dedup();
                assert_eq!(
                    projected.input_elements(&[4], element, &[8]),
                    Some(expected)
                );
            }
        }
        assert_eq!(
            existential(0).without_unused_axes(),
            existential(-1).without_unused_axes()
        );
    }

    #[test]
    fn infeasible_existential_axis_empties_the_relation() {
        let raw = existential(-3);
        assert_eq!(raw.input_elements(&[4], 0, &[8]), Some(vec![]));
        assert!(raw.without_unused_axes().is_empty());
        let negative = Coordinates::access(1, &[3], vec![form(2, &[0, 0])]).restricted(
            form(1, &[0, -2]),
            -4,
            -2,
        );
        assert_eq!(
            negative.clone().without_unused_axes(),
            Coordinates::access(1, &[], vec![form(2, &[0])])
        );
        let none =
            Coordinates::access(1, &[3], vec![form(2, &[0, 0])]).restricted(form(0, &[0, 2]), 1, 1);
        assert!(none.without_unused_axes().is_empty());
    }

    /// The sampled #1011 shape: a 6x6 output reads one input element through
    /// a 6x6 free pair that one flat-index guard pins to the value `pin`.
    fn pinned_flat_index(constant: i64, lower: i64, upper: i64) -> Coordinates {
        Coordinates::access(2, &[6, 6], vec![form(12, &[0, 0, 0, 0])]).restricted(
            form(constant, &[0, 0, 6, 1]),
            lower,
            upper,
        )
    }

    /// Every input element each output element reads, deduplicated.
    fn reads(relation: &Coordinates, output: &[u32], input: &[u32]) -> Vec<Vec<usize>> {
        let count = output.iter().product::<u32>() as usize;
        (0..count)
            .map(|element| {
                let mut elements = relation.input_elements(output, element, input).unwrap();
                elements.sort_unstable();
                elements.dedup();
                elements
            })
            .collect()
    }

    #[test]
    fn a_pinned_flat_index_group_projects_to_one_relation_for_every_pin() {
        let projected = Coordinates::access(2, &[], vec![form(12, &[0, 0])]);
        for pin in [0, 1, 17, 35] {
            let raw = pinned_flat_index(0, pin, pin);
            assert_eq!(raw.clone().without_unused_axes(), projected, "pin {pin}");
            assert_eq!(
                reads(&raw.clone().without_unused_axes(), &[6, 6], &[40]),
                reads(&raw, &[6, 6], &[40])
            );
        }
        // A constant shifts the image: c + 6*f0 + f1 takes [c, c + 35].
        assert_eq!(
            pinned_flat_index(-5, 30, 31).without_unused_axes(),
            projected
        );
        assert!(
            pinned_flat_index(-5, 31, 31)
                .without_unused_axes()
                .is_empty()
        );
    }

    #[test]
    fn a_flat_index_group_outside_its_image_or_box_is_empty() {
        for (lower, upper) in [(36, 40), (-3, -1), (2, 1)] {
            let raw = pinned_flat_index(0, lower, upper);
            assert!(
                raw.clone().without_unused_axes().is_empty(),
                "{lower}..{upper}"
            );
            assert!(reads(&raw, &[6, 6], &[40]).iter().all(Vec::is_empty));
        }
        let zero = Coordinates::access(1, &[0, 6], vec![form(1, &[0, 0, 0])]).restricted(
            form(0, &[0, 6, 1]),
            0,
            0,
        );
        assert!(zero.without_unused_axes().is_empty());
    }

    #[test]
    fn guards_that_are_not_an_isolated_flat_index_keep_todays_path() {
        let unchanged = |relation: Coordinates| {
            assert_eq!(relation.clone().without_unused_axes(), relation);
        };
        // Not the mixed-radix strides: bounds are met but 5 is unreachable.
        unchanged(
            Coordinates::access(1, &[2, 2], vec![form(1, &[0, 0, 0])]).restricted(
                form(0, &[0, 4, 7]),
                5,
                5,
            ),
        );
        // The guard also reads an output axis: o + 2*f0 + f1 = 0 holds only
        // at output 0, so dropping it would widen the relation.
        unchanged(
            Coordinates::access(1, &[2, 2], vec![form(1, &[0, 0, 0])]).restricted(
                form(0, &[1, 2, 1]),
                0,
                0,
            ),
        );
        // Another guard reads one of the axes.
        unchanged(pinned_flat_index(0, 7, 7).restricted(form(0, &[0, 0, 0, 1]), 0, 2));
        // A subscript reads one of the axes.
        unchanged(
            Coordinates::access(2, &[6, 6], vec![form(0, &[0, 0, 0, 1])]).restricted(
                form(0, &[0, 0, 6, 1]),
                7,
                7,
            ),
        );
        // The strides do not fit in 64 bits: the proof does not check.
        let wide = i64::from(u32::MAX);
        unchanged(
            Coordinates::access(
                1,
                &[u32::MAX, u32::MAX, u32::MAX],
                vec![form(1, &[0, 0, 0, 0])],
            )
            .restricted(form(0, &[0, 1, wide, 1]), 3, 3),
        );
    }

    #[test]
    fn flat_index_projection_reads_exactly_what_the_raw_relation_reads() {
        // Every pair of bounds, empty ones included, around the image.
        let bounds = |size: i64| -> Vec<(i64, i64)> {
            (-3..=size + 3)
                .flat_map(|lower| (lower - 1..=size + 3).map(move |upper| (lower, upper)))
                .collect()
        };
        let cases = [[1u32, 1], [2, 3], [3, 2], [4, 4]]
            .into_iter()
            .flat_map(|extents| {
                let pairs = bounds(i64::from(extents[0] * extents[1]));
                [-2, 0, 3].into_iter().flat_map(move |constant| {
                    pairs
                        .clone()
                        .into_iter()
                        .map(move |(lower, upper)| (extents, constant, lower, upper))
                })
            });
        for (extents, constant, lower, upper) in cases {
            let raw = Coordinates::access(1, &extents, vec![form(2, &[0, 0, 0])]).restricted(
                form(constant, &[0, i64::from(extents[1]), 1]),
                lower,
                upper,
            );
            assert_eq!(
                reads(&raw.clone().without_unused_axes(), &[3], &[5]),
                reads(&raw, &[3], &[5]),
                "{extents:?} c={constant} [{lower}, {upper}]"
            );
        }
    }

    #[test]
    fn coupled_existential_axis_is_retained() {
        let coupled = Coordinates::access(1, &[3], vec![form(2, &[0, 0])]).restricted(
            form(0, &[1, -1]),
            0,
            0,
        );
        assert_eq!(coupled.clone().without_unused_axes(), coupled);
        assert_eq!(coupled.input_elements(&[4], 3, &[8]), Some(vec![]));
        assert_eq!(coupled.input_elements(&[4], 1, &[8]), Some(vec![2]));
    }

    #[test]
    fn complete_free_box_retains_existing_scalar_order_and_empty_free_policy() {
        let coordinates = Coordinates::access(
            1,
            &[3],
            vec![AffineForm {
                constant: 0,
                coeffs: vec![3, 1],
            }],
        );
        assert_eq!(coordinates.complete_domain(&[2], &[6]), Some(()));
        assert_eq!(
            coordinates.input_elements(&[2], 1, &[6]),
            Some(vec![3, 4, 5])
        );
        let empty = Coordinates::access(
            1,
            &[0],
            vec![AffineForm {
                constant: -99,
                coeffs: vec![],
            }],
        );
        assert_eq!(empty.complete_domain(&[2], &[6]), Some(()));
        assert_eq!(empty.input_elements(&[2], 1, &[6]), Some(vec![]));
    }
}
