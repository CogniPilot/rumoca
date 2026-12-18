//! Which element writes of a function value may run in place on its storage.
//!
//! DAE keeps an indexed Modelica assignment as a compact tensor SSA node,
//! `ArrayUpdate(base, value, subscripts)`, so a run of element and region
//! writes to one function value is a chain of such nodes. Every lowering route
//! that wants to store those writes into the target's own storage, instead of
//! building a new aggregate, owes the same proof: which region each write
//! names, that its selectors may be evaluated where the store runs, that the
//! chain starts from the target's own value, and that no write reads storage
//! an earlier write (or its own region) has already changed. That proof is
//! derived here once, from the checked DAE, as [`InPlaceUpdates`]; the
//! lowering routes only place and print what it admits.

use std::collections::HashSet;

use rumoca_ir_dae as dae;

/// The proven in-place writes one function-value assignment stands for.
///
/// The witness is bound to the target it was proven for: its extents and
/// scalar type come from the checked DAE declaration of that target, never
/// from the caller, so a second consumer cannot feed it a mismatched shape or
/// reuse it for another value.
pub struct InPlaceUpdates<'dae> {
    target: dae::FunctionValueView<'dae>,
    target_type: &'dae dae::ValueType,
    chain: IndexedUpdateChain<'dae>,
}

/// One proven write: `target[subscripts] := value` over `region`.
pub struct InPlaceWrite<'a, 'dae> {
    pub value: dae::ExprId<'dae>,
    pub subscripts: dae::SubscriptsView<'dae>,
    pub region: &'a UpdateRegion<'dae>,
}

impl<'dae> InPlaceUpdates<'dae> {
    /// Recover and prove the writes `expression` stands for when it is
    /// assigned to `target`.
    ///
    /// `None` when there is no write to recover, when the chain does not start
    /// from the target's own value or a generated seed, or when a write reads
    /// storage the replay has already changed; the assignment then belongs to
    /// the aggregate route, which is correct for every shape.
    pub fn derive(
        view: dae::DaeView<'dae>,
        target: dae::FunctionValueView<'dae>,
        expression: dae::ExprId<'dae>,
    ) -> Option<Self> {
        let target_type = view
            .value_type(target.value_type())
            .expect("checked function value type resolves");
        if target_type.is_record() {
            return None;
        }
        let chain = peel_indexed_updates(view, target_type, expression);
        (!chain.writes.is_empty()
            && writes_may_run_in_place(view, target, chain.root)
            && writes_read_only_untouched_elements(view, target, target_type.dimensions(), &chain))
        .then_some(Self {
            target,
            target_type,
            chain,
        })
    }

    /// The function value the writes were proven for.
    pub fn target(&self) -> dae::FunctionValueView<'dae> {
        self.target
    }

    /// The target's checked declared type: its extents bound every region.
    pub fn target_type(&self) -> &'dae dae::ValueType {
        self.target_type
    }

    /// The value the first write updates: the target's own value or a
    /// generated seed.
    pub fn root(&self) -> dae::ExprId<'dae> {
        self.chain.root
    }

    /// The writes in the order the algorithm performs them.
    pub fn in_execution_order(&self) -> impl Iterator<Item = InPlaceWrite<'_, 'dae>> {
        self.chain
            .writes
            .iter()
            .rev()
            .map(|(value, subscripts, region)| InPlaceWrite {
                value: *value,
                subscripts: *subscripts,
                region,
            })
    }
}

/// One function value's element writes, recovered from a tensor SSA chain.
struct IndexedUpdateChain<'dae> {
    /// The peeled writes, outermost (last executed) first. Every entry is a
    /// full-rank update of the target whose every axis is an index or a
    /// literal unit-stride range ([`UpdateRegion`]), which is what makes it
    /// expressible as GALEC element stores: `target[i, j] := value;` for an
    /// all-index write, a bounded loop nest over the range axes otherwise.
    writes: Vec<(
        dae::ExprId<'dae>,
        dae::SubscriptsView<'dae>,
        UpdateRegion<'dae>,
    )>,
    /// The aggregate the first peeled write starts from.
    root: dae::ExprId<'dae>,
}

/// Recover every element write one tensor SSA value stands for.
///
/// Peeling stops at the first node that is not a full-rank update of the
/// target with an [`UpdateRegion`]: a strided or computed slice, an index
/// list, a partial subscript list, or any non-update value is the aggregate
/// the recovered writes build on, not a write itself.
fn peel_indexed_updates<'dae>(
    view: dae::DaeView<'dae>,
    target_type: &dae::ValueType,
    expression: dae::ExprId<'dae>,
) -> IndexedUpdateChain<'dae> {
    let mut writes = Vec::new();
    let mut root = expression;
    while let dae::ExpressionOperation::ArrayUpdate {
        base,
        value,
        subscripts,
    } = view
        .expression(root)
        .expect("checked indexed function update resolves")
        .operation()
    {
        let Some(region) = UpdateRegion::of(view, subscripts, target_type.dimensions()) else {
            break;
        };
        writes.push((value, subscripts, region));
        root = base;
    }
    IndexedUpdateChain { writes, root }
}

/// Decide whether the recovered writes may run in place on the target.
///
/// An in-place `target[i] := ...` sequence updates exactly the elements it
/// names and keeps every other element of whatever the target already holds.
/// That is faithful for two roots and no others:
///
/// * the target's own current value — which is what the sequence is defined
///   against in the first place;
/// * a generated function-aggregate seed — MLS §12.4.4 gives an unwritten
///   function value no initial value, and analysis mints a seed only after
///   proving the algorithm writes every declared element before anything
///   reads the value. The seed is therefore a dead store whose elements are
///   all overwritten, and the emitted algorithm must not repeat it.
///
/// Any other root is a value the algorithm really assigned to the whole
/// target. Emitting only the element writes would drop that assignment, so
/// the chain is handed back to the aggregate path, which materializes the
/// root and the updates together.
fn writes_may_run_in_place<'dae>(
    view: dae::DaeView<'dae>,
    target: dae::FunctionValueView<'dae>,
    root: dae::ExprId<'dae>,
) -> bool {
    if preserves_function_target(view, target, root) {
        return true;
    }
    matches!(
        view.expression(root)
            .expect("checked indexed update root resolves")
            .provenance()
            .origin(),
        dae::DaeProvenanceOrigin::Generated(dae::DaeGeneration::FunctionAggregateLowering)
    )
}

/// The checked region one full-rank update writes, read off the DAE
/// subscripts.
///
/// Every axis is either an index or a literal unit-stride range (`:` is the
/// range over the whole extent), and every range lies inside the declared
/// extent and is non-empty. That is the shape the Solve route issues as one
/// `update_slice`/`update_view`, and here it is what lets the store run as a
/// loop nest over exactly the written coordinates, with no guard and no
/// element of the target outside the region touched.
///
/// In a write with a range axis, an index axis is admitted only when its
/// selector is a literal or a plain scalar read. Such a selector can neither fault nor raise a status, and the
/// region's own writes cannot change what it reads (the read-safety proof
/// refuses any selector that reads the target), so evaluating it per element,
/// once, or before the value is indistinguishable. Any other selector keeps
/// the update on the aggregate path, which evaluates it where the DAE does.
#[derive(Clone)]
pub struct UpdateRegion<'dae> {
    axes: Vec<RegionAxis<'dae>>,
}

/// One axis of an [`UpdateRegion`].
#[derive(Clone)]
pub enum RegionAxis<'dae> {
    Index(dae::ExprId<'dae>),
    /// A unit-stride range, `:` being the range over the whole extent.
    Range(dae::UnitInterval),
}

impl<'dae> UpdateRegion<'dae> {
    fn of(
        view: dae::DaeView<'dae>,
        subscripts: dae::SubscriptsView<'dae>,
        dimensions: &[u32],
    ) -> Option<Self> {
        if subscripts.len() != dimensions.len() {
            return None;
        }
        // An all-index update names one element and evaluates its selectors
        // before its single store, exactly as written, so any selector is
        // admitted there; totality is owed only where the store becomes a loop.
        let element = subscripts
            .iter()
            .all(|subscript| matches!(subscript, dae::SubscriptView::Index { .. }));
        let axes = subscripts
            .iter()
            .zip(dimensions)
            .map(|(subscript, &extent)| RegionAxis::of(view, subscript, extent, element))
            .collect::<Option<Vec<_>>>()?;
        Some(Self { axes })
    }

    /// The region's axes, in declaration order.
    pub fn axes(&self) -> &[RegionAxis<'dae>] {
        &self.axes
    }

    /// Whether every axis is an index, so the write names one element.
    pub fn is_element(&self) -> bool {
        self.axes
            .iter()
            .all(|axis| matches!(axis, RegionAxis::Index(_)))
    }

    /// The coordinates the write may store, one interval per axis: a literal
    /// index is itself, a computed one may be any coordinate of the extent.
    fn coordinates(&self, view: dae::DaeView<'dae>, dimensions: &[u32]) -> Vec<dae::UnitInterval> {
        self.axes
            .iter()
            .zip(dimensions)
            .map(|(axis, &extent)| match axis {
                RegionAxis::Index(expression) => {
                    let (first, last) = literal_integer(view, *expression)
                        .map_or((1, i64::from(extent)), |index| (index, index));
                    dae::UnitInterval {
                        first,
                        last,
                        reversed: false,
                    }
                }
                RegionAxis::Range(interval) => *interval,
            })
            .collect()
    }
}

impl<'dae> RegionAxis<'dae> {
    /// One axis of an [`UpdateRegion`], or `None` when the subscript is not one
    /// a region admits.
    fn of(
        view: dae::DaeView<'dae>,
        subscript: dae::SubscriptView<'dae>,
        extent: u32,
        element: bool,
    ) -> Option<Self> {
        let interval = match subscript {
            dae::SubscriptView::Index { expression, .. } => {
                return (element || is_total_selector(view, expression))
                    .then_some(Self::Index(expression));
            }
            dae::SubscriptView::Whole { .. } => dae::UnitInterval {
                first: 1,
                last: i64::from(extent),
                reversed: false,
            },
            dae::SubscriptView::Slice { expression, .. } => {
                let dae::ExpressionOperation::Range(range) =
                    view.expression(expression)?.operation()
                else {
                    return None;
                };
                range.unit_interval()?
            }
        };
        interval.within(extent).then_some(Self::Range(interval))
    }
}

/// Whether an index selector is a literal or a plain scalar read, which can
/// neither fault nor raise a status (see [`UpdateRegion`]). Arithmetic is
/// left out: an Integer operation can overflow its configured domain.
fn is_total_selector<'dae>(view: dae::DaeView<'dae>, expression: dae::ExprId<'dae>) -> bool {
    let Some(node) = view.expression(expression) else {
        return false;
    };
    match node.operation() {
        dae::ExpressionOperation::Literal(dae::DaeLiteral::Integer(_))
        | dae::ExpressionOperation::Coordinate(_)
        | dae::ExpressionOperation::FunctionValue { .. }
        | dae::ExpressionOperation::FunctionFoldParameter { .. }
        | dae::ExpressionOperation::AssignedParameter { .. } => {
            node.value_type().dimensions().is_empty()
        }
        dae::ExpressionOperation::PassAssigned { operand } => is_total_selector(view, operand),
        _ => false,
    }
}

/// The elements the in-place replay has already stored, in the order it stores
/// them.
///
/// A write whose subscripts are all integer literals names exactly one element,
/// which is what makes a later read provably a different one. A write with a
/// computed subscript names an element this cannot identify, so from that point
/// on nothing can be shown to have missed the replay.
#[derive(Clone, Default)]
struct WrittenElements {
    /// Per proven write, the interval of coordinates it may store on each
    /// axis. Full-rank because peeling accepts only full-rank updates.
    written: Vec<Vec<dae::UnitInterval>>,
    /// A write landed somewhere this cannot name.
    unproven: bool,
}

impl WrittenElements {
    /// Whether the replay has stored anything yet.
    ///
    /// Before the first write, storage still holds exactly the root, so every
    /// read of it is the value the DAE names and no proof is owed.
    fn touched_anything(&self) -> bool {
        self.unproven || !self.written.is_empty()
    }

    /// Whether the replay may already have overwritten an element the read
    /// whose literal leading coordinates are `prefix` would see.
    ///
    /// A read that names fewer coordinates than the target's rank covers the
    /// whole sub-array under them — `q[1]` on a matrix is all of row 1 — so it
    /// sees a write exactly when the written tuple starts with those
    /// coordinates. For a full-rank read that degenerates to equality.
    fn may_hold(&self, prefix: &[i64]) -> bool {
        self.unproven
            || self.written.iter().any(|written| {
                prefix
                    .iter()
                    .zip(written)
                    .all(|(coordinate, axis)| axis.contains(*coordinate))
            })
    }

    fn record(&mut self, coordinates: Vec<dae::UnitInterval>) {
        self.written.push(coordinates);
    }
}

/// The literal coordinates a subscript list names, when every one is a literal.
fn literal_coordinates<'dae>(
    view: dae::DaeView<'dae>,
    subscripts: dae::SubscriptsView<'dae>,
) -> Option<Vec<i64>> {
    subscripts
        .iter()
        .map(|subscript| match subscript {
            dae::SubscriptView::Index { expression, .. } => literal_integer(view, expression),
            dae::SubscriptView::Slice { .. } | dae::SubscriptView::Whole { .. } => None,
        })
        .collect()
}

/// Prove that no write in the chain reads an element an earlier write of the
/// same chain has already stored.
///
/// [`writes_may_run_in_place`] proves the chain's *root* is a value the element
/// sequence may run against. That is not the same question as whether the
/// sequence's own values still see that root once it starts mutating storage,
/// and only the first was answered. A chain that writes one element and then
/// reads a *different* element of the root is fine — storage there is still the
/// root. A chain that reads an element it has already written is not: the
/// emitted `q[2] := q[1]` reads what this replay just stored, where the DAE
/// value it came from names the root's element 1.
///
/// Reads are checked in replay order — the order the emitted statements change
/// storage — and every read that cannot be placed against the writes so far is
/// treated as one that may collide. Refusing hands the chain to the aggregate
/// path, which materializes the root separately from the updates and so is
/// correct for every shape; the cost of refusing is a whole-target loop rather
/// than an element sequence.
fn writes_read_only_untouched_elements<'dae>(
    view: dae::DaeView<'dae>,
    target: dae::FunctionValueView<'dae>,
    dimensions: &[u32],
    chain: &IndexedUpdateChain<'dae>,
) -> bool {
    let mut written = WrittenElements::default();
    // `writes` runs outermost first, so reversing walks them in the order the
    // emitted statements execute — which is the order storage changes in.
    for (value, subscripts, region) in chain.writes.iter().rev() {
        let coordinates = region.coordinates(view, dimensions);
        // A region write stores element by element while its value is still
        // being read, so its own region counts as written for its own reads:
        // `m[2:3, 1] := m[1:2, 1]` would otherwise read the m[2, 1] it has just
        // stored. An element write evaluates its value before it stores, and
        // nothing is owed before the first write, where storage still holds
        // exactly the root.
        let mut seen = written.clone();
        if !region.is_element() {
            seen.record(coordinates.clone());
        }
        if seen.touched_anything()
            && !write_reads_untouched_storage(view, target, chain, *value, *subscripts, &seen)
        {
            return false;
        }
        written.record(coordinates);
    }
    true
}

/// Whether one write's value and computed subscripts both read only storage the
/// replay has not already changed.
fn write_reads_untouched_storage<'dae>(
    view: dae::DaeView<'dae>,
    target: dae::FunctionValueView<'dae>,
    chain: &IndexedUpdateChain<'dae>,
    value: dae::ExprId<'dae>,
    subscripts: dae::SubscriptsView<'dae>,
    written: &WrittenElements,
) -> bool {
    if reads_replayed_storage(view, target, chain.root, value, written) {
        return false;
    }
    // A computed subscript is evaluated against the same storage the values
    // are, so it owes the same proof.
    // Range axes are literals; only index selectors read anything.
    for subscript in subscripts.iter() {
        let dae::SubscriptView::Index { expression, .. } = subscript else {
            continue;
        };
        if reads_replayed_storage(view, target, chain.root, expression, written) {
            return false;
        }
    }
    true
}

/// Whether `expression` reads the aggregate the replay is mutating at a place
/// the replay has already changed, or reads it in a way that cannot be placed.
///
/// The aggregate is named two ways: the chain's own root node, and any other
/// node denoting the same function value — a second read of the target mints a
/// distinct expression identity for the same storage, so identity alone would
/// miss it.
fn reads_replayed_storage<'dae>(
    view: dae::DaeView<'dae>,
    target: dae::FunctionValueView<'dae>,
    root: dae::ExprId<'dae>,
    expression: dae::ExprId<'dae>,
    written: &WrittenElements,
) -> bool {
    // The value is a DAG whose shared subexpressions can be reached along many
    // paths and nest deeply, so it is walked once, iteratively: each node's
    // answer depends only on the node, never on the path that reached it. The
    // visited set belongs to this one query.
    let mut pending = vec![expression];
    let mut visited = HashSet::new();
    while let Some(expression) = pending.pop() {
        if visited.insert(expression)
            && node_reads_replayed_storage(view, target, root, expression, written, &mut pending)
        {
            return true;
        }
    }
    false
}

/// Whether one node itself reads replayed storage. Children that still owe the
/// answer are pushed onto `pending` instead of being visited here.
fn node_reads_replayed_storage<'dae>(
    view: dae::DaeView<'dae>,
    target: dae::FunctionValueView<'dae>,
    root: dae::ExprId<'dae>,
    expression: dae::ExprId<'dae>,
    written: &WrittenElements,
    pending: &mut Vec<dae::ExprId<'dae>>,
) -> bool {
    if expression == root {
        // A whole-value read sees every element, so any store already made is
        // visible in it.
        return true;
    }
    let Some(node) = view.expression(expression) else {
        return true;
    };
    if preserves_function_target(view, target, expression) {
        return true;
    }
    let mut children = Vec::new();
    match node.operation() {
        // An element read of the aggregate is the case worth being exact
        // about: it is proven safe exactly when no write so far landed under
        // the coordinates it names.
        dae::ExpressionOperation::Index { base, subscripts }
            if base == root || preserves_function_target(view, target, base) =>
        {
            let Some(prefix) = literal_coordinates(view, subscripts) else {
                return true;
            };
            return written.may_hold(&prefix);
        }
        dae::ExpressionOperation::Literal(_)
        | dae::ExpressionOperation::Coordinate(_)
        | dae::ExpressionOperation::FunctionValue { .. }
        | dae::ExpressionOperation::FunctionFoldParameter { .. }
        | dae::ExpressionOperation::FunctionFoldOutput { .. }
        | dae::ExpressionOperation::AssignedParameter { .. }
        | dae::ExpressionOperation::FunctionConditionalOutput { .. } => {}
        dae::ExpressionOperation::Unary { operand, .. }
        | dae::ExpressionOperation::PassAssigned { operand } => children.push(operand),
        dae::ExpressionOperation::Binary { lhs, rhs, .. } => children.extend([lhs, rhs]),
        dae::ExpressionOperation::Conditional(operands)
        | dae::ExpressionOperation::Array(operands)
        | dae::ExpressionOperation::Record(operands)
        | dae::ExpressionOperation::Builtin {
            arguments: operands,
            ..
        } => children.extend(operands.iter()),
        dae::ExpressionOperation::Call {
            owner, arguments, ..
        } => {
            children.push(owner);
            children.extend(arguments.iter());
        }
        dae::ExpressionOperation::Field { base, .. } => children.push(base),
        // MLS §10.4.1 builds a comprehension's domain from extents rather than
        // expressions, so the body is the whole of what it can read.
        dae::ExpressionOperation::Comprehension { body, .. } => children.push(body),
        dae::ExpressionOperation::Range(range) => {
            children.push(range.start().expression());
            if let Some(step) = range.explicit_step() {
                children.push(step.expression());
            }
            children.push(range.stop().expression());
        }
        dae::ExpressionOperation::Index { base, subscripts } => {
            children.push(base);
            children.extend(subscript_expressions(subscripts));
        }
        dae::ExpressionOperation::ArrayUpdate {
            base,
            value,
            subscripts,
        } => {
            children.extend([base, value]);
            children.extend(subscript_expressions(subscripts));
        }
        dae::ExpressionOperation::StringConversion { value, format, .. } => {
            children.push(value);
            match format {
                dae::StringConversionFormatView::Options {
                    minimum_length,
                    left_justified,
                    significant_digits,
                } => children.extend(
                    [minimum_length, left_justified, significant_digits]
                        .into_iter()
                        .flatten(),
                ),
                dae::StringConversionFormatView::Format { value } => children.push(value),
            }
        }
        dae::ExpressionOperation::ClockTransfer { source, .. } => children.push(source),
    }
    pending.extend(children);
    false
}

pub fn preserves_function_target<'dae>(
    view: dae::DaeView<'dae>,
    target: dae::FunctionValueView<'dae>,
    expression: dae::ExprId<'dae>,
) -> bool {
    match view
        .expression(expression)
        .expect("checked function fallback resolves")
        .operation()
    {
        dae::ExpressionOperation::FunctionValue { definition, .. } => {
            definition.target() == target.id()
        }
        dae::ExpressionOperation::FunctionConditionalOutput { value, .. } => value == target.id(),
        dae::ExpressionOperation::FunctionFoldParameter { fold, carried, .. }
        | dae::ExpressionOperation::FunctionFoldOutput { fold, carried, .. } => {
            view.function_fold(fold)
                .and_then(|fold| fold.targets().nth(carried as usize))
                == Some(target.id())
        }
        dae::ExpressionOperation::Record(fields) => {
            fields.iter().enumerate().all(|(field, expression)| {
                preserves_function_target_field(view, target, expression, field)
            })
        }
        _ => false,
    }
}

fn preserves_function_target_field<'dae>(
    view: dae::DaeView<'dae>,
    target: dae::FunctionValueView<'dae>,
    expression: dae::ExprId<'dae>,
    expected_field: usize,
) -> bool {
    let dae::ExpressionOperation::Field { base, field } = view
        .expression(expression)
        .expect("checked function record field resolves")
        .operation()
    else {
        return false;
    };
    field as usize == expected_field && preserves_function_target(view, target, base)
}

fn literal_integer<'dae>(view: dae::DaeView<'dae>, expression: dae::ExprId<'dae>) -> Option<i64> {
    match view.expression(expression)?.operation() {
        dae::ExpressionOperation::Literal(dae::DaeLiteral::Integer(value)) => Some(*value),
        _ => None,
    }
}

fn subscript_expressions<'dae>(
    subscripts: dae::SubscriptsView<'dae>,
) -> impl Iterator<Item = dae::ExprId<'dae>> {
    subscripts.iter().filter_map(|subscript| match subscript {
        dae::SubscriptView::Index { expression, .. }
        | dae::SubscriptView::Slice { expression, .. } => Some(expression),
        dae::SubscriptView::Whole { .. } => None,
    })
}
