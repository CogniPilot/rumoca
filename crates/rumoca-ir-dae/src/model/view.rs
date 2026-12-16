mod arena_walks;
mod expression_operands;
mod function_statements;
mod model_conditionals;
mod quotient_owners;
pub use expression_operands::ConditionalExpressionOperands;
pub use function_statements::FunctionStatementView;
pub use model_conditionals::ModelConditionalView;
#[cfg(test)]
mod scalar_owner_tests;
pub use quotient_owners::{RuntimeQuotientOwnerKind, RuntimeQuotientOwnerView};

use super::*;

#[derive(Clone, Copy)]
pub struct DaeView<'dae> {
    pub(super) dae: &'dae Dae,
    pub(super) marker: PhantomData<&'dae mut &'dae ()>,
}

/// Exact packed layout of one field projected from a record value.
///
/// Record arrays remain compact typed values in DAE-IR. Consumers that must
/// cross a scalar execution boundary use this layout to gather the selected
/// field from each record without inventing a second packing convention.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct RecordFieldLayout {
    outer_count: usize,
    record_width: usize,
    field_offset: usize,
    field_width: usize,
}

impl RecordFieldLayout {
    pub const fn outer_count(self) -> usize {
        self.outer_count
    }

    pub const fn record_width(self) -> usize {
        self.record_width
    }

    pub const fn field_offset(self) -> usize {
        self.field_offset
    }

    pub const fn field_width(self) -> usize {
        self.field_width
    }
}

fn checked_extent_product(extents: &[u32]) -> Option<usize> {
    extents
        .iter()
        .try_fold(1usize, |count, extent| count.checked_mul(*extent as usize))
}

macro_rules! storage_count_accessors {
    ($($name:ident => $($field:ident).+),+ $(,)?) => {
        $(pub fn $name(self) -> usize {
            self.dae.storage.$($field).+.len()
        })+
    };
}

macro_rules! storage_id_accessors {
    ($($name:ident => ($id:ident, $($field:ident).+)),+ $(,)?) => {
        $(pub fn $name(self, index: usize) -> Option<$id<'dae>> {
            let raw = u32::try_from(index).ok()?;
            (index < self.dae.storage.$($field).+.len()).then(|| $id::from_raw(raw))
        })+
    };
}

macro_rules! view_getters {
    (
        $(const fn $const_name:ident -> $const_return:ty = |$const_view:ident| $const_body:expr;)*
        $(fn $name:ident -> $return:ty = |$view:ident| $body:expr;)*
    ) => {
        $(pub const fn $const_name(self) -> $const_return {
            let $const_view = self;
            $const_body
        })*

        $(pub fn $name(self) -> $return {
            let $view = self;
            $body
        })*
    };
}

macro_rules! raw_id_slice_view {
    ($view:ident => $id:ident) => {
        #[derive(Clone, Copy)]
        pub struct $view<'dae> {
            raw: &'dae [u32],
            marker: PhantomData<&'dae mut &'dae ()>,
        }

        impl<'dae> $view<'dae> {
            view_getters! {
                const fn len -> usize = |view| view.raw.len();
                const fn is_empty -> bool = |view| view.raw.is_empty();
            }

            pub fn get(self, index: usize) -> Option<$id<'dae>> {
                self.raw.get(index).copied().map($id::from_raw)
            }

            pub fn iter(self) -> impl ExactSizeIterator<Item = $id<'dae>> {
                self.raw.iter().copied().map($id::from_raw)
            }
        }
    };
}

impl<'dae> DaeView<'dae> {
    pub fn predefined_string_declaration(self) -> Option<rumoca_core::DefId> {
        self.dae.storage.predefined_string_declaration
    }

    /// Returns one exact source span that can own a whole-model diagnostic.
    ///
    /// This is intentionally optional: an empty, source-free DAE has no
    /// provenance to invent. Consumers must emit an explicitly unspanned
    /// diagnostic for that case.
    pub fn responsible_span(self) -> Option<Span> {
        self.dae
            .storage
            .variables
            .first()
            .map(|variable| variable.declaration.span())
            .or_else(|| {
                self.dae
                    .storage
                    .expressions
                    .provenance
                    .first()
                    .map(|provenance| provenance.span())
            })
            .or_else(|| {
                self.dae
                    .storage
                    .value_type_provenance
                    .first()
                    .map(|provenance| provenance.span())
            })
            .or_else(|| {
                self.dae
                    .storage
                    .functions
                    .first()
                    .map(|function| function.declaration.span())
            })
            .or_else(|| {
                self.dae
                    .storage
                    .domains
                    .first()
                    .map(|domain| domain.provenance.span())
            })
    }

    storage_count_accessors! {
        expression_count => expressions.nodes,
        variable_count => variables,
        domain_count => domains,
        value_type_count => value_types,
        function_count => functions,
        continuous_equation_count => continuous_equations,
        continuous_owner_count => continuous_equation_owners,
        continuous_family_count => continuous_families,
        initialization_family_count => initialization_families,
        initialization_equation_count => initialization_equations,
        initialization_owner_count => initialization_equation_owners,
        initial_discrete_value_count => initial_discrete_values,
        initial_parameter_value_count => initial_parameter_values,
        discrete_real_equation_count => discrete_real_equations,
        discrete_value_owner_count => discrete_value_owners,
        model_event_transaction_count => model_event_transactions,
        relation_count => relations,
        condition_count => conditions,
        root_count => roots,
        structured_root_count => structured_roots,
        time_event_count => time_events,
        event_action_count => event_actions,
        clock_count => clocks,
        clock_ownership_count => clock_ownerships,
        previous_value_count => previous_values,
        terminal_count => terminals,
        delay_count => delays,
    }

    storage_id_accessors! {
        domain_id => (DomainId, domains),
        value_type_id => (ValueTypeId, value_types),
        expression_id => (ExprId, expressions.nodes),
        function_id => (FunctionId, functions),
        variable_id => (VariableId, variables),
        discrete_value_owner_id => (DiscreteValueOwnerId, discrete_value_owners),
        model_event_transaction_id => (ModelEventTransactionId, model_event_transactions),
        relation_id => (RelationId, relations),
        condition_id => (ConditionId, conditions),
        root_id => (RootId, roots),
        structured_root_id => (StructuredRootId, structured_roots),
        time_event_id => (TimeEventId, time_events),
        event_action_id => (EventActionId, event_actions),
        clock_id => (ClockId, clocks),
        clock_ownership_id => (ClockOwnershipId, clock_ownerships),
        previous_id => (PreviousId, previous_values),
        terminal_id => (TerminalId, terminals),
        delay_id => (DelayId, delays),
    }

    pub fn domain(self, id: DomainId<'dae>) -> Option<DomainView<'dae>> {
        Some(DomainView {
            entry: self.dae.storage.domains.get(id.index() as usize)?,
            marker: PhantomData,
        })
    }

    pub fn value_type(self, id: ValueTypeId<'dae>) -> Option<&'dae ValueType> {
        self.dae.storage.value_types.get(id.index() as usize)
    }

    pub fn record_field(
        self,
        id: ValueTypeId<'dae>,
        ordinal: usize,
    ) -> Option<(&'dae VarName, ValueTypeId<'dae>)> {
        let value_type = self.value_type(id)?;
        Some((
            value_type.record_field_name(ordinal)?,
            ValueTypeId::from_raw(value_type.record_field_type(ordinal)?),
        ))
    }

    /// Return the one certified element-major packing layout for a record
    /// field, including compact outer record-array dimensions.
    pub fn record_field_layout(
        self,
        id: ValueTypeId<'dae>,
        ordinal: usize,
    ) -> Option<RecordFieldLayout> {
        let record = self.value_type(id)?;
        if !record.is_record() {
            return None;
        }
        let outer_count = checked_extent_product(record.dimensions())?;
        let prefixes = self
            .dae
            .storage
            .record_field_prefixes
            .get(id.index() as usize)?
            .as_deref()?;
        let field_offset = *prefixes.get(ordinal)?;
        let field_width = prefixes.get(ordinal + 1)? - field_offset;
        let record_width = *prefixes.last()?;
        outer_count.checked_mul(record_width)?;
        outer_count.checked_mul(field_width)?;
        Some(RecordFieldLayout {
            outer_count,
            record_width,
            field_offset,
            field_width,
        })
    }

    /// Number of scalar lanes one value of this type occupies once packed.
    ///
    /// This is `ValueType::scalar_count` for every non-record type. A record
    /// has no scalar count of its own, so consumers that must lay one out in a
    /// scalar execution buffer, such as a loop-carried tuple, use the packed
    /// width of its fields instead.
    pub fn packed_scalar_count(self, id: ValueTypeId<'dae>) -> Option<usize> {
        self.packed_value_count(id)
    }

    fn packed_value_count(self, id: ValueTypeId<'dae>) -> Option<usize> {
        self.dae
            .storage
            .packed_value_counts
            .get(id.index() as usize)
            .copied()?
    }

    pub fn value_type_provenance(self, id: ValueTypeId<'dae>) -> Option<DaeProvenance> {
        self.dae
            .storage
            .value_type_provenance
            .get(id.index() as usize)
            .copied()
    }

    pub fn effective_flat_type(self, id: ValueTypeId<'dae>) -> Option<TypeId> {
        self.dae
            .storage
            .flat_type_ids
            .get(id.index() as usize)
            .copied()
            .flatten()
    }

    pub fn function(self, id: FunctionId<'dae>) -> Option<FunctionView<'dae>> {
        Some(FunctionView {
            dae: self.dae,
            id,
            entry: self.dae.storage.functions.get(id.index() as usize)?,
        })
    }

    pub fn function_definition(
        self,
        id: FunctionDefinitionId<'dae>,
    ) -> Option<FunctionDefinitionView<'dae>> {
        let entry = self
            .dae
            .storage
            .functions
            .get(id.function().index() as usize)?
            .definitions
            .get(id.ordinal() as usize)?;
        Some(FunctionDefinitionView { id, entry })
    }

    pub fn function_fold(self, id: FunctionFoldId<'dae>) -> Option<FunctionFoldView<'dae>> {
        let function = self
            .dae
            .storage
            .functions
            .get(id.function().index() as usize)?;
        let raw = *function.folds.get(id.ordinal() as usize)?;
        let entry = self.dae.storage.function_folds.get(raw as usize)?;
        (entry.function == id.function().index() && entry.ordinal == id.ordinal()).then_some(
            FunctionFoldView {
                dae: self.dae,
                id,
                entry,
                marker: PhantomData,
            },
        )
    }

    pub fn variable_declaration(self, id: VariableId<'dae>) -> Option<DaeProvenance> {
        self.dae
            .storage
            .variables
            .get(id.index() as usize)
            .map(|variable| variable.declaration)
    }

    pub fn variable(self, id: VariableId<'dae>) -> Option<VariableView<'dae>> {
        let value_type = self
            .dae
            .storage
            .variables
            .get(id.index() as usize)?
            .value_type;
        Some(VariableView {
            id,
            entry: self.dae.storage.variables.get(id.index() as usize)?,
            value_type_id: ValueTypeId::from_raw(value_type),
            value_type: self.dae.storage.value_types.get(value_type as usize)?,
            marker: PhantomData,
        })
    }

    pub fn variables(
        self,
    ) -> impl ExactSizeIterator<Item = (VariableId<'dae>, VariableView<'dae>)> {
        (0..self.variable_count()).map(move |index| {
            let id = self
                .variable_id(index)
                .expect("finalized dense variable index has a u32 identity");
            let variable = self
                .variable(id)
                .expect("finalized dense variable identity resolves");
            (id, variable)
        })
    }

    /// The channels a simulation trace of this model must record: every scalar
    /// of each source (not generated) variable whose role is State or Output,
    /// by this model's own scalar naming.
    pub fn required_trace_channels(self) -> Vec<String> {
        self.variables()
            .filter(|(_, variable)| {
                matches!(variable.role(), VariableRole::State | VariableRole::Output)
                    && variable.origin() == VariableOrigin::Source
            })
            .flat_map(|(_, variable)| variable.scalar_names())
            .collect()
    }

    #[inline]
    pub fn expression(self, id: ExprId<'dae>) -> Option<ExpressionView<'dae>> {
        let index = id.index() as usize;
        Some(ExpressionView {
            dae: self.dae,
            node: self.dae.storage.expressions.nodes.get(index)?,
            provenance: *self.dae.storage.expressions.provenance.get(index)?,
            variability: *self.dae.storage.expressions.variability.get(index)?,
            binder_domain: *self.dae.storage.expressions.binder_domains.get(index)?,
            function_scope: *self.dae.storage.expressions.function_scopes.get(index)?,
            value_type_id: ValueTypeId::from_raw(
                *self.dae.storage.expressions.value_types.get(index)?,
            ),
            value_type: self
                .dae
                .storage
                .value_types
                .get(*self.dae.storage.expressions.value_types.get(index)? as usize)?,
        })
    }

    pub fn continuous_equation(self, index: usize) -> Option<ResidualEquationView<'dae>> {
        Some(residual_equation_view(
            self.dae.storage.continuous_equations.get(index)?,
        ))
    }

    pub fn continuous_owner(self, index: usize) -> Option<ContinuousOwnerView<'dae>> {
        #[cfg(test)]
        scalar_owner_tests::OWNER_VIEWS.with(|count| count.set(count.get() + 1));
        Some(
            match self.dae.storage.continuous_equation_owners.get(index)?.kind {
                EquationOwnerKind::Residual(raw) => ContinuousOwnerView::Residual {
                    id: ContinuousEquationId::from_raw(raw),
                    equation: self.continuous_equation(raw as usize)?,
                },
                EquationOwnerKind::Structured(raw) => ContinuousOwnerView::Structured {
                    id: ContinuousFamilyId::from_raw(raw),
                    family: self.continuous_family(raw as usize)?,
                },
            },
        )
    }

    pub fn continuous_owners(self) -> impl ExactSizeIterator<Item = ContinuousOwnerView<'dae>> {
        (0..self.continuous_owner_count()).map(move |index| {
            self.continuous_owner(index)
                .expect("finalized continuous owner resolves")
        })
    }

    /// Resolve a scalar row in O(log owners), without expanding structured domains.
    pub fn continuous_owner_for_scalar_row(
        self,
        scalar_row: usize,
    ) -> Option<ContinuousOwnerView<'dae>> {
        let index = self
            .dae
            .storage
            .continuous_equation_owners
            .partition_point(|owner| owner.scalar_row_end <= scalar_row);
        self.continuous_owner(index)
    }

    pub fn continuous_family(self, index: usize) -> Option<StructuredFamilyView<'dae>> {
        self.structured_family(self.dae.storage.continuous_families.get(index)?)
    }

    pub fn initialization_family(self, index: usize) -> Option<StructuredFamilyView<'dae>> {
        self.structured_family(self.dae.storage.initialization_families.get(index)?)
    }

    pub fn initialization_equation(self, index: usize) -> Option<ResidualEquationView<'dae>> {
        Some(residual_equation_view(
            self.dae.storage.initialization_equations.get(index)?,
        ))
    }

    pub fn initialization_owner(self, index: usize) -> Option<InitializationOwnerView<'dae>> {
        Some(
            match self
                .dae
                .storage
                .initialization_equation_owners
                .get(index)?
                .kind
            {
                EquationOwnerKind::Residual(raw) => InitializationOwnerView::Residual {
                    id: InitializationEquationId::from_raw(raw),
                    equation: self.initialization_equation(raw as usize)?,
                },
                EquationOwnerKind::Structured(raw) => InitializationOwnerView::Structured {
                    id: InitializationFamilyId::from_raw(raw),
                    family: self.initialization_family(raw as usize)?,
                },
            },
        )
    }

    pub fn initialization_owners(
        self,
    ) -> impl ExactSizeIterator<Item = InitializationOwnerView<'dae>> {
        (0..self.initialization_owner_count()).map(move |index| {
            self.initialization_owner(index)
                .expect("finalized initialization owner resolves")
        })
    }

    /// Borrow every finalized B.1c target in owner insertion order.
    ///
    /// The aggregate owns one packed target slice; construction appends complete
    /// owner ranges atomically, so iteration carries checked target identities
    /// without recovering owners through optional ordinal lookups.
    pub fn discrete_value_targets(self) -> crate::DiscreteValueTargets<'dae> {
        crate::DiscreteValueTargets {
            raw: &self.dae.storage.discrete_value_targets,
            marker: PhantomData,
        }
    }

    pub fn discrete_value_target_indices(
        self,
        target: crate::DiscreteValueTarget<'dae>,
    ) -> Option<Vec<i64>> {
        let offset = target.scalar_selection()?;
        let variable = self.variable(target.variable().into())?;
        crate::discrete_values::selection_indices(variable.value_type().dimensions(), offset)
    }

    pub fn discrete_value_owner(
        self,
        id: DiscreteValueOwnerId<'dae>,
    ) -> Option<DiscreteValueOwnerView<'dae>> {
        let entry = self
            .dae
            .storage
            .discrete_value_owners
            .get(id.index() as usize)?;
        Some(DiscreteValueOwnerView {
            targets: crate::DiscreteValueTargets {
                raw: self
                    .dae
                    .storage
                    .discrete_value_targets
                    .get(entry.targets.indices())?,
                marker: PhantomData,
            },
            branches: crate::DiscreteValueBranches {
                entries: self
                    .dae
                    .storage
                    .discrete_value_branches
                    .get(entry.branches.indices())?,
                values: &self.dae.storage.discrete_value_branch_values,
                value_provenance: &self.dae.storage.discrete_value_branch_value_provenance,
                marker: PhantomData,
            },
            structure: entry
                .structure
                .map(|structure| crate::StructuredDiscreteValueView {
                    domain: DomainId::from_raw(structure.domain),
                    scalar_view: structure.scalar_view,
                    scalar_rows: structure.scalar_rows,
                }),
            observed: entry.observed,
            provenance: entry.provenance,
        })
    }

    pub fn discrete_value_definition_count(self) -> usize {
        self.dae
            .storage
            .discrete_value_owners
            .iter()
            .map(|owner| owner.targets.len as usize)
            .sum()
    }

    pub fn periodic_clock(
        self,
        id: crate::PeriodicClockId<'dae>,
    ) -> &'dae rumoca_core::PeriodicClockSchedule {
        let entry = &self.dae.storage.clocks[id.index() as usize];
        let crate::clocks::ClockKind::Periodic(lattice) = &entry.kind else {
            unreachable!("PeriodicClockId is minted only for periodic clocks");
        };
        lattice
    }

    pub fn delay(self, id: DelayId<'dae>) -> Option<DelayView<'dae>> {
        let entry = self.dae.storage.delays.get(id.index() as usize)?;
        let source = ExprId::from_raw(entry.source);
        let source_view = self.expression(source)?;
        let operation = match &entry.kind {
            DelayKind::ParameterDelay { delay_time } => DelayOperation::ParameterDelay {
                delay_time: positive_parameter_view(delay_time),
            },
            DelayKind::BoundedDelay {
                delay_time,
                delay_max,
            } => DelayOperation::BoundedDelay {
                delay_time: ExprId::from_raw(*delay_time),
                delay_max: positive_parameter_view(delay_max),
            },
        };
        Some(DelayView {
            source,
            operation,
            value_type: source_view.value_type(),
            variability: source_view.variability(),
            provenance: entry.provenance,
        })
    }

    pub fn source_text(self, provenance: DaeProvenance) -> Option<&'dae str> {
        source_text(&self.dae.source_map, provenance)
    }

    fn structured_family(
        self,
        entry: &'dae StructuredFamilyEntry,
    ) -> Option<StructuredFamilyView<'dae>> {
        Some(StructuredFamilyView {
            domain: DomainId::from_raw(entry.domain),
            scalar_view: entry.scalar_view,
            bodies: ExpressionOperands {
                raw: self
                    .dae
                    .storage
                    .equation_family_bodies
                    .get(entry.bodies.indices())?,
                marker: PhantomData,
            },
            scalar_rows: entry.scalar_rows,
            provenance: entry.provenance,
        })
    }
}

#[derive(Clone, Copy)]
pub struct VariableView<'dae> {
    id: VariableId<'dae>,
    entry: &'dae VariableEntry,
    value_type_id: ValueTypeId<'dae>,
    value_type: &'dae ValueType,
    marker: PhantomData<&'dae mut &'dae ()>,
}

impl<'dae> VariableView<'dae> {
    view_getters! {
        const fn id -> VariableId<'dae> = |view| view.id;
        const fn role -> VariableRole = |view| view.entry.role;
        const fn variability -> ExpressionVariability = |view| view.entry.variability;
        const fn value_type -> &'dae ValueType = |view| view.value_type;
        const fn value_type_id -> ValueTypeId<'dae> = |view| view.value_type_id;
        const fn declaration -> DaeProvenance = |view| view.entry.declaration;
        fn name -> &'dae VarName = |view| &view.entry.name;
        fn component_reference -> Option<&'dae ComponentReference> =
            |view| view.attributes().component_ref.as_ref();
        fn binding -> Option<ExprId<'dae>> =
            |view| view.attributes().binding.map(ExprId::from_raw);
        fn start -> Option<ExprId<'dae>> =
            |view| view.attributes().start.map(ExprId::from_raw);
        fn start_confidences -> &'dae [Option<rumoca_core::StartConfidence>] =
            |view| view.attributes().start_confidence.as_slice();
        fn fixed -> Option<&'dae [bool]> = |view| view.attributes().fixed.as_deref();
        fn minimum -> Option<ExprId<'dae>> =
            |view| view.attributes().min.map(ExprId::from_raw);
        fn maximum -> Option<ExprId<'dae>> =
            |view| view.attributes().max.map(ExprId::from_raw);
        fn nominal -> Option<ExprId<'dae>> =
            |view| view.attributes().nominal.map(ExprId::from_raw);
        fn unit -> Option<&'dae str> = |view| view.attributes().unit.as_deref();
        fn display_unit -> Option<&'dae str> =
            |view| view.attributes().display_unit.as_deref();
        fn physical -> &'dae PhysicalAttributes = |view| &view.attributes().physical;
        fn state_select -> StateSelect = |view| view.attributes().state_select;
        fn description -> Option<&'dae str> =
            |view| view.attributes().description.as_deref();
        fn enumeration -> Option<&'dae rumoca_core::EnumerationDeclaration> =
            |view| view.attributes().enumeration.as_ref();
        fn causality -> VariableCausality = |view| view.attributes().causality;
        fn declared_causality -> DeclaredCausality =
            |view| view.attributes().declared_causality;
        fn is_tunable -> bool = |view| view.attributes().is_tunable;
        fn is_held -> bool = |view| view.attributes().is_held;
        fn is_evaluable -> bool = |view| view.attributes().evaluable;
        fn origin -> VariableOrigin = |view| view.attributes().origin;
    }

    /// The `fixed` attribute reduced to a single Boolean when every element
    /// agrees (MLS §4.8): `None` when the attribute is absent or the element
    /// values differ.
    pub fn fixed_uniform(self) -> Option<bool> {
        crate::model::uniform_fixed(self.fixed())
    }

    /// The `fixed` value that governs one scalar element (MLS §4.8, §4.8.6): a
    /// single stored value broadcasts over every element; an array indexes by
    /// element position.
    pub fn fixed_scalar(self, scalar: usize) -> Option<bool> {
        crate::model::scalar_fixed(self.fixed(), scalar)
    }

    /// How confident the start of one scalar element is as a guess (MLS
    /// §8.6.2), broadcast as `fixed` is; `None` when nothing writes a start.
    pub fn start_confidence(self, scalar: usize) -> Option<rumoca_core::StartConfidence> {
        match self.start_confidences() {
            [single] => *single,
            values => values.get(scalar).copied().flatten(),
        }
    }

    /// Whether any element is declared `fixed = true` (MLS §4.8.6): the
    /// declaration then contributes at least one stated initial value even when
    /// its elements disagree.
    pub fn fixed_any_true(self) -> bool {
        self.fixed()
            .is_some_and(|values| values.iter().any(|&value| value))
    }

    /// The `stateSelect` request of a continuous Real declaration, the only
    /// kind state selection ranks (MLS 3.7 §4.9.7.1); `None` for any other.
    pub fn continuous_state_select(self) -> Option<StateSelect> {
        (self.entry.variability == ExpressionVariability::Continuous
            && self.value_type.scalar_type() == ScalarType::Real)
            .then(|| self.state_select())
    }

    pub fn identity(self) -> VariableIdentity<'dae> {
        match self.entry.role {
            VariableRole::Parameter | VariableRole::Constant => {
                VariableIdentity::Parameter(ParameterId::from_raw(self.id.index()))
            }
            VariableRole::Input => VariableIdentity::Input(InputId::from_raw(self.id.index())),
            VariableRole::State => VariableIdentity::State(StateId::from_raw(self.id.index())),
            VariableRole::Algebraic | VariableRole::Output => {
                VariableIdentity::Algebraic(AlgebraicId::from_raw(self.id.index()))
            }
            VariableRole::DiscreteReal => {
                VariableIdentity::DiscreteReal(DiscreteRealId::from_raw(self.id.index()))
            }
            VariableRole::DiscreteValue => {
                VariableIdentity::DiscreteValue(DiscreteValueId::from_raw(self.id.index()))
            }
        }
    }

    pub fn scalar_count(self) -> usize {
        self.value_type
            .scalar_count()
            .expect("final DAE value type has a checked scalar capacity")
    }

    /// Spread a single evaluated attribute or binding value over this
    /// variable's scalars; see [`broadcast_scalar_values`].
    pub fn broadcast_values<T: Clone>(self, values: &mut Vec<T>) {
        broadcast_scalar_values(values, self.scalar_count());
    }

    /// Every scalar name of this declaration, in flat order.
    pub fn scalar_names(self) -> impl Iterator<Item = String> + 'dae {
        (0..self.scalar_count()).filter_map(move |scalar| self.scalar_name(scalar))
    }

    pub fn scalar_name(self, flat_index: usize) -> Option<String> {
        if self.value_type.is_record() {
            return None;
        }
        rumoca_core::scalar_component_name(
            self.entry.name.as_str(),
            self.value_type.dimensions(),
            flat_index,
        )
    }

    fn attributes(self) -> &'dae VariableAttributesWire {
        let Some(attributes) = &self.entry.attributes else {
            unreachable!("final DAE cannot contain an unfilled variable");
        };
        attributes
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum VariableIdentity<'dae> {
    Parameter(ParameterId<'dae>),
    Input(InputId<'dae>),
    State(StateId<'dae>),
    Algebraic(AlgebraicId<'dae>),
    DiscreteReal(DiscreteRealId<'dae>),
    DiscreteValue(DiscreteValueId<'dae>),
}

#[derive(Clone, Copy)]
pub struct FunctionView<'dae> {
    dae: &'dae Dae,
    id: FunctionId<'dae>,
    entry: &'dae FunctionEntry,
}

impl<'dae> FunctionView<'dae> {
    /// Exact operation interval issued by the function construction callback.
    /// Closed body expressions have no function value scope, but remain within
    /// this global construction suspension during checked reconstruction.
    pub fn construction_expression_range(self) -> std::ops::Range<u32> {
        self.entry.construction_start..self.entry.construction_end
    }

    pub fn derivatives(self) -> impl ExactSizeIterator<Item = FunctionDerivativeView<'dae>> {
        self.entry
            .derivatives
            .iter()
            .enumerate()
            .map(move |(ordinal, entry)| FunctionDerivativeView {
                source: self.id,
                ordinal: ordinal as u32,
                types: &self.dae.storage.value_types,
                parameters: &self.entry.parameters,
                results: &self.entry.results,
                entry,
            })
    }

    view_getters! {
        const fn id -> FunctionId<'dae> = |view| view.id;
        const fn declaration -> DaeProvenance = |view| view.entry.declaration;
        // `inline`: the MLS §18.3 `Inline`/`LateInline` request this
        // declaration wrote. A request, not a decision: a backend that can
        // substitute this body answers to it, and one that cannot ignores it,
        // because an annotation changes nothing about what the function means.
        const fn inline -> rumoca_core::InlineAnnotation = |view| view.entry.inline;
        // Parameter ordinals a call may pass without a value, increasing.
        fn absent_parameters -> &'dae [u32] = |view| &view.entry.absent_parameters;
        fn name -> &'dae VarName = |view| &view.entry.name;
        fn parameter_types -> ValueTypeOperands<'dae> = |view| ValueTypeOperands {
            raw: &view.entry.parameters,
            marker: PhantomData,
        };
        fn result_types -> ValueTypeOperands<'dae> = |view| ValueTypeOperands {
            raw: &view.entry.results,
            marker: PhantomData,
        };
        fn definition_count -> usize = |view| view.entry.definitions.len();
        fn fold_count -> usize = |view| view.entry.folds.len();
    }

    pub fn parameters(self) -> impl ExactSizeIterator<Item = FunctionParameterView<'dae>> {
        arena_walks::ArenaWalk::new(&self.entry.parameter_values).map(move |(ordinal, entry)| {
            FunctionParameterView {
                id: FunctionParameterId::from_raw(self.id.index(), ordinal),
                entry,
            }
        })
    }

    /// Result definitions of a Modelica body.
    ///
    /// An MLS §12.9 external body defines its outputs through its foreign
    /// interface rather than through DAE definitions, so this view is empty
    /// there and consumers must reach [`FunctionView::external`] instead of
    /// treating a missing definition as a value.
    pub fn result_values(self) -> FunctionDefinitionValues<'dae> {
        let definition = self
            .entry
            .definition
            .as_ref()
            .expect("final DAE cannot contain an undefined function");
        FunctionDefinitionValues {
            dae: self.dae,
            function: self.id,
            raw: definition.modelica().map_or(&[][..], |body| &body.results),
        }
    }

    /// The checked MLS §12.9 external interface, when this function has one.
    pub fn external(self) -> Option<ExternalFunctionView<'dae>> {
        self.entry
            .definition
            .as_ref()
            .expect("final DAE cannot contain an undefined function")
            .external()
            .map(|entry| ExternalFunctionView {
                function: self.id,
                entry,
            })
    }

    /// Whether this function is defined by a foreign body rather than Modelica.
    pub fn is_external(self) -> bool {
        self.external().is_some()
    }

    pub fn definition_id(self, index: usize) -> Option<FunctionDefinitionId<'dae>> {
        let ordinal = u32::try_from(index).ok()?;
        (index < self.entry.definitions.len())
            .then(|| FunctionDefinitionId::from_raw(self.id.index(), ordinal))
    }

    pub fn fold_id(self, index: usize) -> Option<FunctionFoldId<'dae>> {
        self.entry
            .folds
            .get(index)
            .and_then(|_| u32::try_from(index).ok())
            .map(|ordinal| FunctionFoldId::from_raw(self.id.index(), ordinal))
    }

    pub fn values(self) -> impl ExactSizeIterator<Item = FunctionValueView<'dae>> {
        arena_walks::ArenaWalk::new(&self.entry.values).map(move |(ordinal, entry)| {
            FunctionValueView {
                id: FunctionValueId::from_raw(self.id.index(), ordinal),
                entry,
            }
        })
    }

    /// Ordered Modelica body statements; empty for an external interface.
    pub fn statements(self) -> FunctionStatements<'dae> {
        let definition = self
            .entry
            .definition
            .as_ref()
            .expect("final DAE cannot contain an undefined function");
        FunctionStatements {
            dae: self.dae,
            function: self.id,
            statements: definition
                .modelica()
                .map_or(&[][..], |body| &body.statements),
            next: 0,
        }
    }
}

/// Read-only view of one checked MLS §12.9 external function interface.
#[derive(Clone, Copy)]
pub struct ExternalFunctionView<'dae> {
    function: FunctionId<'dae>,
    entry: &'dae ExternalBodyEntry,
}

impl<'dae> ExternalFunctionView<'dae> {
    view_getters! {
        const fn purity -> FunctionPurity = |view| view.entry.purity;
        const fn language -> ExternalLanguage = |view| view.entry.language;
        fn symbol -> &'dae VarName = |view| &view.entry.symbol;
        fn linkage -> &'dae ExternalLinkage = |view| &view.entry.linkage;
        fn argument_count -> usize = |view| view.entry.arguments.len();
    }

    /// The SPEC_0040 DAE-C30 compiler-defined body construction proved this
    /// interface matches, if any.
    pub fn native_body(self) -> Option<NativeBodyView<'dae>> {
        self.entry
            .native
            .as_ref()
            .map(|binding| NativeBodyView { binding })
    }

    /// A MAT reader whose declared external interface was checked at construction.
    pub const fn mat_read(self) -> Option<rumoca_core::foreign_read::MatRead> {
        self.entry.mat_read
    }

    /// Output bound by the MLS §12.9 `output = symbol(...)` return form.
    pub fn result(self) -> Option<FunctionValueId<'dae>> {
        self.entry
            .result
            .map(|value| FunctionValueId::from_raw(self.function.index(), value))
    }

    /// Ordered ABI arguments in declaration order.
    pub fn arguments(self) -> impl ExactSizeIterator<Item = ExternalArgumentView<'dae>> {
        let function = self.function;
        self.entry
            .arguments
            .iter()
            .map(move |argument| match argument {
                ExternalArgumentEntry::Input(expression) => {
                    ExternalArgumentView::Input(ExprId::from_raw(*expression))
                }
                ExternalArgumentEntry::Output(value) => ExternalArgumentView::Output(
                    FunctionValueId::from_raw(function.index(), *value),
                ),
            })
    }
}

/// Read-only view of one proven SPEC_0040 DAE-C30 native body binding.
#[derive(Clone, Copy)]
pub struct NativeBodyView<'dae> {
    binding: &'dae NativeBodyBinding,
}

impl<'dae> NativeBodyView<'dae> {
    pub const fn body(self) -> rumoca_core::native_body::NativeBody {
        self.binding.body
    }

    /// The argument expression each catalog input reads, in interface order;
    /// each is closed over the function's own parameters.
    pub fn inputs(self) -> impl ExactSizeIterator<Item = ExprId<'dae>> {
        self.binding.inputs.iter().map(|raw| ExprId::from_raw(*raw))
    }

    /// The function result position each catalog output writes, in interface
    /// order.
    pub fn results(self) -> &'dae [u32] {
        &self.binding.results
    }
}

/// One ordered ABI argument position of an external interface.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum ExternalArgumentView<'dae> {
    Input(ExprId<'dae>),
    Output(FunctionValueId<'dae>),
}

#[derive(Clone, Copy)]
pub struct FunctionParameterView<'dae> {
    id: FunctionParameterId<'dae>,
    entry: &'dae FunctionParameterEntry,
}

impl<'dae> FunctionParameterView<'dae> {
    view_getters! {
        const fn id -> FunctionParameterId<'dae> = |view| view.id;
        const fn value_type -> ValueTypeId<'dae> =
            |view| ValueTypeId::from_raw(view.entry.value_type);
        const fn declaration -> DaeProvenance = |view| view.entry.declaration;
        fn name -> &'dae VarName = |view| &view.entry.name;
    }
}

#[derive(Clone, Copy)]
pub struct FunctionValueView<'dae> {
    id: FunctionValueId<'dae>,
    entry: &'dae FunctionValueEntry,
}

impl<'dae> FunctionValueView<'dae> {
    view_getters! {
        const fn id -> FunctionValueId<'dae> = |view| view.id;
        const fn value_type -> ValueTypeId<'dae> =
            |view| ValueTypeId::from_raw(view.entry.value_type);
        const fn role -> FunctionValueRole = |view| view.entry.role;
        const fn declaration -> DaeProvenance = |view| view.entry.declaration;
        fn name -> &'dae VarName = |view| &view.entry.name;
    }
}

#[derive(Clone, Copy)]
pub struct FunctionDefinitionView<'dae> {
    id: FunctionDefinitionId<'dae>,
    entry: &'dae FunctionDefinitionEntry,
}

impl<'dae> FunctionDefinitionView<'dae> {
    view_getters! {
        const fn id -> FunctionDefinitionId<'dae> = |view| view.id;
        const fn target -> FunctionValueId<'dae> = |view| FunctionValueId::from_raw(
            view.id.function().index(),
            view.entry.target,
        );
        const fn rhs -> ExprId<'dae> = |view| ExprId::from_raw(view.entry.rhs);
        const fn provenance -> DaeProvenance = |view| view.entry.provenance;
    }
}

#[derive(Clone, Copy)]
pub struct FunctionDefinitionValues<'dae> {
    dae: &'dae Dae,
    function: FunctionId<'dae>,
    raw: &'dae [u32],
}

impl<'dae> FunctionDefinitionValues<'dae> {
    view_getters! {
        const fn len -> usize = |view| view.raw.len();
        const fn is_empty -> bool = |view| view.raw.is_empty();
    }

    pub fn get(self, index: usize) -> Option<FunctionDefinitionView<'dae>> {
        self.raw
            .get(index)
            .copied()
            .map(|raw| function_definition_view(self.dae, self.function, raw))
    }

    pub fn iter(self) -> impl ExactSizeIterator<Item = FunctionDefinitionView<'dae>> {
        self.raw
            .iter()
            .copied()
            .map(move |raw| function_definition_view(self.dae, self.function, raw))
    }

    pub fn rhs(self, index: usize) -> Option<ExprId<'dae>> {
        self.get(index).map(FunctionDefinitionView::rhs)
    }

    pub fn rhs_iter(self) -> impl ExactSizeIterator<Item = ExprId<'dae>> {
        self.iter().map(FunctionDefinitionView::rhs)
    }
}

pub(super) fn function_definition_view<'dae>(
    dae: &'dae Dae,
    function: FunctionId<'dae>,
    ordinal: u32,
) -> FunctionDefinitionView<'dae> {
    let id = FunctionDefinitionId::from_raw(function.index(), ordinal);
    DaeView {
        dae,
        marker: PhantomData,
    }
    .function_definition(id)
    .expect("final DAE definition identity resolves")
}

#[derive(Clone)]
pub struct FunctionStatements<'dae> {
    dae: &'dae Dae,
    function: FunctionId<'dae>,
    statements: &'dae [FunctionStatementWire],
    next: usize,
}

impl<'dae> FunctionStatements<'dae> {
    pub(super) const fn new(
        dae: &'dae Dae,
        function: FunctionId<'dae>,
        statements: &'dae [FunctionStatementWire],
    ) -> Self {
        Self {
            dae,
            function,
            statements,
            next: 0,
        }
    }
}

impl<'dae> Iterator for FunctionStatements<'dae> {
    type Item = FunctionStatementView<'dae>;

    fn next(&mut self) -> Option<Self::Item> {
        let statement = self.statements.get(self.next)?;
        self.next += 1;
        Some(FunctionStatementView::from_wire(
            self.dae,
            self.function,
            statement,
        ))
    }

    fn size_hint(&self) -> (usize, Option<usize>) {
        let remaining = self.statements.len() - self.next;
        (remaining, Some(remaining))
    }
}

impl ExactSizeIterator for FunctionStatements<'_> {}

#[derive(Clone, Copy)]
pub struct FunctionFoldView<'dae> {
    pub(super) dae: &'dae Dae,
    pub(super) id: FunctionFoldId<'dae>,
    pub(super) entry: &'dae FunctionFoldEntry,
    pub(super) marker: PhantomData<&'dae mut &'dae ()>,
}

impl<'dae> FunctionFoldView<'dae> {
    view_getters! {
        const fn id -> FunctionFoldId<'dae> = |view| view.id;
        const fn domain -> DomainId<'dae> = |view| DomainId::from_raw(view.entry.domain);
        const fn provenance -> DaeProvenance = |view| view.entry.provenance;
        fn initial_values -> FunctionDefinitionValues<'dae> = |view| FunctionDefinitionValues {
            dae: view.dae,
            function: view.id.function(),
            raw: &view.entry.initial_definitions,
        };
        fn parameter_values -> FunctionDefinitionValues<'dae> = |view| FunctionDefinitionValues {
            dae: view.dae,
            function: view.id.function(),
            raw: &view.entry.parameter_definitions,
        };
        fn update_values -> FunctionDefinitionValues<'dae> = |view| FunctionDefinitionValues {
            dae: view.dae,
            function: view.id.function(),
            raw: &view.entry.update_definitions,
        };
        fn output_values -> FunctionDefinitionValues<'dae> = |view| FunctionDefinitionValues {
            dae: view.dae,
            function: view.id.function(),
            raw: &view.entry.output_definitions,
        };
    }

    /// The Boolean predicate a bounded `while` fold evaluates on its carried
    /// state before each pass; the first false value ends the fold.
    pub fn continuation(self) -> Option<ExprId<'dae>> {
        self.entry.continuation.map(ExprId::from_raw)
    }

    pub fn targets(self) -> impl ExactSizeIterator<Item = FunctionValueId<'dae>> {
        self.entry
            .targets
            .iter()
            .copied()
            .map(move |target| FunctionValueId::from_raw(self.entry.function, target))
    }

    pub fn iteration_locals(self) -> impl ExactSizeIterator<Item = FunctionValueId<'dae>> {
        self.entry
            .iteration_locals
            .iter()
            .copied()
            .map(move |target| FunctionValueId::from_raw(self.entry.function, target))
    }
}

raw_id_slice_view!(ValueTypeOperands => ValueTypeId);

#[derive(Clone, Copy)]
pub struct DomainView<'dae> {
    entry: &'dae DomainEntry,
    marker: PhantomData<&'dae mut &'dae ()>,
}

impl<'dae> DomainView<'dae> {
    view_getters! {
        const fn scalar_count -> u32 = |view| view.entry.scalar_count;
        const fn provenance -> DaeProvenance = |view| view.entry.provenance;
        fn parent -> Option<DomainId<'dae>> =
            |view| view.entry.parent.map(DomainId::from_raw);
        fn structured -> &'dae StructuredIndexDomain = |view| &view.entry.domain;
        fn extents -> &'dae [u32] = |view| &view.entry.extents;
    }
}

#[derive(Clone, Copy)]
pub struct ExpressionView<'dae> {
    dae: &'dae Dae,
    node: &'dae ExprNode,
    provenance: DaeProvenance,
    variability: ExpressionVariability,
    binder_domain: Option<u32>,
    function_scope: Option<u32>,
    value_type_id: ValueTypeId<'dae>,
    value_type: &'dae ValueType,
}

impl<'dae> ExpressionView<'dae> {
    /// The source call and selected link that constructed a supplied derivative.
    pub fn call_derivative(self) -> Option<(ExprId<'dae>, FunctionDerivativeId<'dae>)> {
        let ExprNode::Call {
            derivative: Some((source, ordinal)),
            ..
        } = self.node
        else {
            return None;
        };
        let ExprNode::Call { function, .. } = self.dae.storage.expressions.nodes[*source as usize]
        else {
            unreachable!("a differentiated call has a checked earlier source")
        };
        Some((
            ExprId::from_raw(*source),
            FunctionDerivativeId::from_raw(function, *ordinal),
        ))
    }

    view_getters! {
        const fn provenance -> DaeProvenance = |view| view.provenance;
        const fn value_type -> &'dae ValueType = |view| view.value_type;
        const fn value_type_id -> ValueTypeId<'dae> = |view| view.value_type_id;
        const fn variability -> ExpressionVariability = |view| view.variability;
        fn binder_domain -> Option<DomainId<'dae>> =
            |view| view.binder_domain.map(DomainId::from_raw);
        fn function_scope -> Option<FunctionId<'dae>> =
            |view| view.function_scope.map(FunctionId::from_raw);
    }

    pub fn kind(self) -> ExpressionKind {
        match self.node {
            ExprNode::Literal(_) => ExpressionKind::Literal,
            ExprNode::Coordinate(_) => ExpressionKind::Coordinate,
            ExprNode::Unary { .. } => ExpressionKind::Unary,
            ExprNode::Binary { .. } => ExpressionKind::Binary,
            ExprNode::Conditional { .. } => ExpressionKind::Conditional,
            ExprNode::Array { .. } => ExpressionKind::Array,
            ExprNode::Record { .. } => ExpressionKind::Record,
            ExprNode::Field { .. } => ExpressionKind::Field,
            ExprNode::PassAssigned { .. } => ExpressionKind::PassAssigned,
            ExprNode::AssignedParameter { .. } => ExpressionKind::AssignedParameter,
            ExprNode::Range { .. } => ExpressionKind::Range,
            ExprNode::Comprehension { .. } => ExpressionKind::Comprehension,
            ExprNode::Index { .. } => ExpressionKind::Index,
            ExprNode::ArrayUpdate { .. } => ExpressionKind::ArrayUpdate,
            ExprNode::Builtin { .. } => ExpressionKind::Builtin,
            ExprNode::Call { .. } => ExpressionKind::Call,
            ExprNode::StringConversion { .. } => ExpressionKind::StringConversion,
            ExprNode::FunctionValue { .. } => ExpressionKind::FunctionValue,
            ExprNode::FunctionFoldParameter { .. } => ExpressionKind::FunctionFoldParameter,
            ExprNode::FunctionFoldOutput { .. } => ExpressionKind::FunctionFoldOutput,
            ExprNode::FunctionConditionalOutput { .. } => ExpressionKind::FunctionConditionalOutput,
            ExprNode::ClockTransfer { .. } => ExpressionKind::ClockTransfer,
        }
    }

    #[inline]
    pub fn operation(self) -> ExpressionOperation<'dae> {
        match self.node {
            ExprNode::Literal(_)
            | ExprNode::Coordinate(_)
            | ExprNode::Unary { .. }
            | ExprNode::Binary { .. } => self.primitive_operation(),
            ExprNode::Conditional { .. }
            | ExprNode::Array { .. }
            | ExprNode::Record { .. }
            | ExprNode::Field { .. }
            | ExprNode::PassAssigned { .. }
            | ExprNode::AssignedParameter { .. }
            | ExprNode::Range { .. }
            | ExprNode::Comprehension { .. } => self.aggregate_operation(),
            ExprNode::Index { .. }
            | ExprNode::ArrayUpdate { .. }
            | ExprNode::Builtin { .. }
            | ExprNode::Call { .. }
            | ExprNode::StringConversion { .. } => self.application_operation(),
            ExprNode::ClockTransfer { .. } => self.application_operation(),
            ExprNode::FunctionValue { .. }
            | ExprNode::FunctionFoldParameter { .. }
            | ExprNode::FunctionFoldOutput { .. }
            | ExprNode::FunctionConditionalOutput { .. } => self.function_operation(),
        }
    }

    fn primitive_operation(self) -> ExpressionOperation<'dae> {
        match self.node {
            ExprNode::Literal(value) => ExpressionOperation::Literal(value),
            ExprNode::Coordinate(coordinate) => {
                ExpressionOperation::Coordinate(coordinate_view(*coordinate))
            }
            ExprNode::Unary { operator, operand } => ExpressionOperation::Unary {
                operator: *operator,
                operand: ExprId::from_raw(*operand),
            },
            ExprNode::Binary { operator, lhs, rhs } => ExpressionOperation::Binary {
                operator: *operator,
                lhs: ExprId::from_raw(*lhs),
                rhs: ExprId::from_raw(*rhs),
            },
            _ => unreachable!("expression operation family is selected from its checked node"),
        }
    }

    fn aggregate_operation(self) -> ExpressionOperation<'dae> {
        match self.node {
            ExprNode::Conditional { operands } => {
                ExpressionOperation::Conditional(self.expression_operands(*operands))
            }
            ExprNode::Array { operands } => {
                ExpressionOperation::Array(self.expression_operands(*operands))
            }
            ExprNode::Record { operands } => {
                ExpressionOperation::Record(self.expression_operands(*operands))
            }
            ExprNode::Field { base, field } => ExpressionOperation::Field {
                base: ExprId::from_raw(*base),
                field: *field,
            },
            ExprNode::PassAssigned { operand } => ExpressionOperation::PassAssigned {
                operand: ExprId::from_raw(*operand),
            },
            ExprNode::AssignedParameter {
                function,
                ordinal,
                checked,
            } => ExpressionOperation::AssignedParameter {
                parameter: FunctionParameterId::from_raw(*function, *ordinal),
                checked: *checked,
            },
            ExprNode::Range {
                start,
                explicit_step,
                stop,
            } => ExpressionOperation::Range(RangeView {
                dae: self.dae,
                start: *start,
                explicit_step: *explicit_step,
                stop: *stop,
            }),
            ExprNode::Comprehension { domain, body } => ExpressionOperation::Comprehension {
                domain: DomainId::from_raw(*domain),
                body: ExprId::from_raw(*body),
            },
            _ => unreachable!("expression operation family is selected from its checked node"),
        }
    }

    fn application_operation(self) -> ExpressionOperation<'dae> {
        match self.node {
            ExprNode::Index { base, subscripts } => ExpressionOperation::Index {
                base: ExprId::from_raw(*base),
                subscripts: self.subscripts(*subscripts),
            },
            ExprNode::ArrayUpdate {
                base,
                value,
                subscripts,
            } => ExpressionOperation::ArrayUpdate {
                base: ExprId::from_raw(*base),
                value: ExprId::from_raw(*value),
                subscripts: self.subscripts(*subscripts),
            },
            ExprNode::Builtin { builtin, operands } => ExpressionOperation::Builtin {
                builtin: *builtin,
                arguments: self.expression_operands(*operands),
            },
            ExprNode::Call {
                owner,
                function,
                output,
                operands,
                ..
            } => ExpressionOperation::Call {
                owner: ExprId::from_raw(*owner),
                function: FunctionId::from_raw(*function),
                output: *output,
                arguments: self.expression_operands(*operands),
            },
            ExprNode::StringConversion {
                declaration,
                value,
                minimum_length,
                left_justified,
                significant_digits,
                format,
            } => ExpressionOperation::StringConversion {
                declaration: *declaration,
                value: ExprId::from_raw(*value),
                format: match format {
                    Some(format) => StringConversionFormatView::Format {
                        value: ExprId::from_raw(*format),
                    },
                    None => StringConversionFormatView::Options {
                        minimum_length: minimum_length.map(ExprId::from_raw),
                        left_justified: left_justified.map(ExprId::from_raw),
                        significant_digits: significant_digits.map(ExprId::from_raw),
                    },
                },
            },
            ExprNode::ClockTransfer {
                kind,
                source,
                source_clock,
                target_clock,
            } => ExpressionOperation::ClockTransfer {
                kind: *kind,
                source: ExprId::from_raw(*source),
                source_clock: ClockId::from_raw(*source_clock),
                target_clock: ClockId::from_raw(*target_clock),
            },
            _ => unreachable!("expression operation family is selected from its checked node"),
        }
    }

    fn function_operation(self) -> ExpressionOperation<'dae> {
        match self.node {
            ExprNode::FunctionConditionalOutput {
                function,
                conditional,
                value,
                definition_ordinal,
            } => ExpressionOperation::FunctionConditionalOutput {
                conditional: FunctionConditionalId::from_raw(*function, *conditional),
                value: FunctionValueId::from_raw(*function, *value),
                definition: function_definition_view(
                    self.dae,
                    FunctionId::from_raw(*function),
                    *definition_ordinal,
                ),
            },
            ExprNode::FunctionValue {
                function,
                value,
                definition_ordinal,
            } => ExpressionOperation::FunctionValue {
                value: FunctionValueId::from_raw(*function, *value),
                definition: function_definition_view(
                    self.dae,
                    FunctionId::from_raw(*function),
                    *definition_ordinal,
                ),
            },
            ExprNode::FunctionFoldParameter {
                function,
                fold,
                carried,
                definition_ordinal,
            } => ExpressionOperation::FunctionFoldParameter {
                fold: FunctionFoldId::from_raw(*function, *fold),
                carried: *carried,
                definition: function_definition_view(
                    self.dae,
                    FunctionId::from_raw(*function),
                    *definition_ordinal,
                ),
            },
            ExprNode::FunctionFoldOutput {
                function,
                fold,
                carried,
                definition_ordinal,
            } => ExpressionOperation::FunctionFoldOutput {
                fold: FunctionFoldId::from_raw(*function, *fold),
                carried: *carried,
                definition: function_definition_view(
                    self.dae,
                    FunctionId::from_raw(*function),
                    *definition_ordinal,
                ),
            },
            _ => unreachable!("expression operation family is selected from its checked node"),
        }
    }

    pub fn variable_coordinate(self) -> Option<VariableId<'dae>> {
        match self.node {
            ExprNode::Coordinate(
                Coordinate::Parameter(variable)
                | Coordinate::Input(variable)
                | Coordinate::State(variable)
                | Coordinate::Derivative(variable)
                | Coordinate::Algebraic(variable)
                | Coordinate::DiscreteReal(variable)
                | Coordinate::DiscreteValue(variable)
                | Coordinate::PreDiscreteReal(variable)
                | Coordinate::PreDiscreteValue(variable)
                | Coordinate::PreState(variable)
                | Coordinate::PreAlgebraic(variable),
            ) => Some(VariableId::from_raw(*variable)),
            _ => None,
        }
    }

    fn expression_operands(
        self,
        range: crate::expression::OperandRange,
    ) -> ExpressionOperands<'dae> {
        let Some(raw) = self.dae.storage.expressions.operands.get(range.indices()) else {
            unreachable!("final DAE cannot contain an invalid expression operand range");
        };
        ExpressionOperands {
            raw,
            marker: PhantomData,
        }
    }

    fn subscripts(self, range: crate::expression::OperandRange) -> SubscriptsView<'dae> {
        let Some(raw) = self.dae.storage.expressions.subscripts.get(range.indices()) else {
            unreachable!("final DAE cannot contain an invalid subscript range");
        };
        SubscriptsView {
            raw,
            marker: PhantomData,
        }
    }
}

raw_id_slice_view!(ExpressionOperands => ExprId);

#[derive(Clone, Copy)]
pub struct SubscriptsView<'dae> {
    raw: &'dae [crate::expression::PackedSubscript],
    marker: PhantomData<&'dae mut &'dae ()>,
}

impl<'dae> SubscriptsView<'dae> {
    view_getters! {
        const fn len -> usize = |view| view.raw.len();
        const fn is_empty -> bool = |view| view.raw.is_empty();
    }

    pub fn get(self, index: usize) -> Option<SubscriptView<'dae>> {
        self.raw.get(index).map(subscript_view)
    }

    pub fn iter(self) -> impl ExactSizeIterator<Item = SubscriptView<'dae>> {
        self.raw.iter().map(subscript_view)
    }
}

fn subscript_view(subscript: &crate::expression::PackedSubscript) -> SubscriptView<'_> {
    match subscript.kind {
        crate::expression::PackedSubscriptKind::Index(expression) => SubscriptView::Index {
            expression: ExprId::from_raw(expression),
            provenance: subscript.provenance,
        },
        crate::expression::PackedSubscriptKind::Whole => SubscriptView::Whole {
            provenance: subscript.provenance,
        },
        crate::expression::PackedSubscriptKind::Slice(expression) => SubscriptView::Slice {
            expression: ExprId::from_raw(expression),
            provenance: subscript.provenance,
        },
    }
}

#[derive(Debug, Clone, Copy)]
pub enum SubscriptView<'dae> {
    Index {
        expression: ExprId<'dae>,
        provenance: DaeProvenance,
    },
    Whole {
        provenance: DaeProvenance,
    },
    Slice {
        expression: ExprId<'dae>,
        provenance: DaeProvenance,
    },
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum CoordinateView<'dae> {
    Parameter(ParameterId<'dae>),
    Input(InputId<'dae>),
    State(StateId<'dae>),
    Derivative(StateId<'dae>),
    Algebraic(AlgebraicId<'dae>),
    DiscreteReal(DiscreteRealId<'dae>),
    DiscreteValue(DiscreteValueId<'dae>),
    PreDiscreteReal(DiscreteRealId<'dae>),
    PreDiscreteValue(DiscreteValueId<'dae>),
    /// `pre()` of a continuous state: its left limit at event entry.
    PreState(StateId<'dae>),
    /// `pre()` of a continuous algebraic/output: its left limit at event entry.
    PreAlgebraic(AlgebraicId<'dae>),
    Time,
    ClockInterval(crate::PeriodicClockId<'dae>),
    Condition(ConditionId<'dae>),
    Delay(crate::DelayId<'dae>),
    Previous(crate::PreviousId<'dae>),
    Terminal(crate::TerminalId<'dae>),
    Binder(DomainBinderId<'dae>),
    FunctionParameter(FunctionParameterId<'dae>),
}

#[derive(Clone, Copy)]
pub struct RangeBoundView<'dae> {
    id: ExprId<'dae>,
    value: i64,
    provenance: DaeProvenance,
}

impl<'dae> RangeBoundView<'dae> {
    view_getters! {
        const fn expression -> ExprId<'dae> = |view| view.id;
        const fn value -> i64 = |view| view.value;
        const fn provenance -> DaeProvenance = |view| view.provenance;
    }
}

/// The coordinates of a unit-stride range, `first..=last` ascending, and
/// whether the range runs from `last` down to `first`.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct UnitInterval {
    pub first: i64,
    pub last: i64,
    pub reversed: bool,
}

impl UnitInterval {
    /// The range's first coordinate in its own order.
    pub const fn start(self) -> i64 {
        if self.reversed { self.last } else { self.first }
    }

    /// Whether the interval is non-empty and lies inside `1..=extent`.
    pub fn within(self, extent: u32) -> bool {
        1 <= self.first && self.first <= self.last && self.last <= i64::from(extent)
    }

    /// Whether `coordinate` is one of the interval's coordinates.
    pub const fn contains(self, coordinate: i64) -> bool {
        self.first <= coordinate && coordinate <= self.last
    }
}

#[derive(Clone, Copy)]
pub struct RangeView<'dae> {
    dae: &'dae Dae,
    start: u32,
    explicit_step: Option<u32>,
    stop: u32,
}

impl<'dae> RangeView<'dae> {
    pub fn start(self) -> RangeBoundView<'dae> {
        self.bound(self.start)
    }

    pub fn explicit_step(self) -> Option<RangeBoundView<'dae>> {
        self.explicit_step.map(|step| self.bound(step))
    }

    pub fn stop(self) -> RangeBoundView<'dae> {
        self.bound(self.stop)
    }

    pub fn effective_step(self) -> i64 {
        self.explicit_step().map_or(1, |step| step.value())
    }

    /// The coordinates a unit-stride range names, as one interval: the
    /// checked fact both lowering routes read a slice's region from.
    ///
    /// `None` for a stride other than 1 or -1. An empty range is an interval
    /// with `first > last`, which contains no coordinate. The interval says
    /// nothing about the declared extent; a caller that writes through it
    /// still owes the bounds check.
    pub fn unit_interval(self) -> Option<UnitInterval> {
        let (start, stop) = (self.start().value(), self.stop().value());
        let reversed = match self.effective_step() {
            1 => false,
            -1 => true,
            _ => return None,
        };
        let (first, last) = if reversed {
            (stop, start)
        } else {
            (start, stop)
        };
        Some(UnitInterval {
            first,
            last,
            reversed,
        })
    }

    fn bound(self, raw: u32) -> RangeBoundView<'dae> {
        let id = ExprId::from_raw(raw);
        let node = self
            .dae
            .storage
            .expressions
            .nodes
            .get(raw as usize)
            .expect("checked range bound resolves");
        let ExprNode::Literal(DaeLiteral::Integer(value)) = node else {
            unreachable!("checked range bounds are literal Integer expressions")
        };
        let provenance = self.dae.storage.expressions.provenance[raw as usize];
        RangeBoundView {
            id,
            value: *value,
            provenance,
        }
    }
}

#[derive(Clone, Copy)]
pub enum ExpressionOperation<'dae> {
    FunctionConditionalOutput {
        conditional: FunctionConditionalId<'dae>,
        value: FunctionValueId<'dae>,
        definition: FunctionDefinitionView<'dae>,
    },
    Literal(&'dae DaeLiteral),
    Coordinate(CoordinateView<'dae>),
    Unary {
        operator: crate::UnaryOperator,
        operand: ExprId<'dae>,
    },
    Binary {
        operator: BinaryOperator,
        lhs: ExprId<'dae>,
        rhs: ExprId<'dae>,
    },
    Conditional(ExpressionOperands<'dae>),
    Array(ExpressionOperands<'dae>),
    Record(ExpressionOperands<'dae>),
    Field {
        base: ExprId<'dae>,
        field: u32,
    },
    /// The operand's value or its absence, forwarded unchecked to a call
    /// argument whose parameter may arrive absent.
    PassAssigned {
        operand: ExprId<'dae>,
    },
    /// A parameter that may arrive absent: its checked read, or its value
    /// or absence forwarded to a call argument.
    AssignedParameter {
        parameter: FunctionParameterId<'dae>,
        checked: bool,
    },
    Range(RangeView<'dae>),
    Comprehension {
        domain: DomainId<'dae>,
        body: ExprId<'dae>,
    },
    Index {
        base: ExprId<'dae>,
        subscripts: SubscriptsView<'dae>,
    },
    ArrayUpdate {
        base: ExprId<'dae>,
        value: ExprId<'dae>,
        subscripts: SubscriptsView<'dae>,
    },
    Builtin {
        builtin: crate::PureBuiltin,
        arguments: ExpressionOperands<'dae>,
    },
    Call {
        owner: ExprId<'dae>,
        function: FunctionId<'dae>,
        output: u32,
        arguments: ExpressionOperands<'dae>,
    },
    StringConversion {
        declaration: rumoca_core::DefId,
        value: ExprId<'dae>,
        format: StringConversionFormatView<'dae>,
    },
    ClockTransfer {
        kind: crate::ClockTransferKind,
        source: ExprId<'dae>,
        source_clock: ClockId<'dae>,
        target_clock: ClockId<'dae>,
    },
    FunctionValue {
        value: FunctionValueId<'dae>,
        definition: FunctionDefinitionView<'dae>,
    },
    FunctionFoldParameter {
        fold: FunctionFoldId<'dae>,
        carried: u32,
        definition: FunctionDefinitionView<'dae>,
    },
    FunctionFoldOutput {
        fold: FunctionFoldId<'dae>,
        carried: u32,
        definition: FunctionDefinitionView<'dae>,
    },
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum StringConversionFormatView<'dae> {
    Options {
        minimum_length: Option<ExprId<'dae>>,
        left_justified: Option<ExprId<'dae>>,
        significant_digits: Option<ExprId<'dae>>,
    },
    Format {
        value: ExprId<'dae>,
    },
}

fn coordinate_view<'dae>(coordinate: Coordinate) -> CoordinateView<'dae> {
    match coordinate {
        Coordinate::Parameter(raw) => CoordinateView::Parameter(ParameterId::from_raw(raw)),
        Coordinate::Input(raw) => CoordinateView::Input(InputId::from_raw(raw)),
        Coordinate::State(raw) => CoordinateView::State(StateId::from_raw(raw)),
        Coordinate::Derivative(raw) => CoordinateView::Derivative(StateId::from_raw(raw)),
        Coordinate::Algebraic(raw) => CoordinateView::Algebraic(AlgebraicId::from_raw(raw)),
        Coordinate::DiscreteReal(raw) => {
            CoordinateView::DiscreteReal(DiscreteRealId::from_raw(raw))
        }
        Coordinate::DiscreteValue(raw) => {
            CoordinateView::DiscreteValue(DiscreteValueId::from_raw(raw))
        }
        Coordinate::PreDiscreteReal(raw) => {
            CoordinateView::PreDiscreteReal(DiscreteRealId::from_raw(raw))
        }
        Coordinate::PreDiscreteValue(raw) => {
            CoordinateView::PreDiscreteValue(DiscreteValueId::from_raw(raw))
        }
        Coordinate::PreState(raw) => CoordinateView::PreState(StateId::from_raw(raw)),
        Coordinate::PreAlgebraic(raw) => CoordinateView::PreAlgebraic(AlgebraicId::from_raw(raw)),
        Coordinate::Time => CoordinateView::Time,
        Coordinate::ClockInterval(raw) => {
            CoordinateView::ClockInterval(crate::PeriodicClockId::from_raw(raw))
        }
        Coordinate::Condition(raw) => CoordinateView::Condition(ConditionId::from_raw(raw)),
        Coordinate::Delay(raw) => CoordinateView::Delay(crate::DelayId::from_raw(raw)),
        Coordinate::Previous(raw) => CoordinateView::Previous(crate::PreviousId::from_raw(raw)),
        Coordinate::Terminal(raw) => CoordinateView::Terminal(crate::TerminalId::from_raw(raw)),
        Coordinate::Binder { domain, ordinal } => {
            CoordinateView::Binder(DomainBinderId::from_raw(domain, ordinal))
        }
        Coordinate::FunctionParameter { function, ordinal } => {
            CoordinateView::FunctionParameter(FunctionParameterId::from_raw(function, ordinal))
        }
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum ExpressionKind {
    FunctionConditionalOutput,
    Literal,
    Coordinate,
    Unary,
    Binary,
    Conditional,
    Array,
    Record,
    Field,
    PassAssigned,
    AssignedParameter,
    Range,
    Comprehension,
    Index,
    ArrayUpdate,
    Builtin,
    Call,
    StringConversion,
    FunctionValue,
    FunctionFoldParameter,
    FunctionFoldOutput,
    ClockTransfer,
}

#[derive(Clone, Copy)]
pub struct ResidualEquationView<'dae> {
    residual: ExprId<'dae>,
    provenance: DaeProvenance,
    occurrence: Option<rumoca_core::ComponentOccurrence>,
}

#[derive(Clone, Copy)]
pub struct StructuredFamilyView<'dae> {
    domain: DomainId<'dae>,
    scalar_view: rumoca_core::ComprehensionScalarView,
    bodies: ExpressionOperands<'dae>,
    scalar_rows: u32,
    provenance: DaeProvenance,
}

#[derive(Clone, Copy)]
pub enum ContinuousOwnerView<'dae> {
    Residual {
        id: ContinuousEquationId<'dae>,
        equation: ResidualEquationView<'dae>,
    },
    Structured {
        id: ContinuousFamilyId<'dae>,
        family: StructuredFamilyView<'dae>,
    },
}

#[derive(Clone, Copy)]
pub enum InitializationOwnerView<'dae> {
    Residual {
        id: InitializationEquationId<'dae>,
        equation: ResidualEquationView<'dae>,
    },
    Structured {
        id: InitializationFamilyId<'dae>,
        family: StructuredFamilyView<'dae>,
    },
}

impl<'dae> StructuredFamilyView<'dae> {
    view_getters! {
        const fn domain -> DomainId<'dae> = |view| view.domain;
        const fn scalar_view -> rumoca_core::ComprehensionScalarView =
            |view| view.scalar_view;
        const fn bodies -> ExpressionOperands<'dae> = |view| view.bodies;
        const fn scalar_rows -> u32 = |view| view.scalar_rows;
        const fn provenance -> DaeProvenance = |view| view.provenance;
    }
}

impl<'dae> ResidualEquationView<'dae> {
    view_getters! {
        const fn residual -> ExprId<'dae> = |view| view.residual;
        const fn provenance -> DaeProvenance = |view| view.provenance;
        const fn occurrence -> Option<rumoca_core::ComponentOccurrence> = |view| view.occurrence;
    }
}

fn residual_equation_view(entry: &ResidualEquationEntry) -> ResidualEquationView<'_> {
    ResidualEquationView {
        residual: ExprId::from_raw(entry.residual),
        provenance: entry.provenance,
        occurrence: entry.occurrence,
    }
}

fn positive_parameter_view(entry: &PositiveParameterEntry) -> PositiveParameterView<'_> {
    PositiveParameterView {
        expression: ExprId::from_raw(entry.expression),
        value: entry.value,
        provenance: entry.provenance,
    }
}

/// Spread one evaluated value over `scalar_count` scalars.
///
/// A scalar attribute of a type applies to every element of an array of that
/// type (MLS §4.9, §10.1), so one value covers the whole array, including the
/// empty element set of a zero-size array (MLS §10.3.1). Any other length is
/// left for the caller's shape check.
pub fn broadcast_scalar_values<T: Clone>(values: &mut Vec<T>, scalar_count: usize) {
    if values.len() == 1 && scalar_count != 1 {
        let value = values[0].clone();
        values.clear();
        values.resize(scalar_count, value);
    }
}
