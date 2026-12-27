mod arena;
mod array_nodes;
mod assigned_carry;
mod call_nodes;
mod clock_nodes;
mod derivative_calls;
mod derived_facts;
mod function_facts;
mod function_nodes;
mod leaf_nodes;
mod nodes;
mod operator_nodes;
mod record_nodes;
mod string_conversion;
mod subscript_nodes;
mod target_nodes;
mod type_rules;
mod value_types;

use rumoca_core::Span;
use serde::{Deserialize, Serialize};

use crate::model::{FunctionReadSet, Storage, checked_u32, invalid_arity, unknown};
use crate::temporal::{DelayEntry, DelayKind};
use crate::{
    AlgebraicId, ClockId, ClockTransferKind, DaeConstructionError, DaeProvenance, DelayCoordinate,
    DelayId, DiscreteRealId, DiscreteValueId, DomainBinderId, DomainId, ExprId,
    FunctionConditionalId, FunctionDefinitionId, FunctionFoldId, FunctionId, FunctionParameterId,
    FunctionValueId, InputId, ParameterId, PeriodicClockId, PositiveParameter, StateId,
    ValueTypeId,
};
use derived_facts::{
    common_type, definition_type, max_variability, merge_binder_domain, merged_binder_domain,
};
use function_facts::{FunctionCallFact, node_function_facts};
use function_nodes::function_fold_entry;
pub(crate) use type_rules::QuotientScope;
pub(crate) use type_rules::range_extent;
use type_rules::{
    binary_result, builtin_result, common_value_type, type_mismatch, validate_runtime_quotient,
    validate_static_quotient, validate_subscript,
};

pub(crate) use arena::{ExpressionArenaStorage, FrozenExpressionArenaStorage, OperandRange};
pub(crate) use assigned_carry::carries_assigned_state;
pub(crate) use function_nodes::{
    insert_function_conditional_output, insert_function_fold_output,
    insert_function_fold_parameter, insert_function_value_use,
};
pub use nodes::{BinaryOperator, CoordinateInput, PureBuiltin, UnaryOperator};
pub(crate) use nodes::{Coordinate, ExprNode, PackedSubscript, PackedSubscriptKind};
pub use string_conversion::StringConversionFormatInput;
pub use subscript_nodes::Subscript;
pub(crate) use value_types::RecordFieldType;
pub use value_types::{DaeLiteral, ExpressionVariability, ScalarType, ValueType};

/// Non-owning access to the one DAE-wide expression arena.
pub struct Expressions<'storage, 'dae> {
    pub(crate) source_map: &'storage rumoca_core::SourceMap,
    pub(crate) storage: &'storage mut Storage,
    pub(crate) marker: std::marker::PhantomData<&'dae mut &'dae ()>,
}

impl<'storage, 'dae> Expressions<'storage, 'dae> {
    /// Read the constructor-derived type of an expression already owned by
    /// this aggregate.
    pub fn value_type(
        &self,
        expression: ExprId<'dae>,
        provenance: DaeProvenance,
    ) -> Result<ValueType, DaeConstructionError> {
        Ok(self.storage.expr_type(expression, provenance)?.clone())
    }

    /// Read the constructor-derived variability of an expression already
    /// owned by this aggregate.
    pub fn variability(
        &self,
        expression: ExprId<'dae>,
        provenance: DaeProvenance,
    ) -> Result<ExpressionVariability, DaeConstructionError> {
        self.storage.expr_variability(expression, provenance)
    }

    /// Read the innermost compact domain whose binder the expression captures.
    pub fn binder_domain(
        &self,
        expression: ExprId<'dae>,
        provenance: DaeProvenance,
    ) -> Result<Option<DomainId<'dae>>, DaeConstructionError> {
        Ok(self
            .storage
            .expr_binder_domain(expression, provenance)?
            .map(DomainId::from_raw))
    }

    /// Ordinal of the field `field` declares in the record layout of `base`.
    ///
    /// The record layout is the authority on which fields a value declares and
    /// in what order, so callers project a named field without re-deriving the
    /// layout from their own source metadata. `None` means the value type is
    /// not a record or declares no such field; the caller owns that diagnostic.
    pub fn record_field_ordinal(
        &self,
        base: ExprId<'dae>,
        field: &rumoca_core::VarName,
        provenance: DaeProvenance,
    ) -> Result<Option<usize>, DaeConstructionError> {
        let record = self.storage.expr_type(base, provenance)?;
        Ok((0..record.record_field_count())
            .find(|ordinal| record.record_field_name(*ordinal) == Some(field)))
    }

    /// Recover one whole tensor from a canonical row-major family of scalar
    /// projections of that same tensor.
    ///
    /// This is deliberately an exact recognition operation, not a rewriting
    /// heuristic: every scalar must be a full-rank integer `Index` of one base,
    /// the coordinates must enumerate the claimed extents in row-major order,
    /// and the base must declare those exact extents. Partial, reordered,
    /// duplicate, or mixed-base families therefore return `None`.
    pub fn exact_row_major_projection_base(
        &self,
        scalars: &[ExprId<'dae>],
        extents: &[u32],
        provenance: DaeProvenance,
    ) -> Result<Option<ExprId<'dae>>, DaeConstructionError> {
        let Some(scalar_count) = extents
            .iter()
            .try_fold(1usize, |count, extent| count.checked_mul(*extent as usize))
        else {
            return Ok(None);
        };
        if extents.is_empty() || scalars.len() != scalar_count {
            return Ok(None);
        }
        let Some(ExprNode::Index {
            base: common_base, ..
        }) = scalars
            .first()
            .and_then(|scalar| self.storage.expressions.nodes.get(scalar.index() as usize))
        else {
            return Ok(None);
        };
        let base = ExprId::from_raw(*common_base);
        if self.storage.expr_type(base, provenance)?.dimensions() != extents {
            return Ok(None);
        }
        for (linear, scalar) in scalars.iter().copied().enumerate() {
            if !is_row_major_projection(
                self.storage,
                scalar,
                *common_base,
                extents,
                scalar_count,
                linear,
            ) {
                return Ok(None);
            }
        }
        Ok(Some(base))
    }

    /// Select the exact provenance for the single node inserted next.
    pub fn at<'scope>(&'scope mut self, provenance: DaeProvenance) -> ExpressionAt<'scope, 'dae> {
        ExpressionAt {
            source_map: self.source_map,
            storage: self.storage,
            provenance,
            marker: std::marker::PhantomData,
        }
    }
}

/// True when `scalar` is exactly the full-rank integer `Index` of `base` that
/// sits at row-major position `linear` inside `extents`.
///
/// Every failure is a plain `false`: the caller owns the single
/// "this family is not an exact projection" answer, so this helper never
/// invents a diagnostic of its own.
fn is_row_major_projection(
    storage: &Storage,
    scalar: ExprId<'_>,
    base: u32,
    extents: &[u32],
    scalar_count: usize,
    linear: usize,
) -> bool {
    let Some(ExprNode::Index {
        base: scalar_base,
        subscripts,
    }) = storage.expressions.nodes.get(scalar.index() as usize)
    else {
        return false;
    };
    if *scalar_base != base || subscripts.len as usize != extents.len() {
        return false;
    }
    let mut stride = scalar_count;
    for (subscript, extent) in storage.expressions.subscripts[subscripts.indices()]
        .iter()
        .zip(extents)
    {
        stride /= *extent as usize;
        let expected = ((linear / stride) % *extent as usize) as i64 + 1;
        let PackedSubscriptKind::Index(index) = subscript.kind else {
            return false;
        };
        if !matches!(
            storage.expressions.nodes.get(index as usize),
            Some(ExprNode::Literal(DaeLiteral::Integer(found))) if *found == expected
        ) {
            return false;
        }
    }
    true
}

/// Inline node-construction scope selected by [`Expressions::at`].
pub struct ExpressionAt<'storage, 'dae> {
    source_map: &'storage rumoca_core::SourceMap,
    storage: &'storage mut Storage,
    provenance: DaeProvenance,
    marker: std::marker::PhantomData<&'dae mut &'dae ()>,
}

impl<'dae> ExpressionAt<'_, 'dae> {
    fn insert(
        mut self,
        node: ExprNode,
        ty: ValueTypeId<'dae>,
        variability: ExpressionVariability,
        binder_domain: Option<u32>,
    ) -> Result<ExprId<'dae>, DaeConstructionError> {
        self.insert_borrowed(node, ty, variability, binder_domain)
    }

    fn insert_borrowed(
        &mut self,
        node: ExprNode,
        ty: ValueTypeId<'dae>,
        variability: ExpressionVariability,
        binder_domain: Option<u32>,
    ) -> Result<ExprId<'dae>, DaeConstructionError> {
        let (id, facts) = self.prepare_insertion(&node, ty, variability, binder_domain)?;
        Ok(ExprId::from_raw(self.storage.expressions.push(
            id,
            node,
            facts,
            self.provenance,
        )))
    }

    fn prepare_insertion(
        &mut self,
        node: &ExprNode,
        ty: ValueTypeId<'dae>,
        variability: ExpressionVariability,
        binder_domain: Option<u32>,
    ) -> Result<(u32, ExpressionInsertionFacts), DaeConstructionError> {
        crate::model::check_provenance(self.source_map, self.provenance)?;
        let id = checked_u32(
            self.storage.expressions.nodes.len(),
            "expression arena",
            self.provenance,
        )?;
        let function_facts = node_function_facts(self.storage, node, self.provenance)?;
        let runtime_fill = matches!(
            node,
            ExprNode::Builtin {
                builtin: PureBuiltin::Fill,
                ..
            }
        ) && self
            .storage
            .value_type_at(ty.index(), self.provenance)?
            .runtime_axes()
            .is_some();
        if runtime_fill && function_facts.scope.is_none() {
            return Err(DaeConstructionError::InvalidArrayExtent {
                span: self.provenance.span(),
            });
        }
        assigned_carry::check_carried_operands(self.storage, node, self.provenance)?;
        let accepts_runtime_tensor = matches!(
            node,
            ExprNode::Record { .. }
                | ExprNode::Call { .. }
                | ExprNode::Index { .. }
                | ExprNode::ArrayUpdate { .. }
                | ExprNode::Builtin {
                    builtin: PureBuiltin::Size | PureBuiltin::Sum,
                    ..
                }
        );
        let mut visible = Ok(());
        node.for_each_child(&self.storage.expressions, |child| {
            if visible.is_ok() {
                visible = self.validate_expression_child(child, accepts_runtime_tensor);
            }
        });
        visible?;
        let binder_domain = match self.storage.active_model_arm {
            Some(arm) => {
                let guard = self.storage.model_arms[arm as usize].guard;
                merge_binder_domain(
                    self.storage,
                    binder_domain,
                    self.storage.expressions.binder_domains[guard as usize],
                    self.provenance,
                )?
            }
            None => binder_domain,
        };
        Ok((
            id,
            ExpressionInsertionFacts {
                value_type: ty.index(),
                variability,
                binder_domain,
                function_scope: function_facts.scope,
                function_illegal_coordinate: function_facts.illegal_coordinate,
                function_read_set: function_facts.read_set,
                function_latest_call: function_facts.latest_call,
                model_arm_scope: self.storage.active_model_arm,
                model_conditional_owner: self.storage.closing_model_conditional,
            },
        ))
    }

    fn validate_expression_child(
        &self,
        child: u32,
        accepts_runtime_tensor: bool,
    ) -> Result<(), DaeConstructionError> {
        self.storage
            .expect_model_arm_visible(child, self.provenance)?;
        let value_type = self
            .storage
            .expr_type(ExprId::from_raw(child), self.provenance)?;
        if !accepts_runtime_tensor && value_type.runtime_axes().is_some() {
            return Err(DaeConstructionError::ShapeMismatch {
                span: self.provenance.span(),
            });
        }
        Ok(())
    }

    fn commit_insertion(
        self,
        id: u32,
        node: ExprNode,
        facts: ExpressionInsertionFacts,
    ) -> ExprId<'dae> {
        ExprId::from_raw(
            self.storage
                .expressions
                .push(id, node, facts, self.provenance),
        )
    }
}

/// Per-node facts committed together with the node itself, owned by
/// [`ExpressionAt`] so no other module can fabricate arena rows.
struct ExpressionInsertionFacts {
    model_conditional_owner: Option<u32>,
    model_arm_scope: Option<u32>,
    value_type: u32,
    variability: ExpressionVariability,
    binder_domain: Option<u32>,
    function_scope: Option<u32>,
    function_illegal_coordinate: Option<u32>,
    function_read_set: FunctionReadSet,
    function_latest_call: Option<FunctionCallFact>,
}

impl ExpressionArenaStorage {
    /// Raw arena row insertion, reachable only through
    /// [`ExpressionAt::commit_insertion`].
    fn push(
        &mut self,
        id: u32,
        node: ExprNode,
        facts: ExpressionInsertionFacts,
        provenance: DaeProvenance,
    ) -> u32 {
        debug_assert_eq!(usize::try_from(id).ok(), Some(self.nodes.len()));
        self.nodes.push(node);
        self.provenance.push(provenance);
        self.value_types.push(facts.value_type);
        self.variability.push(facts.variability);
        self.binder_domains.push(facts.binder_domain);
        self.function_scopes.push(facts.function_scope);
        self.function_illegal_coordinates
            .push(facts.function_illegal_coordinate);
        self.function_read_sets.push(facts.function_read_set);
        self.function_latest_calls.push(facts.function_latest_call);
        self.model_arm_scopes.push(facts.model_arm_scope);
        self.model_conditional_owners
            .push(facts.model_conditional_owner);
        debug_assert_eq!(self.nodes.len(), self.provenance.len());
        debug_assert_eq!(self.nodes.len(), self.value_types.len());
        debug_assert_eq!(self.nodes.len(), self.variability.len());
        debug_assert_eq!(self.nodes.len(), self.binder_domains.len());
        debug_assert_eq!(self.nodes.len(), self.function_scopes.len());
        debug_assert_eq!(self.nodes.len(), self.function_illegal_coordinates.len());
        debug_assert_eq!(self.nodes.len(), self.function_read_sets.len());
        debug_assert_eq!(self.nodes.len(), self.function_latest_calls.len());
        id
    }
}

pub(crate) fn source_text(
    source_map: &rumoca_core::SourceMap,
    provenance: DaeProvenance,
) -> Option<&str> {
    let span: Span = provenance.span();
    let (_, source) = source_map.get_source(span.source)?;
    source.get(span.start.0..span.end.0)
}
