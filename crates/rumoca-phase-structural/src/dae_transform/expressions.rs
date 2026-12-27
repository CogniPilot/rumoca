//! Translate every source expression into the rebuilt construction.
//!
//! [`ExpressionRebuilder`] memoizes by source ordinal, so a shared subgraph is
//! rebuilt once and every later reference resolves to the same target
//! identity. Coordinate translation is where the demotion becomes visible: a
//! derivative of the demoted state is not rebuilt as a coordinate at all but
//! replaced by the exact symbolic derivative of its definition, which
//! [`differentiation`](super::differentiation) supplies.

mod scoped_cache;

use rumoca_ir_dae as dae;

use scoped_cache::ScopedReconstructionCache;

use super::constraints::DifferentiationFacts;
use super::declarations::RebuiltDomain;
use super::differentiation::Derivative;
use super::functions::RebuiltFunction;
use super::temporal::RebuiltClock;
use super::variables::{ReservedVariable, TargetVariable};
use super::{DirectStateConstraint, StateDefinition};
use rumoca_eval_dae::FunctionCallContext;

pub(super) fn shaped_zero<'target>(
    target: &mut dae::Expressions<'_, 'target>,
    dimensions: &[u32],
    provenance: dae::DaeProvenance,
) -> Result<dae::ExprId<'target>, dae::DaeConstructionError> {
    if dimensions.is_empty() {
        return target.at(provenance).literal(dae::DaeLiteral::Real(0.0));
    }
    let extents = dimensions
        .iter()
        .map(|&extent| {
            target
                .at(provenance)
                .literal(dae::DaeLiteral::Integer(i64::from(extent)))
        })
        .collect::<Result<Vec<_>, _>>()?;
    target
        .at(provenance)
        .builtin(dae::PureBuiltin::Zeros, extents)
}

pub(super) struct ExpressionRebuilder<'source, 'borrow, 'storage, 'target> {
    pub(super) source: dae::DaeView<'source>,
    pub(super) target: &'borrow mut dae::Expressions<'storage, 'target>,
    types: &'borrow [dae::ValueTypeId<'target>],
    functions: &'borrow [RebuiltFunction<'target>],
    pub(super) variables: &'borrow [ReservedVariable<'target>],
    domains: &'borrow [RebuiltDomain<'target>],
    conditions: &'borrow [dae::ConditionId<'target>],
    clocks: &'borrow [RebuiltClock<'target>],
    previous: &'borrow [dae::PreviousId<'target>],
    terminals: &'borrow [dae::TerminalId<'target>],
    pub(super) facts: &'borrow DifferentiationFacts,
    pub(super) auxiliary_functions: &'borrow super::auxiliary_blocks::AuxiliaryFunctions<'target>,
    pub(super) auxiliary_expressions: std::collections::BTreeMap<
        (u32, u8, bool, Option<u32>),
        super::auxiliary_blocks::AuxiliaryExpression<'target>,
    >,
    pub(super) candidate: Option<DirectStateConstraint>,
    substitute_demoted_value: bool,
    pub(super) state_only_derivative: bool,
    /// Formal prolongation uses the same omission proof as its signature.
    pub(super) formal_products: Option<&'borrow mut rumoca_eval_dae::ZeroCoefficients<'source>>,
    pub(super) derivative_anchors: super::equalities::DerivativeAnchors,
    pub(super) function_context: FunctionCallContext<'source>,
    pub(super) scoped_cache: ScopedReconstructionCache<'source, 'target>,
    /// STRUCT-T10(b): source call nodes replaced by their substituted body.
    inline_calls: &'borrow [bool],
    /// SPEC_0043 §4: source expressions replaced by their literal values.
    literal_expressions:
        &'borrow [Option<std::sync::Arc<super::evaluable_parameters::FoldedValue>>],
    rebuilt: &'borrow mut [Option<dae::ExprId<'target>>],
    pub(super) transforming_model_arm: bool,
    /// The order the nearest enclosing `smooth` certifies for the operand
    /// being differentiated (MLS §3.7.5); `None` outside every `smooth`.
    pub(super) smooth_certificate: Option<u8>,
    /// Relations of formal derivatives that must own an event, with the site
    /// each is written at: the guard of a conditional differentiated past its
    /// `smooth` certificate, and the selection of a `min` or `max`.
    pub(super) event_relations: Vec<(dae::ExprId<'target>, rumoca_core::Span)>,
}

#[derive(Clone, Copy)]
pub(super) struct RebuiltBaseIdentities<'borrow, 'target> {
    pub(super) auxiliary_functions: &'borrow super::auxiliary_blocks::AuxiliaryFunctions<'target>,
    pub(super) types: &'borrow [dae::ValueTypeId<'target>],
    pub(super) variables: &'borrow [ReservedVariable<'target>],
    pub(super) domains: &'borrow [RebuiltDomain<'target>],
    pub(super) conditions: &'borrow [dae::ConditionId<'target>],
    pub(super) clocks: &'borrow [RebuiltClock<'target>],
    pub(super) previous: &'borrow [dae::PreviousId<'target>],
    pub(super) terminals: &'borrow [dae::TerminalId<'target>],
}

#[derive(Clone, Copy)]
pub(super) struct RebuiltIdentities<'borrow, 'target> {
    pub(super) base: RebuiltBaseIdentities<'borrow, 'target>,
    pub(super) functions: &'borrow [RebuiltFunction<'target>],
}

impl<'source, 'borrow, 'storage, 'target> ExpressionRebuilder<'source, 'borrow, 'storage, 'target> {
    pub(super) fn rebuilt_derivative(
        &self,
        source: dae::FunctionDerivativeId<'source>,
    ) -> dae::FunctionDerivativeId<'target> {
        self.functions[source.function().index() as usize].derivatives[source.ordinal() as usize]
    }

    pub(super) fn rebuild_call_value(
        &mut self,
        source_id: dae::ExprId<'source>,
        arguments: &[dae::ExprId<'target>],
        provenance: dae::DaeProvenance,
    ) -> Result<dae::ExprId<'target>, dae::DaeConstructionError> {
        let source = self.source.expression(source_id).expect("checked call");
        let dae::ExpressionOperation::Call {
            owner,
            function,
            output,
            ..
        } = source.operation()
        else {
            unreachable!("call reconstruction consumes a call")
        };
        if owner != source_id {
            let owner = self.rebuild_call_value(owner, arguments, provenance)?;
            return self.target.at(provenance).call_projection(
                owner,
                self.functions[function.index() as usize].id,
                output as usize,
                arguments.iter().copied(),
            );
        }
        if let Some((primal, link)) = source.call_derivative() {
            let dae::ExpressionOperation::Call {
                arguments: prefix, ..
            } = self.source.expression(primal).unwrap().operation()
            else {
                unreachable!("derivative origin is a checked call")
            };
            let primal = self.rebuild_call_value(primal, &arguments[..prefix.len()], provenance)?;
            let link = self.rebuilt_derivative(link);
            return self.target.at(provenance).differentiated_call(
                primal,
                link.ordinal(),
                arguments.iter().copied(),
            );
        }
        self.target.at(provenance).call(
            self.functions[function.index() as usize].id,
            output as usize,
            arguments.iter().copied(),
        )
    }

    pub(super) fn new(
        source: dae::DaeView<'source>,
        target: &'borrow mut dae::Expressions<'storage, 'target>,
        identities: RebuiltIdentities<'borrow, 'target>,
        facts: &'borrow DifferentiationFacts,
        candidate: Option<DirectStateConstraint>,
        rebuilt: &'borrow mut [Option<dae::ExprId<'target>>],
    ) -> Self {
        Self {
            source,
            target,
            types: identities.base.types,
            functions: identities.functions,
            variables: identities.base.variables,
            domains: identities.base.domains,
            conditions: identities.base.conditions,
            clocks: identities.base.clocks,
            previous: identities.base.previous,
            terminals: identities.base.terminals,
            facts,
            auxiliary_functions: identities.base.auxiliary_functions,
            auxiliary_expressions: std::collections::BTreeMap::new(),
            candidate,
            substitute_demoted_value: false,
            state_only_derivative: false,
            formal_products: None,
            derivative_anchors: Default::default(),
            function_context: FunctionCallContext::default(),
            scoped_cache: ScopedReconstructionCache::default(),
            inline_calls: &[],
            literal_expressions: &[],
            rebuilt,
            transforming_model_arm: false,
            smooth_certificate: None,
            event_relations: Vec::new(),
        }
    }

    /// Rebuild a retained manifold after a proved dummy-state demotion,
    /// substituting that state's exact value definition instead of exposing
    /// its new algebraic storage role at the Solve boundary.
    pub(super) fn substituting_demoted_value(mut self) -> Self {
        assert!(self.candidate.is_some());
        self.substitute_demoted_value = true;
        self
    }

    /// Replace the flagged source calls by their substituted bodies.
    pub(super) fn inlining_calls(mut self, inline_calls: &'borrow [bool]) -> Self {
        self.inline_calls = inline_calls;
        self
    }

    /// Replace the planned source expressions by their literal values.
    pub(super) fn replacing_literals(
        mut self,
        literal_expressions: &'borrow [Option<
            std::sync::Arc<super::evaluable_parameters::FoldedValue>,
        >],
    ) -> Self {
        self.literal_expressions = literal_expressions;
        self
    }

    pub(super) fn with_formal_derivatives(
        mut self,
        products: &'borrow mut rumoca_eval_dae::ZeroCoefficients<'source>,
    ) -> Self {
        assert!(self.candidate.is_none());
        self.formal_products = Some(products);
        self
    }

    pub(super) fn rebuild(
        &mut self,
        source_id: dae::ExprId<'source>,
    ) -> Result<dae::ExprId<'target>, dae::DaeConstructionError> {
        let source = self
            .source
            .expression(source_id)
            .expect("finalized expression identity resolves");
        let index = source_id.index() as usize;
        if self.transforming_model_arm {
            if let Some(value) = self.rebuilt[index]
                && self
                    .target
                    .model_arm_of(value, source.provenance())?
                    .is_none()
            {
                return Ok(value);
            }
            return self.rebuild_model_arm_value(source_id, source);
        }
        // A value first rebuilt inside an arm stays memoized for that arm and
        // its descendants; a use the arm cannot reach rebuilds it here.
        let memoized = self.rebuilt[index];
        if let Some(rebuilt) = memoized
            && self
                .target
                .model_arm_visible(rebuilt, source.provenance())?
        {
            return Ok(rebuilt);
        }
        if let Some(owner) = self.source.runtime_quotient_owner(source_id) {
            let provenance = self
                .source
                .expression(source_id)
                .expect("finalized quotient expression resolves")
                .provenance();
            return Err(dae::DaeConstructionError::IncompleteDefinition {
                kind: match owner.kind() {
                    dae::RuntimeQuotientOwnerKind::ModelEvent { .. }
                    | dae::RuntimeQuotientOwnerKind::StructuredModelEvent { .. } => {
                        "runtime quotient model owner replay"
                    }
                    dae::RuntimeQuotientOwnerKind::FunctionBody { .. } => {
                        "runtime quotient function owner replay"
                    }
                },
                index: source_id.index(),
                span: provenance.span(),
            });
        }
        let rebuilt = self.rebuild_value(source_id, source)?;
        if memoized.is_none()
            || self
                .target
                .model_arm_of(rebuilt, source.provenance())?
                .is_none()
        {
            self.rebuilt[index] = Some(rebuilt);
        }
        Ok(rebuilt)
    }

    fn rebuild_value(
        &mut self,
        source_id: dae::ExprId<'source>,
        source: dae::ExpressionView<'source>,
    ) -> Result<dae::ExprId<'target>, dae::DaeConstructionError> {
        let provenance = source.provenance();
        if let Some(value) = self
            .literal_expressions
            .get(source_id.index() as usize)
            .cloned()
            .flatten()
        {
            return super::evaluable_parameters::folded_literal(self.target, &value, provenance);
        }
        let value_type = self.types[source.value_type_id().index() as usize];
        self.rebuild_operation(source_id, source.operation(), provenance, value_type)
    }

    /// A source arm occurrence is rebuilt under the fresh issued arm; the
    /// global source mapping continues to name the original closed occurrence.
    fn rebuild_model_arm_value(
        &mut self,
        source_id: dae::ExprId<'source>,
        source: dae::ExpressionView<'source>,
    ) -> Result<dae::ExprId<'target>, dae::DaeConstructionError> {
        let key = self.scoped_reconstruction_key(source_id, 0, source.provenance());
        if let Some(value) = self.scoped_cache.model_values.get(&key).copied() {
            return Ok(value);
        }
        // A fresh arm cannot read an expression from its closed source arm.
        // Reuse the checked condition so a differentiated value observes the
        // same event side as its primal, including during root location.
        let value = if let Some(&condition) = self.facts.guarded_conditions.get(&source_id.index())
        {
            self.target
                .at(source.provenance())
                .coordinate(dae::CoordinateInput::Condition(
                    self.conditions[condition as usize],
                ))?
        } else {
            self.rebuild_value(source_id, source)?
        };
        self.scoped_cache.model_values.insert(key, value);
        Ok(value)
    }

    /// Replay an exact guard operation selected by its model conditional owner.
    /// STRUCT-T10 may settle its operands, but the owner's parent/arm authority
    /// still consumes this canonical operation, not its selected value.
    pub(super) fn rebuild_model_guard(
        &mut self,
        source_id: dae::ExprId<'source>,
    ) -> Result<dae::ExprId<'target>, dae::DaeConstructionError> {
        let source = self
            .source
            .expression(source_id)
            .expect("issued model guard");
        let rebuilt = match source.operation() {
            dae::ExpressionOperation::Conditional(operands) => {
                self.rebuild_conditional_arms(operands, source.provenance())?
            }
            operation => {
                let value_type = self.types[source.value_type_id().index() as usize];
                self.rebuild_operation(source_id, operation, source.provenance(), value_type)?
            }
        };
        self.rebuilt[source_id.index() as usize] = Some(rebuilt);
        Ok(rebuilt)
    }

    /// Rebuild an expression from a checked Modelica function body after
    /// substituting the exact arguments of the call being differentiated.
    pub(super) fn rebuild_instantiated(
        &mut self,
        source_id: dae::ExprId<'source>,
    ) -> Result<dae::ExprId<'target>, dae::DaeConstructionError> {
        let scoped = self
            .function_context
            .scoped_to_expression(self.source, source_id);
        let previous = std::mem::replace(&mut self.function_context, scoped);
        let provenance = self.source.expression(source_id).unwrap().provenance();
        let key = self.scoped_reconstruction_key(source_id, 0, provenance);
        let rebuilt = match self.scoped_cache.instantiated.get(&key).copied() {
            Some(value) => Ok(value),
            None => {
                let result = self
                    .rebuild_instantiated_scoped(source_id)
                    .and_then(|value| self.preserve_real_value_type(source_id, value, provenance));
                if let Ok(value) = result {
                    self.scoped_cache.instantiated.insert(key, value);
                }
                result
            }
        };
        self.function_context = previous;
        rebuilt
    }

    /// STRUCT-T10(b): the single straight-line result of an admitted call,
    /// with the call's own arguments substituted.
    fn rebuild_inlined_call(
        &mut self,
        call: dae::ExprId<'source>,
    ) -> Result<dae::ExprId<'target>, dae::DaeConstructionError> {
        let (result, context) = FunctionCallContext::default()
            .call_result(self.source, call)
            .expect("the inline plan admits only single-assignment callees");
        let previous = std::mem::replace(&mut self.function_context, context);
        let value = self.rebuild_instantiated(result);
        self.function_context = previous;
        value
    }

    /// Substitution retains the MLS §10.6.13 promotion at a Real argument,
    /// result, or value anchor. Scalar scaling preserves compact tensor shapes
    /// and lets the ordinary mixed-numeric constructor derive the Real type.
    pub(super) fn preserve_real_value_type(
        &mut self,
        source_id: dae::ExprId<'source>,
        value: dae::ExprId<'target>,
        provenance: dae::DaeProvenance,
    ) -> Result<dae::ExprId<'target>, dae::DaeConstructionError> {
        let expected = self.source.expression(source_id).unwrap().value_type();
        if expected.scalar_type() != dae::ScalarType::Real
            || self.target.value_type(value, provenance)?.scalar_type() != dae::ScalarType::Integer
        {
            return Ok(value);
        }
        let one = self
            .target
            .at(provenance)
            .literal(dae::DaeLiteral::Real(1.0))?;
        self.target
            .at(provenance)
            .binary(dae::BinaryOperator::Multiply, one, value)
    }

    pub(super) fn close_comprehension(
        &mut self,
        domain: dae::DomainId<'source>,
        body: dae::ExprId<'target>,
        provenance: dae::DaeProvenance,
    ) -> Result<dae::ExprId<'target>, dae::DaeConstructionError> {
        self.target
            .at(provenance)
            .comprehension(self.domains[domain.index() as usize].id, body)
    }

    fn rebuild_instantiated_scoped(
        &mut self,
        source_id: dae::ExprId<'source>,
    ) -> Result<dae::ExprId<'target>, dae::DaeConstructionError> {
        if let Some(branch) = self
            .function_context
            .selected_branch(self.source, source_id)
        {
            return self.rebuild_instantiated(branch);
        }
        let source = self
            .source
            .expression(source_id)
            .expect("instantiated expression resolves");
        if source.function_scope().is_none() && source.binder_domain().is_none() {
            return self.rebuild(source_id);
        }
        let provenance = source.provenance();
        match source.operation() {
            dae::ExpressionOperation::Call { arguments, .. } => {
                let arguments = self.rebuild_instantiated_operands(arguments)?;
                self.rebuild_call_value(source_id, &arguments, provenance)
            }
            dae::ExpressionOperation::Literal(literal) => self.rebuild_literal(literal, provenance),
            dae::ExpressionOperation::Coordinate(dae::CoordinateView::Binder(_)) => {
                self.rebuild(source_id)
            }
            dae::ExpressionOperation::Coordinate(dae::CoordinateView::FunctionParameter(
                parameter,
            )) => {
                let argument = self
                    .function_context
                    .parameter_argument(parameter)
                    .expect("instantiation proof resolves this function parameter");
                self.rebuild_instantiated(argument)
            }
            dae::ExpressionOperation::Unary { operator, operand } => {
                let operand = self.rebuild_instantiated(operand)?;
                self.target.at(provenance).unary(operator, operand)
            }
            dae::ExpressionOperation::Binary { operator, lhs, rhs } => {
                let lhs = self.rebuild_instantiated(lhs)?;
                let rhs = self.rebuild_instantiated(rhs)?;
                self.target.at(provenance).binary(operator, lhs, rhs)
            }
            dae::ExpressionOperation::Array(elements) => {
                let elements = self.rebuild_instantiated_operands(elements)?;
                self.target.at(provenance).array(elements)
            }
            dae::ExpressionOperation::Comprehension { domain, body } => {
                let body = self.rebuild_instantiated(body)?;
                self.close_comprehension(domain, body, provenance)
            }
            dae::ExpressionOperation::Record(fields) => {
                let fields = self.rebuild_instantiated_operands(fields)?;
                let value_type = self.types[source.value_type_id().index() as usize];
                self.target.at(provenance).record(value_type, fields)
            }
            dae::ExpressionOperation::Field { base, field } => {
                let Some((projected, projected_context)) =
                    self.function_context
                        .projected_field(self.source, base, field)
                else {
                    // A field of a record value no straight-line projection
                    // resolves (the result of a multi-statement call such as
                    // IF97 `waterBaseProp_pT`) is the field of that rebuilt
                    // record value.
                    let base = self.rebuild_instantiated(base)?;
                    return self.target.at(provenance).field(base, field as usize);
                };
                let previous = std::mem::replace(&mut self.function_context, projected_context);
                let rebuilt = self.rebuild_instantiated(projected);
                self.function_context = previous;
                rebuilt
            }
            dae::ExpressionOperation::Index { base, subscripts } => {
                let base = self.rebuild_instantiated(base)?;
                let subscripts = self.rebuild_instantiated_subscripts(subscripts)?;
                self.target.at(provenance).index(base, subscripts)
            }
            dae::ExpressionOperation::Builtin { builtin, arguments } => {
                let arguments = self.rebuild_instantiated_operands(arguments)?;
                self.target.at(provenance).builtin(builtin, arguments)
            }
            // A supplied derivative (MLS 3.7 §12.7.1) hands its function's
            // record fields on: the instantiated argument stays a forward.
            // Differentiating one is refused at admission.
            dae::ExpressionOperation::PassAssigned { operand } => {
                self.rebuild_instantiated_pass(operand, provenance)
            }
            dae::ExpressionOperation::AssignedParameter { parameter, checked } => {
                let argument = self
                    .function_context
                    .parameter_argument(parameter)
                    .expect("instantiation proof resolves this function parameter");
                self.rebuild_instantiated_assigned_argument(argument, checked, provenance)
            }
            // A model expression inside a structured family carries the family's
            // binder domain but no function scope; it needs no argument
            // substitution, so every other operation (a model coordinate, a
            // conditional) is its ordinary rebuild. Only a function-body
            // expression is restricted by the instantiation preflight.
            _ if source.function_scope().is_none() => self.rebuild(source_id),
            _ => unreachable!("instantiation preflight rejects this function expression"),
        }
    }

    fn rebuild_instantiated_operands(
        &mut self,
        operands: dae::ExpressionOperands<'source>,
    ) -> Result<Vec<dae::ExprId<'target>>, dae::DaeConstructionError> {
        operands
            .iter()
            .map(|operand| self.rebuild_instantiated(operand))
            .collect()
    }

    /// An instantiated forward of a call result's field. It stays a forward
    /// while it is still the field of a rebuilt call; a field the instantiation
    /// projects to its defining expression has a value, so it is that value.
    fn rebuild_instantiated_pass(
        &mut self,
        operand: dae::ExprId<'source>,
        provenance: dae::DaeProvenance,
    ) -> Result<dae::ExprId<'target>, dae::DaeConstructionError> {
        let operand = self.rebuild_instantiated(operand)?;
        if self.target.at(provenance).is_call_field(operand) {
            self.target.at(provenance).pass_assigned(operand)
        } else {
            Ok(operand)
        }
    }

    /// The argument an instantiated parameter that may arrive absent stands
    /// for: a function differentiated through its body passes the parameter on
    /// (`mid(x, r) = hvl(x, r)`), and the forward it receives stays a forward.
    ///
    /// A checked read of a forwarded field is refused: no differentiation the
    /// structural phase admits reads one (a body that reads such a field leaves
    /// its preferred state unchosen, ES017), so it gets no untested meaning.
    fn rebuild_instantiated_assigned_argument(
        &mut self,
        argument: dae::ExprId<'source>,
        checked: bool,
        provenance: dae::DaeProvenance,
    ) -> Result<dae::ExprId<'target>, dae::DaeConstructionError> {
        let forwarded = self
            .source
            .expression(argument)
            .expect("instantiated expression resolves")
            .operation();
        if checked && matches!(forwarded, dae::ExpressionOperation::PassAssigned { .. }) {
            return Err(dae::DaeConstructionError::InvalidAssignedStatePass {
                span: provenance.span(),
            });
        }
        self.rebuild_instantiated(argument)
    }

    #[expect(
        clippy::too_many_lines,
        reason = "exhaustive ExpressionOperation reconstruction keeps every IR variant visible"
    )]
    fn rebuild_operation(
        &mut self,
        source_id: dae::ExprId<'source>,
        operation: dae::ExpressionOperation<'source>,
        provenance: dae::DaeProvenance,
        value_type: dae::ValueTypeId<'target>,
    ) -> Result<dae::ExprId<'target>, dae::DaeConstructionError> {
        Ok(match operation {
            dae::ExpressionOperation::Literal(literal) => {
                self.rebuild_literal(literal, provenance)?
            }
            dae::ExpressionOperation::Coordinate(coordinate) => {
                self.rebuild_coordinate(coordinate, provenance)?
            }
            dae::ExpressionOperation::Unary { operator, operand } => {
                let operand = self.rebuild(operand)?;
                self.target.at(provenance).unary(operator, operand)?
            }
            dae::ExpressionOperation::Binary { operator, lhs, rhs } => {
                let lhs = self.rebuild(lhs)?;
                let rhs = self.rebuild(rhs)?;
                self.target.at(provenance).binary(operator, lhs, rhs)?
            }
            dae::ExpressionOperation::StringConversion {
                declaration,
                value,
                format,
            } => self.rebuild_string_conversion(declaration, value, format, provenance)?,
            dae::ExpressionOperation::Conditional(operands) => {
                self.rebuild_conditional(source_id, operands, provenance)?
            }
            dae::ExpressionOperation::Array(operands) => {
                if operands.is_empty() {
                    self.target.at(provenance).empty_array(value_type)?
                } else {
                    let elements = self.rebuild_operands(operands)?;
                    self.target.at(provenance).array(elements)?
                }
            }
            dae::ExpressionOperation::Record(fields) => {
                let fields = self.rebuild_operands(fields)?;
                self.target.at(provenance).record(value_type, fields)?
            }
            dae::ExpressionOperation::Field { base, field } => {
                let base = self.rebuild(base)?;
                self.target.at(provenance).field(base, field as usize)?
            }
            dae::ExpressionOperation::PassAssigned { operand } => {
                let operand = self.rebuild(operand)?;
                self.target.at(provenance).pass_assigned(operand)?
            }
            dae::ExpressionOperation::AssignedParameter { parameter, checked } => {
                let parameter = self.functions[parameter.function().index() as usize].parameters
                    [parameter.ordinal() as usize];
                self.target
                    .at(provenance)
                    .assigned_parameter(parameter, checked)?
            }
            dae::ExpressionOperation::Range(range) => self.rebuild_range(range, provenance)?,
            dae::ExpressionOperation::Comprehension { domain, body } => {
                let body = self.rebuild(body)?;
                self.close_comprehension(domain, body, provenance)?
            }
            dae::ExpressionOperation::Index { base, subscripts } => {
                let base = self.rebuild(base)?;
                let subscripts = self.rebuild_subscripts(subscripts)?;
                self.target.at(provenance).index(base, subscripts)?
            }
            dae::ExpressionOperation::ArrayUpdate {
                base,
                value,
                subscripts,
            } => {
                let base = self.rebuild(base)?;
                let value = self.rebuild(value)?;
                let subscripts = self.rebuild_subscripts(subscripts)?;
                self.target
                    .at(provenance)
                    .array_update(base, value, subscripts)?
            }
            dae::ExpressionOperation::Builtin { builtin, arguments } => {
                let function = (builtin == dae::PureBuiltin::LinearSolve
                    && self
                        .source
                        .expression(source_id)
                        .expect("source expression")
                        .function_scope()
                        .is_none())
                .then(|| self.linear_solve_function(arguments));
                let arguments = self.rebuild_operands(arguments)?;
                match function {
                    Some(function) => self.target.at(provenance).call(function, 0, arguments)?,
                    None => self.target.at(provenance).builtin(builtin, arguments)?,
                }
            }
            dae::ExpressionOperation::Call {
                owner,
                function,
                output,
                arguments,
            } => {
                if self
                    .inline_calls
                    .get(source_id.index() as usize)
                    .copied()
                    .unwrap_or(false)
                {
                    return self.rebuild_inlined_call(source_id);
                }
                let arguments = self.rebuild_operands(arguments)?;
                let function = self.functions[function.index() as usize].id;
                if owner == source_id {
                    self.rebuild_call_value(source_id, &arguments, provenance)?
                } else {
                    let owner = self.rebuild(owner)?;
                    self.target.at(provenance).call_projection(
                        owner,
                        function,
                        output as usize,
                        arguments,
                    )?
                }
            }
            dae::ExpressionOperation::FunctionValue { .. }
            | dae::ExpressionOperation::FunctionConditionalOutput { .. }
            | dae::ExpressionOperation::FunctionFoldParameter { .. }
            | dae::ExpressionOperation::FunctionFoldOutput { .. } => {
                unreachable!("function-owner reconstruction seeds scoped expression identities")
            }
            dae::ExpressionOperation::ClockTransfer {
                kind,
                source,
                source_clock,
                target_clock,
            } => {
                let source = self.rebuild(source)?;
                self.target.at(provenance).clock_transfer(
                    kind,
                    source,
                    self.clocks[source_clock.index() as usize].clock_id(),
                    self.clocks[target_clock.index() as usize].clock_id(),
                )?
            }
        })
    }

    /// Replay one source literal through the constructor that checks it.
    ///
    /// The generic literal entry point rejects enumeration values outright so
    /// that an ordinal always passes its one-based check, which makes the
    /// dedicated enumeration constructor the only way to replay one.
    fn rebuild_literal(
        &mut self,
        literal: &dae::DaeLiteral,
        provenance: dae::DaeProvenance,
    ) -> Result<dae::ExprId<'target>, dae::DaeConstructionError> {
        match literal {
            dae::DaeLiteral::Enumeration(ordinal) => {
                self.target.at(provenance).enumeration_literal(*ordinal)
            }
            literal => self.target.at(provenance).literal(literal.clone()),
        }
    }

    fn rebuild_string_conversion(
        &mut self,
        declaration: rumoca_core::DefId,
        value: dae::ExprId<'source>,
        format: dae::StringConversionFormatView<'source>,
        provenance: dae::DaeProvenance,
    ) -> Result<dae::ExprId<'target>, dae::DaeConstructionError> {
        let value = self.rebuild(value)?;
        let format = match format {
            dae::StringConversionFormatView::Options {
                minimum_length,
                left_justified,
                significant_digits,
            } => dae::StringConversionFormatInput::Options {
                minimum_length: minimum_length
                    .map(|value| self.rebuild(value))
                    .transpose()?,
                left_justified: left_justified
                    .map(|value| self.rebuild(value))
                    .transpose()?,
                significant_digits: significant_digits
                    .map(|value| self.rebuild(value))
                    .transpose()?,
            },
            dae::StringConversionFormatView::Format { value } => {
                dae::StringConversionFormatInput::Format {
                    value: self.rebuild(value)?,
                }
            }
        };
        self.target
            .at(provenance)
            .string_conversion(declaration, value, format)
    }

    fn rebuild_operands(
        &mut self,
        operands: dae::ExpressionOperands<'source>,
    ) -> Result<Vec<dae::ExprId<'target>>, dae::DaeConstructionError> {
        operands
            .iter()
            .map(|operand| self.rebuild(operand))
            .collect()
    }

    fn rebuild_range(
        &mut self,
        range: dae::RangeView<'source>,
        provenance: dae::DaeProvenance,
    ) -> Result<dae::ExprId<'target>, dae::DaeConstructionError> {
        let start = self.rebuild(range.start().expression())?;
        let explicit_step = range
            .explicit_step()
            .map(|step| self.rebuild(step.expression()))
            .transpose()?;
        let stop = self.rebuild(range.stop().expression())?;
        self.target.at(provenance).range(start, explicit_step, stop)
    }

    /// Rebuild an MLS §3.6.5 if-expression, selecting through every condition
    /// a STRUCT-T10(a) fold settles.
    ///
    /// A branch whose condition folds to `false` is never selected and a
    /// condition that folds to `true` makes every later branch unreachable,
    /// so neither contributes a read. The selection keeps the conditional's
    /// value type; a branch of a different type keeps the whole conditional.
    fn rebuild_conditional(
        &mut self,
        conditional: dae::ExprId<'source>,
        operands: dae::ExpressionOperands<'source>,
        provenance: dae::DaeProvenance,
    ) -> Result<dae::ExprId<'target>, dae::DaeConstructionError> {
        if self.transforming_model_arm
            && let Some(owner) = self.source.model_conditional_of(conditional)
        {
            return self.materialize_owned_conditional(
                owner,
                super::differentiation::conditionals::BranchTransform::Rebuild,
                provenance,
            );
        }
        let mut selected = operands
            .get(operands.len() - 1)
            .expect("checked conditional has a fallback");
        let mut live = Vec::with_capacity((operands.len() - 1) / 2);
        for index in (0..operands.len() - 1).step_by(2) {
            let condition = operands
                .get(index)
                .expect("checked conditional branch has a condition");
            let value = operands
                .get(index + 1)
                .expect("checked conditional branch has a value");
            match self.settled_condition(condition) {
                Some(false) => {}
                Some(true) => {
                    selected = value;
                    break;
                }
                None => live.push((condition, value)),
            }
        }
        let value_type = |expression: dae::ExprId<'source>| {
            self.source
                .expression(expression)
                .and_then(|node| self.source.value_type(node.value_type_id()))
        };
        let result_type = value_type(conditional);
        let keeps_type = |expression| value_type(expression) == result_type;
        if !keeps_type(selected) || live.iter().any(|(_, value)| !keeps_type(*value)) {
            return self.rebuild_conditional_arms(operands, provenance);
        }
        let fallback = self.rebuild(selected)?;
        if live.is_empty() {
            return Ok(fallback);
        }
        let mut branches = Vec::with_capacity(live.len());
        for (condition, value) in live {
            branches.push((self.rebuild(condition)?, self.rebuild(value)?));
        }
        self.target.at(provenance).conditional(branches, fallback)
    }

    fn rebuild_conditional_arms(
        &mut self,
        operands: dae::ExpressionOperands<'source>,
        provenance: dae::DaeProvenance,
    ) -> Result<dae::ExprId<'target>, dae::DaeConstructionError> {
        let fallback = self.rebuild(
            operands
                .get(operands.len() - 1)
                .expect("checked conditional has a fallback"),
        )?;
        let mut branches = Vec::with_capacity((operands.len() - 1) / 2);
        for index in (0..operands.len() - 1).step_by(2) {
            branches.push((
                self.rebuild(
                    operands
                        .get(index)
                        .expect("checked conditional branch has a condition"),
                )?,
                self.rebuild(
                    operands
                        .get(index + 1)
                        .expect("checked conditional branch has a value"),
                )?,
            ));
        }
        self.target.at(provenance).conditional(branches, fallback)
    }

    /// The value a condition has once STRUCT-T10(a) folds its parameters: a
    /// Boolean literal, a folded scalar Boolean parameter, or its negation.
    fn settled_condition(&self, condition: dae::ExprId<'source>) -> Option<bool> {
        let node = self.source.expression(condition)?;

        match node.operation() {
            dae::ExpressionOperation::Literal(dae::DaeLiteral::Boolean(value)) => Some(*value),
            dae::ExpressionOperation::Coordinate(dae::CoordinateView::Parameter(parameter)) => {
                let folded = self.variables[parameter.index() as usize]
                    .folded
                    .as_deref()?;
                match (
                    folded.scalar,
                    folded.values.len(),
                    folded.values.runs().next(),
                ) {
                    (
                        dae::ScalarType::Boolean,
                        1,
                        Some(rumoca_eval_dae::NumericInitialRun::Repeat {
                            value: rumoca_eval_dae::NumericSourceScalar::Boolean(value),
                            ..
                        }),
                    ) => Some(value),
                    (
                        dae::ScalarType::Boolean,
                        1,
                        Some(rumoca_eval_dae::NumericInitialRun::Literal(
                            [rumoca_eval_dae::NumericSourceScalar::Boolean(value)],
                        )),
                    ) => Some(*value),
                    _ => None,
                }
            }
            dae::ExpressionOperation::Unary {
                operator: dae::UnaryOperator::Not,
                operand,
            } => self.settled_condition(operand).map(|value| !value),
            _ => None,
        }
    }

    pub(super) fn rebuild_subscripts(
        &mut self,
        subscripts: dae::SubscriptsView<'source>,
    ) -> Result<Vec<dae::Subscript<'target>>, dae::DaeConstructionError> {
        self.rebuild_subscripts_with(subscripts, Self::rebuild)
    }

    pub(super) fn rebuild_instantiated_subscripts(
        &mut self,
        subscripts: dae::SubscriptsView<'source>,
    ) -> Result<Vec<dae::Subscript<'target>>, dae::DaeConstructionError> {
        self.rebuild_subscripts_with(subscripts, Self::rebuild_instantiated)
    }

    fn rebuild_subscripts_with(
        &mut self,
        subscripts: dae::SubscriptsView<'source>,
        rebuild: fn(
            &mut Self,
            dae::ExprId<'source>,
        ) -> Result<dae::ExprId<'target>, dae::DaeConstructionError>,
    ) -> Result<Vec<dae::Subscript<'target>>, dae::DaeConstructionError> {
        subscripts
            .iter()
            .map(|subscript| match subscript {
                dae::SubscriptView::Index {
                    expression,
                    provenance,
                } => Ok(dae::Subscript::Index {
                    expression: rebuild(self, expression)?,
                    provenance,
                }),
                dae::SubscriptView::Whole { provenance } => {
                    Ok(dae::Subscript::Whole { provenance })
                }
                dae::SubscriptView::Slice {
                    expression,
                    provenance,
                } => Ok(dae::Subscript::Slice {
                    expression: rebuild(self, expression)?,
                    provenance,
                }),
            })
            .collect()
    }

    fn rebuild_coordinate(
        &mut self,
        coordinate: dae::CoordinateView<'source>,
        provenance: dae::DaeProvenance,
    ) -> Result<dae::ExprId<'target>, dae::DaeConstructionError> {
        if let (Some(candidate), dae::CoordinateView::State(state)) = (self.candidate, coordinate)
            && self.substitute_demoted_value
            && state.index() == candidate.state
        {
            return self.rebuild_demoted_value(candidate);
        }
        if let (Some(candidate), dae::CoordinateView::Derivative(state)) =
            (self.candidate, coordinate)
            && state.index() == candidate.state
        {
            return self.rebuild_demoted_derivative(candidate);
        }
        if let Some(rebuilt) = self.rebuild_coordinate_alias(coordinate, provenance) {
            return rebuilt;
        }
        let coordinate = match coordinate {
            dae::CoordinateView::Parameter(id) => {
                match self.variables[id.index() as usize].identity {
                    TargetVariable::Parameter(id) => dae::CoordinateInput::Parameter(id),
                    _ => unreachable!("parameter role is preserved"),
                }
            }
            dae::CoordinateView::Input(id) => match self.variables[id.index() as usize].identity {
                TargetVariable::Input(id) => dae::CoordinateInput::Input(id),
                _ => unreachable!("input role is preserved"),
            },
            dae::CoordinateView::State(id) => match self.variables[id.index() as usize].identity {
                TargetVariable::State(id) => dae::CoordinateInput::State(id),
                TargetVariable::Algebraic(id) => dae::CoordinateInput::Algebraic(id),
                _ => unreachable!("state becomes a state or algebraic"),
            },
            dae::CoordinateView::Derivative(id) => {
                match self.variables[id.index() as usize].identity {
                    TargetVariable::State(id) => dae::CoordinateInput::Derivative(id),
                    _ => unreachable!("only the selected state derivative is substituted"),
                }
            }
            dae::CoordinateView::Algebraic(id) => {
                match self.variables[id.index() as usize].identity {
                    TargetVariable::Algebraic(id) => dae::CoordinateInput::Algebraic(id),
                    TargetVariable::State(id) => dae::CoordinateInput::State(id),
                    _ => unreachable!("algebraic becomes an algebraic or promoted state"),
                }
            }
            // Index reduction can demote a state to an algebraic, and the
            // event-entry left limit follows the coordinate to its new role.
            //
            // The demoting branch is defensive: no model is currently known
            // that both takes `pre()` of a state and reduces that same state
            // away — the reviewer's attempts (a high-index pendulum and a
            // constrained-drive shape) fail earlier in flattening — so the
            // `Algebraic` arm below is unexercised by the suite. It is written
            // out rather than left to `unreachable!` because the demotion is a
            // legal transform whose result is well defined.
            dae::CoordinateView::PreState(id) => {
                match self.variables[id.index() as usize].identity {
                    TargetVariable::State(id) => dae::CoordinateInput::PreState(id),
                    TargetVariable::Algebraic(id) => dae::CoordinateInput::PreAlgebraic(id),
                    _ => unreachable!("state becomes a state or algebraic"),
                }
            }
            dae::CoordinateView::PreAlgebraic(id) => {
                match self.variables[id.index() as usize].identity {
                    TargetVariable::Algebraic(id) => dae::CoordinateInput::PreAlgebraic(id),
                    TargetVariable::State(id) => dae::CoordinateInput::PreState(id),
                    _ => unreachable!("algebraic becomes an algebraic or promoted state"),
                }
            }
            dae::CoordinateView::Time => dae::CoordinateInput::Time,
            dae::CoordinateView::ClockInterval(source) => {
                dae::CoordinateInput::ClockInterval(self.clocks[source.index() as usize].periodic())
            }
            discrete @ (dae::CoordinateView::DiscreteReal(_)
            | dae::CoordinateView::DiscreteValue(_)
            | dae::CoordinateView::PreDiscreteReal(_)
            | dae::CoordinateView::PreDiscreteValue(_)) => {
                return self.rebuild_discrete_coordinate(discrete, provenance);
            }
            dae::CoordinateView::Condition(source) => {
                dae::CoordinateInput::Condition(self.conditions[source.index() as usize])
            }
            dae::CoordinateView::Previous(source) => {
                dae::CoordinateInput::Previous(self.previous[source.index() as usize])
            }
            dae::CoordinateView::Terminal(source) => {
                dae::CoordinateInput::Terminal(self.terminals[source.index() as usize])
            }
            dae::CoordinateView::Binder(binder) => {
                return self.target.at(provenance).binder(
                    self.domains[binder.domain().index() as usize].binders
                        [binder.ordinal() as usize],
                );
            }
            dae::CoordinateView::FunctionParameter(parameter) => {
                return self.target.at(provenance).function_parameter(
                    self.functions[parameter.function().index() as usize].parameters
                        [parameter.ordinal() as usize],
                );
            }
            dae::CoordinateView::Delay(_) => {
                unreachable!("delay-owner reconstruction seeds its coordinate identity")
            }
        };
        self.target.at(provenance).coordinate(coordinate)
    }

    /// Read the proved derivative of a demoted state, a STRUCT-T09 derivative
    /// alias, a STRUCT-T10(a) folded parameter as its value, or an eliminated
    /// STRUCT-T02 alias member through its class representative, keeping the
    /// source occurrence's provenance.
    fn rebuild_coordinate_alias(
        &mut self,
        coordinate: dae::CoordinateView<'source>,
        provenance: dae::DaeProvenance,
    ) -> Option<Result<dae::ExprId<'target>, dae::DaeConstructionError>> {
        use super::variables::DemotedDerivative;
        if let dae::CoordinateView::Derivative(state) = coordinate
            && let Some(replacement) = self.variables[state.index() as usize].demoted_derivative
        {
            return Some(match replacement {
                DemotedDerivative::Inert => self.zero_for_demoted_state(state.index(), provenance),
                DemotedDerivative::Alias { anchor, negated } => self.signed_coordinate(
                    dae::CoordinateInput::Derivative(anchor),
                    negated,
                    provenance,
                ),
            });
        }
        if let dae::CoordinateView::Derivative(state) = coordinate
            && let Some(alias) = self.variables[state.index() as usize].derivative_alias
        {
            return Some(
                self.target
                    .at(provenance)
                    .coordinate(dae::CoordinateInput::Algebraic(alias)),
            );
        }
        if let dae::CoordinateView::Parameter(parameter) = coordinate {
            let folded = self.variables[parameter.index() as usize]
                .folded
                .as_deref()?;
            return Some(super::evaluable_parameters::folded_literal(
                self.target,
                folded,
                provenance,
            ));
        }
        let dae::CoordinateView::Algebraic(id) = coordinate else {
            return None;
        };
        let alias = self.variables[id.index() as usize].value_alias?;
        Some(self.signed_coordinate(
            super::variables::value_alias_coordinate(alias),
            alias.negated,
            provenance,
        ))
    }

    fn signed_coordinate(
        &mut self,
        coordinate: dae::CoordinateInput<'target>,
        negated: bool,
        provenance: dae::DaeProvenance,
    ) -> Result<dae::ExprId<'target>, dae::DaeConstructionError> {
        let value = self.target.at(provenance).coordinate(coordinate)?;
        if negated {
            self.target
                .at(provenance)
                .unary(dae::UnaryOperator::Negate, value)
        } else {
            Ok(value)
        }
    }

    fn rebuild_demoted_value(
        &mut self,
        candidate: DirectStateConstraint,
    ) -> Result<dae::ExprId<'target>, dae::DaeConstructionError> {
        let generated = dae::DaeProvenance::generated(
            dae::DaeGeneration::IndexReduction,
            candidate.owner.span(),
        )?;
        let previous = std::mem::replace(&mut self.substitute_demoted_value, false);
        let value = match candidate.rhs {
            StateDefinition::DerivativeExpression(_) => {
                unreachable!("manifold preflight requires an exact value definition")
            }
            StateDefinition::Expression(rhs) => self.materialize_exact_value(
                self.source
                    .expression_id(rhs as usize)
                    .expect("candidate RHS resolves"),
                generated,
            ),
            StateDefinition::Auxiliary(variable) => self.auxiliary_value(variable, 0, generated),
        };
        self.substitute_demoted_value = previous;
        let value = value?;
        match candidate.rhs_sign {
            super::equalities::EqualitySign::Same => Ok(value),
            super::equalities::EqualitySign::Opposite => self
                .target
                .at(generated)
                .unary(dae::UnaryOperator::Negate, value),
        }
    }

    fn rebuild_demoted_derivative(
        &mut self,
        candidate: DirectStateConstraint,
    ) -> Result<dae::ExprId<'target>, dae::DaeConstructionError> {
        let generated = dae::DaeProvenance::generated(
            dae::DaeGeneration::IndexReduction,
            candidate.owner.span(),
        )?;
        let derivative = match candidate.rhs {
            StateDefinition::Expression(rhs) | StateDefinition::DerivativeExpression(rhs) => self
                .differentiate(
                self.source
                    .expression_id(rhs as usize)
                    .expect("candidate RHS resolves"),
                generated,
            )?,
            StateDefinition::Auxiliary(variable) => {
                Derivative::Expression(self.auxiliary_value(variable, 1, generated)?)
            }
        };
        match (candidate.rhs_sign, derivative) {
            (_, Derivative::Zero) => self.zero_for_demoted_state(candidate.state, generated),
            (super::equalities::EqualitySign::Same, Derivative::Expression(expression)) => {
                Ok(expression)
            }
            (super::equalities::EqualitySign::Opposite, Derivative::Expression(expression)) => self
                .target
                .at(generated)
                .unary(dae::UnaryOperator::Negate, expression),
        }
    }

    fn zero_for_demoted_state(
        &mut self,
        state: u32,
        provenance: dae::DaeProvenance,
    ) -> Result<dae::ExprId<'target>, dae::DaeConstructionError> {
        let dimensions = self
            .source
            .variable_id(state as usize)
            .and_then(|id| self.source.variable(id))
            .expect("demoted state declaration resolves")
            .value_type()
            .dimensions()
            .to_vec();
        shaped_zero(self.target, &dimensions, provenance)
    }

    fn rebuild_discrete_coordinate(
        &mut self,
        coordinate: dae::CoordinateView<'source>,
        provenance: dae::DaeProvenance,
    ) -> Result<dae::ExprId<'target>, dae::DaeConstructionError> {
        let coordinate = match coordinate {
            dae::CoordinateView::DiscreteReal(source) => {
                let TargetVariable::DiscreteReal(target) =
                    self.variables[source.index() as usize].identity
                else {
                    unreachable!("discrete-real coordinate retains its variable role")
                };
                dae::CoordinateInput::DiscreteReal(target)
            }
            dae::CoordinateView::DiscreteValue(source) => {
                let TargetVariable::DiscreteValue(target) =
                    self.variables[source.index() as usize].identity
                else {
                    unreachable!("discrete-value coordinate retains its variable role")
                };
                dae::CoordinateInput::DiscreteValue(target)
            }
            dae::CoordinateView::PreDiscreteReal(source) => {
                let TargetVariable::DiscreteReal(target) =
                    self.variables[source.index() as usize].identity
                else {
                    unreachable!("pre(discrete-real) retains its variable role")
                };
                dae::CoordinateInput::PreDiscreteReal(target)
            }
            dae::CoordinateView::PreDiscreteValue(source) => {
                let TargetVariable::DiscreteValue(target) =
                    self.variables[source.index() as usize].identity
                else {
                    unreachable!("pre(discrete-value) retains its variable role")
                };
                dae::CoordinateInput::PreDiscreteValue(target)
            }
            _ => unreachable!("caller passes a discrete coordinate"),
        };
        self.target.at(provenance).coordinate(coordinate)
    }
}
