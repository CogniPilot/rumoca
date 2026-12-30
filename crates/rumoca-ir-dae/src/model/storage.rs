use super::*;

trait DeclaredEntry {
    fn declaration(&self) -> DaeProvenance;
    fn is_complete(&self) -> bool;
}

impl DeclaredEntry for VariableEntry {
    fn declaration(&self) -> DaeProvenance {
        self.declaration
    }

    fn is_complete(&self) -> bool {
        self.attributes.is_some()
    }
}

impl DeclaredEntry for FunctionEntry {
    fn declaration(&self) -> DaeProvenance {
        self.declaration
    }

    fn is_complete(&self) -> bool {
        self.definition.is_some()
    }
}

impl DeclaredEntry for ConditionEntry {
    fn declaration(&self) -> DaeProvenance {
        self.provenance
    }

    fn is_complete(&self) -> bool {
        self.node.is_some()
    }
}

impl Storage {
    pub(super) fn freeze(
        self,
        model_conditionals: Box<[model_conditionals::ClosedModelConditional]>,
    ) -> FrozenStorage {
        let packed_value_counts = packed_value_counts(&self.value_types);
        let record_field_prefixes = record_field_prefixes(&self.value_types, &packed_value_counts);
        FrozenStorage {
            packed_value_counts,
            record_field_prefixes,
            model_conditionals,
            model_arms: self.model_arms.into_boxed_slice(),
            predefined_string_declaration: self.predefined_string_declaration,
            value_types: self.value_types.into_boxed_slice(),
            flat_type_ids: self.flat_type_ids.into_boxed_slice(),
            value_type_provenance: self.value_type_provenance.into_boxed_slice(),
            variables: self.variables.into_boxed_slice(),
            functions: self.functions.into_boxed_slice(),
            function_folds: self.function_folds.into_boxed_slice(),
            domains: self.domains.into_boxed_slice(),
            expressions: self.expressions.freeze(),
            continuous_equations: self.continuous_equations.into_boxed_slice(),
            initialization_equations: self.initialization_equations.into_boxed_slice(),
            initial_discrete_values: self.initial_discrete_values.into_boxed_slice(),
            initial_parameter_values: self.initial_parameter_values.into_boxed_slice(),
            discrete_real_equations: self.discrete_real_equations.into_boxed_slice(),
            discrete_value_owners: self.discrete_value_owners.into_boxed_slice(),
            discrete_value_targets: self.discrete_value_targets.into_boxed_slice(),
            discrete_value_branches: self.discrete_value_branches.into_boxed_slice(),
            discrete_value_branch_values: self.discrete_value_branch_values.into_boxed_slice(),
            discrete_value_branch_value_provenance: self
                .discrete_value_branch_value_provenance
                .into_boxed_slice(),
            model_event_transactions: self.model_event_transactions.into_boxed_slice(),
            continuous_families: self.continuous_families.into_boxed_slice(),
            initialization_families: self.initialization_families.into_boxed_slice(),
            continuous_equation_owners: self.continuous_equation_owners.into_boxed_slice(),
            initialization_equation_owners: self.initialization_equation_owners.into_boxed_slice(),
            equation_family_bodies: self.equation_family_bodies.into_boxed_slice(),
            relations: self.relations.into_boxed_slice(),
            conditions: self.conditions.into_boxed_slice(),
            roots: self.roots.into_boxed_slice(),
            runtime_quotient_owners: self.runtime_quotient_owners.into_boxed_slice(),
            structured_roots: self.structured_roots.into_boxed_slice(),
            time_events: self.time_events.into_boxed_slice(),
            event_actions: self.event_actions.into_boxed_slice(),
            clocks: self.clocks.into_boxed_slice(),
            clock_ownerships: self.clock_ownerships.into_boxed_slice(),
            previous_values: self.previous_values.into_boxed_slice(),
            terminals: self.terminals.into_boxed_slice(),
            delays: self.delays.into_boxed_slice(),
        }
    }

    pub(crate) fn intern_flat_type<'dae>(
        &mut self,
        flat_type: TypeId,
        ty: ValueType,
        at: DaeProvenance,
    ) -> Result<ValueTypeId<'dae>, DaeConstructionError> {
        if ty.runtime_axes().is_some() {
            return Err(DaeConstructionError::ShapeMismatch { span: at.span() });
        }
        if flat_type.is_unknown() {
            return Err(DaeConstructionError::InvalidEffectiveTypeId {
                type_id: flat_type,
                span: at.span(),
            });
        }
        if let Some(&raw) = self.flat_type_lookup.get(&flat_type) {
            let established_type = &self.value_types[raw as usize];
            if established_type == &ty {
                return Ok(ValueTypeId::from_raw(raw));
            }
            return Err(DaeConstructionError::ConflictingEffectiveType {
                type_id: flat_type,
                established_type: Box::new(established_type.clone()),
                attempted_type: Box::new(ty),
                established: self.value_type_provenance[raw as usize],
                attempted: at,
            });
        }
        check_type_capacity(&ty, at)?;
        let raw = checked_u32(self.value_types.len(), "value type arena", at)?;
        self.structural_type_lookup.entry(ty.clone()).or_insert(raw);
        self.value_types.push(ty);
        self.flat_type_ids.push(Some(flat_type));
        self.value_type_provenance.push(at);
        self.flat_type_lookup.insert(flat_type, raw);
        Ok(ValueTypeId::from_raw(raw))
    }

    pub(crate) fn intern_type<'dae>(
        &mut self,
        ty: ValueType,
        at: DaeProvenance,
    ) -> Result<ValueTypeId<'dae>, DaeConstructionError> {
        if let Some(&raw) = self.structural_type_lookup.get(&ty) {
            return Ok(ValueTypeId::from_raw(raw));
        }
        check_type_capacity(&ty, at)?;
        let raw = checked_u32(self.value_types.len(), "value type arena", at)?;
        self.structural_type_lookup.insert(ty.clone(), raw);
        self.value_types.push(ty);
        self.flat_type_ids.push(None);
        self.value_type_provenance.push(at);
        Ok(ValueTypeId::from_raw(raw))
    }

    pub(crate) fn expr_type<'dae>(
        &self,
        expression: ExprId<'dae>,
        at: DaeProvenance,
    ) -> Result<&ValueType, DaeConstructionError> {
        let Some(&ty) = self
            .expressions
            .value_types
            .get(expression.index() as usize)
        else {
            return Err(unknown("expression", expression.index(), at));
        };
        self.value_types
            .get(ty as usize)
            .ok_or_else(|| unknown("value type", ty, at))
    }

    pub(crate) fn expr_variability(
        &self,
        expression: ExprId<'_>,
        at: DaeProvenance,
    ) -> Result<ExpressionVariability, DaeConstructionError> {
        self.expressions
            .variability
            .get(expression.index() as usize)
            .copied()
            .ok_or_else(|| unknown("expression", expression.index(), at))
    }

    pub(crate) fn expr_provenance(
        &self,
        expression: ExprId<'_>,
        at: DaeProvenance,
    ) -> Result<DaeProvenance, DaeConstructionError> {
        self.expressions
            .provenance
            .get(expression.index() as usize)
            .copied()
            .ok_or_else(|| unknown("expression", expression.index(), at))
    }

    pub(crate) fn expect_value_type_compatible(
        &self,
        expected: u32,
        found: u32,
        at: DaeProvenance,
    ) -> Result<(), DaeConstructionError> {
        let expected = self.value_type_at(expected, at)?;
        let found = self.value_type_at(found, at)?;
        if expected.accepts_value_type(found) {
            return Ok(());
        }
        Err(DaeConstructionError::ShapeMismatch { span: at.span() })
    }

    pub(crate) fn expect_attribute_type_compatible(
        &self,
        expected: u32,
        found: u32,
        at: DaeProvenance,
    ) -> Result<(), DaeConstructionError> {
        let expected_type = self.value_type_at(expected, at)?;
        let found_type = self.value_type_at(found, at)?;
        if found_type.is_scalar()
            && (!expected_type.is_scalar())
            && (expected_type.scalar_type() == found_type.scalar_type()
                || (expected_type.scalar_type() == ScalarType::Real
                    && found_type.scalar_type() == ScalarType::Integer))
        {
            return Ok(());
        }
        self.expect_value_type_compatible(expected, found, at)
    }

    pub(crate) fn expr_binder_domain(
        &self,
        expression: ExprId<'_>,
        at: DaeProvenance,
    ) -> Result<Option<u32>, DaeConstructionError> {
        self.expressions
            .binder_domains
            .get(expression.index() as usize)
            .copied()
            .ok_or_else(|| unknown("expression", expression.index(), at))
    }

    pub(crate) fn expr_function_scope(
        &self,
        expression: ExprId<'_>,
        at: DaeProvenance,
    ) -> Result<Option<u32>, DaeConstructionError> {
        self.expressions
            .function_scopes
            .get(expression.index() as usize)
            .copied()
            .ok_or_else(|| unknown("expression", expression.index(), at))
    }

    pub(crate) fn static_integer(&self, expression: ExprId<'_>) -> Option<i64> {
        let mut current = expression.index();
        for _ in 0..=self.variables.len() {
            match self.expressions.nodes.get(current as usize)? {
                ExprNode::Literal(crate::DaeLiteral::Integer(value)) => return Some(*value),
                ExprNode::Coordinate(crate::expression::Coordinate::Parameter(variable)) => {
                    current = self
                        .variables
                        .get(*variable as usize)?
                        .attributes
                        .as_ref()?
                        .binding?;
                }
                _ => return None,
            }
        }
        None
    }

    pub(crate) fn expect_closed_expression(
        &self,
        expression: ExprId<'_>,
        at: DaeProvenance,
    ) -> Result<(), DaeConstructionError> {
        self.expect_discharged_model_arm(expression, at)?;
        self.expect_closed_coordinates(expression, at)
    }

    /// Closed coordinates may additionally belong to a separately checked
    /// model activation owner. This helper does not discharge that owner.
    pub(crate) fn expect_closed_coordinates(
        &self,
        expression: ExprId<'_>,
        at: DaeProvenance,
    ) -> Result<(), DaeConstructionError> {
        match self.expr_binder_domain(expression, at)? {
            None => {}
            Some(found_domain) => Err(DaeConstructionError::InvalidBinderScope {
                expected_domain: None,
                found_domain,
                span: at.span(),
            })?,
        }
        self.expect_closed_function_scope(expression, at)
    }

    fn expect_closed_function_scope(
        &self,
        expression: ExprId<'_>,
        at: DaeProvenance,
    ) -> Result<(), DaeConstructionError> {
        match self.expr_function_scope(expression, at)? {
            None => Ok(()),
            Some(found_function) => Err(DaeConstructionError::InvalidFunctionScope {
                expected_function: None,
                found_function,
                span: at.span(),
            }),
        }
    }

    pub(crate) fn expect_domain_expression(
        &self,
        expression: ExprId<'_>,
        domain: DomainId<'_>,
        at: DaeProvenance,
    ) -> Result<(), DaeConstructionError> {
        self.expect_discharged_model_arm(expression, at)?;
        self.expect_domain_coordinates(expression, domain, at)
    }

    pub(crate) fn expect_domain_coordinates(
        &self,
        expression: ExprId<'_>,
        domain: DomainId<'_>,
        at: DaeProvenance,
    ) -> Result<(), DaeConstructionError> {
        match self.expr_binder_domain(expression, at)? {
            None => Ok(()),
            Some(found_domain)
                if self.domain_is_ancestor_or_same(found_domain, domain.index(), at)? =>
            {
                Ok(())
            }
            Some(found_domain) => Err(DaeConstructionError::InvalidBinderScope {
                expected_domain: Some(domain.index()),
                found_domain,
                span: at.span(),
            }),
        }
    }

    pub(crate) fn domain_parent(
        &self,
        domain: DomainId<'_>,
        at: DaeProvenance,
    ) -> Result<Option<u32>, DaeConstructionError> {
        self.domains
            .get(domain.index() as usize)
            .map(|entry| entry.parent)
            .ok_or_else(|| unknown("domain", domain.index(), at))
    }

    pub(crate) fn domain_is_ancestor_or_same(
        &self,
        ancestor: u32,
        mut domain: u32,
        at: DaeProvenance,
    ) -> Result<bool, DaeConstructionError> {
        loop {
            if ancestor == domain {
                return Ok(true);
            }
            let entry = self
                .domains
                .get(domain as usize)
                .ok_or_else(|| unknown("domain", domain, at))?;
            let Some(parent) = entry.parent else {
                return Ok(false);
            };
            domain = parent;
        }
    }

    pub(crate) fn domain_binder(
        &self,
        domain: u32,
        ordinal: u32,
        at: DaeProvenance,
    ) -> Result<&rumoca_core::StructuredIndexBinder, DaeConstructionError> {
        self.domains
            .get(domain as usize)
            .ok_or_else(|| unknown("domain", domain, at))?
            .domain
            .binders
            .get(ordinal as usize)
            .ok_or_else(|| unknown("domain binder", ordinal, at))
    }

    pub(crate) fn coordinate_facts<'dae>(
        &mut self,
        coordinate: CoordinateInput<'dae>,
        at: DaeProvenance,
    ) -> Result<(ValueTypeId<'dae>, ExpressionVariability), DaeConstructionError> {
        let (raw, variability) = match coordinate {
            CoordinateInput::Parameter(id) => self.coordinate_variable_facts(
                id.index(),
                &[VariableRole::Parameter, VariableRole::Constant],
                at,
            )?,
            CoordinateInput::Input(id) => {
                self.coordinate_variable_facts(id.index(), &[VariableRole::Input], at)?
            }
            CoordinateInput::State(id) | CoordinateInput::Derivative(id) => {
                self.coordinate_variable_facts(id.index(), &[VariableRole::State], at)?
            }
            CoordinateInput::Algebraic(id) => self.coordinate_variable_facts(
                id.index(),
                &[VariableRole::Algebraic, VariableRole::Output],
                at,
            )?,
            // MLS §3.7.5: `pre()` of a continuous coordinate is the left limit
            // captured at event entry, so the read is a discrete-time
            // expression even though its source coordinate is continuous.
            CoordinateInput::PreState(id) => {
                let (raw, _) =
                    self.coordinate_variable_facts(id.index(), &[VariableRole::State], at)?;
                (raw, ExpressionVariability::Discrete)
            }
            CoordinateInput::PreAlgebraic(id) => {
                let (raw, _) = self.coordinate_variable_facts(
                    id.index(),
                    &[VariableRole::Algebraic, VariableRole::Output],
                    at,
                )?;
                (raw, ExpressionVariability::Discrete)
            }
            CoordinateInput::DiscreteReal(id) | CoordinateInput::PreDiscreteReal(id) => {
                self.coordinate_variable_facts(id.index(), &[VariableRole::DiscreteReal], at)?
            }
            CoordinateInput::DiscreteValue(id) | CoordinateInput::PreDiscreteValue(id) => {
                self.coordinate_variable_facts(id.index(), &[VariableRole::DiscreteValue], at)?
            }
            CoordinateInput::Time => {
                let ty = self.intern_type(ValueType::scalar(ScalarType::Real), at)?;
                return Ok((ty, ExpressionVariability::Continuous));
            }
            CoordinateInput::ClockInterval(id) => {
                self.clocks
                    .get(id.index() as usize)
                    .ok_or_else(|| unknown("clock", id.index(), at))?;
                let ty = self.intern_type(ValueType::scalar(ScalarType::Real), at)?;
                return Ok((ty, ExpressionVariability::Discrete));
            }
            CoordinateInput::Condition(id) => {
                if self.conditions.get(id.index() as usize).is_none() {
                    return Err(unknown("condition", id.index(), at));
                }
                let ty = self.intern_type(ValueType::scalar(ScalarType::Boolean), at)?;
                return Ok((ty, ExpressionVariability::Discrete));
            }
            CoordinateInput::Previous(id) => {
                let previous = self
                    .previous_values
                    .get(id.index() as usize)
                    .ok_or_else(|| unknown("previous value", id.index(), at))?;
                (
                    self.variable(previous.variable, at)?.value_type,
                    ExpressionVariability::Discrete,
                )
            }
            CoordinateInput::Terminal(id) => {
                self.terminals
                    .get(id.index() as usize)
                    .ok_or_else(|| unknown("terminal coordinate", id.index(), at))?;
                let ty = self.intern_type(ValueType::scalar(ScalarType::Boolean), at)?;
                return Ok((ty, ExpressionVariability::Discrete));
            }
            CoordinateInput::FunctionParameter(id) => {
                return self.function_parameter_facts(id, at);
            }
        };
        Ok((ValueTypeId::from_raw(raw), variability))
    }

    pub(crate) fn function_parameter_facts<'dae>(
        &self,
        parameter: FunctionParameterId<'dae>,
        at: DaeProvenance,
    ) -> Result<(ValueTypeId<'dae>, ExpressionVariability), DaeConstructionError> {
        let function = self
            .functions
            .get(parameter.function().index() as usize)
            .ok_or_else(|| unknown("function", parameter.function().index(), at))?;
        let value_type = function
            .parameters
            .get(parameter.ordinal() as usize)
            .copied()
            .ok_or_else(|| unknown("function parameter", parameter.ordinal(), at))?;
        Ok((
            ValueTypeId::from_raw(value_type),
            ExpressionVariability::Continuous,
        ))
    }

    pub(crate) fn function_value_facts<'dae>(
        &self,
        value: FunctionValueId<'dae>,
        at: DaeProvenance,
    ) -> Result<ValueTypeId<'dae>, DaeConstructionError> {
        let value_type = self
            .functions
            .get(value.function().index() as usize)
            .and_then(|function| function.values.get(value.ordinal() as usize))
            .map(|value| value.value_type)
            .ok_or_else(|| unknown("function value", value.ordinal(), at))?;
        Ok(ValueTypeId::from_raw(value_type))
    }

    fn coordinate_variable_facts(
        &self,
        raw: u32,
        roles: &[VariableRole],
        at: DaeProvenance,
    ) -> Result<(u32, ExpressionVariability), DaeConstructionError> {
        let variable = self
            .variables
            .get(raw as usize)
            .ok_or_else(|| unknown("variable", raw, at))?;
        if !roles.contains(&variable.role) {
            return Err(DaeConstructionError::InvalidVariableRole {
                name: variable.name.clone(),
                span: at.span(),
            });
        }
        Ok((variable.value_type, variable.variability))
    }

    pub(crate) fn expect_procedure<'dae>(
        &self,
        function: FunctionId<'dae>,
        arguments: &[ExprId<'dae>],
        provenance: DaeProvenance,
    ) -> Result<(), DaeConstructionError> {
        expect_complete_function(self, function, provenance)?;
        let results = self.checked_call_results(function, arguments, provenance)?;
        if !results.is_empty() {
            return Err(invalid_arity(0, results.len(), provenance));
        }
        Ok(())
    }

    pub(crate) fn function_signature<'dae>(
        &self,
        function: FunctionId<'dae>,
        at: DaeProvenance,
    ) -> Result<(&[u32], &[u32]), DaeConstructionError> {
        self.functions
            .get(function.index() as usize)
            .map(|function| (function.parameters.as_slice(), function.results.as_slice()))
            .ok_or_else(|| unknown("function", function.index(), at))
    }

    pub(crate) fn domain_extents<'dae>(
        &self,
        domain: DomainId<'dae>,
        at: DaeProvenance,
    ) -> Result<&[u32], DaeConstructionError> {
        self.domains
            .get(domain.index() as usize)
            .map(|domain| domain.extents.as_ref())
            .ok_or_else(|| unknown("domain", domain.index(), at))
    }

    pub(crate) fn domain_scalar_count(
        &self,
        domain: DomainId<'_>,
        at: DaeProvenance,
    ) -> Result<usize, DaeConstructionError> {
        self.domains
            .get(domain.index() as usize)
            .map(|domain| domain.scalar_count as usize)
            .ok_or_else(|| unknown("domain", domain.index(), at))
    }

    pub(crate) fn expect_real_residual(
        &self,
        residual: ExprId<'_>,
        shape: ResidualShape,
        at: DaeProvenance,
    ) -> Result<(), DaeConstructionError> {
        self.expect_closed_expression(residual, at)?;
        let ty = self.expr_type(residual, at)?;
        if ty.scalar_type() != ScalarType::Real {
            return Err(DaeConstructionError::TypeMismatch {
                expected: ScalarType::Real,
                found: ty.scalar_type(),
                span: at.span(),
            });
        }
        if matches!(shape, ResidualShape::Scalar) && !ty.is_scalar() {
            return Err(DaeConstructionError::ExpectedScalar { span: at.span() });
        }
        Ok(())
    }

    pub(crate) fn expect_primitive_relation(
        &self,
        relation: ExprId<'_>,
        at: DaeProvenance,
    ) -> Result<(), DaeConstructionError> {
        self.expect_relation_model_arm(relation, at)?;
        for root in self.model_expression_roots(relation.index()) {
            self.expect_closed_coordinates(ExprId::from_raw(root), at)?;
        }
        self.expect_relation_node(relation, at)
    }

    pub(crate) fn expect_domain_relation(
        &self,
        relation: ExprId<'_>,
        domain: DomainId<'_>,
        at: DaeProvenance,
    ) -> Result<(), DaeConstructionError> {
        self.expect_relation_model_arm(relation, at)?;
        for root in self.model_expression_roots(relation.index()) {
            let root = ExprId::from_raw(root);
            self.expect_domain_coordinates(root, domain, at)?;
            self.expect_closed_function_scope(root, at)?;
        }
        self.expect_relation_node(relation, at)
    }

    fn expect_relation_node(
        &self,
        relation: ExprId<'_>,
        at: DaeProvenance,
    ) -> Result<(), DaeConstructionError> {
        let ty = self.expr_type(relation, at)?;
        let node = self
            .expressions
            .nodes
            .get(relation.index() as usize)
            .ok_or_else(|| unknown("expression", relation.index(), at))?;
        if ty.is_scalar()
            && ty.scalar_type() == ScalarType::Boolean
            && matches!(
                node,
                ExprNode::Binary {
                    operator: BinaryOperator::Equal
                        | BinaryOperator::NotEqual
                        | BinaryOperator::Less
                        | BinaryOperator::LessEqual
                        | BinaryOperator::Greater
                        | BinaryOperator::GreaterEqual,
                    ..
                }
            )
        {
            return Ok(());
        }
        Err(DaeConstructionError::ExpectedPrimitiveRelation { span: at.span() })
    }

    pub(crate) fn expect_discrete_value_target_id(
        &self,
        target: u32,
        at: DaeProvenance,
    ) -> Result<(), DaeConstructionError> {
        let variable = self
            .variables
            .get(target as usize)
            .ok_or_else(|| unknown("variable", target, at))?;
        if variable.requires_discrete_value_owner() {
            return Ok(());
        }
        Err(DaeConstructionError::InvalidVariableRole {
            name: variable.name.clone(),
            span: at.span(),
        })
    }

    pub(crate) fn expect_discrete_value_raw(
        &self,
        target: u32,
        value: u32,
        at: DaeProvenance,
    ) -> Result<(), DaeConstructionError> {
        let value = ExprId::from_raw(value);
        self.expect_closed_expression(value, at)?;
        let variable = self
            .variables
            .get(target as usize)
            .ok_or_else(|| unknown("variable", target, at))?;
        if !variable.requires_discrete_value_owner() {
            return Err(DaeConstructionError::InvalidVariableRole {
                name: variable.name.clone(),
                span: at.span(),
            });
        }
        let found = self
            .expressions
            .value_types
            .get(value.index() as usize)
            .copied()
            .ok_or_else(|| unknown("expression", value.index(), at))?;
        self.expect_value_type_compatible(variable.value_type, found, at)
    }

    pub(crate) fn expect_discrete_target_value(
        &self,
        target: crate::discrete_values::DiscreteValueTargetEntry,
        value: u32,
        at: DaeProvenance,
    ) -> Result<(), DaeConstructionError> {
        if target.scalar_selection.is_none() {
            return self.expect_discrete_value_raw(target.variable, value, at);
        }
        self.expect_discrete_value_target_id(target.variable, at)?;
        self.expect_closed_expression(ExprId::from_raw(value), at)?;
        let variable = &self.variables[target.variable as usize];
        let expected = self.value_type_at(variable.value_type, at)?.scalar_type();
        let found = self.expr_type(ExprId::from_raw(value), at)?;
        if expected != found.scalar_type() {
            return Err(DaeConstructionError::TypeMismatch {
                expected,
                found: found.scalar_type(),
                span: at.span(),
            });
        }
        if !found.is_scalar() {
            return Err(DaeConstructionError::ShapeMismatch { span: at.span() });
        }
        Ok(())
    }

    pub(crate) fn expect_discrete_value_topology_open(
        &self,
        declaration: DaeProvenance,
    ) -> Result<(), DaeConstructionError> {
        if self.discrete_value_topology_complete {
            return Err(DaeConstructionError::DuplicateTopology {
                kind: "B.1c topology",
                span: Some(declaration.span()),
            });
        }
        Ok(())
    }

    pub(crate) fn register_required_discrete_value(
        &mut self,
        target: u32,
        declaration: DaeProvenance,
    ) {
        self.required_discrete_value_count += 1;
        self.first_required_discrete_value
            .get_or_insert((target, declaration));
    }

    pub(crate) fn expect_state_update(
        &self,
        state: StateId<'_>,
        value: ExprId<'_>,
        at: DaeProvenance,
    ) -> Result<(), DaeConstructionError> {
        self.expect_closed_expression(value, at)?;
        let variable = self
            .variables
            .get(state.index() as usize)
            .ok_or_else(|| unknown("state", state.index(), at))?;
        if variable.role != VariableRole::State {
            return Err(DaeConstructionError::InvalidVariableRole {
                name: variable.name.clone(),
                span: at.span(),
            });
        }
        let value_type = self
            .expressions
            .value_types
            .get(value.index() as usize)
            .copied()
            .ok_or_else(|| unknown("expression", value.index(), at))?;
        self.expect_value_type_compatible(variable.value_type, value_type, at)
    }

    pub(crate) fn variable(
        &self,
        raw: u32,
        at: DaeProvenance,
    ) -> Result<&VariableEntry, DaeConstructionError> {
        self.variables
            .get(raw as usize)
            .ok_or_else(|| unknown("variable", raw, at))
    }

    /// MLS §12.3: a Modelica body is pure; only an external body may declare
    /// itself `impure`.
    pub(crate) fn function_is_pure(
        &self,
        raw: u32,
        at: DaeProvenance,
    ) -> Result<bool, DaeConstructionError> {
        let entry = self
            .functions
            .get(raw as usize)
            .ok_or_else(|| unknown("function", raw, at))?;
        Ok(entry
            .definition
            .as_ref()
            .and_then(FunctionBodyEntry::external)
            .is_none_or(|external| external.purity.is_pure()))
    }

    pub(crate) fn total_residual_equation_count(&self) -> usize {
        self.continuous_equations.len()
            + self.initialization_equations.len()
            + self.discrete_real_equations.len()
    }

    pub(super) fn finish_construction(
        &self,
    ) -> Result<Box<[model_conditionals::ClosedModelConditional]>, DaeConstructionError> {
        let active_owner = self
            .active_model_arm
            .or_else(|| self.active_model_ancestors.iter().copied().min())
            .map(|arm| self.model_arms[arm as usize].owner)
            .or(self.closing_model_conditional);
        let active_provenance = active_owner
            .map(|owner| self.model_conditionals[owner as usize].provenance)
            .or(self.owned_quotient_surface);
        if let Some(provenance) = active_provenance {
            return Err(DaeConstructionError::InvalidModelActivationScope {
                span: provenance.span(),
            });
        }
        let model_conditionals = self
            .model_conditionals
            .iter()
            .enumerate()
            .map(|(index, entry)| {
                entry
                    .closed
                    .clone()
                    .ok_or_else(|| incomplete("model conditional", index, entry.provenance))
            })
            .collect::<Result<Box<[_]>, _>>()?;
        if self.unfilled_variables != 0 {
            return Err(self.incomplete_arena("variable", &self.variables));
        }
        self.validate_evaluable_dependencies()?;
        if self.unfilled_functions != 0 {
            return Err(self.incomplete_arena("function", &self.functions));
        }
        if self.unfilled_function_folds != 0 {
            let (index, fold) = self
                .function_folds
                .iter()
                .enumerate()
                .find(|(_, entry)| entry.update_definitions.is_empty())
                .expect("private function-fold count matches its arena");
            return Err(DaeConstructionError::IncompleteDefinition {
                kind: "function loop transition",
                index: u32::try_from(index)
                    .expect("checked dense arena remains within u32 capacity"),
                span: fold.provenance.span(),
            });
        }
        if self.unfilled_conditions != 0 {
            return Err(self.incomplete_arena("condition", &self.conditions));
        }
        if let Some(pending) = self
            .pending_quotient_replays
            .iter()
            .find_map(|slot| slot.as_ref())
        {
            return Err(DaeConstructionError::UnconsumedQuotientReplay {
                span: pending.span(),
            });
        }
        if self.required_discrete_value_count != 0 && !self.discrete_value_topology_complete {
            let (index, declaration) = self
                .first_required_discrete_value
                .expect("nonempty B.1c role view has a first declaration");
            return Err(DaeConstructionError::IncompleteDefinition {
                kind: "B.1c topology",
                index,
                span: declaration.span(),
            });
        }
        Ok(model_conditionals)
    }

    fn incomplete_arena<T: DeclaredEntry>(
        &self,
        kind: &'static str,
        entries: &[T],
    ) -> DaeConstructionError {
        let Some((index, entry)) = entries
            .iter()
            .enumerate()
            .find(|(_, entry)| !entry.is_complete())
        else {
            unreachable!("private forward-definition count diverged from its arena");
        };
        DaeConstructionError::IncompleteDefinition {
            kind,
            index: u32::try_from(index)
                .expect("a dense DAE arena cannot exceed its checked u32 capacity"),
            span: entry.declaration().span(),
        }
    }

    pub(crate) fn value_type_at(
        &self,
        raw: u32,
        at: DaeProvenance,
    ) -> Result<&ValueType, DaeConstructionError> {
        self.value_types
            .get(raw as usize)
            .ok_or_else(|| unknown("value type", raw, at))
    }
}

/// Packed scalar width of every value type: `scalar_count` for non-records,
/// the outer extent product times the summed field widths for records.
fn packed_value_counts(value_types: &[ValueType]) -> Box<[Option<usize>]> {
    #[derive(Clone, Copy)]
    enum Slot {
        Unvisited,
        InProgress,
        Done(Option<usize>),
    }
    fn width(types: &[ValueType], slots: &mut [Slot], index: usize) -> Option<usize> {
        match slots.get(index).copied()? {
            Slot::Done(count) => return count,
            Slot::InProgress => return None,
            Slot::Unvisited => {}
        }
        slots[index] = Slot::InProgress;
        let value_type = &types[index];
        let count = if value_type.is_record() {
            let outer = value_type
                .dimensions()
                .iter()
                .try_fold(1usize, |count, extent| count.checked_mul(*extent as usize));
            let record = (0..value_type.record_field_count()).try_fold(0usize, |sum, ordinal| {
                let field = value_type.record_field_type(ordinal)? as usize;
                sum.checked_add(width(types, slots, field)?)
            });
            outer
                .zip(record)
                .and_then(|(outer, record)| outer.checked_mul(record))
        } else {
            value_type.scalar_count()
        };
        slots[index] = Slot::Done(count);
        count
    }
    let mut slots = vec![Slot::Unvisited; value_types.len()];
    (0..value_types.len())
        .map(|index| width(value_types, &mut slots, index))
        .collect()
}

/// The running sum of packed field widths of every record type, one entry
/// past the last field. A type that is not a record, or whose field widths do
/// not all exist and sum without overflow, has no table.
fn record_field_prefixes(
    value_types: &[ValueType],
    packed_counts: &[Option<usize>],
) -> Box<[Option<Box<[usize]>>]> {
    value_types
        .iter()
        .map(|value_type| {
            if !value_type.is_record() {
                return None;
            }
            let mut prefixes = vec![0usize];
            for ordinal in 0..value_type.record_field_count() {
                let field = value_type.record_field_type(ordinal)? as usize;
                let width = (*packed_counts.get(field)?)?;
                prefixes.push(prefixes.last()?.checked_add(width)?);
            }
            Some(prefixes.into_boxed_slice())
        })
        .collect()
}
