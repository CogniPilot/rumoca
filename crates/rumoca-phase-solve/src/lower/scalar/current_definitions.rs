//! Current algebraic reads project the structural engine's exact definition.

use super::*;
use std::collections::BTreeMap;

#[cfg(test)]
mod tests;

/// One dependency path, including substitutions across derivative and event rows.
#[derive(Clone, Copy, PartialEq, Eq)]
pub(super) enum ActiveDefinition<'dae> {
    /// Only a proven scalar order permits re-entry at another scalar.
    Current(u32, Option<usize>),
    Derivative(dae::StateId<'dae>, usize),
}

type DefinitionFacts =
    BTreeMap<u32, Result<(bool, bool), rumoca_phase_structural::SameTickOrderError>>;

#[derive(Clone)]
pub(in crate::lower) struct DefinitionOwner<'dae> {
    definitions: Rc<rumoca_phase_structural::SameTickDefinitions<'dae>>,
    targets: Rc<BTreeSet<u32>>,
    facts: Rc<RefCell<DefinitionFacts>>,
}

impl PartialEq for DefinitionOwner<'_> {
    fn eq(&self, other: &Self) -> bool {
        Rc::ptr_eq(&self.definitions, &other.definitions)
            && Rc::ptr_eq(&self.targets, &other.targets)
    }
}
impl Eq for DefinitionOwner<'_> {}

impl<'dae> DefinitionOwner<'dae> {
    pub(in crate::lower) fn new(
        definitions: Rc<rumoca_phase_structural::SameTickDefinitions<'dae>>,
        targets: Rc<BTreeSet<u32>>,
    ) -> Self {
        Self {
            definitions,
            targets,
            facts: Rc::new(RefCell::new(BTreeMap::new())),
        }
    }

    fn facts(
        &self,
        view: dae::DaeView<'dae>,
        variable: u32,
    ) -> Result<(bool, bool), rumoca_phase_structural::SameTickOrderError> {
        if let Some(facts) = self.facts.borrow().get(&variable) {
            return facts.clone();
        }
        let facts = self
            .definitions
            .read_closure(view, &self.definitions.definition_values(variable), &[])
            .map(|reads| {
                (
                    !reads.is_disjoint(&self.targets),
                    !reads.contains(&variable),
                )
            });
        self.facts.borrow_mut().insert(variable, facts.clone());
        facts
    }
}

impl<'layout, 'dae> ScalarCompiler<'layout, 'dae> {
    pub(in crate::lower) fn with_current_definitions(
        mut self,
        owner: DefinitionOwner<'dae>,
    ) -> Self {
        self.same_tick_definitions = Some(owner);
        self
    }

    pub(in crate::lower) fn current_definition_program(
        mut self,
        owner: DefinitionOwner<'dae>,
        expression: dae::ExprId<'dae>,
        scalar: usize,
    ) -> Result<Vec<solve::LinearOp>, LowerError> {
        self = self.with_current_definitions(owner);
        self.project_current_definitions = true;
        self.program(expression, scalar)
    }

    pub(super) fn inherit_definitions(&mut self, parent: &Self) {
        self.same_tick_definitions = parent.same_tick_definitions.clone();
        self.project_current_definitions = parent.project_current_definitions;
        self.active_definitions = parent.active_definitions.clone();
        self.derivative_definitions = parent.derivative_definitions;
        self.affine_derivative_systems = parent.affine_derivative_systems;
        self.derivative_seeds = parent.derivative_seeds.clone();
    }

    pub(super) fn current_definition(
        &self,
        coordinate: dae::CoordinateView<'dae>,
    ) -> Result<Option<(u32, dae::ExprId<'dae>)>, LowerError> {
        if !self.project_current_definitions || self.sampled_source {
            return Ok(None);
        }
        let Some(owner) = self.same_tick_definitions.as_ref() else {
            return Ok(None);
        };
        let variable = match coordinate {
            dae::CoordinateView::Algebraic(variable) => variable.index(),
            dae::CoordinateView::DiscreteValue(variable) => {
                return Ok(owner
                    .definitions
                    .scalar_event_input_alias(self.view, variable.index())
                    .map(|source| (variable.index(), source)));
            }
            _ => return Ok(None),
        };
        let Some(definition) = owner.definitions.definition(variable) else {
            return Ok(None);
        };
        if !owner.facts(self.view, variable)?.0 {
            return Ok(None);
        }
        Ok(Some((variable, definition)))
    }

    fn current_cycle(&self, variable: u32, scalar: Option<usize>, span: Span) -> LowerError {
        let name = |id| {
            self.same_tick_definitions
                .as_ref()
                .and_then(|owner| owner.definitions.variable_id(id))
                .and_then(|id| self.view.variable(id))
                .map(|v| v.name().to_string())
                .unwrap_or_else(|| format!("coordinate {id}"))
        };
        let edge = ActiveDefinition::Current(variable, scalar);
        let path = self
            .active_definitions
            .iter()
            .skip_while(|&&key| key != edge)
            .copied()
            .chain(std::iter::once(edge))
            .map(|step| match step {
                ActiveDefinition::Current(id, Some(n)) => {
                    format!("{} (element {})", name(id), n + 1)
                }
                ActiveDefinition::Current(id, None) => name(id),
                ActiveDefinition::Derivative(state, n) => {
                    let label = self
                        .view
                        .variable(state.into())
                        .map(|var| var.name().to_string())
                        .unwrap_or_else(|| format!("state {}", state.index()));
                    format!("der({label}) (element {})", n + 1)
                }
            })
            .collect::<Vec<_>>();
        LowerError::non_computable(
            format!(
                "same-tick algebraic definitions require a coupled owner ({})",
                path.join(" -> ")
            ),
            span,
        )
    }

    fn begin_current_definition(
        &mut self,
        variable: u32,
        scalar: Option<usize>,
        span: Span,
    ) -> Result<(), LowerError> {
        let key = ActiveDefinition::Current(variable, scalar);
        if self.active_definitions.contains(&key) {
            return Err(self.current_cycle(variable, scalar, span));
        }
        self.active_definitions.push(key);
        Ok(())
    }

    pub(super) fn current_definition_is_acyclic(&self, variable: u32) -> bool {
        self.same_tick_definitions
            .as_ref()
            .is_some_and(|owner| owner.facts(self.view, variable).is_ok_and(|facts| facts.1))
    }

    /// Whether one expression is this coordinate's whole definition, so an
    /// analysis of that expression covers every scalar of the coordinate.
    pub(super) fn current_definition_is_uniform(&self, variable: u32) -> bool {
        self.same_tick_definitions
            .as_ref()
            .is_some_and(|owner| owner.definitions.definition_values(variable).len() == 1)
    }

    /// The value of scalar `scalar` of a coordinate's exact definition.
    fn current_definition_scalar(
        &mut self,
        variable: u32,
        scalar: usize,
        span: Span,
    ) -> Result<solve::Reg, LowerError> {
        let definition = self
            .same_tick_definitions
            .as_ref()
            .and_then(|owner| owner.definitions.scalar_definition(variable, scalar))
            .ok_or_else(|| LowerError::contract("current definition has no such scalar", span))?;
        match definition.domain {
            Some(domain) => {
                let body = scalar_count(self.view, definition.value);
                self.comprehension(
                    domain,
                    definition.value,
                    definition.point * body + definition.expression_scalar,
                )
            }
            None => self.expression(definition.value, definition.expression_scalar),
        }
    }

    pub(super) fn current_definition_value(
        &mut self,
        (variable, source): (u32, dae::ExprId<'dae>),
        scalar: usize,
        span: Span,
    ) -> Result<solve::Reg, LowerError> {
        if self.view.expression(source).is_some_and(|value| {
            matches!(
                value.operation(),
                dae::ExpressionOperation::Coordinate(dae::CoordinateView::Input(_))
            )
        }) {
            return self.expression(source, scalar);
        }
        // A derivative-seeded program reads a directional derivative, not the
        // value, so it never shares one. A value already derived in this
        // program is complete, so returning it can't hide a re-entered loop.
        let reusable = self.derivative_seeds.is_none();
        if reusable && let Some(&value) = self.current_definition_values.get(&(variable, scalar)) {
            return Ok(value);
        }
        let element = self.has_scalar_order(variable).then_some(scalar);
        self.begin_current_definition(variable, element, span)?;
        let value = self.current_definition_scalar(variable, scalar, span);
        self.active_definitions.pop();
        if reusable && let Ok(value) = value {
            self.current_definition_values
                .insert((variable, scalar), value);
        }
        value
    }

    fn has_scalar_order(&self, variable: u32) -> bool {
        self.same_tick_definitions
            .as_ref()
            .is_some_and(|owner| owner.definitions.scalar_order(variable).is_some())
    }

    pub(super) fn pack_current_definition(
        &mut self,
        coordinate: dae::CoordinateView<'dae>,
        span: Span,
    ) -> Result<Option<solve::Reg>, LowerError> {
        let Some((variable, definition)) = self.current_definition(coordinate)? else {
            return Ok(None);
        };
        self.begin_current_definition(variable, None, span)?;
        let split = self.same_tick_definitions.as_ref().is_some_and(|owner| {
            owner
                .definitions
                .definition_domain(self.view, variable)
                .is_some()
        }) || !self.current_definition_is_uniform(variable);
        let value = if split {
            let scalars = self
                .same_tick_definitions
                .as_ref()
                .and_then(|owner| owner.definitions.variable_id(variable))
                .and_then(|id| self.view.variable(id))
                .map(|node| node.scalar_count())
                .ok_or_else(|| {
                    LowerError::contract("current definition variable resolves", span)
                })?;
            (0..scalars)
                .map(|scalar| self.current_definition_scalar(variable, scalar, span))
                .collect::<Result<Vec<_>, _>>()
                .and_then(|values| self.pack_registers(&values, span))
        } else {
            self.pack_expression(definition)
        };
        self.active_definitions.pop();
        value.map(Some)
    }

    pub(super) fn with_entry_definition_reads(
        &mut self,
        owner: ActivationCondition<'dae>,
        span: Span,
    ) -> Result<solve::Reg, LowerError> {
        let previous_mode = std::mem::replace(&mut self.project_current_definitions, false);
        self.enter_context(ScalarContextFrame::EntryDefinitions {
            parent: self.context_id,
        });
        let value = self.materialize_activation_condition(owner, span);
        self.leave_context();
        self.project_current_definitions = previous_mode;
        value
    }
}
