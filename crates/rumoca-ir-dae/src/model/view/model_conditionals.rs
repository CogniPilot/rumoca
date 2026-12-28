//! Read-only identities of construction-issued model conditional arms.

use super::*;

#[derive(Clone, Copy)]
pub struct ModelConditionalView<'dae> {
    view: DaeView<'dae>,
    owner: u32,
}

impl<'dae> ModelConditionalView<'dae> {
    pub const fn index(self) -> u32 {
        self.owner
    }
    pub fn kind(self) -> ModelConditionalKind {
        self.entry().kind
    }
    /// The selected operand of a scalar logical operation, if any.
    pub fn logical_rhs(self) -> Option<ExprId<'dae>> {
        let short = self.kind().short_circuit_value()?;
        let expression = self
            .view
            .expression(self.expression())
            .expect("checked model conditional");
        let ExpressionOperation::Conditional(operands) = expression.operation() else {
            unreachable!("closed model conditional owns its expression")
        };
        Some(
            operands
                .get(1 + usize::from(short))
                .expect("checked logical operand"),
        )
    }
    pub fn condition(self) -> ExprId<'dae> {
        ExprId::from_raw(self.entry().condition)
    }
    pub fn guards(self) -> [ExprId<'dae>; 2] {
        self.entry()
            .arms
            .map(|arm| ExprId::from_raw(self.view.dae.storage.model_arms[arm as usize].guard))
    }
    /// Canonical operations consumed by this checked activation owner.
    /// The source condition may settle; its issued negation and parent guards
    /// retain their operation identities when a whole DAE is reconstructed.
    pub fn guard_operations(self) -> impl Iterator<Item = ExprId<'dae>> {
        self.entry()
            .guard_operations
            .into_iter()
            .flatten()
            .map(ExprId::from_raw)
    }
    pub fn parent_arm(self) -> Option<ModelArm<'dae>> {
        self.view.dae.storage.model_arms[self.entry().arms[0] as usize]
            .parent
            .map(|index| ModelArm {
                index,
                marker: PhantomData,
            })
    }
    pub fn arm(self, selected: bool) -> ModelArm<'dae> {
        ModelArm {
            index: self.entry().arms[usize::from(!selected)],
            marker: PhantomData,
        }
    }
    pub fn expression(self) -> ExprId<'dae> {
        ExprId::from_raw(self.entry().expression)
    }
    pub fn provenance(self) -> DaeProvenance {
        self.entry().provenance
    }
    fn entry(self) -> &'dae crate::model::model_conditionals::ClosedModelConditional {
        &self.view.dae.storage.model_conditionals[self.owner as usize]
    }
}

impl<'dae> DaeView<'dae> {
    pub fn model_conditional_count(self) -> usize {
        self.dae.storage.model_conditionals.len()
    }
    pub fn model_conditional_at(self, owner: usize) -> Option<ModelConditionalView<'dae>> {
        (owner < self.model_conditional_count()).then_some(ModelConditionalView {
            view: self,
            owner: owner as u32,
        })
    }
    pub fn model_conditional_of(
        self,
        expression: ExprId<'dae>,
    ) -> Option<ModelConditionalView<'dae>> {
        self.dae.storage.expressions.model_conditional_owners[expression.index() as usize]
            .map(|owner| ModelConditionalView { view: self, owner })
    }
    /// The immediately enclosing conditional, independent of any nested
    /// conditional the expression may itself introduce.
    pub fn enclosing_model_conditional(
        self,
        expression: ExprId<'dae>,
    ) -> Option<ModelConditionalView<'dae>> {
        let arm = self.model_arm_of(expression)?;
        let owner = self.dae.storage.model_arms[arm.index() as usize].owner;
        Some(ModelConditionalView { view: self, owner })
    }
    /// Value activation of an expression constructed in a model arm.
    /// Its separately published numeric surface and Boolean observation
    /// must use the same activation policy.
    pub fn model_activation_guard(self, expression: ExprId<'dae>) -> Option<ExprId<'dae>> {
        crate::model::model_conditionals::activation_guard(
            &self.dae.storage.expressions.model_arm_scopes,
            &self.dae.storage.model_arms,
            expression.index(),
        )
        .map(ExprId::from_raw)
    }
    /// Data and activation roots of one checked model expression. Scheduling
    /// and dependency proofs must include the issued guard, not only the value.
    pub fn model_expression_roots(
        self,
        expression: ExprId<'dae>,
    ) -> impl Iterator<Item = ExprId<'dae>> {
        crate::model::model_conditionals::expression_roots(
            &self.dae.storage.expressions.model_arm_scopes,
            &self.dae.storage.model_arms,
            expression.index(),
        )
        .map(ExprId::from_raw)
    }
    pub fn model_arm_of(self, expression: ExprId<'dae>) -> Option<ModelArm<'dae>> {
        self.dae.storage.expressions.model_arm_scopes[expression.index() as usize].map(|index| {
            ModelArm {
                index,
                marker: PhantomData,
            }
        })
    }
}
