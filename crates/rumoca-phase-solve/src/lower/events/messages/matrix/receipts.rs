//! Join the statement-order invocation and its single conditional Boolean
//! definition by call identity. The B.1c ordering alone is simultaneous.

use super::*;

#[derive(Default)]
pub(in crate::lower::events) struct Receipts<'dae> {
    calls: HashMap<dae::ExprId<'dae>, usize>,
    owners: BTreeSet<usize>,
}

impl<'dae> Receipts<'dae> {
    pub(in crate::lower::events) fn owns(&self, index: usize) -> bool {
        self.owners.contains(&index)
    }

    pub(super) fn receiver(&self, call: dae::ExprId<'dae>) -> Option<usize> {
        self.calls.get(&call).copied()
    }

    pub(in crate::lower::events) fn derive(view: dae::DaeView<'dae>) -> Result<Self, LowerError> {
        let mut results = Self::default();
        let mut invocations = HashMap::new();
        for (_, action) in view.event_actions() {
            if let dae::EventActionOperation::Invoke { call } = action.operation()
                && action.trigger() == action.guard()
                && matches!(
                    view.resolved_condition(action.trigger()).operation(),
                    dae::ConditionOperation::Initial
                )
                && external_call(view, call, Io::WriteRealMatrix).is_some()
                && invocations.insert(call, action.trigger()).is_some()
            {
                return Err(LowerError::unsupported(
                    "duplicate initialization matrix invocation",
                    action.provenance().span(),
                ));
            }
        }
        if invocations.is_empty() {
            return Ok(results);
        }
        for i in 0..view.discrete_value_owner_count() {
            let owner = view
                .discrete_value_owner(
                    view.discrete_value_owner_id(i)
                        .expect("dense B.1c identity"),
                )
                .expect("checked B.1c owner");
            let Some((call, guard, variable)) = definition(owner) else {
                continue;
            };
            if invocations.get(&call) != Some(&guard) {
                continue;
            }
            if fixed_matrix_input(view, call).is_none() {
                // The ordinary unsupported-external diagnostic retains this call's source.
                continue;
            }
            if results.calls.insert(call, variable).is_some() {
                return Err(LowerError::unsupported(
                    "a matrix call has more than one receiver",
                    owner.provenance().span(),
                ));
            }
            results.owners.insert(i);
        }
        invocations.retain(|call, _| results.calls.contains_key(call));
        results.check_sequence(view, &invocations)?;
        Ok(results)
    }

    fn check_sequence(
        &self,
        view: dae::DaeView<'dae>,
        invocations: &HashMap<dae::ExprId<'dae>, dae::ConditionId<'dae>>,
    ) -> Result<(), LowerError> {
        if self.calls.is_empty() {
            return Ok(());
        }
        let mut labels = BTreeMap::new();
        for (_, action) in view.event_actions() {
            let span = action.provenance().span();
            let writer = match action.operation() {
                dae::EventActionOperation::Invoke { call } => self.receiver(call).map(|_| call),
                _ => None,
            };
            if writer.is_none()
                && invocations
                    .values()
                    .any(|trigger| *trigger == action.trigger())
            {
                return Err(LowerError::unsupported(
                    "initial matrix results cannot be interleaved with other effects",
                    span,
                ));
            }
            let Some(call) = writer else {
                continue;
            };
            let args = external_call(view, call, Io::WriteRealMatrix).expect("checked writer");
            let (label, _, write) = destination(view, args, &[]).ok_or_else(|| {
                LowerError::unsupported(
                    "expected a local matrix label, name and supported MAT version",
                    span,
                )
            })?;
            if write == SolveMatrixWrite::Append4
                && labels.get(&label) != Some(&(action.trigger(), SolveMatrixWrite::Replace4))
            {
                return Err(LowerError::unsupported(
                    "MAT append requires an earlier v4 replacement in the same initial() branch",
                    span,
                ));
            }
            if write != SolveMatrixWrite::Append4
                && labels.insert(label, (action.trigger(), write)).is_some()
            {
                return Err(LowerError::unsupported(
                    "multiple writers replacing one matrix output",
                    span,
                ));
            }
        }
        Ok(())
    }
}

fn definition<'dae>(
    owner: dae::DiscreteValueOwnerView<'dae>,
) -> Option<(dae::ExprId<'dae>, dae::ConditionId<'dae>, usize)> {
    if owner.structure().is_some()
        || owner.observed()
        || owner.targets().len() != 1
        || owner.branches().len() != 1
    {
        return None;
    }
    let target = owner.targets().get(0)?;
    let branch = owner.branches().get(0)?;
    let dae::DiscreteBranchActivation::When { trigger, guard } = branch.activation() else {
        return None;
    };
    if target.scalar_selection().is_some() || trigger != guard {
        return None;
    }
    Some((branch.values().get(0)?.0, guard, target.index() as usize))
}

fn fixed_matrix_input<'dae>(view: dae::DaeView<'dae>, call: dae::ExprId<'dae>) -> Option<()> {
    let args = external_call(view, call, Io::WriteRealMatrix)?;
    let Op::Coordinate(CoordinateView::Parameter(parameter)) =
        view.expression(args.get(2)?)?.operation()
    else {
        return None;
    };
    if view.variable(parameter.into())?.fixed_uniform() == Some(false)
        || view
            .initial_parameter_values()
            .any(|item| item.target().index() == parameter.index())
    {
        return None;
    }
    Some(())
}

pub(super) fn push(
    context: MessageActionContext<'_, '_>,
    output: solve::SolveMatrixOutput,
    action: dae::EventActionView<'_>,
    actions: &mut Vec<solve::SolveEventAction>,
    conditions: &mut ScalarRows,
) -> Result<(), LowerError> {
    let span = action.provenance().span();
    let index = context
        .layout
        .solve_layout
        .initial_event_parameter_index
        .ok_or_else(|| LowerError::contract("initial matrix writer lost its activation", span))?;
    conditions.push(
        vec![
            solve::LinearOp::LoadP { dst: 0, index },
            solve::LinearOp::StoreOutput { src: 0 },
        ],
        span,
        actions.len(),
    );
    actions.push(solve::SolveEventAction {
        kind: solve::SolveEventActionKind::Matrix(Box::new(output)),
        message: solve::SolveEventMessage::default(),
        span,
        origin: action.provenance().origin().to_string(),
        clock_owner: None,
        assertion_projection: None,
    });
    Ok(())
}
