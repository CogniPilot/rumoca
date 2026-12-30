use std::marker::PhantomData;

use rumoca_core::ClockRational;

use crate::conditions::ConditionNode;
use crate::expression::ExprNode;
use crate::model::{Storage, check_provenance, checked_u32, unknown};
use crate::{
    ConditionId, DaeConstructionError, DaeProvenance, EventActionId, ExprId, ScalarType, StateId,
    TimeEventId,
};

#[derive(Debug, Clone, PartialEq, serde::Serialize)]
#[serde(untagged)]
pub(crate) enum TimeEventKind {
    Static { instant: ClockRational },
    Dynamic { deadline: u32 },
}

#[derive(Debug, Clone, PartialEq, serde::Serialize)]
#[serde(deny_unknown_fields)]
pub(crate) struct TimeEventEntry {
    #[serde(flatten)]
    pub(crate) kind: TimeEventKind,
    pub(crate) provenance: DaeProvenance,
}

#[derive(Debug, Clone, PartialEq, Eq, serde::Serialize)]
#[serde(rename_all = "snake_case")]
pub(crate) enum EventActionKind {
    Assert {
        message: u32,
    },
    Warning {
        message: u32,
        condition: u32,
    },
    Terminate {
        message: u32,
    },
    Print {
        message: u32,
    },
    Reinitialize {
        state: u32,
        value: u32,
    },
    Invoke {
        call: u32,
    },
    Procedure {
        function: u32,
        arguments: Box<[u32]>,
    },
}

/// The MLS §8.3.7 level of a function assertion.
///
/// An error-level assertion aborts the current evaluation when its condition
/// is false. A warning-level assertion never aborts it and has no influence
/// on the behavior of the model: its condition is evaluated without events
/// and a violation is only reported.
#[derive(
    Debug, Clone, Copy, Default, PartialEq, Eq, Hash, serde::Serialize, serde::Deserialize,
)]
#[serde(rename_all = "snake_case")]
pub enum AssertionLevel {
    #[default]
    Error,
    Warning,
}

#[derive(Debug, Clone, PartialEq, serde::Serialize)]
#[serde(deny_unknown_fields)]
pub(crate) struct EventActionEntry {
    pub(crate) trigger: u32,
    pub(crate) guard: u32,
    pub(crate) kind: EventActionKind,
    pub(crate) provenance: DaeProvenance,
}

#[derive(Debug, Clone, Copy)]
pub struct TimeEventView<'dae> {
    pub(crate) operation: TimeEventOperation<'dae>,
    pub(crate) provenance: DaeProvenance,
}

#[derive(Debug, Clone, Copy)]
pub enum TimeEventOperation<'dae> {
    Static(&'dae ClockRational),
    Dynamic(ExprId<'dae>),
}

impl<'dae> TimeEventView<'dae> {
    pub const fn operation(self) -> TimeEventOperation<'dae> {
        self.operation
    }

    pub const fn instant(self) -> Option<&'dae ClockRational> {
        match self.operation {
            TimeEventOperation::Static(instant) => Some(instant),
            TimeEventOperation::Dynamic(_) => None,
        }
    }

    pub const fn deadline(self) -> Option<ExprId<'dae>> {
        match self.operation {
            TimeEventOperation::Static(_) => None,
            TimeEventOperation::Dynamic(deadline) => Some(deadline),
        }
    }

    pub const fn provenance(self) -> DaeProvenance {
        self.provenance
    }
}

#[derive(Debug, Clone, Copy)]
pub enum EventActionOperation<'dae> {
    Assert {
        message: ExprId<'dae>,
    },
    /// A warning-level assertion (MLS §8.3.7). `condition` is the Boolean
    /// expression that holds unless the warning is violated; it is evaluated
    /// without events and is no event condition, so it owns no relation,
    /// memory, or root. The action reports while its guard is active and
    /// `condition` is false, and never aborts.
    Warning {
        message: ExprId<'dae>,
        condition: ExprId<'dae>,
    },
    Terminate {
        message: ExprId<'dae>,
    },
    /// One MLS 3.7 §12.9 `ModelicaInternal_print` call to the terminal: the
    /// String `message` is reported, followed by a line end, each time the
    /// action is active at a settled event.
    Print {
        message: ExprId<'dae>,
    },
    /// Execute a function statement for its effects. Its original call
    /// occurrence owns the arguments. An initialization writer may also
    /// bind that occurrence to a Boolean definition in B.1c.
    Invoke {
        call: ExprId<'dae>,
    },
    /// The callee declares no results. Its arguments belong to this action.
    Procedure {
        function: crate::FunctionId<'dae>,
        arguments: crate::ExpressionOperands<'dae>,
    },
    Reinitialize {
        state: StateId<'dae>,
        value: ExprId<'dae>,
    },
}

#[derive(Debug, Clone, Copy)]
pub struct EventActionView<'dae> {
    pub(crate) trigger: ConditionId<'dae>,
    pub(crate) guard: ConditionId<'dae>,
    pub(crate) operation: EventActionOperation<'dae>,
    pub(crate) provenance: DaeProvenance,
}

impl<'dae> EventActionView<'dae> {
    pub const fn trigger(self) -> ConditionId<'dae> {
        self.trigger
    }

    pub const fn guard(self) -> ConditionId<'dae> {
        self.guard
    }

    pub const fn operation(self) -> EventActionOperation<'dae> {
        self.operation
    }

    pub const fn provenance(self) -> DaeProvenance {
        self.provenance
    }
}

pub struct Events<'storage, 'dae> {
    pub(crate) source_map: &'storage rumoca_core::SourceMap,
    pub(crate) storage: &'storage mut Storage,
    pub(crate) marker: PhantomData<&'dae mut &'dae ()>,
}

impl<'dae> Events<'_, 'dae> {
    pub fn time_event(
        &mut self,
        instant: ClockRational,
        provenance: DaeProvenance,
    ) -> Result<TimeEventId<'dae>, DaeConstructionError> {
        check_provenance(self.source_map, provenance)?;
        let instant =
            ClockRational::new(instant.numerator(), instant.denominator()).map_err(|source| {
                DaeConstructionError::InvalidClockLattice {
                    source,
                    span: provenance.span(),
                }
            })?;
        let raw = checked_u32(
            self.storage.time_events.len(),
            "time event arena",
            provenance,
        )?;
        self.storage.time_events.push(TimeEventEntry {
            kind: TimeEventKind::Static { instant },
            provenance,
        });
        Ok(TimeEventId::from_raw(raw))
    }

    /// Own a time-event deadline. Discrete/parameter deadlines are announced
    /// as ordinary time events; continuously state-dependent deadlines are
    /// lowered to checked FMI event-indicator sources so an integrator cannot
    /// step across their moving zero surface.
    pub fn dynamic_time_event(
        &mut self,
        deadline: ExprId<'dae>,
        provenance: DaeProvenance,
    ) -> Result<TimeEventId<'dae>, DaeConstructionError> {
        check_provenance(self.source_map, provenance)?;
        self.storage
            .expect_closed_expression(deadline, provenance)?;
        let ty = self.storage.expr_type(deadline, provenance)?;
        if !ty.is_scalar() || ty.scalar_type() != ScalarType::Real {
            return Err(DaeConstructionError::InvalidDynamicTimeEventDeadline {
                span: provenance.span(),
            });
        }
        let raw = checked_u32(
            self.storage.time_events.len(),
            "time event arena",
            provenance,
        )?;
        self.storage.time_events.push(TimeEventEntry {
            kind: TimeEventKind::Dynamic {
                deadline: deadline.index(),
            },
            provenance,
        });
        Ok(TimeEventId::from_raw(raw))
    }

    pub fn assert(
        &mut self,
        trigger: ConditionId<'dae>,
        guard: ConditionId<'dae>,
        message: ExprId<'dae>,
        provenance: DaeProvenance,
    ) -> Result<EventActionId<'dae>, DaeConstructionError> {
        self.message_action(
            trigger,
            guard,
            message,
            provenance,
            EventActionKind::Assert {
                message: message.index(),
            },
        )
    }

    /// One MLS §8.3.7 warning-level assertion: report `message` while `guard`
    /// is active on `trigger` and the Boolean `condition` is false.
    pub fn warning(
        &mut self,
        trigger: ConditionId<'dae>,
        guard: ConditionId<'dae>,
        condition: ExprId<'dae>,
        message: ExprId<'dae>,
        provenance: DaeProvenance,
    ) -> Result<EventActionId<'dae>, DaeConstructionError> {
        self.expect_scalar(condition, ScalarType::Boolean, provenance)?;
        self.message_action(
            trigger,
            guard,
            message,
            provenance,
            EventActionKind::Warning {
                message: message.index(),
                condition: condition.index(),
            },
        )
    }

    pub fn terminate(
        &mut self,
        trigger: ConditionId<'dae>,
        guard: ConditionId<'dae>,
        message: ExprId<'dae>,
        provenance: DaeProvenance,
    ) -> Result<EventActionId<'dae>, DaeConstructionError> {
        self.message_action(
            trigger,
            guard,
            message,
            provenance,
            EventActionKind::Terminate {
                message: message.index(),
            },
        )
    }

    /// Report `message` on the terminal each time `guard` is active on
    /// `trigger` (MLS 3.7 §12.9, `Modelica.Utilities.Streams.print`).
    pub fn print(
        &mut self,
        trigger: ConditionId<'dae>,
        guard: ConditionId<'dae>,
        message: ExprId<'dae>,
        provenance: DaeProvenance,
    ) -> Result<EventActionId<'dae>, DaeConstructionError> {
        self.message_action(
            trigger,
            guard,
            message,
            provenance,
            EventActionKind::Print {
                message: message.index(),
            },
        )
    }

    /// Retain a call with no receiver under its statement activation.
    pub fn invoke(
        &mut self,
        trigger: ConditionId<'dae>,
        guard: ConditionId<'dae>,
        call: ExprId<'dae>,
        provenance: DaeProvenance,
    ) -> Result<EventActionId<'dae>, DaeConstructionError> {
        self.expect_call_activation(trigger, guard, provenance)?;
        self.storage.expect_closed_expression(call, provenance)?;
        let owns_call = matches!(
            self.storage.expressions.nodes.get(call.index() as usize),
            Some(ExprNode::Call { owner, output: 0, derivative: None, .. }) if *owner == call.index()
        );
        if !owns_call || self.storage.expr_provenance(call, provenance)? != provenance {
            return Err(DaeConstructionError::InvalidEventInvocation {
                span: provenance.span(),
            });
        }
        self.insert_action(
            trigger,
            guard,
            EventActionKind::Invoke { call: call.index() },
            provenance,
        )
    }

    pub fn procedure(
        &mut self,
        trigger: ConditionId<'dae>,
        guard: ConditionId<'dae>,
        function: crate::FunctionId<'dae>,
        arguments: &[ExprId<'dae>],
        provenance: DaeProvenance,
    ) -> Result<EventActionId<'dae>, DaeConstructionError> {
        self.expect_call_activation(trigger, guard, provenance)?;
        self.storage
            .expect_procedure(function, arguments, provenance)?;
        for &argument in arguments {
            self.storage
                .expect_closed_expression(argument, provenance)?;
        }
        self.insert_action(
            trigger,
            guard,
            EventActionKind::Procedure {
                function: function.index(),
                arguments: arguments.iter().copied().map(ExprId::index).collect(),
            },
            provenance,
        )
    }

    fn expect_call_activation(
        &self,
        trigger: ConditionId<'dae>,
        guard: ConditionId<'dae>,
        provenance: DaeProvenance,
    ) -> Result<(), DaeConstructionError> {
        if matches!(
            self.expect_activation(trigger, guard, provenance)?,
            ConditionNode::Always
        ) {
            return Err(DaeConstructionError::InvalidEventInvocation {
                span: provenance.span(),
            });
        }
        Ok(())
    }

    pub fn reinitialize(
        &mut self,
        trigger: ConditionId<'dae>,
        guard: ConditionId<'dae>,
        state: StateId<'dae>,
        value: ExprId<'dae>,
        provenance: DaeProvenance,
    ) -> Result<EventActionId<'dae>, DaeConstructionError> {
        self.expect_activation(trigger, guard, provenance)?;
        self.storage.expect_state_update(state, value, provenance)?;
        self.insert_action(
            trigger,
            guard,
            EventActionKind::Reinitialize {
                state: state.index(),
                value: value.index(),
            },
            provenance,
        )
    }

    fn message_action(
        &mut self,
        trigger: ConditionId<'dae>,
        guard: ConditionId<'dae>,
        message: ExprId<'dae>,
        provenance: DaeProvenance,
        kind: EventActionKind,
    ) -> Result<EventActionId<'dae>, DaeConstructionError> {
        self.expect_activation(trigger, guard, provenance)?;
        self.expect_scalar(message, ScalarType::String, provenance)?;
        self.insert_action(trigger, guard, kind, provenance)
    }

    fn expect_scalar(
        &self,
        expression: ExprId<'dae>,
        expected: ScalarType,
        provenance: DaeProvenance,
    ) -> Result<(), DaeConstructionError> {
        self.storage
            .expect_closed_expression(expression, provenance)?;
        let ty = self.storage.expr_type(expression, provenance)?;
        if !ty.is_scalar() || ty.scalar_type() != expected {
            return Err(DaeConstructionError::TypeMismatch {
                expected,
                found: ty.scalar_type(),
                span: provenance.span(),
            });
        }
        Ok(())
    }

    fn expect_activation(
        &self,
        trigger: ConditionId<'dae>,
        guard: ConditionId<'dae>,
        provenance: DaeProvenance,
    ) -> Result<&ConditionNode, DaeConstructionError> {
        check_provenance(self.source_map, provenance)?;
        let condition = |id: ConditionId<'dae>| {
            self.storage
                .conditions
                .get(id.index() as usize)
                .ok_or_else(|| unknown("condition", id.index(), provenance))?
                .node
                .as_ref()
                .ok_or_else(|| DaeConstructionError::IncompleteDefinition {
                    kind: "event guard condition",
                    index: id.index(),
                    span: provenance.span(),
                })
        };
        let trigger = condition(trigger)?;
        condition(guard)?;
        Ok(trigger)
    }

    fn insert_action(
        &mut self,
        trigger: ConditionId<'dae>,
        guard: ConditionId<'dae>,
        kind: EventActionKind,
        provenance: DaeProvenance,
    ) -> Result<EventActionId<'dae>, DaeConstructionError> {
        let raw = checked_u32(
            self.storage.event_actions.len(),
            "event action arena",
            provenance,
        )?;
        self.storage.event_actions.push(EventActionEntry {
            trigger: trigger.index(),
            guard: guard.index(),
            kind,
            provenance,
        });
        Ok(EventActionId::from_raw(raw))
    }
}
