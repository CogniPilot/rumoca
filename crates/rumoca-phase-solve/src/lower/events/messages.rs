//! Solve lowering of event-action messages (`assert`/`terminate` text).
//!
//! Every numeric conversion and format operand runs under the same clock
//! as the action guard. Text concatenation introduces no clock of its own.

mod matrix;

use super::*;
pub(super) use matrix::{Receipts, push_invocation};

#[derive(Clone, Copy)]
pub(super) struct MessageActionContext<'borrow, 'dae> {
    pub(super) view: dae::DaeView<'dae>,
    pub(super) layout: &'borrow EventCompilationContext<'borrow, 'dae>,
    pub(super) clocks: &'borrow LoweredClocks<'dae>,
}

pub(super) fn push_message_action<'dae>(
    context: MessageActionContext<'_, 'dae>,
    action: dae::EventActionView<'dae>,
    message: dae::ExprId<'dae>,
    kind: solve::SolveEventActionKind,
    holds: Option<dae::ExprId<'dae>>,
    actions: &mut Vec<solve::SolveEventAction>,
    conditions: &mut ScalarRows,
) -> Result<(), LowerError> {
    let message = context.operands(action).lower(message)?;
    push_action(context, action, message, kind, holds, actions, conditions)
}

impl<'borrow, 'dae> MessageActionContext<'borrow, 'dae> {
    fn operands(self, action: dae::EventActionView<'dae>) -> MessageOperands<'borrow, 'dae> {
        MessageOperands {
            view: self.view,
            layout: self.layout,
            clock: condition_clock_owner(self.view, action.guard()),
        }
    }
}

fn push_action<'dae>(
    context: MessageActionContext<'_, 'dae>,
    action: dae::EventActionView<'dae>,
    message: solve::SolveEventMessage,
    kind: solve::SolveEventActionKind,
    holds: Option<dae::ExprId<'dae>>,
    actions: &mut Vec<solve::SolveEventAction>,
    conditions: &mut ScalarRows,
) -> Result<(), LowerError> {
    let MessageActionContext {
        view,
        layout,
        clocks,
    } = context;
    let span = action.provenance().span();
    let compiler = layout.scalar_compiler(view, None);
    let clock = condition_clock_owner(view, action.guard());
    let program = match (clock, holds) {
        (Some(clock), None) => {
            compiler.clocked_action_condition_program(clock, action.guard(), span)?
        }
        (Some(clock), Some(holds)) => {
            compiler.clocked_warning_condition_program(clock, action.guard(), holds, span)?
        }
        (None, holds) => {
            let trigger_memory = condition_memory(layout, action.trigger(), span)?;
            match holds {
                None => compiler.edge_condition_program(
                    action.trigger(),
                    action.guard(),
                    trigger_memory,
                    span,
                )?,
                Some(holds) => compiler.warning_condition_program(
                    action.trigger(),
                    action.guard(),
                    trigger_memory,
                    holds,
                    span,
                )?,
            }
        }
    };
    conditions.push(program, span, actions.len());
    actions.push(solve::SolveEventAction {
        kind,
        message,
        span,
        origin: action.provenance().origin().to_string(),
        clock_owner: clock.map(|clock| clocks.clock(clock)).transpose()?,
        assertion_projection: None,
    });
    Ok(())
}

#[derive(Clone, Copy)]
struct MessageOperands<'borrow, 'dae> {
    view: dae::DaeView<'dae>,
    layout: &'borrow EventCompilationContext<'borrow, 'dae>,
    clock: Option<dae::ClockId<'dae>>,
}

impl<'dae> MessageOperands<'_, 'dae> {
    fn program(self, value: dae::ExprId<'dae>) -> Result<Vec<solve::LinearOp>, LowerError> {
        let compiler = self.layout.scalar_compiler(self.view, None);
        match self.clock {
            Some(clock) => compiler.clocked_program(clock, value, 0),
            None => compiler.program(value, 0),
        }
    }

    fn lower(self, message: dae::ExprId<'dae>) -> Result<solve::SolveEventMessage, LowerError> {
        let mut parts = Vec::new();
        self.append_parts(message, &mut parts)?;
        Ok(solve::SolveEventMessage { parts })
    }

    fn append_parts(
        self,
        message: dae::ExprId<'dae>,
        parts: &mut Vec<solve::SolveEventMessagePart>,
    ) -> Result<(), LowerError> {
        let expression = self
            .view
            .expression(message)
            .expect("checked event message expression resolves");
        match expression.operation() {
            dae::ExpressionOperation::Literal(dae::DaeLiteral::String(message)) => {
                parts.push(solve::SolveEventMessagePart::Text(message.clone()));
                Ok(())
            }
            dae::ExpressionOperation::Binary {
                operator: dae::BinaryOperator::Add,
                lhs,
                rhs,
            } if expression.value_type().scalar_type() == dae::ScalarType::String => {
                self.append_parts(lhs, parts)?;
                self.append_parts(rhs, parts)
            }
            dae::ExpressionOperation::StringConversion { value, format, .. } => {
                self.conversion(value, value, format, parts)
            }
            // MLS 3.7 §8.3.7, §8.3.8: a message is any String expression. A
            // String parameter (`terminate(terminationText)` in
            // `Modelica.Blocks.Logical.TerminateSimulation`) has the value of
            // its declaration; the runtime owns no String storage, so that
            // value is the message.
            dae::ExpressionOperation::Coordinate(dae::CoordinateView::Parameter(parameter))
                if expression.value_type().scalar_type() == dae::ScalarType::String =>
            {
                let value = crate::lower::message_text::declared(self.view, parameter).ok_or_else(|| {
                LowerError::unsupported(
                    "a String parameter read by a Solve event message has no declared value",
                    expression.provenance().span(),
                )
            })?;
                self.append_parts(value, parts)
            }
            _ => Err(crate::lower::message_text::unsupported(
                self.view,
                expression,
                "Solve event messages require String literals, concatenation, or checked String conversions",
            )),
        }
    }

    fn conversion(
        self,
        source_value: dae::ExprId<'dae>,
        value: dae::ExprId<'dae>,
        format: dae::StringConversionFormatView<'dae>,
        parts: &mut Vec<solve::SolveEventMessagePart>,
    ) -> Result<(), LowerError> {
        let source = match self
            .view
            .expression(source_value)
            .expect("checked String conversion value resolves")
            .value_type()
            .scalar_type()
        {
            dae::ScalarType::Real => solve::SolveStringConversionSource::Real,
            dae::ScalarType::Integer => solve::SolveStringConversionSource::Integer,
            dae::ScalarType::Boolean => solve::SolveStringConversionSource::Boolean,
            dae::ScalarType::Enumeration | dae::ScalarType::String | dae::ScalarType::Record => {
                unreachable!("checked String conversion has a supported scalar source")
            }
        };
        let value = self.program(value)?;
        let format = self.format(format)?;
        parts.push(solve::SolveEventMessagePart::Conversion {
            value,
            source,
            format,
        });
        Ok(())
    }

    fn format(
        self,
        format: dae::StringConversionFormatView<'dae>,
    ) -> Result<solve::SolveStringConversionFormat, LowerError> {
        Ok(match format {
            dae::StringConversionFormatView::Options {
                minimum_length,
                left_justified,
                significant_digits,
            } => solve::SolveStringConversionFormat::Options {
                minimum_length: self.option(minimum_length)?,
                left_justified: self.option(left_justified)?,
                significant_digits: self.option(significant_digits)?,
            },
            dae::StringConversionFormatView::Format { value } => {
                let expression = self
                    .view
                    .expression(value)
                    .expect("checked String format expression resolves");
                return Err(LowerError::unsupported(
                    "explicit String format is not representable in checked Solve event messages",
                    expression.provenance().span(),
                ));
            }
        })
    }

    fn option(
        self,
        value: Option<dae::ExprId<'dae>>,
    ) -> Result<Option<Vec<solve::LinearOp>>, LowerError> {
        value.map(|value| self.program(value)).transpose()
    }
}
