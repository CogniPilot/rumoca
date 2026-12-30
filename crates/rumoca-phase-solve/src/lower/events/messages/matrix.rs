//! A matrix write with a discarded result can publish one Modelica array
//! at a settled event. A wrapper may first clear that same output. Its
//! cleanup must leave the slot empty whether or not a value was present.
//! No path or external entry point is passed to the runtime.

mod receipts;

use super::*;
use crate::lower::message_text;
use dae::{
    CoordinateView, DaeLiteral, ExpressionOperation as Op, FunctionStatementView as Statement,
    IoInterface as Io,
};
pub(in crate::lower::events) use receipts::Receipts;
use solve::SolveMatrixWrite;

pub(in crate::lower::events) fn push_invocation<'dae>(
    context: MessageActionContext<'_, 'dae>,
    action: dae::EventActionView<'dae>,
    call: dae::ExprId<'dae>,
    actions: &mut Vec<solve::SolveEventAction>,
    conditions: &mut ScalarRows,
) -> Result<(), LowerError> {
    let operands = context.operands(action);
    let memory = condition_memory(context.layout, action.trigger(), action.provenance().span())?;
    let mut compiler = context
        .layout
        .discrete_scalar_compiler(context.view, None)
        .event_call_compiler(
            operands.clock,
            (action.trigger(), action.guard(), call, memory),
        );
    let receiver = context.layout.receipts.receiver(call);
    let Some(source) = Replacement::prove(context.view, call) else {
        return compiler.schedule_discarded_call(call);
    };
    let program = compiler.event_matrix_program(
        call,
        source.function,
        &source.statements,
        source.matrix,
        source.span,
    )?;
    let message = source.message(operands, call)?;
    let output = solve::SolveMatrixOutput::checked(
        source.label,
        source.name,
        program,
        source.write,
        receiver,
    )
    .map_err(|reason| LowerError::unsupported(reason, source.span))?;
    if receiver.is_some() {
        return receipts::push(context, output, action, actions, conditions);
    }
    if actions.iter().any(|prior| {
        matches!(&prior.kind, solve::SolveEventActionKind::Matrix(previous)
        if previous.label() == output.label())
    }) {
        return Err(LowerError::unsupported(
            "multiple event owners for one matrix output",
            source.span,
        ));
    }
    push_action(
        context,
        action,
        message,
        solve::SolveEventActionKind::Matrix(Box::new(output)),
        None,
        actions,
        conditions,
    )
}

struct Replacement<'dae> {
    function: dae::FunctionView<'dae>,
    statements: Vec<Statement<'dae>>,
    matrix: dae::ExprId<'dae>,
    write: SolveMatrixWrite,
    label: String,
    name: String,
    span: Span,
    print: Option<dae::ExprId<'dae>>,
}

fn interface<'dae>(view: dae::DaeView<'dae>, function: dae::FunctionId<'dae>) -> Option<Io> {
    view.function(function)?.external()?.io_interface()
}

fn external_call<'dae>(
    view: dae::DaeView<'dae>,
    expr: dae::ExprId<'dae>,
    expected: Io,
) -> Option<dae::ExpressionOperands<'dae>> {
    let Op::Call {
        function,
        arguments,
        ..
    } = view.expression(expr)?.operation()
    else {
        return None;
    };
    (interface(view, function) == Some(expected)).then_some(arguments)
}

fn destination<'dae>(
    view: dae::DaeView<'dae>,
    args: dae::ExpressionOperands<'dae>,
    frames: &[dae::ExprId<'dae>],
) -> Option<(String, String, SolveMatrixWrite)> {
    let text = |i| message_text::resolve(view, args.get(i)?, frames);
    let Op::Literal(DaeLiteral::Boolean(append)) = view.expression(args.get(3)?)?.operation()
    else {
        return None;
    };
    let write = match (append, text(4)?.as_str()) {
        (false, "4") => SolveMatrixWrite::Replace4,
        (true, "4") => SolveMatrixWrite::Append4,
        (false, "6") => SolveMatrixWrite::Replace6,
        (false, "7") => SolveMatrixWrite::Replace7,
        _ => return None,
    };
    Some((text(0)?, text(1)?, write))
}

impl<'dae> Replacement<'dae> {
    fn prove(view: dae::DaeView<'dae>, call: dae::ExprId<'dae>) -> Option<Self> {
        let Op::Call { function, .. } = view.expression(call)?.operation() else {
            return None;
        };
        let function = view.function(function)?;
        if let Some(external) = function.external() {
            let args = external_call(view, call, Io::WriteRealMatrix)?;
            let (label, name, write) = destination(view, args, &[])?;
            // The checked ABI's matrix input is a coordinate of this
            // function. Forward that coordinate through the usual call frame.
            let dae::ExternalArgumentView::Input(matrix) = external.arguments().nth(2)? else {
                return None;
            };
            return Some(Self {
                function,
                statements: Vec::new(),
                matrix,
                label,
                name,
                write,
                span: view.expression(call)?.provenance().span(),
                print: None,
            });
        }
        let results = function.result_values();
        if results.len() != 1 {
            return None;
        }
        let result = results.get(0)?;
        let args = external_call(view, result.rhs(), Io::WriteRealMatrix)?;
        let mut statements = function.statements().collect::<Vec<_>>();
        let print_branch = match statements.last()? {
            Statement::Conditional { conditional } => Some(*conditional),
            _ => None,
        };
        if print_branch.is_some() {
            statements.pop();
        }
        let Statement::Assignment { definition } = statements.pop()? else {
            return None;
        };
        if definition.id() != result.id() {
            return None;
        }
        let (label, name, write) = destination(view, args, &[call])?;
        let matrix = args.get(2)?;
        let reset = statements
            .iter()
            .position(|s| matches!(s, Statement::Procedure { .. }))?;
        let Statement::Procedure {
            function: cleanup,
            arguments,
            ..
        } = statements.remove(reset)
        else {
            return None;
        };
        if arguments.len() != 1 || message_text::resolve(view, arguments.get(0)?, &[call])? != label
        {
            return None;
        }
        prove_reset(view, view.function(cleanup)?)?;
        let print = match print_branch {
            None => None,
            Some(branch) => Some(success_print(view, branch, definition, call)?),
        };
        Some(Self {
            function,
            statements,
            matrix,
            label,
            name,
            write,
            span: definition.provenance().span(),
            print,
        })
    }

    fn location(
        &self,
        view: dae::DaeView<'dae>,
        call: dae::ExprId<'dae>,
        expr: dae::ExprId<'dae>,
    ) -> Option<String> {
        let args = external_call(view, expr, Io::FullPathName)?;
        let path = message_text::resolve(view, args.get(0)?, &[call])?;
        (path == self.label).then(|| format!("memory:///{}", self.label))
    }

    fn message(
        &self,
        operands: MessageOperands<'_, 'dae>,
        call: dae::ExprId<'dae>,
    ) -> Result<solve::SolveEventMessage, LowerError> {
        let Some(print) = self.print else {
            return Ok(solve::SolveEventMessage::default());
        };
        let mut parts = Vec::new();
        let mut todo = vec![print];
        let view = operands.view;
        let invalid =
            || LowerError::unsupported("unbound operand of a matrix output message", self.span);
        while let Some(expr) = todo.pop() {
            match view.expression(expr).ok_or_else(invalid)?.operation() {
                Op::Binary {
                    operator: dae::BinaryOperator::Add,
                    lhs,
                    rhs,
                } => todo.extend([rhs, lhs]),
                Op::StringConversion {
                    value,
                    format:
                        format @ dae::StringConversionFormatView::Options {
                            minimum_length: None,
                            left_justified: None,
                            significant_digits: None,
                        },
                    ..
                } => {
                    let argument = converted_argument(view, call, value).ok_or_else(invalid)?;
                    operands.conversion(value, argument, format, &mut parts)?;
                }
                Op::Call { .. } => {
                    let text = self.location(view, call, expr).ok_or_else(invalid)?;
                    parts.push(solve::SolveEventMessagePart::Text(text));
                }
                _ => parts.push(solve::SolveEventMessagePart::Text(
                    message_text::resolve(view, expr, &[call]).ok_or_else(invalid)?,
                )),
            }
        }
        Ok(solve::SolveEventMessage { parts })
    }
}

fn converted_argument<'dae>(
    view: dae::DaeView<'dae>,
    call: dae::ExprId<'dae>,
    value: dae::ExprId<'dae>,
) -> Option<dae::ExprId<'dae>> {
    let Op::Coordinate(CoordinateView::FunctionParameter(input)) =
        view.expression(value)?.operation()
    else {
        return None;
    };
    message_text::bound_argument(view, call, input)
}

fn success_print<'dae>(
    view: dae::DaeView<'dae>,
    branch: dae::FunctionConditionalBodyView<'dae>,
    success: dae::FunctionDefinitionView<'dae>,
    call: dae::ExprId<'dae>,
) -> Option<dae::ExprId<'dae>> {
    if branch.conditions().len() != 1 || branch.fallback().statements().len() != 0 {
        return None;
    }
    let guard = view.expression(branch.conditions().next()?)?;
    if !matches!(guard.operation(), Op::FunctionValue { definition, .. } if definition.id() == success.id())
    {
        return None;
    }
    let mut body = branch.branches().next()?.statements();
    let Statement::Procedure {
        function,
        arguments,
        ..
    } = body.next()?
    else {
        return None;
    };
    if body.len() != 0
        || interface(view, function)? != Io::Print
        || !message_text::resolve(view, arguments.get(1)?, &[call])?.is_empty()
    {
        return None;
    }
    arguments.get(0)
}

fn prove_reset<'dae>(view: dae::DaeView<'dae>, function: dae::FunctionView<'dae>) -> Option<()> {
    let input = function.parameters().next()?.id();
    let bound = |args: dae::ExpressionOperands<'dae>| {
        let operand = view.expression(args.get(0)?)?;
        matches!(operand.operation(), Op::Coordinate(CoordinateView::FunctionParameter(p)) if p == input).then_some(())
    };
    let mut statements = function.statements();
    let Statement::Assignment { definition: status } = statements.next()? else {
        return None;
    };
    bound(external_call(view, status.rhs(), Io::FileStatus)?)?;
    let Statement::Conditional { conditional } = statements.next()? else {
        return None;
    };
    if statements.len() != 0 || conditional.fallback().statements().len() != 0 {
        return None;
    }
    let mut removed = false;
    // FileStatus proves the exact enumeration including its literal order.
    for (guard, branch) in conditional.conditions().zip(conditional.branches()) {
        let Op::Binary {
            operator: dae::BinaryOperator::Equal,
            lhs,
            rhs,
        } = view.expression(guard)?.operation()
        else {
            return None;
        };
        if !matches!(view.expression(lhs)?.operation(), Op::FunctionValue{definition,..} if definition.id()==status.id())
        {
            return None;
        }
        match view.expression(rhs)?.operation() {
            Op::Literal(DaeLiteral::Enumeration(3 | 4)) => continue,
            Op::Literal(DaeLiteral::Enumeration(2)) if !removed => {}
            _ => return None,
        }
        let mut body = branch.statements();
        for expected in [Io::CloseFile, Io::RemoveFile] {
            let Statement::Procedure {
                function,
                arguments,
                ..
            } = body.next()?
            else {
                return None;
            };
            if interface(view, function)? != expected {
                return None;
            }
            bound(arguments)?;
        }
        if body.len() != 0 {
            return None;
        }
        removed = true;
    }
    removed.then_some(())
}
