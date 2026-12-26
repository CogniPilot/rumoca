//! Numeric event test backend with observable ordered batches.
use super::*;
use std::cell::Cell;

#[derive(Default)]
pub(crate) struct EventBatchBackend {
    pub(crate) batch_order: RefCell<Vec<rumoca_core::Span>>,
    pub(crate) calls: Rc<Cell<usize>>,
    pub(crate) fault: Option<rumoca_core::Span>,
}

struct Batch {
    calls: Rc<Cell<usize>>,
    fault: Option<rumoca_core::Span>,
    code: Rc<dyn CompiledSolveExpression>,
}

impl SolveExecutionBackend for EventBatchBackend {
    fn compile_expression(
        &self,
        block: &solve::ScalarProgramBlock,
    ) -> Result<Rc<dyn CompiledSolveExpression>, crate::CompileRefusal> {
        super::expression(block).map_err(Into::into)
    }

    fn compile_jacobian_expression(
        &self,
        block: &solve::ScalarProgramBlock,
    ) -> Result<Rc<dyn CompiledSolveJacobianExpression>, crate::CompileRefusal> {
        super::jacobian(block).map_err(Into::into)
    }

    fn compile_expression_batch(
        &self,
        block: solve::ScalarProgramBlock,
    ) -> Result<Option<Rc<dyn CompiledSolveExpression>>, crate::CompileRefusal> {
        self.batch_order.replace(block.program_spans().to_vec());
        Ok(Some(Rc::new(Batch {
            calls: self.calls.clone(),
            fault: self.fault,
            code: self.compile_expression(&block)?,
        })))
    }
}

impl CompiledSolveExpression for Batch {
    fn call(
        &self,
        y: &[f64],
        p: &[f64],
        t: f64,
        tables: &[rumoca_core::ExternalTableData],
        out: &mut [f64],
    ) -> Result<(), RuntimeSolveError> {
        self.calls.set(self.calls.get() + 1);
        if let Some(span) = self.fault {
            out[0] = 91.0;
            return Err(RuntimeSolveError::SourceFault {
                message: "second condition faulted".into(),
                span: Some(span),
            });
        }
        self.code.call(y, p, t, tables, out)
    }
}
