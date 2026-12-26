//! Selected entries retain their original compiled source and executable arena.

use std::cell::RefCell;
use std::rc::Rc;

use super::*;

pub struct CompiledExpressionProgram {
    _source: ScalarProgramBlock,
    entries: emit::BoundResidualPrograms,
}

pub struct CompiledJacobianProgram {
    jit: Rc<emit::CompiledJacobianRows>,
    _source: ScalarProgramBlock,
    program: usize,
    outputs: usize,
    span: rumoca_core::Span,
    scratch: RefCell<Vec<f64>>,
}

fn source_program_metadata(
    issued: &ScalarProgramBlock,
    requested: &ScalarProgramBlock,
    program: usize,
) -> Result<(usize, rumoca_core::Span), CompileError> {
    if !issued.shares_program_owner(requested) {
        return Err(CompileError::Input(
            "selected entry belongs to a different program owner".into(),
        ));
    }
    let operations = requested.programs().get(program).ok_or_else(|| {
        CompileError::Input("selected entry is outside its source programs".into())
    })?;
    let span = requested
        .program_spans()
        .get(program)
        .copied()
        .ok_or_else(|| CompileError::Input("selected entry has no source program span".into()))?;
    Ok((ScalarProgramBlock::program_output_count(operations), span))
}

impl CompiledExpressionRows {
    /// Bind an actual independently emitted entry of this exact source owner.
    /// An aggregate batch declines before execution or new compilation.
    pub fn bind_program(
        &self,
        source: &ScalarProgramBlock,
        program: usize,
    ) -> Result<Option<CompiledExpressionProgram>, CompileError> {
        self.bind_programs(source, &[program])
    }

    /// Prefer a fused entry when a call-free selection fits into a single native
    /// batch. Larger selections reuse the independent entries already emitted
    /// for this owner instead of compiling the bodies a second time.
    pub fn bind_program_batch(
        &self,
        source: &ScalarProgramBlock,
        programs: &[usize],
    ) -> Result<Option<CompiledExpressionProgram>, CompileError> {
        let Some(entries) = self.bind_programs(source, programs)? else {
            return Ok(None);
        };
        let rows = programs
            .iter()
            .map(|&index| source.programs()[index].as_slice());
        Ok((!emit::fits_residual_batch(rows)).then_some(entries))
    }

    /// Bind the complete outputs of each listed program in order. Repeated
    /// programs run each time they appear, including all checked operations.
    pub(crate) fn bind_programs(
        &self,
        source: &ScalarProgramBlock,
        programs: &[usize],
    ) -> Result<Option<CompiledExpressionProgram>, CompileError> {
        let entries = self.jit.bind_residual_programs(programs, |index| {
            source_program_metadata(&self.source, source, index)
        })?;
        Ok(entries.map(|entries| CompiledExpressionProgram {
            _source: self.source.clone(),
            entries,
        }))
    }
}

impl CompiledJacobianV {
    /// Directional compilation emits one independent entry per source program.
    pub fn bind_program(
        &self,
        source: &ScalarProgramBlock,
        program: usize,
    ) -> Result<CompiledJacobianProgram, CompileError> {
        let (outputs, span) = source_program_metadata(&self.source, source, program)?;
        if self.jit.independent_program_output_count(program) != Some(outputs) {
            return Err(CompileError::Input(
                "selected directional entry does not cover its source outputs".into(),
            ));
        }
        Ok(CompiledJacobianProgram {
            jit: Rc::clone(&self.jit),
            _source: self.source.clone(),
            program,
            outputs,
            span,
            scratch: RefCell::default(),
        })
    }
}

impl CompiledExpressionProgram {
    pub fn call(
        &self,
        y: &[f64],
        p: &[f64],
        t: f64,
        tables: &[ExternalTableData],
        out: &mut [f64],
    ) -> Result<(), CompileError> {
        self.entries.call(y, p, t, tables, out)
    }
}

impl CompiledJacobianProgram {
    pub fn call(
        &self,
        inputs: rumoca_eval_solve::JacobianEvalInputs<'_>,
        tables: &[ExternalTableData],
        out: &mut [f64],
    ) -> Result<(), CompileError> {
        if out.len() != self.outputs {
            return Err(CompileError::Input(
                "selected directional output extent differs from its source".into(),
            ));
        }
        let mut values = self.scratch.borrow_mut();
        self.jit
            .call_program_outputs(self.program, inputs, tables, &mut values)
            .map_err(|error| selected_source_error(error, self.span))?;
        out.copy_from_slice(&values);
        Ok(())
    }
}

pub(super) fn selected_source_error(
    error: CompileError,
    source: rumoca_core::Span,
) -> CompileError {
    match error {
        CompileError::SourceOperation {
            kind,
            message,
            span: None,
        } => CompileError::SourceOperation {
            kind,
            message,
            span: Some(source),
        },
        error => error,
    }
}
