use super::*;
use rumoca_ir_solve::ProjectionJacobianApplication;

#[cfg(test)]
mod reuse_tests;

/// A source-bound colored Jacobian with exclusively leased numeric storage.
pub struct CompiledProjectionJacobian {
    #[cfg(test)]
    jit: Rc<CompiledJacobianRows>,
    inputs: InputRequirements,
    kernel: ProjectionKernel,
    application: ProjectionJacobianApplication,
    required_y_len: usize,
    #[cfg(test)]
    validate: bool,
    /// The seed vector, shared by the applications prepared together: it is
    /// all zero between calls, so one serves each of them in turn.
    seed: Rc<RefCell<Vec<f64>>>,
    scratch: RefCell<ProjectionScratch>,
}

enum ProjectionKernel {
    Selected {
        source: Rc<CompiledJacobianRows>,
        output: (usize, usize),
        seed_index: usize,
    },
    Batch(super::projection_batch::ProjectionBatch),
}

impl ProjectionKernel {
    /// A scalar projection with one seed and one destination is precisely
    /// a call to an existing JVP program. A lowered derivative may have the
    /// same canonical owner but a different program, so require the actual
    /// source to match before sharing its executable.
    fn selected(
        application: &ProjectionJacobianApplication,
        source: &Rc<CompiledJacobianRows>,
    ) -> Option<Self> {
        if !application
            .source()
            .shares_program_owner(application.canonical_source())
        {
            return None;
        }
        let [color] = application.colors() else {
            return None;
        };
        let [seed_index] = color.seed_indices() else {
            return None;
        };
        let [program] = color.outputs().programs() else {
            return None;
        };
        let [(offset, target)] = program.placements() else {
            return None;
        };
        let compact = application.compact_layout();
        (compact.len() == 1 && compact.dense_slot(*target) == Some(0)).then(|| Self::Selected {
            source: Rc::clone(source),
            output: (program.program(), *offset),
            seed_index: *seed_index,
        })
    }

    fn prepare(
        applications: &[ProjectionJacobianApplication],
        jit: &Rc<CompiledJacobianRows>,
        shared: &super::SharedProjectionModule,
    ) -> Result<Vec<Self>, CompileError> {
        let mut batches = Vec::new();
        let kernels = applications
            .iter()
            .map(|application| {
                let kernel = Self::selected(application, jit);
                if kernel.is_none() {
                    batches.push(application);
                }
                kernel
            })
            .collect::<Vec<_>>();
        let mut compiled = super::projection_batch::ProjectionBatch::compile_all(
            &batches,
            jit._pure_calls.as_ref(),
            shared,
        )?
        .into_iter();
        kernels
            .into_iter()
            .map(|kernel| {
                kernel
                    .or_else(|| compiled.next().map(Self::Batch))
                    .ok_or_else(|| CompileError::Input("missing projection batch".into()))
            })
            .collect()
    }
}

struct ProjectionScratch {
    #[cfg(test)]
    program_output: Vec<f64>,
    matrix: Vec<f64>,
}

/// One past the largest Y index `application` seeds.
fn required_y_len(application: &ProjectionJacobianApplication) -> Result<usize, CompileError> {
    application
        .y_indices()
        .iter()
        .copied()
        .max()
        .map_or(Some(0), |index| index.checked_add(1))
        .ok_or_else(|| CompileError::Input("projection seed extent overflows".into()))
}

/// The seed length `application` needs: its own Y extent or its rows' seed
/// reads, whichever is longer.
fn seed_extent(
    application: &ProjectionJacobianApplication,
    inputs: InputRequirements,
) -> Result<usize, CompileError> {
    Ok(required_y_len(application)?.max(inputs.seed_len))
}

impl CompiledProjectionJacobian {
    /// Share single-output entries and finalize remaining batches together.
    pub(crate) fn new_all(
        applications: Vec<ProjectionJacobianApplication>,
        source: &ScalarProgramBlock,
        jit: &Rc<CompiledJacobianRows>,
        shared: &super::SharedProjectionModule,
    ) -> Result<Vec<Self>, CompileError> {
        let mut prepared = Vec::with_capacity(applications.len());
        let mut seed_len = 0;
        for application in &applications {
            let same_source = source.shares_program_owner(application.source());
            let inputs = if same_source {
                jit.input_requirements
            } else {
                let rows = application.source().programs();
                rows.iter()
                    .try_for_each(|row| validate_row_supported_by_jit(row, RowKind::JacobianV))?;
                input_requirements_for_plans(&plan_rows(rows)?)
            };
            seed_len = seed_len.max(seed_extent(application, inputs)?);
            prepared.push((inputs, program_output_capacity(application)?));
        }
        let seed = Rc::new(RefCell::new(vec![0.0; seed_len]));
        let kernels = ProjectionKernel::prepare(&applications, jit, shared)?;
        applications
            .into_iter()
            .zip(kernels)
            .zip(prepared)
            .map(|((application, kernel), (inputs, capacity))| {
                #[cfg(test)]
                let reference = if source.shares_program_owner(application.source()) {
                    jit.clone()
                } else {
                    Rc::new(compile_jacobian_rows_attached(
                        application.source().programs(),
                        jit._pure_calls.clone(),
                        Some(application.block_index()),
                    )?)
                };
                Self::with_kernel(
                    application,
                    kernel,
                    inputs,
                    (capacity, Rc::clone(&seed)),
                    #[cfg(test)]
                    reference,
                )
            })
            .collect()
    }

    /// The issued size of this application's first frame-stack chunk.
    #[cfg(test)]
    pub(crate) fn first_chunk_cells(&self) -> usize {
        match &self.kernel {
            ProjectionKernel::Selected { source, output, .. } => {
                source.rows[output.0].scratch.first_chunk_cells()
            }
            ProjectionKernel::Batch(batch) => batch.first_chunk_cells(),
        }
    }

    fn with_kernel(
        application: ProjectionJacobianApplication,
        kernel: ProjectionKernel,
        inputs: InputRequirements,
        (_output_count, seed): (usize, Rc<RefCell<Vec<f64>>>),
        #[cfg(test)] jit: Rc<CompiledJacobianRows>,
    ) -> Result<Self, CompileError> {
        let required_y_len = required_y_len(&application)?;
        #[cfg(test)]
        let validate = application.colors().iter().any(|color| {
            color.outputs().programs().iter().any(|program| {
                let row = &jit.rows[program.program()];
                row.interpreter_supported
            })
        });
        let scratch = RefCell::new(ProjectionScratch {
            #[cfg(test)]
            program_output: vec![0.0; _output_count],
            matrix: vec![0.0; application.compact_layout().len()],
        });
        Ok(Self {
            inputs,
            #[cfg(test)]
            jit,
            kernel,
            application,
            required_y_len,
            #[cfg(test)]
            validate,
            seed,
            scratch,
        })
    }

    /// Write the block Jacobian at `(y, p, t)` into `out` in the application's
    /// compact pattern layout, one value per pattern entry.
    pub fn call(
        &self,
        y: &[f64],
        p: &[f64],
        t: f64,
        external_tables: &[ExternalTableData],
        out: &mut [f64],
    ) -> Result<(), CompileError> {
        if out.len() != self.application.compact_layout().len() || y.len() < self.required_y_len {
            return Err(CompileError::Input(
                "projection Jacobian extent mismatch".into(),
            ));
        }
        let mut seed = self.seed.try_borrow_mut().map_err(|_| {
            CompileError::Input("projection Jacobian seed is already in use".into())
        })?;
        let batch = match &self.kernel {
            ProjectionKernel::Selected {
                source,
                output,
                seed_index,
            } => {
                seed[*seed_index] = 1.0;
                let result = source.call_program_output(*output, y, p, t, &seed, external_tables);
                seed[*seed_index] = 0.0;
                out[0] = result?;
                return Ok(());
            }
            ProjectionKernel::Batch(batch) => batch,
        };
        let mut scratch = self.scratch.try_borrow_mut().map_err(|_| {
            CompileError::Input("projection Jacobian workspace is already in use".into())
        })?;
        validate_input_requirements(self.inputs, y, p, Some(&seed))?;
        #[cfg(test)]
        let mut registers = self.jit.regs_scratch.try_borrow_mut().map_err(|_| {
            CompileError::Input("Jacobian register workspace is already in use".into())
        })?;
        // The seed is all zero between calls: every color sets and clears its
        // own seed entries, and a failed call clears the whole seed below.
        let called = with_active_external_tables(external_tables, || {
            batch.call(y, p, t, &mut seed, &mut scratch.matrix)?;
            #[cfg(test)]
            self.jit.record_jit_call();
            #[cfg(test)]
            if self.validate {
                let actual = scratch.matrix.clone();
                self.evaluate(
                    &mut scratch,
                    (&mut seed, &mut registers),
                    (y, p, t),
                    external_tables,
                )?;
                validate_matrix(&actual, &scratch.matrix)?;
                scratch.matrix.copy_from_slice(&actual);
            }
            Ok::<_, CompileError>(())
        });
        if let Err(error) = called {
            seed.fill(0.0);
            return Err(error);
        }
        out.copy_from_slice(&scratch.matrix);
        Ok(())
    }

    #[cfg(test)]
    fn evaluate(
        &self,
        scratch: &mut ProjectionScratch,
        (seed, registers): (&mut [f64], &mut Vec<f64>),
        (y, p, t): (&[f64], &[f64], f64),
        external_tables: &[ExternalTableData],
    ) -> Result<(), CompileError> {
        for color in self.application.colors() {
            for &index in color.seed_indices() {
                seed[index] = 1.0;
            }
            let context = JacobianCallContext {
                y,
                p,
                t,
                v: seed,
                external_tables,
            };
            self.evaluate_color(
                color.outputs(),
                &mut scratch.program_output,
                &mut scratch.matrix,
                registers,
                &context,
            )?;
            for &index in color.seed_indices() {
                seed[index] = 0.0;
            }
        }
        Ok(())
    }
    #[cfg(test)]
    fn evaluate_color(
        &self,
        selection: &rumoca_ir_solve::ProjectionOutputSelection,
        program_output: &mut [f64],
        matrix: &mut [f64],
        registers: &mut Vec<f64>,
        context: &JacobianCallContext<'_>,
    ) -> Result<(), CompileError> {
        for program in selection.programs() {
            let output = &mut program_output[..program.output_count()];
            self.jit.call_jacobian_row(
                &self.jit.rows[program.program()],
                registers,
                context,
                output,
            )?;
            let placements = super::projection_batch::compact_placements(
                &self.application,
                program.placements(),
            )?;
            for (offset, slot) in placements {
                matrix[slot] = output[offset];
            }
        }
        Ok(())
    }
}

#[cfg(test)]
fn validate_matrix(actual: &[f64], expected: &[f64]) -> Result<(), CompileError> {
    for (&actual, &expected) in actual.iter().zip(expected) {
        validate_jit_matches_interpreter("projection application", actual, expected)?;
    }
    Ok(())
}

fn program_output_capacity(
    application: &ProjectionJacobianApplication,
) -> Result<usize, CompileError> {
    let mut count = 0;
    for color in application.colors() {
        for program in color.outputs().programs() {
            let row = application
                .source()
                .program(program.program())
                .ok_or_else(|| {
                    CompileError::Input("projection program is outside compiled rows".into())
                })?;
            if ScalarProgramBlock::program_output_count(row) != program.output_count() {
                return Err(CompileError::Input(
                    "projection program output extent mismatch".into(),
                ));
            }
            count = count.max(program.output_count());
        }
    }
    Ok(count)
}
