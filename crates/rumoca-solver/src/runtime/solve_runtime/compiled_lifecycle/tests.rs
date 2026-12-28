use super::super::test_kernels::recording::RecordingBackend;
use super::*;
use std::cell::Cell;

#[derive(Clone, Copy)]
enum FamilyMode {
    Bind,
    ActionBlock,
    Decline,
    DeclineEntries,
    BindingError,
}

struct Backend {
    mode: FamilyMode,
    refused: Option<rumoca_core::Span>,
    fault: Option<rumoca_core::Span>,
    families: Cell<usize>,
    individuals: Cell<usize>,
    executed: Rc<RefCell<Vec<rumoca_core::Span>>>,
}

struct Family {
    source: solve::ScalarProgramBlock,
    mode: FamilyMode,
    fault: Option<rumoca_core::Span>,
    executed: Rc<RefCell<Vec<rumoca_core::Span>>>,
    entry: Option<(Rc<dyn CompiledSolveExpression>, rumoca_core::Span)>,
}

impl CompiledSolveExpression for Family {
    fn bind_program(
        &self,
        source: &solve::ScalarProgramBlock,
        program: usize,
    ) -> Result<Option<Rc<dyn CompiledSolveExpression>>, String> {
        assert!(self.source.shares_program_owner(source));
        match self.mode {
            FamilyMode::DeclineEntries => return Ok(None),
            FamilyMode::BindingError => return Err("wrong source owner".into()),
            _ => {}
        }
        let span = source.program_span(program).unwrap();
        let block = solve::ScalarProgramBlock::with_program_spans(
            vec![source.programs()[program].clone()],
            vec![span],
        )
        .unwrap();
        Ok(Some(Rc::new(Self {
            source: self.source.clone(),
            mode: self.mode,
            entry: Some((super::super::test_kernels::expression(&block)?, span)),
            fault: self.fault,
            executed: self.executed.clone(),
        })))
    }

    fn bind_programs(
        &self,
        source: &solve::ScalarProgramBlock,
        programs: &[usize],
    ) -> Result<Option<Rc<dyn CompiledSolveExpression>>, String> {
        if !matches!(self.mode, FamilyMode::ActionBlock) {
            return Ok(None);
        }
        assert!(self.source.shares_program_owner(source));
        let selection = solve::ScalarProgramBlock::with_program_spans(
            programs
                .iter()
                .map(|&i| source.programs()[i].clone())
                .collect(),
            programs
                .iter()
                .map(|&i| source.program_span(i).unwrap())
                .collect(),
        )
        .unwrap();
        Ok(Some(Rc::new(Self {
            source: selection,
            mode: self.mode,
            fault: self.fault,
            executed: self.executed.clone(),
            entry: None,
        })))
    }

    fn call(
        &self,
        y: &[f64],
        p: &[f64],
        t: f64,
        tables: &[rumoca_core::ExternalTableData],
        out: &mut [f64],
    ) -> Result<(), RuntimeSolveError> {
        if self.entry.is_none() && matches!(self.mode, FamilyMode::ActionBlock) {
            self.executed
                .borrow_mut()
                .push(self.source.program_span(0).unwrap());
            return super::super::test_kernels::expression(&self.source)
                .unwrap()
                .call(y, p, t, tables, out);
        }
        let (inner, span) = self
            .entry
            .as_ref()
            .expect("lifecycle must call only its bound original program");
        self.executed.borrow_mut().push(*span);
        if self.fault == Some(*span) {
            return Err(RuntimeSolveError::SourceFault {
                message: "owned operation".into(),
                span: Some(*span),
            });
        }
        inner.call(y, p, t, tables, out)
    }
}

impl SolveExecutionBackend for Backend {
    fn selects_programs(&self) -> bool {
        matches!(self.mode, FamilyMode::ActionBlock)
    }
    fn compile_jacobian_expression(
        &self,
        source: &solve::ScalarProgramBlock,
    ) -> Result<Rc<dyn CompiledSolveJacobianExpression>, crate::CompileRefusal> {
        super::super::test_kernels::jacobian(source).map_err(Into::into)
    }
    fn compile_selectable_expression(
        &self,
        source: &solve::ScalarProgramBlock,
    ) -> Result<Rc<dyn CompiledSolveExpression>, crate::CompileRefusal> {
        self.families.set(self.families.get() + 1);
        if matches!(self.mode, FamilyMode::Decline) {
            return Err("optional family unavailable".into());
        }
        Ok(Rc::new(Family {
            source: source.clone(),
            mode: self.mode,
            fault: self.fault,
            executed: self.executed.clone(),
            entry: None,
        }))
    }
    fn compile_expression(
        &self,
        source: &solve::ScalarProgramBlock,
    ) -> Result<Rc<dyn CompiledSolveExpression>, crate::CompileRefusal> {
        self.individuals.set(self.individuals.get() + 1);
        if matches!(self.mode, FamilyMode::ActionBlock) {
            return super::super::test_kernels::expression(source).map_err(Into::into);
        }
        assert_eq!(source.row_count(), 1);
        if self.refused == source.program_span(0) {
            return Err("mandatory base unavailable".into());
        }
        super::super::test_kernels::expression(source).map_err(Into::into)
    }
}

fn fixture(mode: FamilyMode) -> (solve::ScalarProgramBlock, Backend) {
    let spans = ["family_first.mo", "family_second.mo"].map(|name| {
        rumoca_core::Span::from_offsets(rumoca_core::SourceId::from_source_name(name), 1, 2)
    });
    let source = solve::ScalarProgramBlock::with_program_spans(
        vec![
            vec![
                solve::LinearOp::LoadY { dst: 0, index: 0 },
                solve::LinearOp::StoreOutput { src: 0 },
                solve::LinearOp::LoadTime { dst: 1 },
                solve::LinearOp::StoreOutput { src: 1 },
            ],
            vec![
                solve::LinearOp::LoadY { dst: 0, index: 1 },
                solve::LinearOp::StoreOutput { src: 0 },
            ],
        ],
        spans.to_vec(),
    )
    .unwrap();
    (
        source,
        Backend {
            mode,
            refused: None,
            fault: None,
            families: Cell::new(0),
            individuals: Cell::new(0),
            executed: Rc::new(RefCell::new(Vec::new())),
        },
    )
}

#[test]
fn bound_family_keeps_original_program_scope_outputs_and_fault_commit() {
    let (source, mut backend) = fixture(FamilyMode::Bind);
    backend.fault = source.program_span(1);
    let backend = Rc::new(backend);
    let recorded = RecordingBackend::new(backend.clone());
    let programs = CompiledPrograms::new("family", &source, &recorded).unwrap();
    assert_eq!(recorded.requests(), (0, 0, 0));
    assert_eq!((backend.families.get(), backend.individuals.get()), (1, 0));
    let mut out = vec![-99.0];
    let point = RowEvalPoint {
        y: &[2.0, 7.0],
        p: &[],
        t: 3.0,
    };
    programs.call(0, point, &[], &mut out).unwrap();
    assert_eq!(out, vec![2.0, 3.0]);
    assert_eq!(
        *backend.executed.borrow(),
        vec![source.program_span(0).unwrap()]
    );
    let error = programs.call(1, point, &[], &mut out).unwrap_err();
    assert!(
        matches!(error, RuntimeSolveError::SourceFault { span, .. } if span == source.program_span(1))
    );
    assert_eq!(out, vec![2.0, 3.0]);
}

#[test]
fn declined_family_still_requires_each_original_compiled_base_cold() {
    let (source, mut backend) = fixture(FamilyMode::Decline);
    backend.refused = source.program_span(1);
    let backend = Rc::new(backend);
    let recorded = RecordingBackend::new(backend.clone());
    let error = CompiledPrograms::new("family", &source, &recorded)
        .err()
        .unwrap();
    assert_eq!(recorded.requests(), (0, 0, 0));
    assert!(
        matches!(error, EvalSolveError::CompiledExecution { message, span }
        if span == source.program_span(1) && message.contains("family[1]")
            && message.contains("mandatory base unavailable"))
    );
    assert_eq!((backend.families.get(), backend.individuals.get()), (1, 2));
    assert!(backend.executed.borrow().is_empty());
}

#[test]
fn declined_family_entries_prepare_original_programs_before_admission() {
    let (source, backend) = fixture(FamilyMode::DeclineEntries);
    let backend = Rc::new(backend);
    let recorded = RecordingBackend::new(backend.clone());
    let programs = CompiledPrograms::new("family", &source, &recorded).unwrap();
    assert_eq!(recorded.requests(), (0, 0, 0));
    assert_eq!((backend.families.get(), backend.individuals.get()), (1, 2));
    assert!(backend.executed.borrow().is_empty());
    let mut out = vec![-99.0];
    programs
        .call(
            1,
            RowEvalPoint {
                y: &[2.0, 7.0],
                p: &[],
                t: 3.0,
            },
            &[],
            &mut out,
        )
        .unwrap();
    assert_eq!(out, vec![7.0]);
    assert_eq!(backend.individuals.get(), 2);
}

#[test]
fn family_binding_error_preserves_original_span_and_is_fatal_cold() {
    let (source, backend) = fixture(FamilyMode::BindingError);
    let backend = Rc::new(backend);
    let recorded = RecordingBackend::new(backend.clone());
    let error = CompiledPrograms::new("family", &source, &recorded)
        .err()
        .unwrap();
    assert_eq!(recorded.requests(), (0, 0, 0));
    assert!(
        matches!(error, EvalSolveError::CompiledExecution { message, span }
        if span == source.program_span(0) && message.contains("wrong source owner"))
    );
    assert_eq!(backend.individuals.get(), 0);
    assert!(backend.executed.borrow().is_empty());
}

/// Rows: `y[1]`, `y[0] + time`, `p[0]`, `y[0] + time` again, `time` and
/// `y[0] * time`.
fn visible_rows() -> solve::ScalarProgramBlock {
    let copy = |load| vec![load, solve::LinearOp::StoreOutput { src: 0 }];
    let with_time = |op| {
        vec![
            solve::LinearOp::LoadY { dst: 0, index: 0 },
            solve::LinearOp::LoadTime { dst: 1 },
            solve::LinearOp::Binary {
                dst: 2,
                op,
                lhs: 0,
                rhs: 1,
            },
            solve::LinearOp::StoreOutput { src: 2 },
        ]
    };
    let programs = vec![
        copy(solve::LinearOp::LoadY { dst: 0, index: 1 }),
        with_time(solve::BinaryOp::Add),
        copy(solve::LinearOp::LoadP { dst: 0, index: 0 }),
        with_time(solve::BinaryOp::Add),
        copy(solve::LinearOp::LoadTime { dst: 0 }),
        with_time(solve::BinaryOp::Mul),
    ];
    let spans = (0..programs.len())
        .map(|row| {
            rumoca_core::Span::from_offsets(
                rumoca_core::SourceId::from_source_name("visible_rows.mo"),
                row,
                row + 1,
            )
        })
        .collect();
    solve::ScalarProgramBlock::with_program_spans(programs, spans).unwrap()
}

#[test]
fn a_visible_row_that_copies_an_input_requests_no_code() {
    let source = visible_rows();
    let (_, backend) = fixture(FamilyMode::DeclineEntries);
    let plan = visible_value_plan(&source, source.row_count()).unwrap();
    let programs = CompiledPrograms::visible(&source, Some(&plan), &backend).unwrap();
    // One family and one entry per distinct expression: the sum and the product.
    assert_eq!((backend.families.get(), backend.individuals.get()), (1, 2));

    let point = RowEvalPoint {
        y: &[2.0, -0.0],
        p: &[5.0],
        t: 3.0,
    };
    let mut out = Vec::new();
    let expected: [f64; 6] = [-0.0, 5.0, 5.0, 5.0, 3.0, 6.0];
    for (row, expected) in expected.into_iter().enumerate() {
        programs.call(row, point, &[], &mut out).unwrap();
        assert_eq!(out.len(), 1);
        assert_eq!(out[0].to_bits(), expected.to_bits(), "row {row}");
    }

    let short = RowEvalPoint { y: &[2.0], ..point };
    let error = programs.call(0, short, &[], &mut out).unwrap_err();
    assert_eq!(error.source_span(), source.program_span(0));
    assert_eq!(out, vec![6.0], "a failed read commits nothing");
}

#[test]
fn visible_rows_that_only_copy_inputs_never_reach_the_backend() {
    let rows = visible_rows();
    let copies = [0, 2, 4];
    let source = solve::ScalarProgramBlock::with_program_spans(
        copies
            .map(|row| rows.program(row).unwrap().to_vec())
            .to_vec(),
        copies.map(|row| rows.program_span(row).unwrap()).to_vec(),
    )
    .unwrap();
    let (_, backend) = fixture(FamilyMode::Bind);
    let plan = visible_value_plan(&source, source.row_count()).unwrap();
    CompiledPrograms::visible(&source, Some(&plan), &backend).unwrap();
    assert_eq!((backend.families.get(), backend.individuals.get()), (0, 0));
}

#[test]
fn unplanned_visible_rows_all_request_code() {
    let source = visible_rows();
    let (_, backend) = fixture(FamilyMode::DeclineEntries);
    CompiledPrograms::visible(&source, None, &backend).unwrap();
    assert_eq!((backend.families.get(), backend.individuals.get()), (1, 6));
}

#[test]
fn active_actions_follow_the_exact_output_sequence_across_clock_ticks() {
    let (source, _) = fixture(FamilyMode::ActionBlock);
    let block = PreparedScalarProgramBlock::new(source).unwrap();
    let mut actions = ActiveActions::default();
    for rows in [&[0, 2][..], &[0, 2], &[1, 2], &[], &[0, 1, 2]] {
        actions.pending.clear();
        actions.pending.extend_from_slice(rows);
        assert_eq!(actions.select(&block).unwrap().rows(), rows);
    }
    actions.pending = vec![3];
    assert!(actions.select(&block).is_err());
    actions.pending = vec![0, 1, 2];
    assert_eq!(actions.select(&block).unwrap().rows(), &[0, 1, 2]);
}

#[test]
fn a_reported_warning_switches_the_block_to_selected_action_calls() {
    let (spans, backend) = fixture(FamilyMode::ActionBlock);
    let mut model = super::super::tests::scalar_dispatch::warning_model();
    let events = &mut model.problem.events;
    let row = events.action_conditions.program(0).unwrap().to_vec();
    let first = spans.program_span(0).unwrap();
    let second = spans.program_span(1).unwrap();
    events.action_conditions = solve::ScalarProgramBlock::with_program_spans(
        vec![
            row,
            vec![
                solve::LinearOp::LoadTime { dst: 0 },
                solve::LinearOp::StoreOutput { src: 0 },
            ],
        ],
        vec![first, second],
    )
    .unwrap();
    events.actions.push(events.actions[0].clone());
    let backend = Rc::new(backend);
    let runtime = SolveRuntime::new_fixture_with_backend(&model, backend.clone()).unwrap();
    runtime.observe_warnings(&[], &[], 0.0).unwrap();
    assert_eq!(runtime.diagnostics().len(), 1);
    assert_eq!(&*backend.executed.borrow(), &[first], "one full call");
    runtime.observe_warnings(&[], &[], 1.0).unwrap();
    assert_eq!(runtime.diagnostics().len(), 2);
    assert_eq!(
        &*backend.executed.borrow(),
        &[first, second],
        "only the pending program"
    );
}

fn guarded_entries(backend: &Backend) -> guarded::GuardedPrograms {
    use super::super::guarded_assignments::frozen_event_entry_tests::reads_parameter;
    let mut model = solve::SolveModel::default();
    model.problem.discrete.guarded_assignments = vec![
        reads_parameter(0, 2),
        reads_parameter(1, 3),
        reads_parameter(2, 4),
    ];
    let discrete = &model.problem.discrete;
    let prepared = discrete
        .guarded_assignments
        .iter()
        .map(PreparedGuardedAssignmentProgram::new)
        .collect::<Result<Vec<_>, _>>()
        .unwrap();
    guarded::GuardedPrograms::prepare(
        discrete,
        &PreparedEventTransactionCoverage::new(&model),
        &prepared,
        backend,
    )
    .unwrap()
}

#[test]
fn guarded_family_binds_exactly_the_independent_prefix_and_retains_single_entries() {
    let (_, backend) = fixture(FamilyMode::ActionBlock);
    let code = guarded_entries(&backend);
    let point = RowEvalPoint {
        y: &[],
        p: &[2.0, -3.0, 17.0, 0.0, 0.0],
        t: 0.0,
    };
    let mut values = Vec::new();
    assert_eq!(code.append(0, point, &[], &mut values).unwrap(), Some(2));
    assert_eq!(values, [2.0, -3.0]);
    assert!(code.append(1, point, &[], &mut values).unwrap().is_none());
    assert_eq!(code.append(2, point, &[], &mut values).unwrap(), Some(3));
    assert_eq!(values, [2.0, -3.0, 17.0]);
    let mut single = Vec::new();
    code.one(1, point, &[], &mut single).unwrap();
    assert_eq!(single, [-3.0]);
    code.one(2, point, &[], &mut single).unwrap();
    assert_eq!(single, [17.0]);
}

#[test]
fn guarded_reuse_compares_only_executed_inputs_by_their_bits() {
    let (_, backend) = fixture(FamilyMode::ActionBlock);
    let code = guarded_entries(&backend);
    let run = |p: &[f64], t| {
        let point = RowEvalPoint { y: &[], p, t };
        let mut values = Vec::new();
        code.append(0, point, &[], &mut values).unwrap().unwrap();
        values
            .iter()
            .map(|value| value.to_bits())
            .collect::<Vec<_>>()
    };
    let initial = run(&[0.0, 2.0, 3.0], 1.0);
    assert_eq!(initial, run(&[0.0, 2.0, 7.0], 1.0));
    assert_eq!(backend.executed.borrow().len(), 1);
    assert_eq!(
        run(&[-0.0, 2.0, 7.0], 1.0),
        [-0.0_f64, 2.0].map(f64::to_bits)
    );
    assert_eq!(backend.executed.borrow().len(), 2);
    assert_eq!(run(&[0.0, 3.0, 7.0], 1.0), [0.0_f64, 3.0].map(f64::to_bits));
    assert_eq!(backend.executed.borrow().len(), 4);
    assert_eq!(run(&[0.0, 3.0, 7.0], 2.0), [0.0_f64, 3.0].map(f64::to_bits));
    assert_eq!(backend.executed.borrow().len(), 4);
}

#[test]
fn a_failed_guarded_update_does_not_certify_its_new_inputs() {
    use super::super::guarded_assignments::frozen_event_entry_tests::reads_parameter;
    let (_, mut backend) = fixture(FamilyMode::ActionBlock);
    backend.fault = Some(reads_parameter(1, 3).span());
    let code = guarded_entries(&backend);
    let point = RowEvalPoint {
        y: &[],
        p: &[2.0, 3.0],
        t: 0.0,
    };
    let mut values = Vec::new();
    code.append(0, point, &[], &mut values).unwrap().unwrap();
    let changed = RowEvalPoint {
        p: &[2.0, 5.0],
        ..point
    };
    assert!(matches!(
        code.append(0, changed, &[], &mut values),
        Err(RuntimeSolveError::SourceFault { span, .. }) if span == backend.fault
    ));
    // A new complete execution must establish a new receipt.
    assert_eq!(values, [2.0, 3.0]);
    values.clear();
    code.append(0, changed, &[], &mut values).unwrap().unwrap();
    assert_eq!(values, [2.0, 5.0]);
    assert_eq!(backend.executed.borrow().len(), 3);
}

#[test]
fn a_selected_batch_refreshes_complete_results_in_visit_order() {
    let (source, backend) = fixture(FamilyMode::ActionBlock);
    let first = source.program_span(0).unwrap();
    let second = source.program_span(1).unwrap();
    let original = CompiledPrograms::new("selection", &source, &backend).unwrap();
    // A batch visits its groups as given, here with one owner recurring. A
    // `ProgramSelection` promises ascending owners and cannot hold this order.
    let groups: [native_specialization::ProgramGroup; 3] = [
        (1, Box::new([(0, 0)])),
        (0, Box::new([(1, 1), (2, 0)])),
        (1, Box::new([(3, 0)])),
    ];
    let batch = root_batches::NumericBatch::prepare(&groups, &source, &original, &backend)
        .unwrap()
        .unwrap();
    let evaluate = |y: &[f64], t| {
        let mut outputs = [0.; 4];
        batch
            .for_each_value(RowEvalPoint { y, p: &[], t }, &[], |i, value| {
                outputs[i] = value;
            })
            .unwrap();
        outputs
    };
    assert_eq!(evaluate(&[7., 4.], 2.), [4., 2., 7., 4.]);
    assert_eq!(evaluate(&[7., 4.], 3.), [4., 3., 7., 4.]);
    assert_eq!(evaluate(&[7., 5.], 3.), [5., 3., 7., 5.]);
    assert_eq!(evaluate(&[7., 5.], 3.), [5., 3., 7., 5.]);
    assert_eq!(*backend.executed.borrow(), [second, first, second, second]);
}
