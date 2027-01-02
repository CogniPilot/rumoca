//! A direction takes the rows of an issued group of a declaration run from
//! one evaluation of the group's program, with the bits each row's own
//! evaluation gives.

use super::*;
use crate::runtime::projection::ImplicitProjectionModel;
use std::cell::Cell;

/// Elements of the run `z = p * x`: one state `x`, the algebraics `z` and the
/// parameters `p`, every array of this length.
const ELEMENTS: usize = 21;

/// Seed index of the tangent of `z[element]`.
const fn z_seed(element: usize) -> usize {
    1 + element
}

/// Seed index of the tangent of `p[element]`.
const fn p_seed(element: usize) -> usize {
    1 + ELEMENTS + element
}

fn parameters() -> Vec<f64> {
    (0..ELEMENTS).map(|element| 0.5 + element as f64).collect()
}

/// The implicit rows `z - p * x` as one tensor program with one ranged store.
fn run_program() -> Vec<solve::LinearOp> {
    use solve::{BinaryOp as B, LinearOp as L, TensorInputKind as Input};
    let n = u32::try_from(ELEMENTS).unwrap();
    let tensor = |dst_start, op, lhs_start, rhs_start| L::TensorBinary {
        dst_start,
        op,
        lhs_start,
        rhs_start,
        count: ELEMENTS,
        lhs_stride: 1,
        rhs_stride: 1,
        lanes: 1,
    };
    let load = |dst_start, input, input_start| L::TensorLoad {
        dst_start,
        input,
        input_start,
        count: ELEMENTS,
        seed_start: None,
        lanes: 1,
    };
    vec![
        L::LoadY { dst: 0, index: 0 },
        L::TensorFill {
            dst_start: 1,
            value_start: 0,
            count: ELEMENTS,
            lanes: 1,
        },
        load(1 + n, Input::P, 0),
        tensor(1 + 2 * n, B::Mul, 1 + n, 1),
        load(1 + 3 * n, Input::Y, 1),
        tensor(1 + 4 * n, B::Sub, 1 + 3 * n, 1 + 2 * n),
        L::StoreOutputRange {
            start: 1 + 4 * n,
            count: ELEMENTS,
            stride: 1,
        },
    ]
}

/// How the complete directional program of the run is made.
#[derive(Clone, Copy, Default, PartialEq, Eq)]
enum Tangent {
    /// By hand: an element reads its own unknown, `x` and its own parameter.
    #[default]
    Own,
    /// As `Own`, and the program draws at random, so its success stands for
    /// no repetition.
    Draws,
    /// As `Own`, and the first element of each pair also reads the unknown
    /// of the second; an element reads one other at most.
    Reads(&'static [(usize, usize)]),
    /// By the producer, from the run's tensor residual.
    Derived,
}

/// The second element also reads the unknown of the first.
const NEIGHBOUR: Tangent = Tangent::Reads(&[(1, 0)]);

/// Element 8 reads the unknown of element 3, and element 12 that of
/// element 5.
const TWO_PARTS: Tangent = Tangent::Reads(&[(8, 3), (12, 5)]);

impl Tangent {
    /// The element whose unknown `element` reads besides its own.
    fn other_read(self, element: usize) -> Option<usize> {
        let Self::Reads(reads) = self else {
            return None;
        };
        reads
            .iter()
            .find(|(reader, _)| *reader == element)
            .map(|&(_, read)| read)
    }
}

/// The run's directional derivative `dz - p * dx`, and with `full` also
/// `- x * dp`: every element in one program, by hand.
fn run_tangent_program(full: bool, tangent: Tangent) -> Vec<solve::LinearOp> {
    use solve::{BinaryOp as B, LinearOp as L};
    let mut ops = Vec::new();
    let mut stores = Vec::new();
    for element in 0..ELEMENTS {
        let base = 12 * u32::try_from(element).unwrap();
        let binary = |dst, op, lhs, rhs| L::Binary { dst, op, lhs, rhs };
        ops.extend([
            L::LoadSeed {
                dst: base,
                index: z_seed(element),
            },
            L::LoadP {
                dst: base + 1,
                index: element,
            },
            L::LoadSeed {
                dst: base + 2,
                index: 0,
            },
            binary(base + 3, B::Mul, base + 1, base + 2),
            binary(base + 4, B::Sub, base, base + 3),
        ]);
        let mut result = base + 4;
        if full {
            ops.extend([
                L::LoadY {
                    dst: base + 5,
                    index: 0,
                },
                L::LoadSeed {
                    dst: base + 6,
                    index: p_seed(element),
                },
                binary(base + 7, B::Mul, base + 5, base + 6),
                binary(base + 8, B::Sub, base + 4, base + 7),
            ]);
            result = base + 8;
        }
        if let Some(read) = tangent.other_read(element) {
            ops.extend([
                L::LoadSeed {
                    dst: base + 9,
                    index: z_seed(read),
                },
                binary(base + 10, B::Sub, result, base + 9),
            ]);
            result = base + 10;
        }
        stores.push(L::StoreOutput { src: result });
    }
    if tangent == Tangent::Draws {
        let stream = 12 * u32::try_from(ELEMENTS).unwrap();
        ops.extend([
            L::Const {
                dst: stream,
                value: 1.0,
            },
            L::ImpureRandom {
                dst: stream + 1,
                id: stream,
                call_site: 0,
            },
        ]);
    }
    ops.extend(stores);
    ops
}

fn tangent_block(full: bool, tangent: Tangent, name: &'static str) -> solve::ScalarProgramBlock {
    let state = vec![
        solve::LinearOp::LoadSeed { dst: 0, index: 0 },
        solve::LinearOp::StoreOutput { src: 0 },
    ];
    solve::ScalarProgramBlock::with_program_spans(
        vec![state, run_tangent_program(full, tangent)],
        vec![test_span(name); 2],
    )
    .unwrap()
}

/// The complete directional program the producer derives from `residual`.
fn derived_tangent_block(
    residual: &solve::ComputeBlock,
    layout: &solve::VarLayout,
) -> solve::ScalarProgramBlock {
    let tangent =
        solve_eval::ad::lower_compute_block_full_jvp(residual, layout.y_scalars()).unwrap();
    solve_eval::to_scalar_program_block(&tangent).unwrap()
}

/// The model with `z` issued as one declaration run, or with `explicit` as
/// the same singleton blocks one by one.
fn model(explicit: bool) -> solve::SolveModel {
    model_with(explicit, Tangent::Own)
}

fn model_with(explicit: bool, tangent: Tangent) -> solve::SolveModel {
    use solve::{SolveVariableStorageRole as Role, SolveVariableValueKind as Kind};
    let span = test_span("run_direction.mo");
    let mut model = warm_start_test_model();
    model.problem.layout = solve::VarLayout::from_parts_with_shapes_and_spans(
        IndexMap::from([
            ("x".into(), solve::scalar_slot_y(0)),
            ("z".into(), solve::scalar_slot_y(1)),
            ("p".into(), solve::scalar_slot_p(0)),
        ]),
        IndexMap::from([("z".into(), vec![ELEMENTS]), ("p".into(), vec![ELEMENTS])]),
        IndexMap::from([("z".into(), span), ("p".into(), span)]),
        1 + ELEMENTS,
        ELEMENTS,
    )
    .unwrap();
    let storage = |base, scalar_count, role| solve::SolveVariableStorageRun {
        base,
        scalar_count,
        role,
        value_kind: Kind::Real,
    };
    model.problem.solve_layout = solve::SolveLayout {
        state_scalar_count: 1,
        algebraic_scalar_count: ELEMENTS,
        parameter_count: ELEMENTS,
        compiled_parameter_len: ELEMENTS,
        variable_storage_runs: vec![
            storage(solve::scalar_slot_y(0), 1, Role::State),
            storage(solve::scalar_slot_y(1), ELEMENTS, Role::Algebraic),
            storage(solve::scalar_slot_p(0), ELEMENTS, Role::Parameter),
        ],
        variable_declarations: [Role::State, Role::Algebraic, Role::Parameter]
            .map(|role| solve::SolveVariableDeclaration::new(role, Kind::Real))
            .to_vec(),
        ..Default::default()
    };
    model.problem.continuous.implicit_rhs = solve::ComputeBlock::from_scalar_program_block(
        solve::ScalarProgramBlock::with_program_spans(
            vec![derivative_placeholder_row(0), run_program()],
            vec![span; 2],
        )
        .unwrap(),
    );
    let run = solve::ProjectionBlocks::from_stages(vec![
        solve::ProjectionStage::SingletonDeclarationRun {
            source: solve::RefreshScalarProgramSource::checked(0, 1).unwrap(),
            first_row: 1,
            declaration: 1,
            storage: model.problem.solve_layout.variable_storage_runs[1],
        },
    ])
    .unwrap();
    let blocks = if explicit {
        run.scalar_blocks().to_vec().into()
    } else {
        run
    };
    model.problem.continuous.implicit_row_targets =
        solve::ImplicitRowTargets::from_projection(&blocks);
    model.problem.continuous.algebraic_projection_plan.blocks = blocks;
    model.problem.continuous.refresh_owners =
        solve_eval::refresh_plan::build_continuous_refresh_owners(&mut model.problem).unwrap();
    model.artifacts.continuous.implicit_jacobian_v =
        solve::ComputeBlock::from_scalar_program_block(tangent_block(
            false,
            Tangent::Own,
            "run_direction_y.mo",
        ))
        .into();
    model.artifacts.continuous.implicit_jacobian_v_scalar = match tangent {
        Tangent::Derived => derived_tangent_block(
            &model.problem.continuous.implicit_rhs,
            &model.problem.layout,
        ),
        by_hand => tangent_block(true, by_hand, "run_direction_full.mo"),
    };
    derive_test_structural_artifacts(&mut model);
    model.initial_y = point().into();
    model.parameters = parameters().into();
    model
}

/// `x` and a `z` on the run.
fn point() -> Vec<f64> {
    let x = 2.0;
    std::iter::once(x)
        .chain(parameters().into_iter().map(|p| p * x))
        .collect()
}

/// A direction of `x` and `p`, with entries for `z` that a sweep must replace.
fn direction(dx: f64) -> Vec<f64> {
    let mut seed = vec![99.0; 1 + 2 * ELEMENTS];
    seed[0] = dx;
    for element in 0..ELEMENTS {
        seed[p_seed(element)] = 0.25 - 0.125 * element as f64;
    }
    seed
}

fn linearization(parameters: &[f64]) -> AlgebraicLinearization<'_> {
    AlgebraicLinearization {
        t: 0.0,
        params: parameters,
        settle: AlgebraicSettle {
            tol: 1e-10,
            max_iters: 4,
        },
    }
}

fn sweep(runtime: &SolveRuntime, seed: &mut [f64]) -> Result<(), RuntimeSolveError> {
    let view = runtime.scalar_execution().unwrap();
    view.seed_refresh_with_plan(
        &view.scalar.algebraic_refresh,
        linearization(&parameters()),
        &point(),
        seed,
    )
}

fn bits(values: &[f64]) -> Vec<u64> {
    values.iter().map(|value| value.to_bits()).collect()
}

/// The compiled directional program, counting each execution of the run's
/// program for a direction by the pass of the sweep that asked for it.
#[derive(Default)]
struct CountedRun {
    /// Executions for the right-hand sides, then for the certificate.
    executions: [Cell<usize>; 2],
    /// The hand-made program it stands for.
    tangent: Tangent,
}

impl CountedRun {
    fn element(&self, element: usize, y: &[f64], p: &[f64], seed: &[f64]) -> f64 {
        let own = (seed[z_seed(element)] - p[element] * seed[0]) - y[0] * seed[p_seed(element)];
        match self.tangent.other_read(element) {
            Some(read) => own - seed[z_seed(read)],
            None => own,
        }
    }

    /// A right-hand side is evaluated before the sweep solves the element; the
    /// certificate after it solved every element.
    fn count(&self, solved: bool) {
        let pass = &self.executions[usize::from(solved)];
        pass.set(pass.get() + 1);
    }

    fn executions(&self) -> [usize; 2] {
        self.executions.each_ref().map(Cell::get)
    }

    fn reset(&self) {
        self.executions.iter().for_each(|pass| pass.set(0));
    }
}

impl CompiledSolveJacobianExpression for CountedRun {
    fn programs_committing(
        self: std::rc::Rc<Self>,
    ) -> Option<std::rc::Rc<dyn crate::CompiledProgramsCommitting>> {
        None
    }

    fn call(
        &self,
        _: &[f64],
        _: &[f64],
        _: f64,
        _: &[f64],
        _: &[rumoca_core::ExternalTableData],
        _: &mut [f64],
    ) -> Result<(), crate::RuntimeSolveError> {
        panic!("a direction evaluates only the programs of its blocks")
    }

    fn call_program_output(
        &self,
        (program, offset): (usize, usize),
        y: &[f64],
        p: &[f64],
        _: f64,
        seed: &[f64],
        _: &[rumoca_core::ExternalTableData],
    ) -> Result<Option<f64>, crate::RuntimeSolveError> {
        assert_eq!(program, 1, "the state row is not projected");
        // The unit seed of an element's own unknown assembles its block's
        // matrix and is no direction.
        let unit = |(index, &entry): (usize, &f64)| {
            entry == if index == z_seed(offset) { 1.0 } else { 0.0 }
        };
        if !seed.iter().enumerate().all(unit) {
            self.count(seed[z_seed(offset)] != 0.0);
        }
        Ok(Some(self.element(offset, y, p, seed)))
    }

    fn call_program_outputs(
        &self,
        program: usize,
        inputs: solve_eval::JacobianEvalInputs<'_>,
        _: &[rumoca_core::ExternalTableData],
        out: &mut Vec<f64>,
    ) -> Result<bool, crate::RuntimeSolveError> {
        assert_eq!(program, 1, "the state row is not projected");
        let solve_eval::JacobianEvalInputs { y, p, seed, .. } = inputs;
        self.count((0..ELEMENTS).any(|element| seed[z_seed(element)] != 0.0));
        out.clear();
        out.extend((0..ELEMENTS).map(|element| self.element(element, y, p, seed)));
        Ok(true)
    }
}

fn counted_runtime(explicit: bool) -> (SolveRuntime, Rc<CountedRun>) {
    counted(explicit, Tangent::Own)
}

/// The model of a hand-made `tangent` with its counting compiled program.
fn counted(explicit: bool, tangent: Tangent) -> (SolveRuntime, Rc<CountedRun>) {
    let mut runtime = SolveRuntime::new_fixture(&model_with(explicit, tangent)).unwrap();
    let native = Rc::new(CountedRun {
        tangent,
        ..CountedRun::default()
    });
    install_mock_jacobian(&mut runtime, true, native.clone());
    (runtime, native)
}

/// The projection of the whole plan along the complete directional program.
fn complete_projection(view: ScalarExecutionView<'_>) -> RefreshProjectionModel<'_> {
    let refresh = &view.scalar.algebraic_refresh;
    RefreshProjectionModel {
        runtime: view,
        seed_linearizations: None,
        plan: &refresh.simultaneous_plan,
        block_indices: &refresh.simultaneous_block_indices,
        plan_validated: false,
        jacobian_v: ProjectionJacobian::SolverYAndParameters(&view.scalar.implicit_jacobian_v),
    }
}

/// One sweep passes over the run twice, for the right-hand sides and for the
/// certificate; each pass executes the run's program once, not once for each
/// of its elements.
#[test]
fn a_direction_executes_the_program_of_a_run_once_in_each_pass() {
    let (runtime, native) = counted_runtime(false);
    // The first direction at a point also assembles the blocks' matrices.
    sweep(&runtime, &mut direction(1.0)).unwrap();
    native.reset();
    let mut seed = direction(-3.0);
    sweep(&runtime, &mut seed).unwrap();
    assert_eq!(
        native.executions(),
        [1, 1],
        "executions of the run's program for the right-hand sides and for the certificate"
    );
    let (x, p) = (point()[0], parameters());
    for element in 0..ELEMENTS {
        let expected = p[element] * -3.0 + x * seed[p_seed(element)];
        assert!(
            (seed[z_seed(element)] - expected).abs() < 1e-12,
            "element {element}: {} instead of {expected}",
            seed[z_seed(element)]
        );
    }
}

/// The run taken from one execution is, bit for bit, the direction its
/// elements give as blocks of their own.
#[test]
fn a_run_taken_from_one_execution_is_its_elements_bit_for_bit() {
    for dx in [1.0, -3.0, 0.1, 0.0, 1e-300, -7.5e12] {
        let mut by_elements = direction(dx);
        let (runtime, native) = counted_runtime(true);
        sweep(&runtime, &mut by_elements).unwrap();
        native.reset();
        by_elements = direction(dx);
        sweep(&runtime, &mut by_elements).unwrap();
        assert_eq!(
            native.executions().map(|pass| pass > 0),
            [true, true],
            "blocks of their own evaluate their rows"
        );

        let mut by_run = direction(dx);
        let (runtime, _) = counted_runtime(false);
        sweep(&runtime, &mut by_run).unwrap();
        assert_eq!(bits(&by_run), bits(&by_elements), "compiled, dx = {dx}");

        let mut interpreted_run = direction(dx);
        sweep(
            &SolveRuntime::new_fixture(&model(false)).unwrap(),
            &mut interpreted_run,
        )
        .unwrap();
        let mut interpreted_elements = direction(dx);
        sweep(
            &SolveRuntime::new_fixture(&model(true)).unwrap(),
            &mut interpreted_elements,
        )
        .unwrap();
        assert_eq!(
            bits(&interpreted_run),
            bits(&interpreted_elements),
            "interpreted, dx = {dx}"
        );
        assert_eq!(
            bits(&interpreted_run),
            bits(&by_run),
            "the fixture's compiled program is its interpreted one, dx = {dx}"
        );
    }
}

/// A subset of the plan, as an initialization sweeps it, names its blocks by
/// their issued indices: the elements it holds are still one run.
#[test]
fn a_subset_of_the_plan_takes_its_elements_from_one_execution() {
    let (runtime, native) = counted_runtime(false);
    let view = runtime.scalar_execution().unwrap();
    let refresh = &view.scalar.algebraic_refresh;
    let elements = 3..10;
    let plan = solve::AlgebraicProjectionPlan {
        blocks: refresh.simultaneous_plan.blocks.scalar_blocks()[elements.clone()]
            .to_vec()
            .into(),
    };
    let indices = refresh.simultaneous_block_indices[elements.clone()].to_vec();
    let p = parameters();
    // The elements outside the subset keep their entries; zero, they leave
    // the pass that asks to the entries of the subset.
    let subset_direction = |dx| {
        let mut seed = direction(dx);
        for element in (0..ELEMENTS).filter(|element| !elements.contains(element)) {
            seed[z_seed(element)] = 0.0;
        }
        seed
    };
    let project = |seed: &mut [f64]| {
        view.seed_refresh_blocks((&plan, &indices), linearization(&p), &point(), seed, None)
    };
    project(&mut subset_direction(1.0)).unwrap();
    native.reset();
    let mut seed = subset_direction(-3.0);
    project(&mut seed).unwrap();
    assert_eq!(native.executions(), [1, 1]);
    let mut whole = direction(-3.0);
    sweep(&runtime, &mut whole).unwrap();
    for element in 0..ELEMENTS {
        let expected = if elements.contains(&element) {
            whole[z_seed(element)]
        } else {
            0.0
        };
        assert_eq!(
            seed[z_seed(element)].to_bits(),
            expected.to_bits(),
            "element {element}"
        );
    }
}

/// The run is issued for the complete directional program, whose rows no
/// static gradient answers, and one execution gives the rows' own values.
#[test]
fn the_complete_directional_program_issues_the_run_and_its_rows_values() {
    let runtime = SolveRuntime::new_fixture(&model(false)).unwrap();
    let view = runtime.scalar_execution().unwrap();
    let refresh = &view.scalar.algebraic_refresh;
    let projection = |jacobian_v| RefreshProjectionModel {
        runtime: view,
        seed_linearizations: None,
        plan: &refresh.simultaneous_plan,
        block_indices: &refresh.simultaneous_block_indices,
        plan_validated: false,
        jacobian_v,
    };
    let complete = projection(ProjectionJacobian::SolverYAndParameters(
        &view.scalar.implicit_jacobian_v,
    ));
    let solver_y = projection(ProjectionJacobian::SolverY(
        &view.scalar.implicit_projection_scalar_jacobian_v,
    ));
    let run = complete.projection_run(0);
    assert!(run.is_some());
    assert!((0..ELEMENTS).all(|block| complete.projection_run(block) == run));
    assert_eq!(complete.projection_run(ELEMENTS), None);
    assert_eq!(solver_y.projection_run(0), None);

    let (y, p, seed) = (point(), parameters(), direction(-3.0));
    // Any consecutive blocks of the group, as a pass over a subset asks.
    for blocks in [0..ELEMENTS, 3..10, ELEMENTS - 2..ELEMENTS] {
        let mut values = vec![f64::NAN; blocks.len()];
        complete
            .eval_run_jacobian_v(blocks.clone(), (&y, &p, 0.0), &seed, &mut values)
            .unwrap();
        for (block, value) in blocks.zip(&values) {
            let row = refresh.simultaneous_plan.blocks.scalar_blocks()[block].rows[0];
            let own = complete
                .eval_implicit_jacobian_v_row(row, &y, &p, 0.0, &seed)
                .unwrap()
                .unwrap();
            assert_eq!(value.to_bits(), own.to_bits(), "block {block}");
        }
    }
    let mut values = vec![f64::NAN; ELEMENTS];
    assert!(
        solver_y
            .eval_run_jacobian_v(0..ELEMENTS, (&y, &p, 0.0), &seed[..=ELEMENTS], &mut values)
            .is_err(),
        "a static gradient may answer a solver-Y row, which is of no group"
    );
    assert!(
        complete
            .eval_run_jacobian_v(
                ELEMENTS - 1..ELEMENTS + 1,
                (&y, &p, 0.0),
                &seed,
                &mut [0.0; 2]
            )
            .is_err(),
        "a block the plan does not hold is of no group"
    );
    assert!(
        complete
            .eval_run_jacobian_v(0..ELEMENTS, (&y, &p, 0.0), &seed, &mut [0.0; 2])
            .is_err(),
        "one value for each block"
    );
}

/// A program that draws at random is executed as often as its rows are asked
/// for, so its elements keep evaluating their own rows.
#[test]
fn a_run_whose_program_cannot_be_repeated_is_evaluated_by_its_elements() {
    let (runtime, native) = counted(false, Tangent::Draws);
    let projection = complete_projection(runtime.scalar_execution().unwrap());
    assert!((0..ELEMENTS).all(|block| projection.projection_run(block).is_none()));
    sweep(&runtime, &mut direction(1.0)).unwrap();
    native.reset();
    let mut seed = direction(-3.0);
    sweep(&runtime, &mut seed).unwrap();
    assert_eq!(native.executions(), [ELEMENTS, ELEMENTS]);
    let mut repeatable = direction(-3.0);
    sweep(&counted_runtime(false).0, &mut repeatable).unwrap();
    assert_eq!(bits(&seed), bits(&repeatable));
}

/// The second element of this hand-made program also reads the unknown of
/// the first, which a pass solves between the two. One execution, before the
/// first is solved, is then not the second's own evaluation. So the plan
/// divides the run there: the first element keeps its own evaluation and the
/// others are one group, executed when the pass reaches the second.
#[test]
fn a_run_is_divided_where_an_element_reads_the_unknown_of_another() {
    let (runtime, native) = counted(false, NEIGHBOUR);
    let projection = complete_projection(runtime.scalar_execution().unwrap());
    assert_eq!(projection.projection_run(0), None);
    let group = projection.projection_run(1);
    assert!(group.is_some());
    assert!((1..ELEMENTS).all(|block| projection.projection_run(block) == group));
    sweep(&runtime, &mut direction(1.0)).unwrap();
    native.reset();
    let mut seed = direction(-3.0);
    sweep(&runtime, &mut seed).unwrap();
    assert_eq!(
        native.executions().iter().sum::<usize>(),
        4,
        "each of the two passes evaluates the first element's row and executes the group once"
    );

    let mut by_elements = direction(-3.0);
    sweep(&counted(true, NEIGHBOUR).0, &mut by_elements).unwrap();
    assert_eq!(bits(&seed), bits(&by_elements), "compiled");
    for explicit in [false, true] {
        let model = model_with(explicit, NEIGHBOUR);
        let mut interpreted = direction(-3.0);
        sweep(
            &SolveRuntime::new_fixture(&model).unwrap(),
            &mut interpreted,
        )
        .unwrap();
        assert_eq!(bits(&seed), bits(&interpreted), "interpreted, {explicit}");
    }

    // The second element follows the first's solved unknown.
    let (x, p) = (point()[0], parameters());
    let alone = |element: usize| p[element] * -3.0 + x * seed[p_seed(element)];
    assert!((seed[z_seed(0)] - alone(0)).abs() < 1e-12 && seed[z_seed(0)] != 0.0);
    assert!((seed[z_seed(1)] - (alone(1) + seed[z_seed(0)])).abs() < 1e-12);
}

/// Element 8 reads the unknown of element 3, so the run has two parts of
/// several blocks each, and element 12, a later row of the second part, reads
/// the unknown of element 5 in the first. The second part is executed when
/// the pass reaches element 8, after the first part is solved: one execution
/// for the whole run would read both unknowns before they are solved.
#[test]
fn the_parts_of_a_divided_run_are_each_executed_where_the_pass_reaches_them() {
    let (runtime, native) = counted(false, TWO_PARTS);
    let projection = complete_projection(runtime.scalar_execution().unwrap());
    let (first, second) = (projection.projection_run(0), projection.projection_run(8));
    assert!(first.is_some() && second.is_some() && first != second);
    assert!((0..8).all(|block| projection.projection_run(block) == first));
    assert!((8..ELEMENTS).all(|block| projection.projection_run(block) == second));
    sweep(&runtime, &mut direction(1.0)).unwrap();
    native.reset();
    let mut seed = direction(-3.0);
    sweep(&runtime, &mut seed).unwrap();
    assert_eq!(
        native.executions().iter().sum::<usize>(),
        4,
        "each of the two passes executes each part once"
    );

    let mut by_elements = direction(-3.0);
    sweep(&counted(true, TWO_PARTS).0, &mut by_elements).unwrap();
    assert_eq!(bits(&seed), bits(&by_elements), "compiled");
    for explicit in [false, true] {
        let model = model_with(explicit, TWO_PARTS);
        let mut interpreted = direction(-3.0);
        sweep(
            &SolveRuntime::new_fixture(&model).unwrap(),
            &mut interpreted,
        )
        .unwrap();
        assert_eq!(bits(&seed), bits(&interpreted), "interpreted, {explicit}");
    }

    // Each reader follows an unknown that the first part solved.
    let (x, p) = (point()[0], parameters());
    let alone = |element: usize| p[element] * -3.0 + x * seed[p_seed(element)];
    let near = |value: f64, expected: f64| (value - expected).abs() <= 1e-12 * expected.abs();
    for (reader, read) in [(8, 3), (12, 5)] {
        let solved = seed[z_seed(read)];
        assert!(near(solved, alone(read)) && solved != 0.0, "element {read}");
        assert!(
            near(seed[z_seed(reader)], alone(reader) + solved),
            "element {reader}"
        );
    }
}

/// The plan is derived over the program that is executed: the complete
/// directional owner's, which is the block the model issues for it.
#[test]
fn the_plan_of_the_runs_is_derived_over_the_program_that_is_executed() {
    for tangent in [Tangent::Own, NEIGHBOUR, TWO_PARTS, Tangent::Derived] {
        let model = model_with(false, tangent);
        let runtime = SolveRuntime::new_fixture(&model).unwrap();
        let view = runtime.scalar_execution().unwrap();
        let projection = complete_projection(view);
        let issued = solve::RunTangentPlan::derive(
            &model.problem.continuous.algebraic_projection_plan,
            &model.artifacts.continuous.implicit_jacobian_v_scalar,
        );
        assert!(!issued.groups().is_empty());
        for block in 0..ELEMENTS {
            assert_eq!(
                projection.projection_run(block),
                issued.group_of(block),
                "block {block}"
            );
        }
    }
}

/// The producer keeps the tangent of the run's tensor residual in tensor
/// operations of two lanes. Each of its rows reads its own unknown alone, so
/// the run is issued and one execution gives its elements' bits.
#[test]
fn the_derived_tangent_of_a_tensor_run_is_executed_once() {
    let model = model_with(false, Tangent::Derived);
    let lanes = |op: &solve::LinearOp| matches!(op, solve::LinearOp::TensorBinary { lanes: 2, .. });
    let tangent = &model.artifacts.continuous.implicit_jacobian_v_scalar;
    assert!(tangent.programs()[1].iter().any(lanes));
    let runtime = SolveRuntime::new_fixture(&model).unwrap();
    let projection = complete_projection(runtime.scalar_execution().unwrap());
    let run = projection.projection_run(0);
    assert!(run.is_some());
    assert!((0..ELEMENTS).all(|block| projection.projection_run(block) == run));
    for dx in [1.0, -3.0, 0.0, -7.5e12] {
        let mut by_run = direction(dx);
        sweep(&runtime, &mut by_run).unwrap();
        let mut by_elements = direction(dx);
        let elements = SolveRuntime::new_fixture(&model_with(true, Tangent::Derived)).unwrap();
        sweep(&elements, &mut by_elements).unwrap();
        assert_eq!(bits(&by_run), bits(&by_elements), "dx = {dx}");
        let mut by_hand = direction(dx);
        sweep(
            &SolveRuntime::new_fixture(&self::model(false)).unwrap(),
            &mut by_hand,
        )
        .unwrap();
        for element in 0..ELEMENTS {
            let (derived, by_hand) = (by_run[z_seed(element)], by_hand[z_seed(element)]);
            assert!(
                (derived - by_hand).abs() <= 1e-12 * by_hand.abs().max(1.0),
                "element {element}, dx = {dx}: {derived} and {by_hand}"
            );
        }
    }
}
