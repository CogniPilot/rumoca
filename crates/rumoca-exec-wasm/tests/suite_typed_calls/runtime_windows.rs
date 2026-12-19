//! A window view from a runtime start reads and writes the same block on
//! every executor, and a start past either end faults on every executor
//! without publishing an output.
use super::cross_backend_aliasing::{bits, decode};
use super::*;
use rumoca_eval_solve::PureCallInvocation;

const ROWS: u32 = 5;
const COLUMNS: u32 = 4;
/// Rows the window keeps, so starts 1 to ROWS - WINDOW + 1 fit.
const WINDOW: u32 = 3;

fn matrix_type() -> solve::SolveValueType {
    solve::SolveValueType::tensor(solve::SolveScalarType::real(profile()), vec![ROWS, COLUMNS])
        .unwrap()
}

fn tile_type() -> solve::SolveValueType {
    solve::SolveValueType::tensor(solve::SolveScalarType::real(profile()), vec![WINDOW, 2]).unwrap()
}

/// `(A[s:s+2, 2:3], A with that block negated)`.
fn windows() -> (solve::SolvePureCallTable, solve::SolvePureCallSite) {
    let mut builder = solve::SolvePureCallTable::builder(profile());
    let integer = solve::SolveValueType::scalar(solve::SolveScalarType::integer(profile()));
    let owner = builder
        .add_owner(
            identity(190),
            vec![matrix_type(), integer],
            vec![
                solve::SolvePureCallOutput::result(tile_type()),
                solve::SolvePureCallOutput::result(matrix_type()),
            ],
            span(19000),
            |b, inputs, outputs| {
                let matrix = b.load(inputs[0], span(19001))?;
                let start = b.load(inputs[1], span(19002))?;
                let axes = [
                    solve::ProgramTensorViewAxis::Window {
                        start,
                        extent: WINDOW,
                    },
                    solve::ProgramTensorViewAxis::Span {
                        origin: 1,
                        extent: 2,
                    },
                ];
                let tile = b.project_view(matrix, &axes, span(19003))?;
                let negated = b.unary(solve::SolveUnaryOperator::Negate, tile, span(19004))?;
                let updated = b.update_view(matrix, negated, &axes, span(19005))?;
                b.store(outputs[0], tile, span(19006))?;
                b.store(outputs[1], updated, span(19007))
            },
        )
        .unwrap();
    let site = builder.call_site(owner).unwrap();
    (builder.finish(), site)
}

/// Row-major entries; entry 9 is +0.0, so its negation checks the sign bit.
fn matrix() -> Vec<f64> {
    (0..ROWS * COLUMNS).map(|i| f64::from(i) - 9.0).collect()
}

/// `Ok(output bits)` when every executor accepts `start`, or the fault kind
/// when every executor refuses it.
fn run_all(start: i64) -> Result<Vec<u64>, TypedCallFaultKind> {
    let (table, site) = windows();
    let input = vec![
        matrix().into_iter().map(real).collect::<Vec<_>>(),
        vec![solve::SolveValueKind::Integer(start)],
    ];
    let interpreted = oracle(&table, &site, &input);

    let compiled = compile_pure_call_wasm(&table, &site).unwrap();
    let (status, wasm) = Runner::new(&compiled).run(&cells(input.iter().flatten().copied()));

    let native = rumoca_exec_cranelift::compile_pure_call_table(&table).unwrap();
    let flat = matrix()
        .into_iter()
        .chain([start as f64])
        .collect::<Vec<_>>();
    let mut out = vec![0.0; (WINDOW * 2 + ROWS * COLUMNS) as usize];
    let accepted = native.call_scalar_payload(
        PureCallInvocation::Primal(&site),
        &flat,
        &mut out,
        &mut Vec::new(),
        &mut Vec::new(),
    );

    if status == 0 {
        let expected = interpreted.expect("the interpreter refused a start WASM accepted");
        assert_eq!(
            wasm, expected,
            "start {start}: WASM differs from the interpreter"
        );
        accepted.expect("native refused a start WASM accepted");
        assert_eq!(
            out.iter()
                .flat_map(|value| value.to_bits().to_le_bytes())
                .collect::<Vec<_>>(),
            expected,
            "start {start}: native differs from the interpreter"
        );
        Ok(decode(&expected))
    } else {
        assert!(
            interpreted.is_err(),
            "the interpreter accepted start {start}"
        );
        assert!(accepted.is_err(), "native accepted start {start}");
        assert!(
            wasm.iter().all(|&byte| byte == 0xa5),
            "start {start}: a faulting call published an output"
        );
        let fault = compiled
            .faults()
            .iter()
            .find(|fault| fault.status == status as u32)
            .expect("the status names a fault");
        Err(fault.kind)
    }
}

#[test]
fn a_runtime_window_reads_and_writes_the_same_block_on_every_executor() {
    let source = matrix();
    let at = |row: u32, column: u32| source[(row * COLUMNS + column) as usize];
    for start in 1..=ROWS - WINDOW + 1 {
        let out = run_all(i64::from(start)).unwrap();
        let (tile, updated) = out.split_at((WINDOW * 2) as usize);
        let first = start - 1;
        let expected_tile = (first..first + WINDOW)
            .flat_map(|row| (1..3).map(move |column| (row, column)))
            .map(|(row, column)| at(row, column))
            .collect::<Vec<_>>();
        assert_eq!(tile, bits(&expected_tile), "start {start}: tile");
        let expected_matrix = (0..ROWS)
            .flat_map(|row| (0..COLUMNS).map(move |column| (row, column)))
            .map(|(row, column)| {
                let inside = (first..first + WINDOW).contains(&row) && (1..3).contains(&column);
                if inside {
                    -at(row, column)
                } else {
                    at(row, column)
                }
            })
            .collect::<Vec<_>>();
        assert_eq!(updated, bits(&expected_matrix), "start {start}: update");
    }
}

#[test]
fn a_runtime_window_past_either_end_faults_on_every_executor() {
    for start in [i64::MIN, -1, 0, i64::from(ROWS - WINDOW + 2), i64::MAX] {
        assert_eq!(
            run_all(start),
            Err(TypedCallFaultKind::IndexBounds),
            "start {start}"
        );
    }
}
