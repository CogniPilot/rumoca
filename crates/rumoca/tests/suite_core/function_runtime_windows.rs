//! A block whose origin moves at run time is a checked view, not a gather.
//!
//! MLS §10.4.1 sizes `b + 1:b + 2` from its bound distance alone, so the slice
//! keeps a static extent while `b` is read at run time. Blocked matrix
//! algorithms are built from such blocks; Solve must read and write them in
//! place, and a block past either end of its axis must fault like the
//! subscripts it stands for.

use rumoca::Compiler;
use rumoca_eval_solve::{TypedValue, eval_pure_call_checked};
use rumoca_ir_solve::{SolveOperation, SolveTensorViewAxis, SolveValueKind};

const SOURCE: &str = r#"
function scaleBlock
  input Real A[4, 3];
  input Integer tile;
  input Real s;
  output Real B[4, 3];
protected
  Integer b;
algorithm
  B := A;
  b := tile - 1;
  B[b + 1:b + 2, b + 1:b + 2] := s * A[b + 1:b + 2, b + 1:b + 2];
end scaleBlock;

model RuntimeWindows
  input Integer tile = 2;
  input Real s = 10.0;
  Real B[4, 3] = scaleBlock({{1, 2, 3}, {4, 5, 6}, {7, 8, 9}, {10, 11, 12}}, tile, s);
end RuntimeWindows;
"#;

fn windows(axes: &[SolveTensorViewAxis]) -> usize {
    axes.iter()
        .filter(|axis| matches!(axis, SolveTensorViewAxis::Window { extent: 2, .. }))
        .count()
}

#[test]
fn a_moving_block_is_a_checked_window_view() {
    let compiled = Compiler::new()
        .model("RuntimeWindows")
        .compile_str(SOURCE, "RuntimeWindows.mo")
        .expect("the moving block compiles");
    let lowered =
        rumoca_phase_solve::lower_solve_model(&compiled.dae, &Default::default(), |_| {}).unwrap();
    let table = &lowered.model().pure_calls;
    let [owner] = table.owners() else {
        panic!("the fixture has one pure call");
    };
    let operations = owner.body().operations();
    assert!(operations.iter().any(|operation| matches!(
        operation.operation(),
        SolveOperation::ProjectView { axes, .. } if windows(axes) == 2
    )));
    assert!(operations.iter().any(|operation| matches!(
        operation.operation(),
        SolveOperation::UpdateView { axes, .. } if windows(axes) == 2
    )));
    assert!(
        !operations
            .iter()
            .any(|operation| matches!(operation.operation(), SolveOperation::Map { .. })),
        "a window needs no index vector"
    );

    let matrix = TypedValue::construct(
        owner.inputs()[0].clone(),
        (1..=12)
            .map(|value| SolveValueKind::Real64(f64::from(value).to_bits()))
            .collect(),
    )
    .unwrap();
    let scale = TypedValue::construct(
        owner.inputs()[2].clone(),
        vec![SolveValueKind::Real64(10.0_f64.to_bits())],
    )
    .unwrap();
    let evaluate = |tile: i64| {
        let tile = TypedValue::construct(
            owner.inputs()[1].clone(),
            vec![SolveValueKind::Integer(tile)],
        )
        .unwrap();
        eval_pure_call_checked(table, owner.id(), &[matrix.clone(), tile, scale.clone()])
    };
    let expected = |tile: usize| -> Vec<SolveValueKind> {
        (0..12)
            .map(|index| {
                let (row, column) = (index / 3, index % 3);
                let inside =
                    (tile - 1..=tile).contains(&row) && (tile - 1..=tile).contains(&column);
                let value = f64::from(u8::try_from(index + 1).unwrap());
                SolveValueKind::Real64((if inside { 10.0 * value } else { value }).to_bits())
            })
            .collect()
    };
    for tile in 1..=2 {
        let result = evaluate(i64::try_from(tile).unwrap()).unwrap();
        assert_eq!(
            result[0].elements(),
            expected(tile).as_slice(),
            "tile {tile}"
        );
    }
    // Columns admit starts 1 and 2 only; rows admit 1 to 3.
    for tile in [0, 3, 4] {
        assert!(evaluate(tile).is_err(), "tile {tile} faults");
    }
}

#[test]
fn a_zero_row_projection_faults_only_if_its_branch_runs() {
    // MLS 3.7 §§10.5 and 11.2.6. The call interface carries no cells
    // for a zero-row matrix. A reached projection still needs its shape.
    let source = r#"
function relative
  input Real offsets[:, 3];
  input Real velocity[3];
  input Integer support;
  output Real v[3];
algorithm
  v := velocity;
  if support > 0 then
    v := v - offsets[support, :];
  end if;
  annotation(Inline=false);
end relative;

model EmptySupports
  input Integer chosen = 0;
  Real result[3] = relative(zeros(0, 3), {time, 1, 2}, chosen);
end EmptySupports;
"#;
    let model = Compiler::new()
        .model("EmptySupports")
        .compile_str(source, "EmptySupports.mo")
        .unwrap();
    let lowered =
        rumoca_phase_solve::lower_solve_model(&model.dae, &Default::default(), |_| {}).unwrap();
    let table = &lowered.model().pure_calls;
    let [call] = table.owners() else {
        panic!("expected the relative velocity function")
    };
    let [v, k] = call.inputs() else {
        panic!("empty argument must remain leafless")
    };
    let velocity = TypedValue::construct(
        v.clone(),
        [3.0_f64, 2., 1.]
            .map(|x| SolveValueKind::Real64(x.to_bits()))
            .to_vec(),
    )
    .unwrap();
    let evaluate = |index| {
        let support =
            TypedValue::construct(k.clone(), vec![SolveValueKind::Integer(index)]).unwrap();
        eval_pure_call_checked(table, call.id(), &[velocity.clone(), support])
    };
    assert_eq!(evaluate(0).unwrap()[0].elements(), velocity.elements());
    assert!(evaluate(1).is_err(), "a reached read has no possible row");
}
