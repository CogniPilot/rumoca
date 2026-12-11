//! CUDA ODE models built from a Solve model. They need the CUDA toolchain and a
//! device, so they live in a GPU module the required MLIR CPU lane never
//! selects; without either they report and return, like the other GPU tests.

use super::decay_fixture::decay_model;
use super::fixture::spb;
use rumoca_exec_mlir::MlirError;

#[test]
fn cuda_models_reuse_parameters_across_state_and_time_changes() {
    use rumoca_exec_mlir::{
        MlirBackendOptions, MlirTarget, build_cuda_ode_model, compile_to_gpu_blob,
    };
    use rumoca_ir_solve::{
        BinaryOp, ComputeBlock, LinearOp, SolveProblem, VarLayout, scalar_slot_p, scalar_slot_y,
    };
    let mut model = decay_model();
    let row = vec![
        LinearOp::LoadY { dst: 0, index: 0 },
        LinearOp::LoadP { dst: 1, index: 0 },
        LinearOp::Binary {
            dst: 2,
            op: BinaryOp::Mul,
            lhs: 0,
            rhs: 1,
        },
        LinearOp::LoadTime { dst: 3 },
        LinearOp::Binary {
            dst: 4,
            op: BinaryOp::Add,
            lhs: 2,
            rhs: 3,
        },
        LinearOp::StoreOutput { src: 4 },
    ];
    model.problem = SolveProblem::with_derivative_rhs(
        ComputeBlock::from_scalar_program_block(spb(vec![row], "scalar_gain.mo")),
        VarLayout::from_parts(
            [
                ("x".into(), scalar_slot_y(0)),
                ("gain".into(), scalar_slot_p(0)),
            ]
            .into_iter()
            .collect(),
            1,
            1,
        ),
    )
    .unwrap();
    model.artifacts = rumoca_eval_solve::artifacts::lower_solve_artifacts(&model.problem).unwrap();
    let opts = MlirBackendOptions {
        target: MlirTarget::GpuCuda,
        ..Default::default()
    };
    let mut make = |gain| {
        model.parameters = vec![gain].into();
        let blob = compile_to_gpu_blob(
            &model.problem,
            &model.artifacts,
            Some(&model.pure_calls),
            "gain",
            &opts,
        )?;
        build_cuda_ode_model(blob, &model)
    };
    let a = match make(2.0) {
        Ok(a) => a,
        Err(MlirError::ToolNotFound { tool, .. }) => {
            eprintln!("SKIP: {tool} unavailable");
            return;
        }
        Err(MlirError::ToolFailed {
            tool: "cuInit",
            code: 100,
            ..
        }) => {
            eprintln!("SKIP: no CUDA device");
            return;
        }
        Err(err) => panic!("{err}"),
    };
    let b = make(-3.0).unwrap();
    for i in 1..=8 {
        let t = i as f64 * 0.25;
        let y = [i as f64 + 1.0];
        assert_eq!(a.eval_state_derivatives(t, &y).unwrap(), [2.0 * y[0] + t]);
        assert_eq!(b.eval_state_derivatives(t, &y).unwrap(), [-3.0 * y[0] + t]);
    }
    drop(b);
    assert!(a.eval_state_derivatives(0.0, &[]).is_err());
    assert_eq!(a.eval_state_derivatives(1.0, &[2.0]).unwrap(), [5.0]);
}
