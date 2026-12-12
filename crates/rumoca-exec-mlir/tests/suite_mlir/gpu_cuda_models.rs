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

/// `xdot = y * p + t` issued in binary32, its parameter named `name` and
/// declared Integer when `integer` is set (as lowering declares one).
fn binary32_gain_model(name: &str, integer: bool, gain: f64) -> rumoca_ir_solve::SolveModel {
    use rumoca_ir_solve::{
        BinaryOp, ComputeBlock, LinearOp, SolveArithmeticProfile, SolveIntegerDomain, SolveProblem,
        SolveRealFormat, SolveVariableStorageRole, SolveVariableStorageRun, SolveVariableValueKind,
        VarLayout, scalar_slot_p, scalar_slot_y,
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
        ComputeBlock::from_scalar_program_block(spb(vec![row], "binary32_gain.mo")),
        VarLayout::from_parts(
            [
                ("x".into(), scalar_slot_y(0)),
                (name.into(), scalar_slot_p(0)),
            ]
            .into_iter()
            .collect(),
            1,
            1,
        ),
    )
    .unwrap();
    model.problem.row_arithmetic =
        SolveArithmeticProfile::construct(SolveRealFormat::Binary32, SolveIntegerDomain::FULL);
    if integer {
        model.problem.solve_layout.variable_storage_runs = vec![
            SolveVariableStorageRun {
                base: scalar_slot_y(0),
                scalar_count: 1,
                role: SolveVariableStorageRole::State,
                value_kind: SolveVariableValueKind::Real,
            },
            SolveVariableStorageRun {
                base: scalar_slot_p(0),
                scalar_count: 1,
                role: SolveVariableStorageRole::Parameter,
                value_kind: SolveVariableValueKind::Integer,
            },
        ];
    }
    model.artifacts = rumoca_eval_solve::artifacts::lower_solve_artifacts(&model.problem).unwrap();
    model.parameters = vec![gain].into();
    model
}

fn cuda_blob(
    model: &rumoca_ir_solve::SolveModel,
) -> Result<rumoca_exec_mlir::GpuCompiledBlob, MlirError> {
    rumoca_exec_mlir::compile_to_gpu_blob(
        &model.problem,
        &model.artifacts,
        Some(&model.pure_calls),
        "binary32_gain",
        &rumoca_exec_mlir::MlirBackendOptions {
            target: rumoca_exec_mlir::MlirTarget::GpuCuda,
            ..Default::default()
        },
    )
}

/// `Some(model)`, or `None` after reporting why this host cannot run it.
fn cuda_model_or_skip(
    built: Result<rumoca_exec_mlir::CudaGpuOdeModel, MlirError>,
) -> Option<rumoca_exec_mlir::CudaGpuOdeModel> {
    match built {
        Ok(model) => Some(model),
        Err(MlirError::ToolNotFound { tool, .. }) => {
            eprintln!("SKIP: {tool} unavailable");
            None
        }
        Err(MlirError::ToolFailed {
            tool: "cuInit",
            code: 100,
            ..
        }) => {
            eprintln!("SKIP: no CUDA device");
            None
        }
        Err(err) => panic!("{err}"),
    }
}

/// A binary32 kernel on the GPU computes what the binary32 CPU module does,
/// bit for bit. This holds because the row is arithmetic only (multiply and
/// add are correctly rounded in IEEE binary32, with FTZ and fp-contract off).
/// A row through exp, sin or pow would need a stated ulp bound instead:
/// libdevice and the CPU's libm differ by ulps.
#[test]
fn a_binary32_cuda_model_matches_the_cpu_module_bit_for_bit() {
    let model = binary32_gain_model("gain", false, 0.1);
    let built =
        cuda_blob(&model).and_then(|blob| rumoca_exec_mlir::build_cuda_ode_model(blob, &model));
    let Some(gpu) = cuda_model_or_skip(built) else {
        return;
    };
    assert_eq!(
        gpu.real_format(),
        rumoca_ir_solve::SolveRealFormat::Binary32
    );
    let cpu =
        rumoca_exec_mlir::compile_derivative_rhs(&model.problem, &model.artifacts, None, "gain")
            .expect("CPU binary32 module");
    for i in 1..=8 {
        let t = f64::from(i) * 0.37;
        let y = [f64::from(i) * 1.3 + 0.1];
        let on_gpu = gpu.eval_state_derivatives(t, &y).unwrap();
        let mut on_cpu = [0.0];
        cpu.call(&y, &[0.1], t, &mut on_cpu).unwrap();
        assert_eq!(
            on_gpu[0].to_bits(),
            on_cpu[0].to_bits(),
            "t = {t}: {on_gpu:?} vs {on_cpu:?}"
        );
        #[allow(clippy::cast_possible_truncation)]
        let expected = f64::from(y[0] as f32 * 0.1_f64 as f32 + t as f32);
        assert_eq!(on_gpu[0].to_bits(), expected.to_bits());
    }
}

/// A binary32 subnormal survives the GPU kernel: flush-to-zero is off.
#[test]
fn a_binary32_cuda_model_keeps_subnormals() {
    let model = binary32_gain_model("gain", false, 1.0);
    let built =
        cuda_blob(&model).and_then(|blob| rumoca_exec_mlir::build_cuda_ode_model(blob, &model));
    let Some(gpu) = cuda_model_or_skip(built) else {
        return;
    };
    let out = gpu.eval_state_derivatives(0.0, &[1e-40]).unwrap();
    #[allow(clippy::cast_possible_truncation)]
    let expected = f64::from(1e-40_f64 as f32);
    assert!(expected != 0.0 && expected.abs() < f64::from(f32::MIN_POSITIVE));
    assert_eq!(out[0].to_bits(), expected.to_bits(), "{out:?}");
}

/// An Integer parameter binary32 cannot hold exactly is refused by name when
/// the model is built, before any driver work, so this row runs on any host
/// with the MLIR tools; 2^24 is accepted.
#[test]
fn a_binary32_cuda_model_refuses_an_integer_it_cannot_hold_exactly() {
    let refused = binary32_gain_model("n", true, 16_777_217.0);
    let blob = match cuda_blob(&refused) {
        Ok(blob) => blob,
        Err(MlirError::ToolNotFound { tool, .. }) => {
            eprintln!("SKIP: {tool} unavailable");
            return;
        }
        Err(err) => panic!("{err}"),
    };
    let Err(error) = rumoca_exec_mlir::build_cuda_ode_model(blob, &refused) else {
        panic!("2^24 + 1 is not a binary32 value");
    };
    assert!(
        error.to_string().contains("Integer variable n = 16777217"),
        "{error}"
    );
    let exact = binary32_gain_model("n", true, 16_777_216.0);
    let built =
        cuda_blob(&exact).and_then(|blob| rumoca_exec_mlir::build_cuda_ode_model(blob, &exact));
    if let Some(gpu) = cuda_model_or_skip(built) {
        assert_eq!(
            gpu.eval_state_derivatives(0.0, &[1.0]).unwrap(),
            [16_777_216.0]
        );
    }
}
