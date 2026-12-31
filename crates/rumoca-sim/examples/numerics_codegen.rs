//! Regenerate numerical kernels from Modelica. Scalar entries use checked Solve
//! programs. Standalone array functions keep their formal extents, and the test
//! model exercises a concrete specialization through DAE and Solve.

mod fmi;
#[cfg(test)]
mod kernel_tests;
mod parameters;
mod tableaus;

use std::{fmt::Write, fs, path::Path};

use rumoca_compile::{
    Session,
    codegen::{
        SolveTemplateRenderer, render_library_functions, templates::builtin_template_source,
    },
};
use rumoca_core::ComponentPath;

#[derive(serde::Serialize)]
struct Kernel<'a> {
    name: &'a str,
    inputs: usize,
    outputs: usize,
    crate_visible: bool,
    #[serde(skip)]
    expression: &'a str,
}

impl Kernel<'_> {
    fn compile(&self, compiler: &mut Session) -> SolveTemplateRenderer {
        let Self {
            inputs,
            outputs,
            expression,
            ..
        } = *self;
        let width = inputs.max(outputs);
        let pad = width - outputs;
        let right = if pad == 0 {
            expression.to_owned()
        } else {
            format!("cat(1, {expression}, zeros({pad}))")
        };
        let source = format!(
            "model Kernel
               import B = Rumoca.DifferentialEquations.BackwardDifferences;
               import D = Rumoca.DifferentialEquations.DenseOutput;
               import DE = Rumoca.DifferentialEquations;
               import F = Rumoca.DifferentialEquations.FixedStep;
               import MS = Rumoca.DifferentialEquations.MethodSelection;
               import PT = Rumoca.DifferentialEquations.PseudoTransient;
               import L = Rumoca.LinearAlgebra.LU2;
               Real x[{width}];
             equation
               der(x) = {right};
             end Kernel;"
        );
        compiler.update_document("Kernel.mo", &source);
        let compiled = compiler
            .compile_model("Kernel")
            .expect("compile numerical function");
        let package =
            rumoca_sim::lower_solve_package(&compiled.dae).expect("lower numerical function");
        let artifacts = package.executable_artifacts().expect("kernel artifacts");
        let renderer = SolveTemplateRenderer::new_owned_with_calls(
            package.problem,
            artifacts,
            package.pure_calls,
            "",
        )
        .unwrap();
        renderer.require_scalar_derivative_programs().unwrap();
        renderer
    }
}

fn session(root: &Path) -> Session {
    let mut compiler = Session::new(Default::default());
    // The encapsulated IO kernels do not need the parent's file adapters or icon.
    compiler
        .add_document("IO/package.mo", "within Rumoca; package IO end IO;")
        .unwrap();
    for file in [
        "package.mo",
        "IO/BinaryFrames.mo",
        "IO/TextTokens.mo",
        "LinearAlgebra/package.mo",
        "LinearAlgebra/LU2.mo",
        "LinearAlgebra/StructuralRank.mo",
        "LinearAlgebra/ColumnLU.mo",
        "LinearAlgebra/reduceAugmented.mo",
        "LinearAlgebra/ColumnOperations.mo",
        "LinearAlgebra/ColumnQR.mo",
        "LinearAlgebra/ColumnScaling.mo",
        "LinearAlgebra/NewtonScaling.mo",
        "LinearAlgebra/ColumnBasis.mo",
        "LinearAlgebra/ThinSVD.mo",
        "LinearAlgebra/Transformations.mo",
        "LinearAlgebra/GMRES.mo",
        "LinearAlgebra/factorDense.mo",
        "LinearAlgebra/solveFactoredDense.mo",
        "LinearAlgebra/Sparse/package.mo",
        "LinearAlgebra/Sparse/Affine.mo",
        "LinearAlgebra/Sparse/Ordering.mo",
        "LinearAlgebra/Sparse/LU/package.mo",
        "LinearAlgebra/Sparse/LU/Banded.mo",
        "LinearAlgebra/Sparse/LU/Panels.mo",
        "LinearAlgebra/Sparse/LU/updatePanel.mo",
        "LinearAlgebra/Sparse/LU/shiftedEntry.mo",
        "DifferentialEquations/package.mo",
        "DifferentialEquations/FixedStep.mo",
        "DifferentialEquations/TimeGrid.mo",
        "DifferentialEquations/Projection.mo",
        "DifferentialEquations/FixedStepMethods.mo",
        "DifferentialEquations/EmbeddedMethods.mo",
        "DifferentialEquations/RightHandSide.mo",
        "DifferentialEquations/AcceptedStep.mo",
        "DifferentialEquations/EmbeddedTrial.mo",
        "DifferentialEquations/adaptiveEmbeddedStep.mo",
        "DifferentialEquations/DormandPrince.mo",
        "DifferentialEquations/BackwardDifferences.mo",
        "DifferentialEquations/DifferenceGrid.mo",
        "DifferentialEquations/BDF.mo",
        "DifferentialEquations/BDFStartup.mo",
        "DifferentialEquations/DenseOutput.mo",
        "DifferentialEquations/embeddedStepFactor.mo",
        "DifferentialEquations/ExponentialStart.mo",
        "DifferentialEquations/MethodSelection.mo",
        "DifferentialEquations/PseudoTransient.mo",
        "DifferentialEquations/Continuation.mo",
        "DifferentialEquations/RootLocation.mo",
        "DifferentialEquations/Trajectory.mo",
        "Simulation/FMI3.mo",
        "Tests/package.mo",
        "Tests/MATFrameTests.mo",
        "Tests/TextTokenTests.mo",
        "Tests/ArrayKernelTests.mo",
        "Tests/DormandPrinceTests.mo",
        "Tests/DifferenceGridTests.mo",
        "Tests/BDFTests.mo",
        "Tests/BDFStartupTests.mo",
        "Tests/ContinuationTests.mo",
        "Tests/RootLocationTests.mo",
        "Tests/TimeGridTests.mo",
        "Tests/FMI3Tests.mo",
        "Tests/ProjectionTests.mo",
        "Tests/TrajectoryTests.mo",
        "Tests/AffineEliminationTests.mo",
        "Tests/NewtonScalingTests.mo",
        "Tests/GMRESTests.mo",
        "Tests/SparseKernelTests.mo",
    ] {
        compiler
            .add_document(
                file,
                &fs::read_to_string(root.join("modelica/Rumoca").join(file)).unwrap(),
            )
            .unwrap();
    }
    for bench in [
        "examples/benchmarks/solvers/HeatBench.mo",
        "examples/benchmarks/solvers/elementary/ElementaryBench.mo",
    ] {
        compiler
            .add_document(bench, &fs::read_to_string(root.join(bench)).unwrap())
            .unwrap();
    }
    compiler
}

type Entry<'a> = (&'a str, usize, usize, &'a str);

const BACKWARD_DIFFERENCES: &[Entry<'static>] = &[
    ("proposal", 3, 3, "B.proposal(x[1],x[2],x[3])"),
    ("step_floor", 2, 1, "{B.stepFloor(x[1],x[2])}"),
    ("start_limit", 3, 1, "{B.startLimit(x[1],x[2],x[3])}"),
    ("midpoint_time", 2, 1, "{B.midpointTime(x[1],x[2])}"),
    ("shift", 2, 1, "{B.shift(x[1],x[2])}"),
    ("retry", 1, 1, "{B.retry(x[1])}"),
    (
        "sample_coordinates",
        3,
        2,
        "B.samplingCoordinates(x[1],x[2],x[3])",
    ),
    ("newton_tolerance", 2, 1, "{B.newtonTolerance(x[1],x[2])}"),
    (
        "starter_differences",
        4,
        2,
        "B.starterDifferences(x[1],x[2],x[3],x[4])",
    ),
    ("order_1", 0, 3, "B.coefficients(1,true)"),
    ("order_2", 0, 3, "B.coefficients(2,true)"),
    ("order_3", 0, 3, "B.coefficients(3,true)"),
    ("order_4", 0, 3, "B.coefficients(4,true)"),
    ("order_5", 0, 3, "B.coefficients(5,true)"),
];

const DENSE_OUTPUT: &[Entry<'static>] = &[
    ("fraction", 3, 1, "{D.fraction(x[1],x[2],x[3])}"),
    ("endpoint", 3, 1, "{D.endpoint(x[1],x[2],x[3])}"),
    (
        "mean_rate",
        5,
        1,
        "{D.dormandPrinceSlope(x[1],x[2],x[3],x[4],x[5])}",
    ),
    (
        "shampine",
        7,
        4,
        "D.shampine(x[1],x[2],x[3],x[4],x[5],x[6],x[7])",
    ),
    ("history_ratio", 2, 1, "{D.historyRatio(x[1],x[2])}"),
    (
        "hermite_tail",
        6,
        2,
        "D.hermiteTail(x[1],x[2],x[3],x[4],x[5],x[6])",
    ),
    (
        "evaluate",
        8,
        1,
        "{D.evaluate(x[1],x[2],x[3],x[4],x[5],x[6],x[7],x[8])}",
    ),
];

const FIXED_STEP: &[Entry<'static>] = &[
    ("grid_count", 2, 1, "{F.gridCount(x[1],x[2])}"),
    ("grid_time", 2, 1, "{F.gridTime(x[1],x[2])}"),
    ("duration", 2, 1, "{F.duration(x[1],x[2])}"),
    ("roundoff", 2, 1, "{F.roundoff(x[1],x[2])}"),
    ("bounds", 2, 2, "F.bounds(x[1],x[2])"),
    ("interval", 4, 2, "F.interval(x[1],x[2],x[3],x[4])"),
    ("fraction", 3, 1, "{F.fraction(x[1],x[2],x[3])}"),
    ("chord", 3, 1, "{F.chord(x[1],x[2],x[3])}"),
    (
        "hermite",
        6,
        1,
        "{F.hermite(x[1],x[2],x[3],x[4],x[5],x[6])}",
    ),
    ("advance", 3, 1, "{D.endpoint(x[1],x[2],x[3])}"),
    ("linear", 3, 1, "{F.linear(x[1],x[2],x[3])}"),
    ("cartesian", 4, 2, "F.cartesian(x[1],x[2],x[3],x[4])"),
    ("right_hand_side", 2, 1, "{F.rightHandSide(x[1],x[2])}"),
    ("endpoint", 2, 1, "{F.endpoint(x[1],x[2])}"),
];

const LU2: &[Entry<'static>] = &[
    ("factor", 4, 5, "L.factor([x[1], x[2]; x[3], x[4]])"),
    (
        "nonsingular",
        5,
        1,
        "{if L.nonsingular({x[1],x[2],x[3],x[4],x[5]}) then 1 else 0}",
    ),
    (
        "solve",
        7,
        2,
        "L.solve({x[1],x[2],x[3],x[4],x[5]}, {x[6],x[7]})",
    ),
];

fn generate(
    compiler: &mut Session,
    package: &str,
    entries: &[Entry<'_>],
    crate_visible: bool,
) -> String {
    let mut units = Vec::new();
    for &(name, inputs, outputs, expression) in entries {
        let kernel = Kernel {
            crate_visible,
            name,
            inputs,
            outputs,
            expression,
        };
        let renderer = kernel.compile(compiler);
        units.push((kernel, renderer));
    }
    let rust = builtin_template_source("rust-ode", "model_ode.rs.jinja").unwrap();
    let printed = SolveTemplateRenderer::render_collection(rust, &units)
        .unwrap_or_else(|e| panic!("{package}: {e}"));
    let mut output = format!("// Generated from {package} by numerics_codegen.\n\n");
    for line in printed.trim().lines().filter(|s| !s.trim().is_empty()) {
        if output.ends_with("}\n") {
            writeln!(output).unwrap();
        }
        writeln!(output, "{}", line.trim_end()).unwrap();
    }
    output
}

/// The `rust-ode` templates print methods of `f64`, whose elementary functions
/// belong to the C library of the machine. A linked solver calls the portable
/// ones from `rumoca-core` instead. The solver crate re-exports them for the
/// kernels at a `path` of its own: its numerical drivers may not name the
/// compiler core (SPEC_0041).
fn with_portable_functions(rust: String, path: &str) -> String {
    let portable = rust
        .replace(".powf(", ".portable_powf(")
        .replace(".ln()", ".portable_ln()");
    for method in [
        "sin", "cos", "tan", "asin", "acos", "atan", "sinh", "cosh", "tanh", "exp", "log10",
    ] {
        assert!(
            !portable.contains(&format!(".{method}()")),
            "add `{method}` to rumoca_core::real_math::PortableReal"
        );
    }
    assert!(
        !portable.contains(".atan2("),
        "add `atan2` to rumoca_core::real_math::PortableReal"
    );
    if portable == rust {
        return rust;
    }
    let (header, body) = portable
        .split_once("\n\n")
        .expect("generated module header");
    let functions = if path.starts_with("crates/rumoca-solver/") {
        "crate"
    } else {
        "rumoca_core"
    };
    format!("{header}\n\nuse {functions}::real_math::PortableReal;\n\n{body}")
}

const RK45: &[(&str, &str)] = &[
    (
        "Rumoca.DifferentialEquations.DormandPrince.limits",
        "limits",
    ),
    (
        "Rumoca.DifferentialEquations.DormandPrince.stageTimes",
        "stage_times",
    ),
    (
        "Rumoca.DifferentialEquations.DormandPrince.stagePoint",
        "stage_point",
    ),
    (
        "Rumoca.DifferentialEquations.DormandPrince.estimate",
        "estimate",
    ),
    ("Rumoca.DifferentialEquations.DormandPrince.adapt", "adapt"),
    (
        "Rumoca.DifferentialEquations.DormandPrince.propose",
        "propose",
    ),
    (
        "Rumoca.DifferentialEquations.DormandPrince.discard",
        "discard",
    ),
    (
        "Rumoca.DifferentialEquations.DormandPrince.retake",
        "retake",
    ),
    (
        "Rumoca.DifferentialEquations.MethodSelection.observe",
        "observe",
    ),
];

const COLUMN_LU: &[(&str, &str)] = &[
    ("Rumoca.LinearAlgebra.ColumnLU.factor", "factor"),
    ("Rumoca.LinearAlgebra.ColumnLU.solve", "solve"),
];

const LINEAR_ALGEBRA: &[(&str, &str)] = &[
    (
        "Rumoca.LinearAlgebra.Transformations.accumulate",
        "accumulate",
    ),
    (
        "Rumoca.LinearAlgebra.Transformations.scaleEntry",
        "scale_entry",
    ),
    ("Rumoca.LinearAlgebra.ColumnOperations.dotFrom", "dot_from"),
    ("Rumoca.LinearAlgebra.Transformations.addEntry", "add_entry"),
    (
        "Rumoca.LinearAlgebra.Transformations.difference",
        "difference",
    ),
    (
        "Rumoca.LinearAlgebra.NewtonScaling.consistentRow",
        "consistent_row",
    ),
    (
        "Rumoca.LinearAlgebra.ColumnOperations.normFrom",
        "norm_from",
    ),
    ("Rumoca.LinearAlgebra.ColumnQR.pivots", "qr_pivots"),
    (
        "Rumoca.LinearAlgebra.ColumnScaling.hasLowLines",
        "has_low_lines",
    ),
    ("Rumoca.LinearAlgebra.ColumnScaling.weights", "weights"),
    (
        "Rumoca.LinearAlgebra.ColumnBasis.independent",
        "independent",
    ),
    (
        "Rumoca.LinearAlgebra.ColumnScaling.correctionRhs",
        "correction_rhs",
    ),
    (
        "Rumoca.LinearAlgebra.ColumnScaling.correctionCutoff",
        "correction_cutoff",
    ),
    (
        "Rumoca.LinearAlgebra.ColumnScaling.conditioning",
        "conditioning",
    ),
    ("Rumoca.LinearAlgebra.Transformations.lowLine", "low_line"),
    (
        "Rumoca.LinearAlgebra.Transformations.lineScale",
        "line_scale",
    ),
    (
        "Rumoca.LinearAlgebra.Transformations.preferPivot",
        "prefer_pivot",
    ),
    (
        "Rumoca.LinearAlgebra.Transformations.eliminate",
        "eliminate",
    ),
    (
        "Rumoca.LinearAlgebra.Transformations.normalize",
        "normalize",
    ),
    ("Rumoca.LinearAlgebra.ThinSVD.factorTall", "factor_tall"),
    (
        "Rumoca.LinearAlgebra.ThinSVD.factorWithRows",
        "factor_with_rows",
    ),
    (
        "Rumoca.LinearAlgebra.ThinSVD.solveProjected",
        "solve_projected",
    ),
    ("Rumoca.LinearAlgebra.ThinSVD.solve", "solve_svd"),
    ("Rumoca.LinearAlgebra.ThinSVD.weakest", "weakest"),
    ("Rumoca.LinearAlgebra.ThinSVD.direction", "direction"),
    (
        "Rumoca.LinearAlgebra.NewtonScaling.residualEntry",
        "residual_entry",
    ),
];

const PRODUCTS: &[(&str, &str)] = &[
    ("Rumoca.LinearAlgebra.ColumnOperations.multiply", "multiply"),
    (
        "Rumoca.LinearAlgebra.ColumnOperations.addOuterProduct",
        "add_outer_product",
    ),
    (
        "Rumoca.LinearAlgebra.ColumnOperations.orderedDot",
        "ordered_dot",
    ),
    (
        "Rumoca.LinearAlgebra.ColumnOperations.orderedRowDot",
        "ordered_row_dot",
    ),
    (
        "Rumoca.LinearAlgebra.ColumnOperations.orderedRowBlock",
        "ordered_row_block",
    ),
];

const SPARSE_LU: &[(&str, &str)] = &[
    (
        "Rumoca.LinearAlgebra.Sparse.Ordering.reduceProfile",
        "reduce_profile",
    ),
    (
        "Rumoca.LinearAlgebra.Sparse.LU.Banded.layout",
        "band_layout",
    ),
    (
        "Rumoca.LinearAlgebra.Sparse.LU.Banded.factor",
        "band_factor",
    ),
    ("Rumoca.LinearAlgebra.Sparse.LU.Banded.solve", "band_solve"),
    (
        "Rumoca.LinearAlgebra.Sparse.LU.Banded.solveTridiagonal",
        "tridiagonal_solve",
    ),
    ("Rumoca.LinearAlgebra.Sparse.LU.Panels.advance", "advance"),
    (
        "Rumoca.LinearAlgebra.Sparse.LU.Panels.substitute",
        "substitute",
    ),
    (
        "Rumoca.LinearAlgebra.Sparse.LU.shiftedEntry",
        "shifted_entry",
    ),
];

const AFFINE: &[(&str, &str)] = &[
    ("Rumoca.LinearAlgebra.Sparse.Affine.reduce", "reduce"),
    ("Rumoca.LinearAlgebra.Sparse.Affine.recover", "recover"),
    ("Rumoca.LinearAlgebra.Sparse.Affine.pivot", "pivot"),
    ("Rumoca.LinearAlgebra.Sparse.Affine.response", "response"),
    ("Rumoca.LinearAlgebra.Sparse.Affine.schur", "schur"),
];

const TIME_GRID: &[(&str, &str)] = &[
    (
        "Rumoca.DifferentialEquations.FixedStep.defaults",
        "defaults",
    ),
    (
        "Rumoca.DifferentialEquations.TimeGrid.sampleTolerance",
        "sample_tolerance",
    ),
    ("Rumoca.DifferentialEquations.TimeGrid.matches", "matches"),
    (
        "Rumoca.DifferentialEquations.TimeGrid.localSpacing",
        "local_spacing",
    ),
    (
        "Rumoca.DifferentialEquations.TimeGrid.withinUlps",
        "within_ulps",
    ),
    (
        "Rumoca.DifferentialEquations.TimeGrid.precedingTick",
        "preceding_tick",
    ),
    (
        "Rumoca.DifferentialEquations.TimeGrid.nextTick",
        "next_tick",
    ),
    (
        "Rumoca.DifferentialEquations.TimeGrid.nearestTick",
        "nearest_tick",
    ),
    (
        "Rumoca.DifferentialEquations.TimeGrid.probeResolution",
        "probe_resolution",
    ),
    (
        "Rumoca.DifferentialEquations.TimeGrid.leftProbe",
        "left_probe",
    ),
    (
        "Rumoca.DifferentialEquations.TimeGrid.eventStepCap",
        "event_step_cap",
    ),
];

const CHARTS: &[(&str, &str)] = &[
    (
        "Rumoca.DifferentialEquations.Projection.keepThreshold",
        "chart_keep",
    ),
    (
        "Rumoca.DifferentialEquations.Projection.assessChart",
        "chart_assess",
    ),
    (
        "Rumoca.DifferentialEquations.Projection.preferChart",
        "chart_prefer",
    ),
];

const NEWTON_SCALING: &[(&str, &str)] = &[
    (
        "Rumoca.LinearAlgebra.NewtonScaling.infinityNorm",
        "infinity_norm",
    ),
    (
        "Rumoca.LinearAlgebra.NewtonScaling.classifyEntry",
        "classify_entry",
    ),
    (
        "Rumoca.LinearAlgebra.NewtonScaling.diagnosticRank",
        "diagnostic_rank",
    ),
    (
        "Rumoca.LinearAlgebra.NewtonScaling.probePoint",
        "probe_point",
    ),
    (
        "Rumoca.LinearAlgebra.NewtonScaling.solveProbedRow",
        "solve_probed_row",
    ),
    (
        "Rumoca.LinearAlgebra.NewtonScaling.assignmentLimits",
        "assignment_limits",
    ),
    (
        "Rumoca.LinearAlgebra.NewtonScaling.assignment",
        "assignment",
    ),
    ("Rumoca.LinearAlgebra.NewtonScaling.decreases", "decreases"),
    (
        "Rumoca.LinearAlgebra.NewtonScaling.targetCorrection",
        "target_correction",
    ),
    (
        "Rumoca.LinearAlgebra.NewtonScaling.withinLimit",
        "within_limit",
    ),
    ("Rumoca.LinearAlgebra.NewtonScaling.progress", "progress"),
    ("Rumoca.LinearAlgebra.NewtonScaling.effective", "effective"),
    (
        "Rumoca.LinearAlgebra.NewtonScaling.coordinate",
        "coordinate",
    ),
    ("Rumoca.LinearAlgebra.NewtonScaling.tolerance", "tolerance"),
    ("Rumoca.LinearAlgebra.NewtonScaling.accepts", "accepts"),
    ("Rumoca.LinearAlgebra.NewtonScaling.assess", "assess"),
    (
        "Rumoca.LinearAlgebra.NewtonScaling.residualNorm",
        "residual_norm",
    ),
    ("Rumoca.LinearAlgebra.NewtonScaling.condition", "condition"),
    (
        "Rumoca.LinearAlgebra.NewtonScaling.scaleResidual",
        "scale_residual",
    ),
    ("Rumoca.LinearAlgebra.NewtonScaling.unscale", "unscale"),
    ("Rumoca.LinearAlgebra.NewtonScaling.measure", "measure"),
    (
        "Rumoca.LinearAlgebra.NewtonScaling.roundingError",
        "rounding_error",
    ),
    (
        "Rumoca.LinearAlgebra.NewtonScaling.certificationCap",
        "certification_cap",
    ),
    (
        "Rumoca.LinearAlgebra.NewtonScaling.originAccepted",
        "origin_accepted",
    ),
    (
        "Rumoca.LinearAlgebra.NewtonScaling.initialFraction",
        "initial_fraction",
    ),
    ("Rumoca.LinearAlgebra.NewtonScaling.trial", "trial"),
    ("Rumoca.LinearAlgebra.NewtonScaling.halve", "halve"),
    ("Rumoca.LinearAlgebra.NewtonScaling.backtrack", "backtrack"),
    (
        "Rumoca.LinearAlgebra.NewtonScaling.sufficientDecrease",
        "sufficient_decrease",
    ),
    (
        "Rumoca.LinearAlgebra.NewtonScaling.acceptsCorrection",
        "accepts_correction",
    ),
    (
        "Rumoca.LinearAlgebra.NewtonScaling.agreesWithOrigin",
        "agrees_with_origin",
    ),
];

const BDF: &[(&str, &str)] = &[
    ("Rumoca.DifferentialEquations.BDF.update", "update"),
    (
        "Rumoca.DifferentialEquations.BDF.shiftedSystem",
        "shifted_system",
    ),
    ("Rumoca.DifferentialEquations.BDF.limits", "limits"),
    ("Rumoca.DifferentialEquations.BDF.chord", "chord"),
    (
        "Rumoca.DifferentialEquations.BDF.convergence",
        "convergence",
    ),
    (
        "Rumoca.DifferentialEquations.BDF.rejectedGrid",
        "rejected_grid",
    ),
    (
        "Rumoca.DifferentialEquations.BDF.checkGrowth",
        "check_growth",
    ),
    (
        "Rumoca.DifferentialEquations.BDF.acceptedGrid",
        "accepted_grid",
    ),
    (
        "Rumoca.DifferentialEquations.BDF.correctionNorm",
        "correction_norm",
    ),
    ("Rumoca.DifferentialEquations.BDF.midpoint", "midpoint"),
    (
        "Rumoca.DifferentialEquations.BDF.recordSecant",
        "record_secant",
    ),
    ("Rumoca.DifferentialEquations.BDF.direction", "direction"),
    (
        "Rumoca.DifferentialEquations.BDF.seriesValue",
        "series_value",
    ),
    ("Rumoca.DifferentialEquations.BDF.acceptance", "acceptance"),
    (
        "Rumoca.DifferentialEquations.BDF.coupledError",
        "coupled_error",
    ),
    ("Rumoca.DifferentialEquations.BDF.series", "series"),
    (
        "Rumoca.DifferentialEquations.BDF.tailResolved",
        "tail_resolved",
    ),
    ("Rumoca.DifferentialEquations.BDF.handoff", "handoff"),
];

const BDF_STARTUP: &[(&str, &str)] = &[
    (
        "Rumoca.DifferentialEquations.BDFStartup.firstGrid",
        "first_grid",
    ),
    (
        "Rumoca.DifferentialEquations.BDFStartup.initialStep",
        "initial_step",
    ),
    ("Rumoca.DifferentialEquations.BDFStartup.probe", "probe"),
    (
        "Rumoca.DifferentialEquations.BDFStartup.jacobianNorm",
        "jacobian_norm",
    ),
    (
        "Rumoca.DifferentialEquations.BDFStartup.decayGrid",
        "decay_grid",
    ),
    (
        "Rumoca.DifferentialEquations.BDFStartup.quadraticGrid",
        "quadratic_grid",
    ),
    (
        "Rumoca.DifferentialEquations.BDFStartup.expansion",
        "expansion",
    ),
];

const DIFFERENCE_GRID: &[(&str, &str)] = &[
    (
        "Rumoca.DifferentialEquations.DifferenceGrid.weights",
        "weights",
    ),
    (
        "Rumoca.DifferentialEquations.DifferenceGrid.regrid",
        "regrid",
    ),
    (
        "Rumoca.DifferentialEquations.DifferenceGrid.transformRow",
        "transform_row",
    ),
    (
        "Rumoca.DifferentialEquations.DifferenceGrid.predict",
        "predict",
    ),
    (
        "Rumoca.DifferentialEquations.DifferenceGrid.interpolate",
        "interpolate",
    ),
    (
        "Rumoca.DifferentialEquations.DifferenceGrid.extend",
        "extend",
    ),
];

/// Resolve each procedure from an executable Modelica test. Check lowering
/// on the test's concrete shapes and export the original formal dimensions.
fn checked_array_root(compiler: &mut Session, model: &str) -> rumoca_compile::compile::FlatModel {
    let compiled = compiler
        .compile_model(model)
        .unwrap_or_else(|err| panic!("{model}: {err}"));
    rumoca_sim::lower_solve_package(&compiled.dae).unwrap_or_else(|err| panic!("{model}: {err}"));
    compiled.flat
}

const ROOT_LOCATION: &[(&str, &str)] = &[
    (
        "Rumoca.DifferentialEquations.FixedStep.intervalRoundoff",
        "roundoff",
    ),
    (
        "Rumoca.DifferentialEquations.RootLocation.resolution",
        "resolution",
    ),
    (
        "Rumoca.DifferentialEquations.RootLocation.tolerance",
        "tolerance",
    ),
    (
        "Rumoca.DifferentialEquations.RootLocation.coincides",
        "coincides",
    ),
    (
        "Rumoca.DifferentialEquations.RootLocation.slidingGap",
        "sliding_gap",
    ),
    (
        "Rumoca.DifferentialEquations.RootLocation.bracket",
        "bracket",
    ),
    (
        "Rumoca.DifferentialEquations.RootLocation.located",
        "located",
    ),
    (
        "Rumoca.DifferentialEquations.RootLocation.crossing",
        "crossing",
    ),
    (
        "Rumoca.DifferentialEquations.RootLocation.followsChord",
        "follows_chord",
    ),
    (
        "Rumoca.DifferentialEquations.RootLocation.earlier",
        "earlier",
    ),
    (
        "Rumoca.DifferentialEquations.RootLocation.preferred",
        "preferred",
    ),
    ("Rumoca.DifferentialEquations.RootLocation.trial", "trial"),
    ("Rumoca.DifferentialEquations.RootLocation.narrow", "narrow"),
    ("Rumoca.DifferentialEquations.RootLocation.window", "window"),
];

const ROOT_SCAN: &[(&str, &str)] = &[
    (
        "Rumoca.DifferentialEquations.RootLocation.initialTolerance",
        "initial_tolerance",
    ),
    (
        "Rumoca.DifferentialEquations.RootLocation.zeroSide",
        "zero_side",
    ),
    (
        "Rumoca.DifferentialEquations.RootLocation.delayDistance",
        "delay_distance",
    ),
    (
        "Rumoca.DifferentialEquations.RootLocation.eventOrder",
        "event_order",
    ),
    (
        "Rumoca.DifferentialEquations.RootLocation.changed",
        "changed",
    ),
    (
        "Rumoca.DifferentialEquations.RootLocation.transition",
        "transition",
    ),
    (
        "Rumoca.DifferentialEquations.RootLocation.coincides",
        "coincides",
    ),
    ("Rumoca.DifferentialEquations.RootLocation.grid", "grid"),
    (
        "Rumoca.DifferentialEquations.RootLocation.samplePoint",
        "sample_point",
    ),
    (
        "Rumoca.DifferentialEquations.RootLocation.agreement",
        "agreement",
    ),
];

fn update_location(root: &Path, model: &rumoca_compile::compile::FlatModel, write: bool) {
    let module = "crates/rumoca-ir-solve/src/fmi/root_location";
    let linked = root.join(module);
    let standalone = root.join("crates/rumoca-phase-codegen/src/templates/rust-fixed-ode");
    let kernels = array_module(model, ROOT_LOCATION, &[]);
    update(
        &linked.join("kernels.rs"),
        &with_portable_functions(kernels, module),
        write,
    );
    let template = builtin_template_source("rust-fixed-ode", "model_fixed_ode.rs.jinja").unwrap();
    let partial = array_module_with_template(model, ROOT_LOCATION, &[], template);
    update(
        &standalone.join("location_kernels.rs.jinja"),
        &partial,
        write,
    );
    let source = fs::read_to_string(linked.join("bracket.rs")).unwrap();
    let (items, _) = source.split_once("\n#[cfg(test)]").expect("bracket tests");
    update(&standalone.join("bracket.rs"), items, write);
}

fn update_integration(
    compiler: &mut Session,
    root: &Path,
    write: bool,
    dense: &rumoca_compile::compile::FlatModel,
) {
    let host = checked_array_root(compiler, "Rumoca.Tests.FMI3Tests");
    let model = checked_array_root(compiler, "Rumoca.Tests.RootLocationTests");
    let step = checked_array_root(compiler, "Rumoca.Tests.DormandPrinceTests");
    let clock = checked_array_root(compiler, "Rumoca.Tests.TimeGridTests");
    let projection = checked_array_root(compiler, "Rumoca.Tests.ProjectionTests");
    let scaling = checked_array_root(compiler, "Rumoca.Tests.NewtonScalingTests");
    update_array_module(
        root,
        "crates/rumoca-solver/src/fmi_me/protocol.rs",
        &host,
        fmi::MODEL_EXCHANGE,
        &[],
        write,
    );
    update_array_module(
        root,
        "crates/rumoca-solver/src/fmi_me/integrator/conformance/kernels.rs",
        &host,
        fmi::CONFORMANCE,
        &[],
        write,
    );
    update_array_module(
        root,
        "crates/rumoca-solver/src/numerics/projection.rs",
        &projection,
        CHARTS,
        &[],
        write,
    );
    update_array_module(
        root,
        "crates/rumoca-solver/src/numerics/scaling.rs",
        &scaling,
        NEWTON_SCALING,
        &[],
        write,
    );
    update_array_module(
        root,
        "crates/rumoca-solver/src/numerics/time_grid.rs",
        &clock,
        TIME_GRID,
        &[],
        write,
    );
    update_array_module(
        root,
        "crates/rumoca-solver/src/fmi_me/embedded/control.rs",
        &step,
        RK45,
        &[],
        write,
    );
    update(
        &root.join("crates/rumoca-phase-codegen/src/templates/fmi3/step_math.jinja"),
        &fmi::generate(&step, &model, &clock, &projection, &scaling, &host, dense),
        write,
    );
    update_location(root, &model, write);
    update_array_module(
        root,
        "crates/rumoca-solver/src/numerics/root_scan.rs",
        &model,
        ROOT_SCAN,
        &[],
        write,
    );
}

fn update_trajectory(compiler: &mut Session, root: &Path, write: bool) {
    let model = checked_array_root(compiler, "Rumoca.Tests.TrajectoryTests");
    for (path, entries) in [
        (
            "crates/rumoca-ir-solve/src/sensitivity/nodes.rs",
            &[(
                "Rumoca.DifferentialEquations.Trajectory.nodeFraction",
                "node_fraction",
            )][..],
        ),
        (
            "crates/rumoca-solver/src/numerics/trajectory.rs",
            &[
                ("Rumoca.DifferentialEquations.Trajectory.history", "history"),
                (
                    "Rumoca.DifferentialEquations.Trajectory.checkpointWeight",
                    "checkpoint_weight",
                ),
                ("Rumoca.DifferentialEquations.Trajectory.linear", "linear"),
                ("Rumoca.DifferentialEquations.Trajectory.term", "term"),
                (
                    "Rumoca.DifferentialEquations.Trajectory.reverseTime",
                    "reverse_time",
                ),
            ][..],
        ),
    ] {
        update_array_module(root, path, &model, entries, &[], write);
    }
}

fn update_array_modules(compiler: &mut Session, root: &Path, write: bool) {
    let dense = checked_array_root(compiler, "Rumoca.Tests.ArrayKernelTests");
    update_integration(compiler, root, write, &dense);
    update_trajectory(compiler, root, write);
    for (path, entries) in [
        (
            "crates/rumoca-eval-solve/src/linalg/arrays.rs",
            LINEAR_ALGEBRA,
        ),
        (
            "crates/rumoca-eval-solve/src/linalg/lu/kernels.rs",
            COLUMN_LU,
        ),
        ("crates/rumoca-eval-solve/src/linalg/products.rs", PRODUCTS),
        (
            "crates/rumoca-core/src/linear_solve/augmented.rs",
            &[("Rumoca.LinearAlgebra.reduceAugmented", "reduce_augmented")],
        ),
        (
            "crates/rumoca-solver/src/runtime/projection/seed_linearization/kernel/pivots.rs",
            &[(
                "Rumoca.LinearAlgebra.StructuralRank.singletonPivots",
                "singleton_pivots",
            )],
        ),
    ] {
        update_array_module(root, path, &dense, entries, &[], write);
    }
    for (model, path, entries, workspaces) in [
        (
            "Rumoca.Tests.ContinuationTests",
            "crates/rumoca-solver/src/numerics/continuation.rs",
            &[
                ("Rumoca.DifferentialEquations.Continuation.limits", "limits"),
                (
                    "Rumoca.DifferentialEquations.Continuation.propose",
                    "propose",
                ),
                (
                    "Rumoca.DifferentialEquations.Continuation.advance",
                    "advance",
                ),
                ("Rumoca.DifferentialEquations.Continuation.retry", "retry"),
                (
                    "Rumoca.DifferentialEquations.Continuation.interiorStart",
                    "interior_start",
                ),
            ][..],
            &[][..],
        ),
        (
            "Rumoca.Tests.GMRESTests",
            "crates/rumoca-solver/src/numerics/gmres.rs",
            &[
                ("Rumoca.LinearAlgebra.GMRES.defaults", "defaults"),
                ("Rumoca.LinearAlgebra.GMRES.length", "length"),
                ("Rumoca.LinearAlgebra.GMRES.residual", "residual"),
                ("Rumoca.LinearAlgebra.GMRES.arnoldi", "arnoldi"),
                ("Rumoca.LinearAlgebra.GMRES.correct", "correct"),
            ][..],
            &[][..],
        ),
        (
            "Rumoca.Tests.BDFTests",
            "crates/rumoca-solver/src/numerics/bdf.rs",
            BDF,
            &[("coupled_error", "CouplingWorkspace")][..],
        ),
        (
            "Rumoca.Tests.BDFStartupTests",
            "crates/rumoca-solver/src/numerics/bdf_startup.rs",
            BDF_STARTUP,
            &[][..],
        ),
        (
            "Rumoca.Tests.DifferenceGridTests",
            "crates/rumoca-solver/src/numerics/difference_grid.rs",
            DIFFERENCE_GRID,
            &[][..],
        ),
        (
            "Rumoca.Tests.SparseKernelTests",
            "crates/rumoca-solver/src/sparse_lu/panels.rs",
            SPARSE_LU,
            &[("advance", "FactorWorkspace")][..],
        ),
        (
            "Rumoca.Tests.AffineEliminationTests",
            "crates/rumoca-solver/src/runtime/projection/sparse_newton/torn/affine.rs",
            AFFINE,
            &[],
        ),
    ] {
        let checked = checked_array_root(compiler, model);
        update_array_module(root, path, &checked, entries, workspaces, write);
    }
}

fn update_array_module(
    root: &Path,
    path: &str,
    model: &rumoca_compile::compile::FlatModel,
    entries: &[(&str, &str)],
    workspaces: &[(&str, &str)],
    write: bool,
) {
    let source = with_portable_functions(array_module(model, entries, workspaces), path);
    update(&root.join(path), &source, write);
}

fn array_module(
    model: &rumoca_compile::compile::FlatModel,
    entries: &[(&str, &str)],
    workspaces: &[(&str, &str)],
) -> String {
    let template = builtin_template_source("rust-ode", "model_ode.rs.jinja").unwrap();
    array_module_with_template(model, entries, workspaces, template)
}

fn array_module_with_template(
    model: &rumoca_compile::compile::FlatModel,
    entries: &[(&str, &str)],
    workspaces: &[(&str, &str)],
    template: &str,
) -> String {
    let printed = render_library_functions(model, entries, workspaces, template)
        .expect("export library functions");
    let library = ComponentPath::from_flat_path(entries[0].0)
        .prefix(2)
        .expect("a library function has a package");
    let mut output = format!("// Generated from {library} by numerics_codegen.\n\n");
    for line in printed.trim().lines() {
        if !line.trim().is_empty() || !output.ends_with("\n\n") {
            writeln!(output, "{}", line.trim_end()).unwrap();
        }
    }
    output
}

fn update_elementary(compiler: &mut Session, root: &Path, write: bool) {
    let elementary = checked_array_root(compiler, "ElementaryBench.Probe");
    update_array_module(
        root,
        "examples/benchmarks/solvers/elementary/kernels.rs",
        &elementary,
        &[
            ("ElementaryBench.exponential", "exponential"),
            ("ElementaryBench.hypotenuse", "hypotenuse"),
        ],
        &[],
        write,
    );
}

fn update_text_tokens(compiler: &mut Session, root: &Path, write: bool) {
    update_array_module(
        root,
        "crates/rumoca-eval-flat/src/translation_reads/tokens.rs",
        &checked_array_root(compiler, "Rumoca.Tests.TextTokenTests"),
        &[
            ("Rumoca.IO.TextTokens.skipWhiteSpace", "skip_white_space"),
            ("Rumoca.IO.TextTokens.scanInteger", "scan_integer"),
            ("Rumoca.IO.TextTokens.scanIdentifier", "scan_identifier"),
            ("Rumoca.IO.TextTokens.scanString", "scan_string"),
            ("Rumoca.IO.TextTokens.scanReal", "scan_real"),
        ],
        &[],
        write,
    );
}

fn regenerate(write: bool) {
    let root = Path::new(env!("CARGO_MANIFEST_DIR")).join("../..");
    let mut compiler = session(&root);
    update_text_tokens(&mut compiler, &root, write);
    update_elementary(&mut compiler, &root, write);
    update(
        &root.join("crates/rumoca-ir-solve/src/fmi/fixed_step_tableau/methods.rs"),
        &tableaus::generate(&mut compiler),
        write,
    );
    update(
        &root.join("crates/rumoca-ir-solve/src/fmi/co_simulation/methods.rs"),
        &tableaus::generate_embedded(&mut compiler),
        write,
    );
    update(
        &root.join("crates/rumoca-eval-solve/src/projection_policy/defaults.rs"),
        &parameters::projection(&mut compiler),
        write,
    );
    update_array_module(
        &root,
        "crates/rumoca-mat/src/frames.rs",
        &checked_array_root(&mut compiler, "Rumoca.Tests.MATFrameTests"),
        &[
            ("Rumoca.IO.BinaryFrames.level4Prefix", "level4_prefix"),
            ("Rumoca.IO.BinaryFrames.level5Prefix", "level5_prefix"),
            ("Rumoca.IO.BinaryFrames.level5Header", "level5_header"),
            ("Rumoca.IO.BinaryFrames.compressedTag", "compressed_tag"),
            ("Rumoca.IO.BinaryFrames.storedBlock", "stored_block"),
            ("Rumoca.IO.BinaryFrames.adler32", "adler32"),
            ("Rumoca.IO.BinaryFrames.checksum", "checksum"),
            ("Rumoca.IO.BinaryFrames.zlibHeader", "zlib_header"),
        ],
        &[],
        write,
    );
    update_array_modules(&mut compiler, &root, write);
    update_kernel_modules(&mut compiler, &root, write);
}

/// Regenerates the generated kernel modules, each from its Modelica package.
fn update_kernel_modules(compiler: &mut Session, root: &Path, write: bool) {
    for (path, package, entries) in [
        (
            "crates/rumoca-ir-solve/src/fmi/fixed_step_tableau/kernels.rs",
            "Rumoca.DifferentialEquations.FixedStep",
            &[
                ("stage_time", 4, 1, "{F.stageTime(x[1],x[2],x[3],x[4])}"),
                ("accumulate", 3, 1, "{D.endpoint(x[1],x[2],x[3])}"),
            ][..],
        ),
        (
            "crates/rumoca-solver/src/fixed_step/kernels.rs",
            "Rumoca.DifferentialEquations.FixedStep",
            FIXED_STEP,
        ),
        (
            "crates/rumoca-solver/src/numerics/backward_differences.rs",
            "Rumoca.DifferentialEquations.BackwardDifferences",
            BACKWARD_DIFFERENCES,
        ),
        (
            "crates/rumoca-solver/src/fmi_me/embedded/dense_output/kernels.rs",
            "Rumoca.DifferentialEquations.DenseOutput",
            DENSE_OUTPUT,
        ),
        (
            "crates/rumoca-solver/src/fmi_me/embedded/switching.rs",
            "Rumoca.DifferentialEquations.MethodSelection",
            &[
                ("initial_margin", 2, 1, "{MS.initialMargin(x[1],x[2])}"),
                ("restart_step", 3, 1, "{MS.restartStep(x[1],x[2],x[3])}"),
            ],
        ),
        (
            "crates/rumoca-solver/src/runtime/projection/steady_state/kernels.rs",
            "Rumoca.DifferentialEquations.PseudoTransient",
            &[
                ("rates", 3, 2, "PT.rates({x[1],x[2]},x[3])"),
                (
                    "inverse_step",
                    4,
                    1,
                    "{PT.inverseStep({x[1],x[2]},x[3],x[4])}",
                ),
                ("shifted_diagonal", 2, 1, "{PT.shiftedDiagonal(x[1],x[2])}"),
            ],
        ),
        (
            "crates/rumoca-solver/src/sparse_lu/lu2.rs",
            "Rumoca.LinearAlgebra.LU2",
            LU2,
        ),
        (
            "examples/benchmarks/solvers/workload/heat.rs",
            "HeatBench",
            &[
                ("row", 4, 1, "{HeatBench.row(x[1], x[2], x[3], x[4])}"),
                ("solution", 3, 1, "{HeatBench.solution(x[1], x[2], x[3])}"),
            ],
        ),
    ] {
        let mut expected = generate(
            compiler,
            package,
            entries,
            path.starts_with("crates/rumoca-solver/src/numerics/"),
        );
        if path.starts_with("crates/") {
            expected = with_portable_functions(expected, path);
        }
        update(&root.join(path), &expected, write);
    }
}

fn update(file: &Path, expected: &str, write: bool) {
    if write {
        if fs::read_to_string(file).is_ok_and(|current| current == expected) {
            return;
        }
        fs::create_dir_all(file.parent().expect("generated file has a parent")).unwrap();
        fs::write(file, expected).unwrap();
    } else {
        assert_eq!(
            fs::read_to_string(file).unwrap(),
            expected,
            "stale kernels in {}. Regenerate with cargo run -p rumoca-sim --example numerics_codegen -- --write",
            file.display()
        );
    }
}

fn main() {
    let args = std::env::args().skip(1).collect::<Vec<_>>();
    match args.as_slice() {
        [] => regenerate(false),
        [flag] if flag == "--check" => regenerate(false),
        [flag] if flag == "--write" => regenerate(true),
        [mode, scope]
            if matches!(mode.as_str(), "--write" | "--check") && scope == "--elementary" =>
        {
            let root = Path::new(env!("CARGO_MANIFEST_DIR")).join("../..");
            update_elementary(&mut session(&root), &root, mode == "--write");
        }
        [flag] if flag == "--help" || flag == "-h" => {
            println!("numerics_codegen [--check | --write] [--elementary]");
        }
        _ => {
            eprintln!("Usage: numerics_codegen [--check | --write] [--elementary]");
            std::process::exit(2);
        }
    }
}

#[test]
fn numerical_kernels_match_modelica() {
    regenerate(false);
}
