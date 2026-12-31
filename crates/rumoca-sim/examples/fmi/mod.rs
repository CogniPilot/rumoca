//! Source partials for the numerical operations used by packaged FMUs.

use std::fmt::Write;

use rumoca_compile::{
    codegen::{render_library_functions, templates::builtin_template_source},
    compile::FlatModel,
};

use super::{CHARTS, ROOT_LOCATION};

fn group(out: &mut String, name: &str, model: &FlatModel, entries: &[(&str, &str)]) {
    partial(out, name, "rmc_cs_", model, entries);
}

fn partial(
    out: &mut String,
    name: &str,
    prefix: &str,
    model: &FlatModel,
    entries: &[(&str, &str)],
) {
    let template = builtin_template_source("c-ode", "model_ode.c.jinja").unwrap();
    let names: Vec<_> = entries
        .iter()
        .map(|(_, symbol)| format!("{prefix}{symbol}"))
        .collect();
    let exports: Vec<_> = entries
        .iter()
        .zip(&names)
        .map(|(&(path, _), symbol)| (path, symbol.as_str()))
        .collect();
    let printed = render_library_functions(model, &exports, &[], template)
        .unwrap_or_else(|err| panic!("export {name}: {err}"));
    writeln!(out, "{{% macro {name}(qualifier=\"static\") %}}").unwrap();
    for line in printed.lines().filter(|line| !line.trim().is_empty()) {
        writeln!(out, "{}", line.trim_end()).unwrap();
    }
    writeln!(out, "{{% endmacro %}}").unwrap();
}

fn steps(out: &mut String, step: &FlatModel) {
    group(
        out,
        "add",
        step,
        &[("Rumoca.LinearAlgebra.Transformations.addEntry", "add")],
    );
    group(
        out,
        "duration",
        step,
        &[(
            "Rumoca.DifferentialEquations.FixedStep.duration",
            "duration",
        )],
    );
    group(
        out,
        "heun",
        step,
        &[
            (
                "Rumoca.DifferentialEquations.FixedStep.heunPredictor",
                "predict",
            ),
            (
                "Rumoca.DifferentialEquations.FixedStep.heunCorrector",
                "correct",
            ),
        ],
    );
    group(
        out,
        "adaptive",
        step,
        &[
            (
                "Rumoca.DifferentialEquations.EmbeddedMethods.firstStep",
                "first",
            ),
            (
                "Rumoca.LinearAlgebra.Transformations.accumulate",
                "accumulate",
            ),
            (
                "Rumoca.DifferentialEquations.DenseOutput.endpoint",
                "endpoint",
            ),
            (
                "Rumoca.DifferentialEquations.EmbeddedMethods.updateError",
                "error_norm",
            ),
        ],
    );
}

fn location(out: &mut String, events: &FlatModel) {
    let (sliding, location): (Vec<_>, Vec<_>) = ROOT_LOCATION
        .iter()
        .copied()
        .partition(|&(_, symbol)| symbol == "sliding_gap");
    let (mut scan, roots): (Vec<_>, Vec<_>) = location.into_iter().partition(|&(_, symbol)| {
        matches!(
            symbol,
            "roundoff" | "resolution" | "tolerance" | "coincides"
        )
    });
    scan.extend([
        (
            "Rumoca.DifferentialEquations.RootLocation.refinementTolerance",
            "refinement_tolerance",
        ),
        (
            "Rumoca.DifferentialEquations.RootLocation.scanDuration",
            "scan_duration",
        ),
        (
            "Rumoca.DifferentialEquations.RootLocation.untilEvent",
            "until_event",
        ),
        (
            "Rumoca.DifferentialEquations.RootLocation.advancedTime",
            "advanced_time",
        ),
    ]);
    group(out, "sliding", events, &sliding);
    group(out, "roots", events, &roots);
    group(out, "root_scan", events, &scan);
    group(
        out,
        "relations",
        events,
        &[
            (
                "Rumoca.DifferentialEquations.RootLocation.zeroSide",
                "zero_side",
            ),
            (
                "Rumoca.DifferentialEquations.RootLocation.changed",
                "changed",
            ),
        ],
    );
}

fn timing(out: &mut String, clock: &FlatModel) {
    group(
        out,
        "clock",
        clock,
        &[
            (
                "Rumoca.DifferentialEquations.TimeGrid.sampleTolerance",
                "sample_tolerance",
            ),
            ("Rumoca.DifferentialEquations.TimeGrid.matches", "matches"),
            (
                "Rumoca.DifferentialEquations.TimeGrid.tickTime",
                "tick_time",
            ),
            (
                "Rumoca.DifferentialEquations.TimeGrid.uncommittedTick",
                "uncommitted_tick",
            ),
            (
                "Rumoca.DifferentialEquations.TimeGrid.nextTick",
                "next_tick",
            ),
        ],
    );
    group(
        out,
        "nearest",
        clock,
        &[(
            "Rumoca.DifferentialEquations.TimeGrid.nearestTick",
            "nearest_tick",
        )],
    );
}

const SCALING: &[(&str, &str)] = &[
    (
        "Rumoca.LinearAlgebra.NewtonScaling.effective",
        "valid_scale",
    ),
    (
        "Rumoca.LinearAlgebra.NewtonScaling.tolerance",
        "scaled_tolerance",
    ),
    ("Rumoca.LinearAlgebra.NewtonScaling.accepts", "accepts"),
    (
        "Rumoca.LinearAlgebra.NewtonScaling.scaledMagnitude",
        "scaled_magnitude",
    ),
    (
        "Rumoca.LinearAlgebra.NewtonScaling.condition",
        "condition_entry",
    ),
    (
        "Rumoca.LinearAlgebra.NewtonScaling.residualEntry",
        "residual_entry",
    ),
    (
        "Rumoca.LinearAlgebra.NewtonScaling.correctionEntry",
        "correction_entry",
    ),
    ("Rumoca.LinearAlgebra.NewtonScaling.halve", "halve"),
];

const NEWTON_STEPS: &[(&str, &str)] = &[
    (
        "Rumoca.LinearAlgebra.NewtonScaling.aboveFloor",
        "above_floor",
    ),
    ("Rumoca.LinearAlgebra.NewtonScaling.trial", "newton_trial"),
    (
        "Rumoca.LinearAlgebra.NewtonScaling.progress",
        "newton_progress",
    ),
];

const BLOCK_SEARCH: &[(&str, &str)] = &[
    (
        "Rumoca.LinearAlgebra.NewtonScaling.boundFraction",
        "bound_fraction",
    ),
    (
        "Rumoca.LinearAlgebra.NewtonScaling.checkedFraction",
        "checked_fraction",
    ),
    (
        "Rumoca.LinearAlgebra.NewtonScaling.sufficientDecrease",
        "sufficient_decrease",
    ),
];

pub(super) const MODEL_EXCHANGE: &[(&str, &str)] = &[
    (
        "Rumoca.Simulation.FMI3.ModelExchange.iterationLimit",
        "iteration_limit",
    ),
    (
        "Rumoca.Simulation.FMI3.ModelExchange.eventIteration",
        "event_iteration",
    ),
    ("Rumoca.Simulation.FMI3.ModelExchange.nextStop", "next_stop"),
    (
        "Rumoca.Simulation.FMI3.ModelExchange.reachableBound",
        "reachable_bound",
    ),
    (
        "Rumoca.Simulation.FMI3.ModelExchange.bindingCoordinate",
        "binding_coordinate",
    ),
    (
        "Rumoca.Simulation.FMI3.ModelExchange.liveBound",
        "live_bound",
    ),
    (
        "Rumoca.Simulation.FMI3.ModelExchange.holdsYield",
        "holds_yield",
    ),
    (
        "Rumoca.Simulation.FMI3.ModelExchange.rootAtYield",
        "root_at_yield",
    ),
    (
        "Rumoca.Simulation.FMI3.ModelExchange.traceIntervals",
        "trace_intervals",
    ),
    (
        "Rumoca.Simulation.FMI3.ModelExchange.priorNonpositive",
        "prior_nonpositive",
    ),
    (
        "Rumoca.Simulation.FMI3.ModelExchange.mergedEventTime",
        "merged_event_time",
    ),
    (
        "Rumoca.Simulation.FMI3.ModelExchange.eventHorizon",
        "event_horizon",
    ),
    (
        "Rumoca.Simulation.FMI3.ModelExchange.farFromFold",
        "far_from_fold",
    ),
    (
        "Rumoca.Simulation.FMI3.ModelExchange.stepEventPossible",
        "step_event_possible",
    ),
];

pub(super) const CONFORMANCE: &[(&str, &str)] = &[
    ("Rumoca.Tests.FMI3Tests.rk4Interval", "rk4_interval"),
    ("Rumoca.Tests.FMI3Tests.rk4Endpoint", "rk4_endpoint"),
    ("Rumoca.Tests.FMI3Tests.samplePosition", "sample_position"),
    ("Rumoca.Tests.FMI3Tests.sampleHermite", "sample_hermite"),
];

fn protocol(out: &mut String, host: &FlatModel) {
    group(
        out,
        "communication",
        host,
        &[
            (
                "Rumoca.Simulation.FMI3.CoSimulation.communicationPoint",
                "communication_point",
            ),
            ("Rumoca.Simulation.FMI3.CoSimulation.canRetry", "can_retry"),
        ],
    );
    group(
        out,
        "substep",
        host,
        &[("Rumoca.Simulation.FMI3.CoSimulation.substep", "substep")],
    );
    group(
        out,
        "decision",
        host,
        &[
            (
                "Rumoca.Simulation.FMI3.CoSimulation.stageTime",
                "stage_time",
            ),
            (
                "Rumoca.Simulation.FMI3.CoSimulation.finishTrial",
                "finish_trial",
            ),
        ],
    );
}

fn factorizations(out: &mut String, dense: &FlatModel) {
    partial(
        out,
        "lu",
        "rmc_column_",
        dense,
        &[
            ("Rumoca.LinearAlgebra.ColumnLU.factor", "factor"),
            ("Rumoca.LinearAlgebra.ColumnLU.solve", "solve"),
        ],
    );
    partial(
        out,
        "lu_lists",
        "rmc_column_",
        dense,
        &[
            ("Rumoca.LinearAlgebra.ColumnLU.pattern", "pattern"),
            ("Rumoca.LinearAlgebra.ColumnLU.solveListed", "solve_listed"),
        ],
    );
    partial(
        out,
        "qr",
        "rmc_column_",
        dense,
        &[
            ("Rumoca.LinearAlgebra.ColumnQR.pivots", "pivots"),
            (
                "Rumoca.LinearAlgebra.ColumnScaling.conditioning",
                "conditioning",
            ),
        ],
    );
    partial(
        out,
        "svd",
        "rmc_thin_",
        dense,
        &[
            ("Rumoca.LinearAlgebra.ThinSVD.factorTall", "factor"),
            ("Rumoca.LinearAlgebra.ThinSVD.solve", "solve"),
        ],
    );
}

pub(super) fn generate(
    step: &FlatModel,
    events: &FlatModel,
    clock: &FlatModel,
    projection: &FlatModel,
    scaling: &FlatModel,
    host: &FlatModel,
    dense: &FlatModel,
) -> String {
    let mut out =
        String::from("{# Generated from Rumoca Modelica functions by numerics_codegen. #}\n");
    steps(&mut out, step);
    protocol(&mut out, host);
    location(&mut out, events);
    timing(&mut out, clock);
    partial(&mut out, "charts", "rmc_", projection, CHARTS);
    partial(&mut out, "scaling", "rmc_", scaling, SCALING);
    partial(&mut out, "newton_steps", "rmc_", scaling, NEWTON_STEPS);
    partial(&mut out, "block_search", "rmc_", scaling, BLOCK_SEARCH);
    factorizations(&mut out, dense);
    out
}
