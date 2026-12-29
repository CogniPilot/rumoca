//! Source partials for the numerical operations used by packaged FMUs.

use std::fmt::Write;

use rumoca_compile::{
    codegen::{render_library_functions, templates::builtin_template_source},
    compile::FlatModel,
};

use super::ROOT_LOCATION;

fn group(out: &mut String, name: &str, model: &FlatModel, entries: &[(&str, &str)]) {
    let template = builtin_template_source("c-ode", "model_ode.c.jinja").unwrap();
    let names: Vec<_> = entries
        .iter()
        .map(|(_, symbol)| format!("rmc_cs_{symbol}"))
        .collect();
    let exports: Vec<_> = entries
        .iter()
        .zip(&names)
        .map(|(&(path, _), symbol)| (path, symbol.as_str()))
        .collect();
    let printed = render_library_functions(model, &exports, &[], template)
        .unwrap_or_else(|err| panic!("export {name}: {err}"));
    writeln!(out, "{{% macro {name}() %}}").unwrap();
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
            (
                "Rumoca.DifferentialEquations.EmbeddedMethods.stepFactor",
                "factor",
            ),
            ("Rumoca.LinearAlgebra.Transformations.scaleEntry", "scale"),
            (
                "Rumoca.DifferentialEquations.EmbeddedMethods.accepted",
                "accepted",
            ),
        ],
    );
}

fn location(out: &mut String, events: &FlatModel) {
    let (sliding, mut roots): (Vec<_>, Vec<_>) = ROOT_LOCATION
        .iter()
        .copied()
        .partition(|&(_, symbol)| symbol == "sliding_gap");
    roots.extend([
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

pub(super) fn generate(step: &FlatModel, events: &FlatModel, clock: &FlatModel) -> String {
    let mut out =
        String::from("{# Generated from Rumoca Modelica functions by numerics_codegen. #}\n");
    steps(&mut out, step);
    location(&mut out, events);
    timing(&mut out, clock);
    out
}
