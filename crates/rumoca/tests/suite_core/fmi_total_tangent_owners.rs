//! Real source-to-component ownership checks for FMI total tangent preparation.
//! These do not substitute for generated-C/API execution or XML availability.

use rumoca::Compiler;
use rumoca_eval_solve::fmi_tangents::{FmiTangentMode, FmiTangentPlan, FmiTangentPlanError};
use rumoca_ir_solve::fmi::{FmiCCodegenView, FmiStorageColumn};

const INITIAL: &str = include_str!("../fixtures/fmi-partial-derivatives/InitialP.mo");
const POST: &str = "model PostP\nparameter Real gain=2;\nparameter Real k=3*gain;\ninput Real u=0;\nReal x(start=gain,fixed=true);\noutput Real y;\nequation\nder(x)=-k*x+u;\ny=k*x+u;\nend PostP;";
const TIME: &str = include_str!("../fixtures/fmi-partial-derivatives/TimeP.mo");
const OBSERVED: &str = "model ObservedInitial\nReal x(start=1,fixed=true);\nBoolean b;\nequation\nder(x)=-x;\nb=noEvent(x>0.5);\nend ObservedInitial;";

fn lower_component(name: &str, source: &str) -> rumoca_ir_solve::fmi::FmiCodegenView {
    let compiled = Compiler::new()
        .model(name)
        .compile_str(source, &format!("{name}.mo"))
        .expect("compile the exact source fixture");
    let lowered = rumoca_phase_solve::lower_solve_model_for_profile(
        &compiled.dae,
        &std::collections::HashMap::new(),
        rumoca_ir_dae::InputInitializationPolicy::FmiExportDefaults,
        rumoca_ir_solve::RefreshProfile::Scalar,
        |_| {},
    )
    .expect("lower the actual scalar FMI export component");
    rumoca_phase_solve::fmi::finish_fmi_component(lowered)
        .expect("retain the correlated source and executable owners")
        .into_codegen_view()
}

fn c_component(name: &str, source: &str) -> FmiCCodegenView {
    lower_component(name, source)
        .try_c()
        .expect("admit the actual C profile, without swallowing a refusal")
}

fn scalar_slot(component: &FmiCCodegenView, name: &str) -> usize {
    let variable = component
        .variables()
        .iter()
        .find(|variable| variable.name() == name)
        .expect("the fixture declaration survives in the checked inventory");
    assert_eq!(variable.scalar_count(), 1);
    let storage = variable
        .storage()
        .expect("the fixture has source-owned numeric storage");
    storage.base()
        + match storage.column() {
            FmiStorageColumn::Y => 0,
            FmiStorageColumn::P => component.problem().layout.y_scalars(),
        }
}

fn evaluate(
    program: &rumoca_ir_solve::ScalarProgramBlock,
    y: &[f64],
    p: &[f64],
    seed: &[f64],
) -> Vec<f64> {
    let mut result = vec![1234567.0; program.output_count()];
    rumoca_eval_solve::eval_scalar_program_block(program, y, p, 0.0, Some(seed), &mut result)
        .expect("execute the actual issued tangent program");
    result
}

#[test]
fn initial_calculated_parameter_keeps_its_solve_and_given_state_ownership() {
    let component = c_component("InitialP", INITIAL);
    let plan = FmiTangentPlan::derive_initialization(&component)
        .expect("derive the complete source-owned initialization tangent relation");
    assert!(std::ptr::eq(plan.component(), &component));
    assert_eq!(plan.mode(), FmiTangentMode::Initialization);
    let x = scalar_slot(&component, "x");
    let offset = scalar_slot(&component, "offset");
    let system = plan
        .implicit()
        .expect("the initial equation has a solved parameter");
    assert!(
        !system.targets().contains(&x),
        "the exact given state stays independent"
    );
    assert!(
        system.targets().contains(&offset),
        "calculated offset cannot be frozen"
    );
    let y_len = component.problem().layout.y_scalars();
    let (initial_y, initial_p) = component.instantiation_point();
    let (mut y, mut p) = (initial_y.to_vec(), initial_p.to_vec());
    let mut seed = vec![0.0; plan.seed_len()];
    // An analytic primal/tangent point, not an initialization solver or FMU
    // execution substitute: each position is read from the real metadata.
    for (name, value, tangent) in [
        ("gain", 2.0, 5.0),
        ("u", 0.0, 7.0),
        ("x", 1.0, 11.0),
        ("offset", 6.0, 22.0),
        ("y", 6.0, 95.0),
    ] {
        let slot = scalar_slot(&component, name);
        if slot < y_len {
            y[slot] = value;
        } else {
            p[slot - y_len] = value;
        }
        seed[slot] = tangent;
    }
    let residuals = evaluate(system.program(), &y, &p, &seed);
    for (row, &subtract) in system.rows().iter().zip(system.subtract_targets()) {
        let value = residuals[*row]
            - if subtract == 0 {
                0.0
            } else {
                seed[subtract - 1]
            };
        assert!(value.is_finite() && value.abs() < 1e-10);
    }
    if let Some(checks) = plan.consistency() {
        let values = evaluate(checks.program(), &y, &p, &seed);
        for &row in checks.rows() {
            assert!(values[row].is_finite() && values[row].abs() < 1e-10);
        }
    }
    let rhs = evaluate(plan.rhs(), &y, &p, &seed);
    assert_eq!(rhs.len(), 1);
    assert!((rhs[0] - 2.0).abs() < 1e-10);
    seed[offset] += 1.0;
    let wrong = evaluate(system.program(), &y, &p, &seed);
    assert!(
        system
            .rows()
            .iter()
            .zip(system.subtract_targets())
            .any(|(&row, &subtract)| {
                let value = wrong[row]
                    - if subtract == 0 {
                        0.0
                    } else {
                        seed[subtract - 1]
                    };
                value.abs() > 1e-10
            }),
        "a wrong calculated-parameter tangent cannot satisfy the issued relation"
    );
}

#[test]
fn scalar_event_initialization_is_not_relabelled_as_a_complete_initial_relation() {
    let component = c_component("ObservedInitial", OBSERVED);
    assert!(component.requires_event_iteration());
    let error = match FmiTangentPlan::derive_initialization(&component) {
        Ok(_) => panic!("event-initialization ownership must not be fabricated"),
        Err(error) => error,
    };
    assert!(matches!(
        error,
        FmiTangentPlanError::InitializationInventory(_)
    ));
    assert!(
        error
            .to_string()
            .contains("scalar-event initialization transactions")
    );
}

#[test]
fn optional_initialization_tangent_admission_preserves_both_primal_c_exports() {
    for (name, source) in [
        ("InitialP", INITIAL),
        ("ObservedInitial", OBSERVED),
        ("TimeP", TIME),
        ("PostP", POST),
    ] {
        let compiled = Compiler::new()
            .model(name)
            .compile_str(source, &format!("{name}.mo"))
            .expect("compile the actual source fixture");
        for target in ["fmi2", "fmi3"] {
            // Both an admitted initializer and a concrete derivative-owner
            // refusal must leave the actual primal C target renderable.
            let files = rumoca::render_target_files(&compiled, name, target, None)
                .expect("optional derivative preparation must not break primal export");
            let xml = &files
                .iter()
                .find(|file| file.path == "modelDescription.xml")
                .expect("metadata remains present")
                .content;
            for flag in [
                "providesDirectionalDerivative",
                "providesDirectionalDerivatives",
                "providesAdjointDerivatives",
            ] {
                let expected = name != "ObservedInitial"
                    && (target == "fmi3" || flag == "providesDirectionalDerivative")
                    && (target == "fmi2" || flag != "providesDirectionalDerivative");
                assert_eq!(
                    xml.contains(&format!("{flag}=\"true\"")),
                    expected,
                    "capability {flag} must match complete {name}/{target} preparation"
                );
            }
            assert!(files.iter().any(|file| file.path.ends_with("model.c")));
        }
    }
}

/// MLS 3.7 §8.6: with `fixed = false` the initial equation `x = 1` decides
/// `x`, and its `start = 0` is only a guess. The FMI C component initializes
/// `x` from the equation, not from the declaration seed: after
/// initialization `x = 1` and `der(x) = -1`, in Model Exchange and in
/// Co-Simulation, FMI 2 and FMI 3.
#[test]
fn a_declared_state_initializes_from_its_initial_equation_in_the_fmi_c_component() {
    declared_state_initializes_to_one(
        "model DeclaredState\nReal x(start=0,fixed=false);\ninitial equation\nx=1;\nequation\nder(x)=-x;\nend DeclaredState;",
    );
}

/// The same when the initial equation is an array equation, whose residual
/// row is an elementwise map and not a scalar program: it reads the state
/// alone, so the C component admits it (it was refused as a row reading a
/// continuous algebraic).
#[test]
fn a_declared_state_initializes_from_an_array_initial_equation_in_the_fmi_c_component() {
    declared_state_initializes_to_one(
        "model DeclaredState\nReal x(start=0,fixed=false);\ninitial equation\n{x}=fill(1,1);\nequation\nder(x)=-x;\nend DeclaredState;",
    );
}

fn declared_state_initializes_to_one(source: &str) {
    let compiled = Compiler::new()
        .model("DeclaredState")
        .compile_str(source, "DeclaredState.mo")
        .expect("compile the declared state");
    let root = std::path::Path::new(env!("CARGO_MANIFEST_DIR"))
        .parent()
        .and_then(std::path::Path::parent)
        .expect("workspace root");
    for (target, headers, driver) in [
        (
            "fmi2",
            "crates/rumoca/tests/fixtures/fmi2-headers",
            DECLARED_STATE_FMI2,
        ),
        (
            "fmi3",
            "crates/rumoca-phase-codegen/src/templates/fmi-ls-wasm/fmi3-headers",
            DECLARED_STATE_FMI3,
        ),
    ] {
        let files = rumoca::render_target_files(&compiled, "DeclaredState", target, None)
            .unwrap_or_else(|error| panic!("{target}: {error:#}"));
        let work = tempfile::tempdir().expect("declared state work directory");
        let mut units = Vec::new();
        for file in &files {
            let path = work.path().join(&file.path);
            std::fs::create_dir_all(path.parent().expect("rendered file directory")).unwrap();
            std::fs::write(&path, &file.content).unwrap();
            if file.path.ends_with(".c") {
                units.push(path);
            }
        }
        let description = &files
            .iter()
            .find(|file| file.path == "modelDescription.xml")
            .expect("metadata")
            .content;
        let token_key = if target == "fmi2" {
            "guid=\""
        } else {
            "instantiationToken=\""
        };
        let token = description
            .split(token_key)
            .nth(1)
            .and_then(|rest| rest.split('"').next())
            .expect("instantiation token");
        let model_c = units
            .iter()
            .find(|path| path.ends_with("model.c"))
            .expect("rendered model.c");
        let sources = model_c.parent().expect("sources directory").to_path_buf();
        let input = work.path().join("declared_state.c");
        let binary = work.path().join("declared_state");
        std::fs::write(&input, driver.replace("@TOKEN@", token)).unwrap();
        let compilation = std::process::Command::new("cc")
            .args([
                "-std=c11",
                "-ffp-contract=off",
                "-Wall",
                "-Wextra",
                "-Werror",
            ])
            .arg(format!("-I{}", sources.display()))
            .arg(format!("-I{}", root.join(headers).display()))
            .arg(&input)
            .args(&units)
            .args(["-lm", "-o"])
            .arg(&binary)
            .output()
            .expect("run cc");
        assert!(
            compilation.status.success(),
            "{target}: {}",
            String::from_utf8_lossy(&compilation.stderr)
        );
        for mode in ["me", "cs"] {
            let run = std::process::Command::new(&binary)
                .arg(mode)
                .output()
                .expect("run the declared state driver");
            assert!(run.status.success(), "{target}/{mode}: {run:?}");
            // Windows writes stdout in text mode, so a line ends in CRLF there.
            assert_eq!(
                String::from_utf8_lossy(&run.stdout).replace("\r\n", "\n"),
                "x=1 der=-1\n",
                "{target}/{mode}: x starts from its initial equation, not its seed"
            );
        }
    }
}

/// Reads `x` (value reference 1) and `der(x)` (2) right after initialization.
const DECLARED_STATE_FMI2: &str = r#"
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include "model.h"
#include "fmi2Functions.h"
int main(int argc, char** argv) {
    const int cs = argc > 1 && strcmp(argv[1], "cs") == 0;
    fmi2CallbackFunctions callbacks = {0};
    callbacks.allocateMemory = calloc; callbacks.freeMemory = free;
    fmi2Component m = fmi2Instantiate("declared", cs ? fmi2CoSimulation : fmi2ModelExchange, "@TOKEN@", NULL, &callbacks, 0, 0);
    if (!m || fmi2SetupExperiment(m, 0, 0, 0, 0, 0) != fmi2OK || fmi2EnterInitializationMode(m) != fmi2OK || fmi2ExitInitializationMode(m) != fmi2OK) return 2;
    const fmi2ValueReference refs[2] = {1, 2};
    double values[2] = {-9.0, -9.0};
    if (!cs) {
        fmi2EventInfo info;
        if (fmi2NewDiscreteStates(m, &info) != fmi2OK || fmi2EnterContinuousTimeMode(m) != fmi2OK) return 3;
    }
    if (fmi2GetReal(m, refs, 2, values) != fmi2OK) return 4;
    printf("x=%g der=%g\n", values[0], values[1]);
    return 0;
}
"#;

const DECLARED_STATE_FMI3: &str = r#"
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include "model.h"
#include "fmi3Functions.h"
int main(int argc, char** argv) {
    const int cs = argc > 1 && strcmp(argv[1], "cs") == 0;
    fmi3Instance m = cs
        ? fmi3InstantiateCoSimulation("declared", "@TOKEN@", NULL, fmi3False, fmi3False, fmi3False, fmi3False, NULL, 0, NULL, NULL, NULL)
        : fmi3InstantiateModelExchange("declared", "@TOKEN@", NULL, fmi3False, fmi3False, NULL, NULL);
    if (!m || fmi3EnterInitializationMode(m, fmi3False, 0, 0, fmi3False, 0) != fmi3OK || fmi3ExitInitializationMode(m) != fmi3OK) return 2;
    const fmi3ValueReference refs[2] = {1, 2};
    double values[2] = {-9.0, -9.0};
    if (!cs) {
        fmi3Boolean b1, b2, b3, b4, b5;
        double next;
        if (fmi3UpdateDiscreteStates(m, &b1, &b2, &b3, &b4, &b5, &next) != fmi3OK || fmi3EnterContinuousTimeMode(m) != fmi3OK) return 3;
    }
    if (fmi3GetFloat64(m, refs, 2, values, 2) != fmi3OK) return 4;
    printf("x=%g der=%g\n", values[0], values[1]);
    return 0;
}
"#;

#[test]
fn post_initial_relation_propagates_parameter_bindings_without_resetting_state_starts() {
    let source = POST;
    let component = c_component("PostP", source);
    let plan = FmiTangentPlan::derive_event_or_step(&component)
        .expect("issue post-initial parameter/algebraic ownership");
    assert_eq!(plan.mode(), FmiTangentMode::EventOrStep);
    let x = scalar_slot(&component, "x");
    let k = scalar_slot(&component, "k");
    assert!(
        component
            .problem()
            .initialization
            .update_targets()
            .iter()
            .any(
                |slot| matches!(slot, rumoca_ir_solve::ScalarSlot::Y { index, .. } if *index == x)
            ),
        "the source actually owns a parameter-dependent initial-state assignment"
    );
    let system = plan
        .implicit()
        .expect("dependent parameter and output relation");
    assert!(system.targets().contains(&k));
    assert!(
        !system.targets().contains(&x),
        "post-initialization must not reset the initial state"
    );
    let y_len = component.problem().layout.y_scalars();
    let (initial_y, initial_p) = component.instantiation_point();
    let (mut y, mut p) = (initial_y.to_vec(), initial_p.to_vec());
    let mut seed = vec![0.0; plan.seed_len()];
    // An analytic post-initial point, not a runtime trajectory or mode proof.
    for (name, value, tangent) in [
        ("gain", 2.0, 5.0),
        ("k", 6.0, 15.0),
        ("u", 0.0, 7.0),
        ("x", 1.0, 0.0),
        ("y", 6.0, 22.0),
    ] {
        let slot = scalar_slot(&component, name);
        if slot < y_len {
            y[slot] = value;
        } else {
            p[slot - y_len] = value;
        }
        seed[slot] = tangent;
    }
    let values = evaluate(system.program(), &y, &p, &seed);
    for (&row, &subtract) in system.rows().iter().zip(system.subtract_targets()) {
        let residual = values[row]
            - if subtract == 0 {
                0.0
            } else {
                seed[subtract - 1]
            };
        assert!(residual.is_finite() && residual.abs() < 1e-10);
    }
    assert_eq!(evaluate(plan.rhs(), &y, &p, &seed), [-8.0]);
    seed[k] = 0.0;
    let values = evaluate(system.program(), &y, &p, &seed);
    assert!(
        system
            .rows()
            .iter()
            .zip(system.subtract_targets())
            .any(|(&row, &subtract)| {
                let residual = values[row]
                    - if subtract == 0 {
                        0.0
                    } else {
                        seed[subtract - 1]
                    };
                residual.abs() > 1e-10
            }),
        "freezing a dependent parameter cannot satisfy the post-initial relation"
    );
}

#[test]
fn post_initial_relation_does_not_resolve_an_initial_equation_again() {
    let component = c_component("InitialP", INITIAL);
    let plan = FmiTangentPlan::derive_event_or_step(&component)
        .expect("initial-equation results are held after initialization");
    let offset = scalar_slot(&component, "offset");
    let system = plan
        .implicit()
        .expect("the public output still has an algebraic owner");
    assert!(
        !system.targets().contains(&offset),
        "a solved initial parameter is not a post-initial binding"
    );
    let y_len = component.problem().layout.y_scalars();
    let (initial_y, initial_p) = component.instantiation_point();
    let (mut y, mut p) = (initial_y.to_vec(), initial_p.to_vec());
    let mut seed = vec![0.0; plan.seed_len()];
    for (name, value, tangent) in [
        ("gain", 2.0, 5.0),
        ("u", 0.0, 7.0),
        ("x", 1.0, 0.0),
        ("offset", 6.0, 0.0),
        ("y", 6.0, 7.0),
    ] {
        let slot = scalar_slot(&component, name);
        if slot < y_len {
            y[slot] = value;
        } else {
            p[slot - y_len] = value;
        }
        seed[slot] = tangent;
    }
    let values = evaluate(system.program(), &y, &p, &seed);
    for (&row, &subtract) in system.rows().iter().zip(system.subtract_targets()) {
        let residual = values[row]
            - if subtract == 0 {
                0.0
            } else {
                seed[subtract - 1]
            };
        assert!(residual.is_finite() && residual.abs() < 1e-10);
    }
    assert_eq!(evaluate(plan.rhs(), &y, &p, &seed), [2.0]);
}

#[test]
fn actual_component_time_direction_remains_distinct_from_state_and_input_storage() {
    let component = c_component("TimeP", TIME);
    let plan = FmiTangentPlan::derive(&component)
        .expect("derive the same component's time-aware total programs");
    let time = plan.time_seed_index();
    let y_len = component.problem().layout.y_scalars();
    assert_eq!(time, y_len + component.problem().layout.p_scalars());
    assert_eq!(plan.seed_len(), time + 1);
    let x = scalar_slot(&component, "x");
    let u = scalar_slot(&component, "u");
    let output = scalar_slot(&component, "y");
    assert!(x < time && u < time && output < time);
    let (initial_y, initial_p) = component.instantiation_point();
    let (mut y, mut p) = (initial_y.to_vec(), initial_p.to_vec());
    y[x] = 1.0;
    if u < y_len {
        y[u] = 0.0;
    } else {
        p[u - y_len] = 0.0;
    }
    if output < y_len {
        y[output] = 8.0;
    } else {
        p[output - y_len] = 8.0;
    }
    let mut seed = vec![0.0; plan.seed_len()];
    seed[x] = 7.0;
    seed[u] = 11.0;
    seed[time] = 5.0;
    for segment in plan.assignments() {
        let mut values = vec![0.0; segment.program().output_count()];
        rumoca_eval_solve::eval_scalar_program_block(
            segment.program(),
            &y,
            &p,
            2.0,
            Some(&seed),
            &mut values,
        )
        .unwrap();
        for (&target, value) in segment.targets().iter().zip(values) {
            seed[target] = value;
        }
    }
    if let Some(system) = plan.implicit() {
        // This analytic solved column checks the issued relation; it does not
        // execute or stand in for a generated-C implicit solve.
        seed[output] = 29.0;
        let mut values = vec![0.0; system.program().output_count()];
        rumoca_eval_solve::eval_scalar_program_block(
            system.program(),
            &y,
            &p,
            2.0,
            Some(&seed),
            &mut values,
        )
        .unwrap();
        for (&row, &subtract) in system.rows().iter().zip(system.subtract_targets()) {
            let residual = values[row]
                - if subtract == 0 {
                    0.0
                } else {
                    seed[subtract - 1]
                };
            assert!(residual.is_finite() && residual.abs() < 1e-10);
        }
        assert!(
            !system.targets().contains(&time),
            "time cannot become a solved storage cell"
        );
    }
    assert_eq!(seed[output], 29.0);
    let mut rhs = vec![0.0; plan.rhs().output_count()];
    rumoca_eval_solve::eval_scalar_program_block(plan.rhs(), &y, &p, 2.0, Some(&seed), &mut rhs)
        .unwrap();
    assert_eq!(rhs, [30.0]);
}
