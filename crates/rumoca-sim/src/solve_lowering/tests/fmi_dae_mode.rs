//! The fmi-ls-dae DAE mode of a checked FMI component, and the controls that
//! keep a mode from being attached to a component it was not lowered for
//! (SPEC_0044 §3).

use super::*;
use rumoca_ir_solve::RefreshProfile;
use rumoca_ir_solve::fmi::{
    FmiComponent, FmiDaeDependencies, FmiDaeMode, FmiDaeReads, FmiDeploymentCapabilities,
    FmiDeploymentError,
};

/// The example of fmi-ls-dae #72: one state, one algebraic variable.
const EXAMPLE: &str = r#"
model Example
  Real x(start = 1);
  Real z;
initial equation
  0 = sin(x*z) + cos(z) + 1;
equation
  der(x) = x + z;
  0 = z^2 + z - 1 - x;
end Example;
"#;

fn component(source: &str, name: &str, profile: RefreshProfile) -> FmiComponent {
    let dae = compile(source, name);
    let lowered = super::super::entry::lower_correlated_for_fmi_export(
        &dae,
        &SimOptions::default(),
        profile,
        rumoca_ir_solve::SolveArithmeticProfile::BINARY64,
    )
    .unwrap();
    rumoca_phase_solve::fmi::finish_fmi_component_with_dae_mode(lowered).unwrap()
}

fn example() -> FmiComponent {
    component(EXAMPLE, "Example", RefreshProfile::Scalar)
}

fn names(component: &FmiComponent, variables: &[usize]) -> Vec<String> {
    variables
        .iter()
        .map(|&index| component.variables()[index].name().to_string())
        .collect()
}

fn dependencies(component: &FmiComponent, dependencies: &FmiDaeDependencies) -> Vec<String> {
    names(component, &dependencies.variables)
}

fn storage(component: &FmiComponent) -> (usize, usize) {
    let layout = &component.problem().layout;
    (layout.y_scalars(), layout.p_scalars())
}

/// Reattach `mode` to `component` and report why it is refused.
fn refusal(component: FmiComponent, mode: FmiDaeMode) -> String {
    component
        .with_dae_mode(Ok(mode))
        .dae_mode()
        .expect_err("the mode is refused")
        .reason()
        .to_string()
}

#[test]
fn the_dae_mode_owns_its_residuals_unknowns_and_dependencies() {
    let component = example();
    let mode = component.dae_mode().unwrap();
    assert_eq!(names(&component, mode.algebraic_variables()), ["z"]);
    assert_eq!(
        names(&component, mode.initial_algebraic_variables()),
        ["x", "z"]
    );
    let [residual] = mode.residuals() else {
        panic!("one residual")
    };
    let [initial] = mode.initial_equations() else {
        panic!("one initial equation")
    };
    for owner in [residual, initial] {
        let knowns = owner.dependencies.as_ref().expect("derived dependencies");
        assert_eq!(dependencies(&component, knowns), ["x", "z"]);
        assert!(!knowns.time);
    }
    let [(state, Some(derivative))] = mode.derivative_dependencies() else {
        panic!("one state derivative with dependencies")
    };
    assert_eq!(names(&component, &[*state]), ["x"]);
    assert_eq!(dependencies(&component, derivative), ["x", "z"]);
}

/// An array equation is one residual of its shape, with as many scalars as
/// the algebraic array it determines; a scalar equation has no dimensions.
#[test]
fn a_residual_keeps_the_tensor_domain_of_its_equation() {
    let component = component(
        "model Tensor Real x[2,3](each start = 1, each fixed = true); Real z[2,3]; Real s; \
         equation der(x) = -z; z = 2 * x; s = sum(x); end Tensor;",
        "Tensor",
        RefreshProfile::Scalar,
    );
    let mode = component.dae_mode().unwrap();
    let mut shapes = mode
        .residuals()
        .iter()
        .map(|residual| (residual.dimensions.clone(), residual.scalar_count))
        .collect::<Vec<_>>();
    shapes.sort();
    assert_eq!(shapes, [(vec![], 1), (vec![2, 3], 6)]);
    let algebraic = mode.algebraic_variables();
    let scalars = algebraic
        .iter()
        .map(|&index| component.variables()[index].scalar_count())
        .sum::<usize>();
    assert_eq!(scalars, mode.residual_scalar_count());
    let mut names = names(&component, algebraic);
    names.sort();
    assert_eq!(names, ["s", "z"]);
}

/// Mismatched provenance: a mode lowered for another model.
#[test]
fn a_dae_mode_of_another_model_is_refused() {
    let mode = example().dae_mode().unwrap().clone();
    let larger = component(
        &EXAMPLE
            .replace("  der(x) = x + z;", "  der(x) = x + z;\n  der(y) = -y;")
            .replace("  Real z;", "  Real z;\n  Real y(start = 1, fixed = true);"),
        "Example",
        RefreshProfile::Scalar,
    );
    assert!(
        refusal(larger, mode.clone()).contains("storage layout"),
        "a mode lowered for another storage layout"
    );
    let renamed = component(
        &EXAMPLE.replace("z", "w"),
        "Example",
        RefreshProfile::Scalar,
    );
    assert_eq!(storage(&renamed), storage(&example()));
    assert!(
        refusal(renamed, mode).contains("algebraic variable z is not an FMI variable"),
        "a mode whose algebraic variable the component does not have"
    );
}

/// Missing residual ownership: owners that do not cover the programs, and a
/// residual without an algebraic variable.
#[test]
fn residuals_without_owners_or_unknowns_are_refused() {
    let component = example();
    let mode = component.dae_mode().unwrap();
    let residuals = mode.residuals().to_vec();
    let count = residuals.len();
    let construct = |owners, names: Vec<String>| {
        FmiDaeMode::construct(
            owners,
            count,
            mode.programs().clone(),
            names,
            storage(&component),
        )
    };
    let untiled = construct(residuals, vec!["z".to_string()]).expect_err("owners must tile");
    assert!(untiled.reason().contains("store 2 scalars, their owners 1"));

    let owners = [mode.residuals(), mode.initial_equations()].concat();
    let unowned = construct(owners.clone(), Vec::new()).unwrap();
    assert!(refusal(example(), unowned).contains("1 residual scalars for 0 unknowns"));
    for (names, why) in [
        (
            vec!["x"],
            "algebraic variable x is a state or no solver variable",
        ),
        (vec!["z", "z"], "algebraic variable z is listed twice"),
    ] {
        let names = names.into_iter().map(str::to_string).collect();
        let mode = construct(owners.clone(), names).unwrap();
        assert!(refusal(example(), mode).contains(why), "{why}");
    }
}

/// Invalid dependencies: an output that reads a solver coordinate no importer
/// can set is no function of the knowns.
#[test]
fn an_output_reading_no_known_is_refused() {
    let component = example();
    let (y, _) = storage(&component);
    let reads = vec![
        FmiDaeReads {
            y: std::sync::Arc::new(rumoca_ir_solve::IndexIntervals::singleton(y + 7)),
            ..Default::default()
        };
        y
    ];
    let mode = component
        .dae_mode()
        .unwrap()
        .clone()
        .with_derivative_reads(Some(reads));
    let why = refusal(example(), mode);
    assert!(
        why.contains("the derivative of x reads solver coordinate")
            && why.contains("which is no FMI variable"),
        "{why}"
    );
}

/// A deployment of the DAE mode is admitted only for a component that has
/// one: the refusal comes before any template receives the component.
#[test]
fn a_deployment_of_the_dae_mode_needs_one() {
    let dae_mode = || FmiDeploymentCapabilities {
        dae_mode: true,
        ..Default::default()
    };
    let view = example()
        .into_codegen_view()
        .try_deployment(dae_mode())
        .expect("the example has a DAE mode");
    assert!(view.capabilities().dae_mode);

    // An export that does not ask for the DAE mode does not lower it.
    let unrequested = crate::lower_fmi_c_export_component(&compile(EXAMPLE, "Example")).unwrap();
    let why = unrequested
        .dae_mode()
        .expect_err("no DAE mode was requested");
    assert!(why.to_string().contains("not requested"), "{why}");

    let without = component(EXAMPLE, "Example", RefreshProfile::NativeCompact);
    let error = without
        .into_codegen_view()
        .try_deployment(dae_mode())
        .expect_err("a component without a DAE mode");
    assert!(matches!(error, FmiDeploymentError::DaeMode(_)), "{error}");
    assert!(
        error.to_string().contains("unsupported-feature:fmi-ls-dae"),
        "{error}"
    );
}
