use super::*;
use rumoca_compile::parsing::ast;
use std::collections::HashSet;

// =============================================================================
// MSL example target discovery
// =============================================================================

/// Package segments that indicate support/helper classes within Examples trees.
pub(super) const EXAMPLE_SUPPORT_SEGMENTS: &[&str] =
    &["Utilities", "BaseClasses", "Internal", "Interfaces"];
pub(super) const ROOT_MSL_EXAMPLE_SELECTION_PATTERN: &str = "Modelica.*.Examples.*";

/// The packages that hold a library's example models: `Examples` for the
/// MSL, and `Examples` or `Validation` for an included opt-in library that
/// keeps its runnable models there. Any other library has none.
pub(super) fn example_packages(library: &str, included: &[String]) -> &'static [&'static str] {
    match library {
        "Modelica" => &["Examples"],
        "Buildings" if included.iter().any(|name| name == library) => &["Examples", "Validation"],
        _ => &[],
    }
}

/// Root examples by name:
/// - under `Modelica.*.Examples.*`, or an included library's example package
/// - not nested under support/helper package segments
pub(super) fn is_root_msl_example_model_name(model_name: &str) -> bool {
    is_root_example_model_name(model_name, &parity_config().included_libraries())
}

pub(super) fn is_root_example_model_name(model_name: &str, included: &[String]) -> bool {
    let segments: Vec<&str> = rumoca_core::split_path_with_indices(model_name);
    let Some((library, rest)) = segments.split_first() else {
        return false;
    };
    let packages = example_packages(library, included);
    let Some(examples) = rest.iter().position(|segment| packages.contains(segment)) else {
        return false;
    };
    // The package path under the example package, without the class itself.
    let under = &rest[examples + 1..];
    let Some((_, package_path)) = under.split_last() else {
        return false;
    };
    !package_path
        .iter()
        .any(|segment| EXAMPLE_SUPPORT_SEGMENTS.contains(segment))
}

/// Root standalone MSL examples:
/// - root example by package name
/// - non-partial
/// - no top-level input scalars requiring external bindings
/// - no unbound fixed-parameter scalars (fixed=true by default for parameters)
pub(super) fn is_root_standalone_msl_example_dae_model(
    model_name: &str,
    result: &rumoca_compile::compile::DaeCompilationResult,
) -> bool {
    is_root_msl_example_model_name(model_name)
        && !result.flat.is_partial
        && !checked_dae_has_input_scalars(result.dae.as_ref())
        && !result.has_unbound_fixed_parameters
}

struct ClassPathFrame<'a> {
    name: &'a str,
    class_type: &'a rumoca_core::ClassType,
}

pub(super) fn root_msl_example_model_names(
    tree: &ast::ClassTree,
    model_names: &[String],
) -> Vec<String> {
    root_example_model_names(tree, model_names, &parity_config().included_libraries())
}

pub(super) fn root_example_model_names(
    tree: &ast::ClassTree,
    model_names: &[String],
    included: &[String],
) -> Vec<String> {
    let model_name_set: HashSet<&str> = model_names.iter().map(String::as_str).collect();
    let mut selected = Vec::new();
    let mut path = Vec::new();
    for (name, class) in &tree.definitions.classes {
        let scope = (&model_name_set, included);
        collect_root_example_model(name, class, "", scope, &mut path, &mut selected);
    }
    selected.sort();
    selected
}

fn collect_root_example_model<'a>(
    name: &'a str,
    class: &'a ast::ClassDef,
    prefix: &str,
    (model_names, included): (&HashSet<&str>, &[String]),
    path: &mut Vec<ClassPathFrame<'a>>,
    selected: &mut Vec<String>,
) {
    let full_name = if prefix.is_empty() {
        name.to_string()
    } else {
        format!("{prefix}.{name}")
    };
    path.push(ClassPathFrame {
        name,
        class_type: &class.class_type,
    });
    if model_names.contains(full_name.as_str()) && is_root_example_path(path, included) {
        selected.push(full_name.clone());
    }
    for (child_name, child_class) in &class.classes {
        collect_root_example_model(
            child_name,
            child_class,
            &full_name,
            (model_names, included),
            path,
            selected,
        );
    }
    let _ = path.pop();
}

fn is_root_example_path(path: &[ClassPathFrame<'_>], included: &[String]) -> bool {
    let Some(root) = path.first() else {
        return false;
    };
    let packages = example_packages(root.name, included);
    let Some(examples_index) = path.iter().position(|frame| packages.contains(&frame.name)) else {
        return false;
    };
    if examples_index + 1 >= path.len() {
        return false;
    }
    let package_path = &path[examples_index + 1..path.len() - 1];
    if package_path
        .iter()
        .any(|frame| EXAMPLE_SUPPORT_SEGMENTS.contains(&frame.name))
    {
        return false;
    }
    package_path
        .iter()
        .all(|frame| matches!(frame.class_type, rumoca_core::ClassType::Package))
}

#[cfg(test)]
mod tests {
    use super::*;
    use rumoca_compile::compile::Session;

    fn class(name: &str, class_type: rumoca_core::ClassType) -> ast::ClassDef {
        ast::ClassDef {
            name: rumoca_core::Token {
                text: std::sync::Arc::from(name),
                ..Default::default()
            },
            class_type,
            ..Default::default()
        }
    }

    #[test]
    fn root_example_selection_excludes_models_nested_inside_models() {
        let mut tree = ast::ClassTree::new();
        let mut modelica = class("Modelica", rumoca_core::ClassType::Package);
        let mut mechanics = class("Mechanics", rumoca_core::ClassType::Package);
        let mut examples = class("Examples", rumoca_core::ClassType::Package);
        let mut elementary = class("Elementary", rumoca_core::ClassType::Package);
        let mut root_model = class(
            "PointGravityWithPointMasses2",
            rumoca_core::ClassType::Model,
        );
        root_model.classes.insert(
            "SystemWithStandardBodies".to_string(),
            class("SystemWithStandardBodies", rumoca_core::ClassType::Model),
        );
        elementary
            .classes
            .insert("PointGravityWithPointMasses2".to_string(), root_model);
        examples
            .classes
            .insert("Elementary".to_string(), elementary);
        mechanics.classes.insert("Examples".to_string(), examples);
        modelica.classes.insert("Mechanics".to_string(), mechanics);
        tree.definitions
            .classes
            .insert("Modelica".to_string(), modelica);

        let names = vec![
            "Modelica.Mechanics.Examples.Elementary.PointGravityWithPointMasses2".to_string(),
            "Modelica.Mechanics.Examples.Elementary.PointGravityWithPointMasses2.SystemWithStandardBodies"
                .to_string(),
        ];

        assert_eq!(
            root_msl_example_model_names(&tree, &names),
            vec!["Modelica.Mechanics.Examples.Elementary.PointGravityWithPointMasses2"]
        );
    }

    /// Assert the checked DAE retained `name` under `role` carrying no scalars.
    fn assert_retained_zero_cardinality_dae_variable(
        dae: &Dae,
        name: &str,
        role: rumoca_ir_dae::VariableRole,
    ) {
        let retained = dae.inspect(|view| {
            view.variables()
                .find(|(_, variable)| variable.name().as_str() == name)
                .map(|(_, variable)| (variable.role(), variable.scalar_count()))
        });
        let Some((retained_role, scalar_count)) = retained else {
            panic!("the DAE must retain the zero-cardinality declaration `{name}`");
        };
        assert_eq!(retained_role, role);
        assert_eq!(
            scalar_count, 0,
            "a zero-cardinality `{name}` contributes no scalar unknown"
        );
    }

    /// MLS 3.6 §10.1: "Zero-valued dimensions are allowed, so: `C x[0];`
    /// declares an empty vector" (§10.7 calls these empty arrays). §4.7
    /// "Balanced Models" counts "the elements after expanding all records,
    /// operator record, and arrays to a set of scalars of primitive types", so
    /// an empty array contributes no unknown and no equation.
    ///
    /// The declaration is therefore retained (Flat keeps `u` with `dims == [0]`,
    /// the DAE keeps an `Input` role with `scalar_count() == 0`) and every
    /// scalar-weighted count stays zero. Retaining it is what lets a model with
    /// `input Real u[0]` still qualify as standalone: the standalone predicate
    /// asks whether any input *scalar* needs an external binding, not whether an
    /// input declaration exists.
    #[test]
    fn zero_sized_inputs_and_parameters_are_retained_and_stay_standalone() {
        let mut session = Session::default();
        session
            .add_document(
                "EmptyBindings.mo",
                r#"
                    model EmptyBindings
                      input Real u[0];
                      parameter Real p[0];
                      Real x(start = 1);
                    equation
                      der(x) = -x;
                    end EmptyBindings;
                "#,
            )
            .expect("parse zero-sized standalone model");
        let result = session
            .compile_model_dae_strict_reachable_uncached_with_recovery("EmptyBindings")
            .expect("compile zero-sized standalone model");

        let counts = checked_dae_counts(result.dae.as_ref());
        for name in ["u", "p"] {
            let declaration = result
                .flat
                .variables
                .get(&rumoca_core::VarName::new(name))
                .unwrap_or_else(|| {
                    panic!("Flat must retain the zero-cardinality declaration `{name}`")
                });
            assert_eq!(
                declaration.dims,
                [0],
                "`{name}` must be retained at its declared zero cardinality"
            );
        }
        for (name, role) in [
            ("u", rumoca_ir_dae::VariableRole::Input),
            ("p", rumoca_ir_dae::VariableRole::Parameter),
        ] {
            assert_retained_zero_cardinality_dae_variable(result.dae.as_ref(), name, role);
        }
        // `*_variables` counts declarations, `*_scalars` counts scalars; each
        // retained zero-sized declaration is one declaration carrying no scalars.
        assert_eq!(counts.input_variables, 1);
        assert_eq!(counts.input_scalars, 0);
        assert_eq!(counts.parameter_variables, 1);
        assert_eq!(counts.parameter_scalars, 0);
        // Balance accounting is scalar-weighted (MLS §4.7), so the retained
        // declaration cannot inflate it.
        assert!(!checked_dae_has_input_scalars(result.dae.as_ref()));
        assert!(!result.has_unbound_fixed_parameters);
        assert!(is_root_standalone_msl_example_dae_model(
            "Modelica.Test.Examples.EmptyBindings",
            &result
        ));
    }

    #[test]
    fn an_included_library_selects_its_example_and_validation_models_by_name() {
        let none: [String; 0] = [];
        let buildings = ["Buildings".to_string()];
        for name in [
            "Buildings.Fluid.Movers.Validation.Pump",
            "Buildings.Controls.OBC.CDL.Reals.Validation.Add",
            "Buildings.Fluid.Movers.Examples.ClosedLoop",
        ] {
            assert!(is_root_example_model_name(name, &buildings), "{name}");
            assert!(!is_root_example_model_name(name, &none), "{name}");
        }
        for name in [
            "Buildings.Fluid.Movers.Examples.BaseClasses.Helper",
            "Buildings.Fluid.Movers.Validation",
            "Buildings.Fluid.Movers.SpeedControlled_y",
        ] {
            assert!(!is_root_example_model_name(name, &buildings), "{name}");
        }
        let msl = "Modelica.Blocks.Examples.BooleanNetwork1";
        assert!(is_root_example_model_name(msl, &none));
        assert!(is_root_example_model_name(msl, &buildings));
        assert!(!is_root_example_model_name(
            "Modelica.Fluid.Examples.Utilities.Helper",
            &buildings
        ));
        assert!(!is_root_example_model_name(
            "Modelica.Blocks.Validation.Thing",
            &buildings
        ));
    }

    #[test]
    fn an_included_library_selects_its_example_and_validation_models_in_the_tree() {
        let mut tree = ast::ClassTree::default();
        let mut buildings = class("Buildings", rumoca_core::ClassType::Package);
        let mut fluid = class("Fluid", rumoca_core::ClassType::Package);
        let mut validation = class("Validation", rumoca_core::ClassType::Package);
        validation.classes.insert(
            "Pump".to_string(),
            class("Pump", rumoca_core::ClassType::Model),
        );
        let mut examples = class("Examples", rumoca_core::ClassType::Package);
        examples.classes.insert(
            "ClosedLoop".to_string(),
            class("ClosedLoop", rumoca_core::ClassType::Model),
        );
        fluid.classes.insert("Validation".to_string(), validation);
        fluid.classes.insert("Examples".to_string(), examples);
        buildings.classes.insert("Fluid".to_string(), fluid);
        tree.definitions
            .classes
            .insert("Buildings".to_string(), buildings);
        let names = vec![
            "Buildings.Fluid.Examples.ClosedLoop".to_string(),
            "Buildings.Fluid.Validation.Pump".to_string(),
        ];
        assert_eq!(
            root_example_model_names(&tree, &names, &["Buildings".to_string()]),
            names
        );
        assert!(root_example_model_names(&tree, &names, &[]).is_empty());
    }
}
