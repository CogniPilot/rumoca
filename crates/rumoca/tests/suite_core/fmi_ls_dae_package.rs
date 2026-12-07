//! The fmi-ls-dae target packages a model whose attributes depend on
//! parameters: the layered-standard manifests name the DAE mode's variables
//! and the attribute variables (SPEC_0044 ME-LSD-001).

use rumoca::Compiler;

#[test]
fn fmi_ls_dae_packages_the_dae_mode_and_the_parameter_attributes() {
    let source = r#"
model Packaged
  parameter Real p = 2;
  Real x(start = 1, fixed = true, max = 2 * p, nominal = p);
  Real z(min = -p);
equation
  der(x) = -z;
  0 = z * z + z - p - x;
end Packaged;
"#;
    let compiled = Compiler::new()
        .model("Packaged")
        .compile_str(source, "Packaged.mo")
        .expect("Packaged compiles");
    let work = tempfile::tempdir().expect("packaging work directory");
    let destination = work.path().join("fmu");
    rumoca::compile_packaged_target(&compiled, "Packaged", "fmi-ls-dae", destination.clone())
        .unwrap_or_else(|error| panic!("fmi-ls-dae: {error:#}"));
    let read = |path: &str| {
        std::fs::read_to_string(destination.join("Packaged").join(path))
            .unwrap_or_else(|error| panic!("{path}: {error}"))
    };
    let manifest = read("extra/org.fmi-standard.fmi-ls-dae/fmi-ls-manifest.xml");
    for element in ["<EnableDAEParameter ", "<AlgebraicVariable ", "<Residual "] {
        assert!(manifest.contains(element), "{element} in {manifest}");
    }
    let description = read("modelDescription.xml");
    for variable in ["__dae_mode", "__residual0", "__max(x)"] {
        assert!(
            description.contains(&format!(r#"name="{variable}""#)),
            "{variable} in {description}"
        );
    }
    read("extra/com.yacoda.fmi-ls-param-attr/fmi-ls-manifest.xml");
    // The DAE-mode derivatives are rendered beside the ODE-mode ones.
    assert!(read("sources/model.c").contains("rmc_dae_tangent_request"));
}
