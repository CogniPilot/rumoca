use super::*;

#[test]
fn native_fmi3_restores_a_retained_state_across_instances() {
    let model = "FmiRetainedStateTransfer";
    let result = rumoca::Compiler::new()
        .model(model)
        .compile_str(
            include_str!("../../../fixtures/FmiRetainedStateTransfer.mo"),
            "FmiRetainedStateTransfer.mo",
        )
        .expect("compile retained state fixture");
    let work = tempdir().expect("retained state work directory");
    let target = custom_target(
        work.path(),
        "",
        concat!(
            "[fmi_deployment]\ninterfaces = \"co-simulation\"\n",
            "variable_kinds = [\"Real\"]\nfmu_state = true\nserialize_fmu_state = true\n",
        ),
    );
    let published = rumoca::compile_packaged_target(
        &result,
        model,
        target.to_str().unwrap(),
        work.path().join("out"),
    )
    .expect("publish retained state FMU");
    let (package, _) = published_fmu_paths(&published);
    let xml = fs::read_to_string(package.join("modelDescription.xml")).unwrap();
    assert!(xml.contains("canGetAndSetFMUState=\"true\""));
    assert!(xml.contains("canSerializeFMUState=\"true\""));
    let mut driver = include_str!("retained_state_driver.c")
        .replace("@TOKEN@", lifecycle::attribute(&xml, "instantiationToken"));
    for (placeholder, name) in [
        ("@COMMAND@", "command"),
        ("@X@", "x"),
        ("@HELD@", "held"),
        ("@COUNT@", "count"),
        ("@VOLTAGE@", "voltage"),
    ] {
        let declaration = xml
            .lines()
            .find(|line| line.contains(&format!("name=\"{name}\"")))
            .unwrap_or_else(|| panic!("missing FMI variable {name}"));
        driver = driver.replace(
            placeholder,
            lifecycle::attribute(declaration, "valueReference"),
        );
    }
    let path = package.join("retained_state_driver.c");
    fs::write(&path, driver).unwrap();
    run_fmi_driver(package, &path, model);
}
