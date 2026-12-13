use super::*;

#[test]
fn a_losing_fresh_scope_never_removes_an_identical_later_publication() {
    let work = tempfile::tempdir().unwrap();
    let output = work.path().join("output");
    let artifact = output.join("component.fmu");
    let open = || OutputRecord::package(&output, "fmi3", "Component").unwrap();
    let publish = |destination: &Path| {
        Ok(vec![publish_file(
            &destination.join("component.fmu"),
            b"identical products",
        )?])
    };

    let first = open();
    let error = first
        .publish_target(&output, |stage| {
            assert_ne!(stage, output);
            assert!(!output.exists());
            let products = publish(stage)?;

            // The second compiler wins the initial publication.
            open().publish_target(&output, publish)?;
            assert!(artifact.is_file());

            // The third compiler invalidates the second result and then fails.
            open().invalidate()?;
            assert!(!artifact.exists());

            // The fourth compiler publishes the same bytes under its lease.
            let fourth = open();
            fourth.invalidate()?;
            fourth.publish_target(&output, publish)?;
            Ok(products)
        })
        .expect_err("the first publisher must lose to the existing scope");
    assert!(format!("{error:#}").contains("Install staged compiler product"));
    assert_eq!(fs::read(&artifact).unwrap(), b"identical products");
    open().invalidate().expect("fourth publisher's receipt");
    assert!(!artifact.exists());
}

#[test]
fn a_rejected_fresh_scope_leaves_no_output_directory() {
    let work = tempfile::tempdir().unwrap();
    let output = work.path().join("nested/output");
    let record = OutputRecord::package(&output, "fmi3", "Component").unwrap();
    record.invalidate().unwrap();
    assert!(!output.exists());

    let error = record
        .publish_target(&output, |_| bail!("target rejected"))
        .expect_err("refused first publication");
    assert_eq!(error.to_string(), "target rejected");
    assert!(fs::read_dir(work.path()).unwrap().next().is_none());
}
