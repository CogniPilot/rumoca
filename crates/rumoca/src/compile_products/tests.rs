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
            let staged_lock = stage.join(first.lock.strip_prefix(&first.scope).unwrap());
            assert!(!staged_lock.exists(), "a private stage needs no lease");
            let products = publish(stage).expect("stage the first compiler's products");

            // The second compiler wins the initial publication.
            open()
                .publish_target(&output, publish)
                .expect("publish the second compiler into the fresh scope");
            assert!(artifact.is_file());

            // The third compiler invalidates the second result and then fails.
            open()
                .invalidate()
                .expect("invalidate the second compiler's publication");
            assert!(!artifact.exists());

            // The fourth compiler publishes the same bytes under its lease.
            let fourth = open();
            fourth.invalidate().expect("prepare the fourth compiler");
            fourth
                .publish_target(&output, publish)
                .expect("publish the fourth compiler into the existing scope");
            Ok(products)
        })
        .expect_err("the first publisher must lose to the existing scope");
    assert_eq!(
        error.downcast_ref::<io::Error>().map(io::Error::kind),
        Some(io::ErrorKind::AlreadyExists),
        "expected a destination collision: {error:#}"
    );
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

#[test]
fn output_paths_use_ordinary_windows_drive_and_network_spelling() {
    for (canonical, given) in [
        (
            r"\\?\C:\Users\Example\out\GalecCliSmoke",
            r"C:\Users\Example\out\GalecCliSmoke",
        ),
        (
            r"\\?\UNC\server\share\model.efmu",
            r"\\server\share\model.efmu",
        ),
        (r"D:\out\model.efmu", r"D:\out\model.efmu"),
        (r"out\model.efmu", r"out\model.efmu"),
        (r"\\?\Volume{example}\out", r"\\?\Volume{example}\out"),
    ] {
        assert_eq!(display_windows_product_path(canonical), given);
    }
}

#[test]
fn destination_refusal_keeps_the_requested_path_spelling() {
    let work = tempfile::tempdir().unwrap();
    let output = work.path().join("out");
    let path = output.join("model");
    fs::create_dir_all(&path).unwrap();
    let requested = output.join(".").join("model");
    assert_ne!(requested.as_os_str(), path.as_os_str());
    let error = require_target_destination_absent(&output, &requested)
        .expect_err("an unowned destination must be refused");
    assert_eq!(
        error.to_string(),
        format!(
            "Output '{}' is not a recognized compiler product; refusing to remove it.",
            display_product_path(&requested),
        ),
    );
    assert!(path.is_dir());
}
