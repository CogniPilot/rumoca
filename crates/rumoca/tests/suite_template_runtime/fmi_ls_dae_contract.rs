use sha1::{Digest, Sha1};
use std::path::PathBuf;

fn fixture_root() -> PathBuf {
    PathBuf::from(env!("CARGO_MANIFEST_DIR"))
        .join("tests")
        .join("fixtures")
        .join("fmi-ls-dae-upstream")
}

#[test]
fn fmi_ls_dae_contract_pins_exact_upstream_schema_bytes_and_registers_the_target() {
    let root = fixture_root();
    let expected = [
        (
            "schemas/fmi3LayeredStandardDaeManifest.xsd",
            "71131c7404e66a76b8962b52d3fa0a266f9666ab",
        ),
        (
            "schemas/LICENSE.txt",
            "b296dee6f153d4f425e16b47e1785460ac05fc88",
        ),
    ];
    for (relative, digest) in expected {
        let bytes = std::fs::read(root.join(relative)).expect("pinned fixture must be readable");
        assert_eq!(format!("{:x}", Sha1::digest(bytes)), digest, "{relative}");
    }

    let upstream = std::fs::read_to_string(root.join("UPSTREAM.md"))
        .expect("fixture provenance must be readable");
    assert!(upstream.contains("9505686a75b5b896e45285d5363554641136493e"));
    assert!(
        rumoca_compile::codegen::templates::builtin_target("fmi-ls-dae").is_some(),
        "the layered DAE profile is a built-in target"
    );
}
