//! String batch setters must publish only after the whole request can commit.

use super::*;

const SOURCE: &str = r#"
model TextBatch
  parameter String a = "alpha";
  parameter String b = "beta";
  Real x = time;
end TextBatch;
"#;

#[test]
fn packaged_fmi_string_setters_stage_every_owned_copy_before_publication() {
    let compiled = rumoca::Compiler::new()
        .model("TextBatch")
        .compile_str(SOURCE, "TextBatch.mo")
        .expect("compile string batch fixture");
    let work = tempdir().expect("temporary string FMUs");
    for (target, fixture, headers, token_key) in [
        (
            "fmi2",
            FMI2,
            "crates/rumoca/tests/fixtures/fmi2-headers",
            "guid",
        ),
        (
            "fmi3",
            FMI3,
            "crates/rumoca-phase-codegen/src/templates/fmi-ls-wasm/fmi3-headers",
            "instantiationToken",
        ),
    ] {
        let destination = work.path().join(target);
        rumoca::compile_packaged_target(&compiled, "TextBatch", target, destination.clone())
            .expect("package string batch fixture");
        let root = destination.join("TextBatch");
        let description = fs::read_to_string(root.join("modelDescription.xml")).unwrap();
        let driver = root.join("batch.c");
        let binary = root.join("batch");
        fs::write(
            &driver,
            fixture.replace("@TOKEN@", lifecycle::attribute(&description, token_key)),
        )
        .unwrap();
        checked_output(
            Command::new("cc")
                .args(["-std=c11", "-Wall", "-Wextra", "-Werror"])
                .arg(format!("-I{}", root.join("sources").display()))
                .arg(format!("-I{}", workspace_root().join(headers).display()))
                .arg(&driver)
                .args(lifecycle::source_units(&root))
                .args(["-lm", "-o"])
                .arg(&binary),
            "build string batch importer",
        );
        checked_output(&mut Command::new(&binary), "run string batch importer");
    }
}

const FMI2: &str = r#"
#include <stdlib.h>
#include <string.h>
#include "model.h"
#include "fmi2Functions.h"
static int fail_after = -1;
static void* allocate(size_t count, size_t size) {
    if (fail_after == 0) return NULL;
    if (fail_after > 0) --fail_after;
    return calloc(count,size);
}
int main(void) {
    fmi2CallbackFunctions callbacks = {0};
    callbacks.allocateMemory = allocate;
    callbacks.freeMemory = free;
    fmi2Component m = fmi2Instantiate("batch", fmi2ModelExchange,
        "@TOKEN@", NULL, &callbacks, 0, 0);
    if (!m) return 1;
    const fmi2ValueReference refs[] = {1,2};
    const fmi2String initial[] = {"owned alpha","owned beta"};
    const fmi2String updated[] = {"new alpha","new beta"};
    fmi2String current[2];
    unsigned failures = 0;
    for (int k = 0; k < 8; ++k) {
        if (fmi2SetString(m, refs, 2, initial) != fmi2OK) return 2;
        fail_after = k;
        fmi2Status status = fmi2SetString(m, refs, 2, updated);
        fail_after = -1;
        if (fmi2GetString(m, refs, 2, current) != fmi2OK) return 3;
        if (status == fmi2OK) {
            if (strcmp(current[0],updated[0]) || strcmp(current[1],updated[1])) return 4;
            break;
        }
        ++failures;
        if (status != fmi2Error || strcmp(current[0],initial[0]) || strcmp(current[1],initial[1])) return 5;
    }
    if (failures < 2 || failures == 8) return 6;
    if (fmi2SetString(m,refs,2,initial) != fmi2OK ||
        fmi2GetString(m,refs,2,current) != fmi2OK) return 7;
    const fmi2String reversed[] = {current[1],current[0]};
    if (fmi2SetString(m,refs,2,reversed) != fmi2OK ||
        fmi2GetString(m,refs,2,current) != fmi2OK ||
        strcmp(current[0],initial[1]) || strcmp(current[1],initial[0])) return 8;
    fmi2FreeInstance(m);
    return 0;
}
"#;

const FMI3: &str = r#"
#include <string.h>
#include "model.h"
#include "fmi3Functions.h"
int main(void) {
    fmi3Instance m = fmi3InstantiateModelExchange("batch", "@TOKEN@", NULL,
        fmi3False, fmi3False, NULL, NULL);
    if (!m) return 1;
    const fmi3ValueReference refs[] = {1,2};
    const fmi3String initial[] = {"owned alpha","owned beta"};
    fmi3String current[2];
    if (fmi3SetString(m,refs,2,initial,2) != fmi3OK ||
        fmi3GetString(m,refs,2,current,2) != fmi3OK) return 2;
    const fmi3String reversed[] = {current[1],current[0]};
    if (fmi3SetString(m,refs,2,reversed,2) != fmi3OK ||
        fmi3GetString(m,refs,2,current,2) != fmi3OK ||
        strcmp(current[0],initial[1]) || strcmp(current[1],initial[0])) return 3;
    fmi3FreeInstance(m);
    return 0;
}
"#;

#[test]
fn fmi_string_starts_preserve_xml_whitespace_and_refuse_unrepresentable_characters() {
    let work = tempdir().unwrap();
    for (label, text, expected) in [
        (
            "space",
            r#"a\tb\nc\rd\"&<>"#,
            Ok("a&#x9;b&#xA;c&#xD;d&quot;&amp;&lt;&gt;"),
        ),
        ("backspace", r"a\bb", Err("U+0008")),
        ("form_feed", r"a\fb", Err("U+000C")),
    ] {
        let compiled = rumoca::Compiler::new()
            .model("TextBatch")
            .compile_str(&SOURCE.replace("alpha", text), "TextBatch.mo")
            .unwrap();
        for target in ["fmi2", "fmi3"] {
            let out = work.path().join(label).join(target);
            let product =
                rumoca::compile_packaged_target(&compiled, "TextBatch", target, out.clone());
            match expected {
                Ok(attribute) => {
                    product.unwrap();
                    let xml =
                        fs::read_to_string(out.join("TextBatch/modelDescription.xml")).unwrap();
                    assert!(xml.contains(attribute), "{target} {xml}");
                }
                Err(reason) => {
                    let error = product.err().expect("unrepresentable XML text");
                    assert!(format!("{error:#}").contains(reason), "{target} {error:#}");
                    assert!(!out.join("TextBatch.fmu").exists());
                    assert!(!out.join("TextBatch/modelDescription.xml").exists());
                }
            }
        }
    }
}
