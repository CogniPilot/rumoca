use std::{fs, num::NonZeroU64, process::Command};

use rumoca_core::{
    IndexBinderProvenance, SourceId, Span, StructuredIndexBinder, StructuredIndexDomain,
    native_body::NativeBody,
};
use rumoca_ir_solve::{
    SolveArithmeticProfile, SolvePureCallIdentity, SolvePureCallOutput, SolvePureCallTable,
    SolveScalarType, SolveValue, SolveValueType,
};

use crate::codegen::create_environment;

fn table() -> SolvePureCallTable {
    let profile = SolveArithmeticProfile::BINARY64;
    let at = Span::from_offsets(SourceId::from_source_name("rust-typed-fold"), 1, 2);
    let real = SolveValueType::scalar(SolveScalarType::real(profile));
    let vector = SolveValueType::tensor(SolveScalarType::real(profile), vec![3]).unwrap();
    SolvePureCallTable::construct(profile, |table| {
        let fma = table.add_owner(
            SolvePureCallIdentity::issued(NonZeroU64::new(1).unwrap()),
            vec![real.clone(); 3],
            vec![SolvePureCallOutput::result(real.clone())],
            at,
            |b, inputs, outputs| {
                let a = b.load(inputs[0], at)?;
                let x = b.load(inputs[1], at)?;
                let sum = b.load(inputs[2], at)?;
                let result = b.native(NativeBody::FusedMultiplyAdd, &[a, x, sum], at)?;
                b.store(outputs[0], result[0], at)
            },
        )?;
        table.add_owner(
            SolvePureCallIdentity::issued(NonZeroU64::new(2).unwrap()),
            vec![vector.clone(), vector],
            vec![SolvePureCallOutput::result(real)],
            at,
            |b, inputs, outputs| {
                let a = b.load(inputs[0], at)?;
                let x = b.load(inputs[1], at)?;
                let zero = b.constant(SolveValue::real(profile, 0.0), at)?;
                let domain = StructuredIndexDomain {
                    binders: vec![StructuredIndexBinder {
                        id: 0,
                        display_name: "row".into(),
                        lower: 3,
                        upper: 1,
                        step: -1,
                        provenance: IndexBinderProvenance::Generated,
                    }],
                };
                let result = b.fold(
                    domain,
                    &[zero],
                    &[a, x],
                    at,
                    |b, carry, captures, binders, out| {
                        let sum = b.load(carry[0], at)?;
                        let av = b.load(captures[0], at)?;
                        let xv = b.load(captures[1], at)?;
                        let row = b.load(binders[0], at)?;
                        let a = b.project_element_dynamic(av, &[row], at)?;
                        let x = b.project_element_dynamic(xv, &[row], at)?;
                        let update = b.call(fma, &[a, x, sum], at)?;
                        b.store(out[0], update[0], at)
                    },
                )?;
                b.store(outputs[0], result[0], at)
            },
        )?;
        Ok(())
    })
    .unwrap()
}

#[test]
fn rust_typed_fold_calls_the_checked_fused_owner_in_domain_order() {
    let work = tempfile::tempdir().unwrap();
    let env = create_environment();
    let context = minijinja::context! {calls => minijinja::Value::from_serialize(table())};
    let generated = env
        .render_str(
            r#"{% from "rust-typed-functions.jinja" import typed_functions %}
#[derive(Debug, PartialEq, Eq)]
struct SolveError;
const RUMOCA_TYPED_ERROR: SolveError = SolveError;
{{ typed_functions(calls) }}
fn main() {
    let a = [1.0, 1.0e20, -1.0e20];
    let x = [1.0; 3];
    assert_eq!(rumoca_typed_1(&a, &x).unwrap().0[0].to_bits(), 1.0_f64.to_bits());
}
"#,
            context,
        )
        .expect("render issued Rust function table");
    fs::write(work.path().join("typed.rs"), generated).unwrap();
    let build = Command::new("rustc")
        .current_dir(work.path())
        .args(["--edition=2024", "-Awarnings", "typed.rs", "-o", "typed"])
        .output()
        .unwrap();
    assert!(
        build.status.success(),
        "{}",
        String::from_utf8_lossy(&build.stderr)
    );
    assert!(
        Command::new(work.path().join("typed"))
            .status()
            .unwrap()
            .success()
    );
}
