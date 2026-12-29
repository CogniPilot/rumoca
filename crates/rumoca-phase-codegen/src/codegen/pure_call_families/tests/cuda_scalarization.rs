// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

use super::{PureCallFamilies, identity, profile, solve, span};
use crate::CudaMapLaunch;
use minijinja::context;
use rumoca_core::native_body::{NativeBody, PtxArithmetic};

const EMIT: &str = r#"{% from "fmi-typed-functions.jinja" import functions %}
{{ functions(typed_pure_calls, device=device) }}"#;

fn indexed_row() -> solve::SolvePureCallTable {
    let real = solve::SolveScalarType::real(profile());
    let vector = solve::SolveValueType::tensor(real, vec![6]).unwrap();
    let index = solve::SolveValueType::scalar(solve::SolveScalarType::integer(profile()));
    let at = span(1);
    let domain = rumoca_core::StructuredIndexDomain {
        binders: vec![rumoca_core::StructuredIndexBinder {
            provenance: rumoca_core::IndexBinderProvenance::Generated,
            id: 0,
            display_name: "j".into(),
            lower: 1,
            upper: 6,
            step: 1,
        }],
    };
    solve::SolvePureCallTable::construct(profile(), |table| {
        table.add_owner(
            identity(1),
            vec![vector.clone(), index],
            vec![solve::SolvePureCallOutput::result(vector)],
            at,
            |b, inputs, outputs| {
                let initial = b.load(inputs[0], at)?;
                let row = b.load(inputs[1], at)?;
                let result = b.fold(
                    domain,
                    &[initial],
                    &[row],
                    at,
                    |b, carried, captures, binders, out| {
                        let old = b.load(carried[0], at)?;
                        let i = b.load(captures[0], at)?;
                        let j = b.load(binders[0], at)?;
                        let x = b.project_element_dynamic(old, &[i], at)?;
                        let y = b.unary(solve::SolveUnaryOperator::Negate, x, at)?;
                        let updated = b.update_element(old, y, &[j], at)?;
                        b.store(out[0], updated, at)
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
fn only_the_selected_cuda_axis_uses_guarded_row_selection() {
    let mut families = PureCallFamilies::new(&indexed_row()).unwrap();
    let mut env = crate::codegen::create_environment();
    env.add_template("axis", EMIT).unwrap();
    let template = env.get_template("axis").unwrap();
    for (extent, device) in [(0, true), (4, true), (6, false), (6, true)] {
        families.cuda_scalarize_extent = extent;
        let source = template
            .render(context! {typed_pure_calls => families.owners_value(), device => device})
            .unwrap();
        let selected = device && extent == 6;
        assert_eq!(source.contains("int64_t ordinal="), selected);
        assert_eq!(source.contains("row != chosen"), selected);
        assert_eq!(source.contains("const size_t index=row*1;"), selected);
        if selected {
            let guard = source.find(">6) return 1;").unwrap();
            assert!(guard < source.find("row != chosen").unwrap());
        }
    }
}

#[test]
fn launch_rejects_trivial_or_unbounded_expansion() {
    assert_eq!(CudaMapLaunch::default().scalarize_extent, 0);
    for extent in [0, 1, 2, 6, 8, 9, u32::MAX] {
        let launch = CudaMapLaunch {
            scalarize_extent: extent,
            ..Default::default()
        };
        assert_eq!(
            launch.validate().is_ok(),
            extent == 0 || (2..=8).contains(&extent)
        );
    }
}

fn clamped_program(floor: f32, guarded: bool) -> solve::SolvePureCallTable {
    let profile = solve::SolveArithmeticProfile::construct(
        solve::SolveRealFormat::Binary32,
        solve::SolveIntegerDomain::FULL,
    );
    let ty = solve::SolveValueType::scalar(solve::SolveScalarType::real(profile));
    let at = span(1);
    solve::SolvePureCallTable::construct(profile, |table| {
        let callee = table.add_owner(
            identity(1),
            vec![ty.clone()],
            vec![solve::SolvePureCallOutput::result(ty.clone())],
            at,
            |b, inputs, outputs| {
                let x = b.load(inputs[0], at)?;
                let value = b.native(
                    NativeBody::Ptx(PtxArithmetic::ReciprocalSquareRoot),
                    &[x],
                    at,
                )?[0];
                let result = if guarded {
                    b.unary(solve::SolveUnaryOperator::Negate, value, at)?
                } else {
                    value
                };
                b.store(outputs[0], result, at)
            },
        )?;
        table.add_owner(
            identity(2),
            vec![ty.clone()],
            vec![solve::SolvePureCallOutput::result(ty)],
            at,
            |b, inputs, outputs| {
                let x = b.load(inputs[0], at)?;
                let limit = b.constant(solve::SolveValue::real(profile, f64::from(floor)), at)?;
                let normal = b.binary(solve::SolveBinaryOperator::Max, limit, x, at)?;
                let y = b.call(callee, &[normal], at)?[0];
                b.store(outputs[0], y, at)
            },
        )?;
        Ok(())
    })
    .unwrap()
}

#[test]
fn only_normal_clamps_on_the_native_rsqrt_lower() {
    assert!(!CudaMapLaunch::default().clamped_rsqrt);
    let mut env = crate::codegen::create_environment();
    env.add_template("clamp", EMIT).unwrap();
    let template = env.get_template("clamp").unwrap();
    for bound in [
        0.,
        -0.,
        -1.,
        f32::from_bits(1),
        f32::MIN_POSITIVE,
        1e-30,
        f32::MAX,
        f32::INFINITY,
        f32::NAN,
    ] {
        for (enabled, guarded) in [(false, false), (true, false), (true, true)] {
            let table = clamped_program(bound, guarded);
            let mut families = PureCallFamilies::new(&table).unwrap();
            if enabled {
                families.specialize_clamped_rsqrt(&table);
            }
            let source = template
                .render(context! {typed_pure_calls => families.owners_value(), device => true})
                .unwrap();
            let eligible = enabled && !guarded && bound.is_normal() && bound.is_sign_positive();
            assert_eq!(source.contains("rsqrt.approx.ftz.f32"), eligible);
            assert_eq!(source.contains(" = fmaxf("), eligible);
            assert!(source.contains(" = rsqrtf("));
        }
    }
}
