//! The frame declaration prints the members Solve IR issues, under the names
//! the method bodies dereference.

use rumoca_core::{SourceId, Span, StructuredIndexBinder, StructuredIndexDomain};
use rumoca_ir_solve as solve;

fn span(index: usize) -> Span {
    Span::from_offsets(
        SourceId::from_source_name("frame_members.solve"),
        index,
        index + 1,
    )
}

/// A method-local array slot, and in the true arm of a conditional a fold
/// with a continuation.
fn owner() -> solve::TypedProgram {
    let profile = solve::SolveArithmeticProfile::construct(
        solve::SolveRealFormat::Binary32,
        solve::SolveIntegerDomain::construct(i32::MIN.into(), i32::MAX.into()).unwrap(),
    );
    let domain = StructuredIndexDomain {
        binders: vec![StructuredIndexBinder {
            provenance: rumoca_core::IndexBinderProvenance::Generated,
            id: 0,
            display_name: "i".to_string(),
            lower: 1,
            upper: 4,
            step: 1,
        }],
    };
    solve::TypedProgram::construct(profile, |builder| {
        builder.declare_slot(
            solve::SolveValueType::tensor(solve::SolveScalarType::real(profile), vec![3]).unwrap(),
            solve::SolveStorageClass::MethodLocal,
            solve::SolveSlotAccess::ReadWrite,
            span(0),
        )?;
        let condition = builder.constant(solve::SolveValue::boolean(true), span(1))?;
        builder.conditional(
            condition,
            &[],
            Vec::new(),
            span(2),
            |region, _, _| {
                let initial =
                    region.constant(solve::SolveValue::integer(profile, 0).unwrap(), span(3))?;
                let enabled = region.constant(solve::SolveValue::boolean(true), span(3))?;
                region.fold_while(
                    domain,
                    &[initial],
                    &[enabled],
                    span(4),
                    |region, _, captures, _, outputs| {
                        let flag = region.load(captures[0], span(5))?;
                        region.store(outputs[0], flag, span(5))
                    },
                    |region, carried, _, binders, outputs| {
                        let old = region.load(carried[0], span(6))?;
                        let index = region.load(binders[0], span(6))?;
                        let next =
                            region.binary(solve::SolveBinaryOperator::Add, old, index, span(6))?;
                        region.store(outputs[0], next, span(6))
                    },
                )?;
                Ok(())
            },
            |region, _, _| {
                region.constant(solve::SolveValue::boolean(false), span(7))?;
                Ok(())
            },
        )?;
        Ok(())
    })
    .unwrap()
}

fn declared(frame_members: serde_json::Value) -> String {
    let mut env = super::super::create_environment();
    let source = crate::templates::builtin_template_source("embedded-c-galec", "solve_c.jinja")
        .expect("the Solve C macros");
    env.add_template("galec-solve-c.jinja", source).unwrap();
    env.add_template(
        "frame",
        "{%- import \"galec-solve-c.jinja\" as solve_c -%}\
         {{- solve_c.members(owner, \"rumoca_galec_\") }}",
    )
    .unwrap();
    env.get_template("frame")
        .unwrap()
        .render(minijinja::context! {
            owner => minijinja::Value::from_serialize(
                serde_json::json!({ "frame_members": frame_members })
            ),
        })
        .unwrap()
}

/// Each issued member is declared once, in issued order, with its C element
/// type and extent; the name spells the regions that lead to its program
/// (`x<operation>_` and the region's letter) and then the member. The fold's
/// binder is a local of its scope, so the frame declares none.
#[test]
fn the_frame_declares_each_issued_member_under_its_dereferenced_name() {
    let issued = owner().frame_layout().unwrap();
    assert_eq!(
        declared(serde_json::to_value(issued.members()).unwrap()),
        "
    float rumoca_galec_s0[3];
    bool rumoca_galec_x1_tx2_done;
    bool rumoca_galec_x1_tx2_more[1];"
    );
}

/// The member kinds and regions the program above does not issue, written in
/// the issued form: an array register of its own, members below the false
/// arm, a fold's continuation and a fold's pass, and a staged carry (the sum
/// above is written in place).
#[test]
fn every_member_kind_and_region_has_a_name() {
    let members = serde_json::json!([
        {"path": [], "kind": "register", "register": 7, "element": "real64", "extent": 4},
        {"path": [{"operation": 3, "region": "otherwise"}, {"operation": 0, "region": "continuation"}],
         "kind": "fold_done", "operation": 5, "element": "boolean", "extent": null},
        {"path": [{"operation": 2, "region": "transition"}],
         "kind": "slot", "slot": 9, "element": "int64", "extent": 2},
        {"path": [{"operation": 1, "region": "if_true"}],
         "kind": "fold_staged", "operation": 2, "position": 0, "element": "int64", "extent": 1},
    ]);
    assert_eq!(
        declared(members),
        "
    double rumoca_galec_r7[4];
    bool rumoca_galec_x3_fx0_cx5_done;
    int64_t rumoca_galec_x2_ss9[2];
    int64_t rumoca_galec_x1_tx2_n0[1];"
    );
}
