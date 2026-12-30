// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! A device entry can build its result privately while ordinary calls keep
//! nullable, commit-after-success publication.
use super::*;
use crate::SolveTemplateRenderer;

fn renderer(keep_base: bool) -> SolveTemplateRenderer {
    let real = solve::SolveScalarType::real(profile());
    let scalar = solve::SolveValueType::scalar(real);
    let patch = solve::SolveValueType::tensor(real, vec![2]).unwrap();
    let index = solve::SolveValueType::scalar(solve::SolveScalarType::integer(profile()));
    let mut results = vec![
        solve::SolvePureCallOutput::result(vector()),
        solve::SolvePureCallOutput::result(scalar.clone()),
    ];
    if keep_base {
        results.push(solve::SolvePureCallOutput::result(vector()));
    }
    let table = solve::SolvePureCallTable::construct(profile(), |table| {
        table.add_owner(
            identity(1),
            vec![scalar, patch, index],
            results,
            span(1),
            |b, input, output| {
                let at = span(2);
                let x = b.load(input[0], at)?;
                let replacement = b.load(input[1], at)?;
                let i = b.load(input[2], at)?;
                let base = b.fill(x, vec![3], at)?;
                let values = b.update_slice(base, replacement, vec![1], at)?;
                let selected = b.project_element_dynamic(values, &[i], at)?;
                b.store(output[0], values, at)?;
                b.store(output[1], selected, at)?;
                if let Some(&original) = output.get(2) {
                    b.store(original, base, at)?;
                }
                Ok(())
            },
        )?;
        Ok(())
    })
    .unwrap();
    let mut model = solve::SolveModel {
        pure_calls: table,
        ..Default::default()
    };
    let row = vec![
        solve::LinearOp::Const { dst: 0, value: 2.0 },
        solve::LinearOp::Const { dst: 1, value: 4.0 },
        solve::LinearOp::Const { dst: 2, value: 5.0 },
        solve::LinearOp::PureCall {
            dst_start: 3,
            input_starts: Box::new([0, 1, 0]),
            site: model.pure_calls.owners()[0].call_site(),
        },
        solve::LinearOp::StoreOutput { src: 6 },
    ];
    let block =
        solve::ScalarProgramBlock::with_output_indices(vec![row], vec![span(3)], vec![0]).unwrap();
    model.problem.continuous.derivative_rhs.nodes = vec![solve::ComputeNode::ScalarPrograms(block)];
    SolveTemplateRenderer::new_owned_model_with_lane_calls(model.into(), None, Default::default())
        .unwrap()
}

#[test]
fn device_update_requires_final_read_and_an_owned_destination() {
    let plan = r#"{{ typed_device_closure([0], [(0,[0])])[0].body.device_updates is defined }}"#;
    assert_eq!(renderer(false).render(plan).unwrap(), "true");
    assert_eq!(renderer(true).render(plan).unwrap(), "false");
}

#[test]
fn private_slots_reject_bad_roots_unissued_scalar_and_repeated_outputs() {
    let model = renderer(false);
    for query in [
        "{{typed_device_closure([],[(0,[0])])}}",
        "{{typed_device_closure([0],[(0,[0]),(0,[0])])}}",
        "{{typed_device_closure([0],[(0,[1])])}}",
        "{{typed_device_closure([0],[(0,[2])])}}",
        "{{typed_device_closure([0],[(0,[0,0])])}}",
    ] {
        assert!(model.render(query).is_err(), "{query}");
    }
}

#[test]
fn private_device_entries_reject_workspace_storage() {
    let result = renderer(false).render(
        r#"
{% from "fmi-typed-functions.jinja" import functions %}
{% set table={"owners":typed_device_closure([0],[(0,[0])]), "forwards_assertions":false, "observes_assertions":false} %}
{{ functions(table,device=true,workspace=true) }}
"#,
    );
    assert!(
        result
            .unwrap_err()
            .to_string()
            .contains("private device tensors")
    );
}

#[cfg(target_os = "linux")]
#[test]
fn private_device_and_nullable_staged_calls_share_one_checked_owner() {
    let code = renderer(false)
        .render(
            r#"
{% from "fmi-typed-functions.jinja" import functions, function_prototypes %}
{% set table={"owners":typed_device_closure([0],[(0,[0])]), "forwards_assertions":false, "observes_assertions":false} %}
{{ function_prototypes(table,device=true) }}
{{ functions(table,device=true) }}
int main(){
    double x=2, replacement[]={4,5}, result[]={-1,-1,-1}, value=-1;
    int64_t index=7;
    const void* in[]={&x, replacement, &index};
    void* out[]={result,&value};
    assert(rumoca_pure_0(in,out,nullptr)!=0);
    assert(result[0]==-1 && result[1]==-1 && result[2]==-1 && value==-1);
    index=2;
    assert(rumoca_pure_0<true>(in,out,nullptr)==0);
    assert(result[0]==2 && result[1]==4 && result[2]==5 && value==4);
    out[0]=nullptr;
    assert(rumoca_pure_0<true>(in,out,nullptr)!=0);
    assert(rumoca_pure_0(in,out,nullptr)==0);
    index=9;
    assert(rumoca_pure_0(in,out,nullptr)!=0);
}
"#,
        )
        .unwrap();
    run_device_code(&code);
}

#[cfg(target_os = "linux")]
pub(super) fn run_device_code(source: &str) {
    let code = [
        r#"
#include <assert.h>
#include <math.h>
#include <stdint.h>
#include <string.h>
#define __device__
#define __forceinline__ inline
#define __noinline__
#define RMC_NOINLINE inline
#define RMC_FMI_CALL_REAL_BITS 64
#define RMC_UNUSED __attribute__((unused))
struct ModelInstance;
"#,
        source,
    ]
    .concat();
    let dir = tempfile::tempdir().unwrap();
    let src = dir.path().join("device.cpp");
    let exe = dir.path().join("device");
    std::fs::write(&src, code).unwrap();
    let built = std::process::Command::new("c++")
        .args(["-std=c++17", "-O2", "-ffp-contract=off"])
        .arg(src)
        .arg("-o")
        .arg(&exe)
        .output()
        .unwrap();
    assert!(
        built.status.success(),
        "{}",
        String::from_utf8_lossy(&built.stderr)
    );
    assert!(std::process::Command::new(exe).status().unwrap().success());
}
