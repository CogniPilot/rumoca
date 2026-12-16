use super::*;

fn guarded_update(table: &mut Builder) -> Owner {
    let vector = vector();
    let integer = solve::SolveValueType::scalar(solve::SolveScalarType::integer(profile()));
    let boolean = solve::SolveValueType::scalar(solve::SolveScalarType::Boolean);
    let at = span(1800);
    let domain = rumoca_core::StructuredIndexDomain {
        binders: vec![rumoca_core::StructuredIndexBinder {
            provenance: rumoca_core::IndexBinderProvenance::Generated,
            id: 0,
            display_name: "i".into(),
            lower: 1,
            upper: 5,
            step: 1,
        }],
    };
    table.add_owner(
        identity(1800),
        vec![vector.clone(), integer, boolean],
        vec![solve::SolvePureCallOutput::result(vector.clone())],
        at,
        |b, inputs, outputs| {
            let original = b.load(inputs[0], at)?;
            let bound = b.load(inputs[1], at)?;
            let choose_new = b.load(inputs[2], at)?;
            let folded = b.fold_while(
                domain,
                &[original],
                &[bound],
                at,
                |r, _, captures, binders, out| {
                    let index = r.load(binders[0], at)?;
                    let bound = r.load(captures[0], at)?;
                    let more = r.compare(solve::SolveCompareOperator::Less, index, bound, at)?;
                    r.store(out[0], more, at)
                },
                |r, carry, _, binders, out| {
                    let array = r.load(carry[0], at)?;
                    let index = r.load(binders[0], at)?;
                    let value = r.constant(solve::SolveValue::real(profile(), -1.0), at)?;
                    let next = r.update_element(array, value, &[index], at)?;
                    r.store(out[0], next, at)
                },
            )?[0];
            let selected = b.conditional(
                choose_new,
                &[folded, original],
                vec![vector],
                at,
                |r, inputs, out| {
                    let array = r.load(inputs[0], at)?;
                    r.store(out[0], array, at)
                },
                |r, inputs, out| {
                    let array = r.load(inputs[1], at)?;
                    r.store(out[0], array, at)
                },
            )?[0];
            b.store(outputs[0], selected, at)
        },
    )
}

#[test]
fn deferred_seed_keeps_the_empty_result_and_materializes_before_edits() {
    let table = solve::SolvePureCallTable::construct(profile(), |table| {
        guarded_update(table)?;
        Ok(())
    })
    .unwrap();
    let mut families = PureCallFamilies::new(&table).unwrap();
    let frames = families
        .link_demands(&table, [], Default::default())
        .unwrap();
    let workspace_bytes = table.host_workspace_bytes(&frames).unwrap();
    assert!(workspace_bytes > 0);
    check_generated_seed(&families, 0);
    check_generated_seed(&families, workspace_bytes);
}

fn check_generated_seed(families: &PureCallFamilies, workspace_bytes: usize) {
    let mut env = crate::codegen::create_environment();
    let emit = EMIT.replace(
        "{{ functions(table) }}",
        "{{ functions(table, workspace=workspace) }}",
    );
    let emit = if workspace_bytes == 0 {
        emit
    } else {
        format!("#define RMC_TYPED_WORKSPACE_OFFSET 0\n{emit}")
    };
    env.add_template("deferred_seed", &emit).unwrap();
    let mut source = env
        .get_template("deferred_seed")
        .unwrap()
        .render(minijinja::context! {
            table => families.owners_value(),
            workspace => workspace_bytes > 0,
            fmi => serde_json::json!({ "local_tensor_bytes": 0 }),
        })
        .unwrap();
    assert!(source.contains("memcpy(carry"), "{source}");
    if workspace_bytes > 0 {
        assert!(source.contains("#define carry") && source.contains("#undef carry"));
        source.push_str(&format!(
            "\n_Alignas(64) static unsigned char workspace[{workspace_bytes}];\n\
             #define evaluate(args, out) rumoca_scalar_pure_0(args,out,NULL,workspace)\n"
        ));
    } else {
        source.push_str("\n#define evaluate(args, out) rumoca_scalar_pure_0(args,out,NULL)\n");
    }
    source.push_str(
        r#"
int main(void) {
    double original[]={2,3,5}, saved[]={2,3,5}, out[3];
    double bound=1, choose_new=1;
    const double *args[]={original,&bound,&choose_new};
    assert(evaluate(args,out)==0);
    assert(memcmp(out,saved,sizeof(out))==0);
    bound=3;
    assert(evaluate(args,out)==0);
    assert(out[0]==-1 && out[1]==-1 && out[2]==5);
    choose_new=0;
    assert(evaluate(args,out)==0);
    assert(memcmp(out,saved,sizeof(out))==0);
    choose_new=1;
    bound=5;
    assert(evaluate(args,out)==1);
    assert(memcmp(out,saved,sizeof(out))==0);
    assert(memcmp(original,saved,sizeof(original))==0);
    return 0;
}
"#,
    );
    super::super::assertion_carrier::compile_and_execute_with_flags(
        &source,
        &["-O2", "-Wrestrict"],
    );
}
