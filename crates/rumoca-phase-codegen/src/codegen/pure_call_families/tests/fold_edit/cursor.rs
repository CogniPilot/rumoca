use super::*;
use solve::{SolveBinaryOperator as Binary, SolveCompareOperator as Compare};

fn cursor_fold(table: &mut Builder, key: u64, stride: i64, upper: i64) -> Owner {
    let real = solve::SolveScalarType::real(profile());
    let vector = solve::SolveValueType::tensor(real, vec![4]).unwrap();
    let int = solve::SolveValueType::scalar(solve::SolveScalarType::integer(profile()));
    let domain = rumoca_core::StructuredIndexDomain {
        binders: vec![rumoca_core::StructuredIndexBinder {
            provenance: rumoca_core::IndexBinderProvenance::Generated,
            id: 0,
            display_name: "pass".into(),
            lower: 1,
            upper,
            step: 1,
        }],
    };
    let at = span(1700);
    table.add_owner(
        identity(key),
        vec![vector.clone(), int.clone(), int.clone(), int],
        vec![solve::SolvePureCallOutput::result(vector)],
        at,
        |b, inputs, outputs| {
            let array = b.load(inputs[0], at)?;
            let first = b.load(inputs[1], at)?;
            let second = b.load(inputs[2], at)?;
            let end = b.load(inputs[3], at)?;
            let values = b.fold_while(
                domain,
                &[array, first, second],
                &[end],
                at,
                |r, carried, captures, _, out| {
                    let index = r.load(carried[1], at)?;
                    let bound = r.load(captures[0], at)?;
                    let test = r.compare(Compare::Less, index, bound, at)?;
                    r.store(out[0], test, at)
                },
                |r, carried, _, _, out| {
                    let array = r.load(carried[0], at)?;
                    let i = r.load(carried[1], at)?;
                    let j = r.load(carried[2], at)?;
                    let x = r.project_element_dynamic(array, &[j], at)?;
                    let next = r.update_element(array, x, &[i], at)?;
                    let one = r.constant(solve::SolveValue::integer(profile(), 1).unwrap(), at)?;
                    let step =
                        r.constant(solve::SolveValue::integer(profile(), stride).unwrap(), at)?;
                    let ii = r.binary(Binary::Add, i, one, at)?;
                    let jj = r.binary(Binary::Add, j, step, at)?;
                    r.store(out[0], next, at)?;
                    r.store(out[1], ii, at)?;
                    r.store(out[2], jj, at)
                },
            )?;
            b.store(outputs[0], values[0], at)
        },
    )
}

#[test]
fn cuda_can_keep_long_early_exit_folds_compact() {
    let table = solve::SolvePureCallTable::construct(profile(), |table| {
        cursor_fold(table, 1700, 2, 31)?;
        cursor_fold(table, 1701, 2, 32)?;
        Ok(())
    })
    .unwrap();
    let families = PureCallFamilies::new(&table).unwrap();
    let env = crate::codegen::create_environment();
    for device in ["false", "'host_unit'", "true"] {
        let source = env
            .render_str(
                &EMIT.replace(
                    "functions(table)",
                    &format!("functions(table, device={device})"),
                ),
                minijinja::context! { table => families.owners_value() },
            )
            .unwrap();
        let marker = "#ifdef RMC_CUDA_KEEP_LONG_FOLDS\n#pragma unroll 1\n#endif\n";
        let mut guarded = source.split(marker).skip(1).peekable();
        assert_eq!(guarded.peek().is_some(), device == "true");
        for body in guarded {
            assert!(
                body.starts_with("for (; b0[0] < INT64_C(33) && !fold_done;"),
                "{:.120}",
                body
            );
        }
    }
}

#[test]
fn checked_span_preserves_overlap_capacity_empty_and_faults() {
    let table = solve::SolvePureCallTable::construct(profile(), |table| {
        cursor_fold(table, 1700, 1, 3)?;
        cursor_fold(table, 1701, 2, 3)?;
        Ok(())
    })
    .unwrap();
    // With unit strides the limit counts the cursor i, which each pass
    // advances. A stride of 2 is not a cursor span, so that fold has no limit.
    let limit = |owner: usize| {
        let body = table.owners()[owner].body();
        let fold = body
            .operations()
            .iter()
            .position(|op| matches!(op.operation(), solve::SolveOperation::Fold { .. }))
            .unwrap();
        let plan = body.print_plan();
        (plan.has_fold_limit(fold), plan.has_cursor_limit(fold))
    };
    assert_eq!((limit(0), limit(1)), ((true, true), (false, false)));
    let families = PureCallFamilies::new(&table).unwrap();
    let mut env = crate::codegen::create_environment();
    env.add_template("cursor", EMIT).unwrap();
    let mut source = env
        .get_template("cursor")
        .unwrap()
        .render(minijinja::context! {table => families.owners_value()})
        .unwrap();
    assert_eq!(source.matches("int64_t fold_count=0;").count(), 1);
    source.push_str(
        r#"
int main(void) {
    double v[]={2,3,5,7}, out[4], i=2, j=1, end=100;
    const double *args[]={v,&i,&j,&end};
    assert(rumoca_scalar_pure_0(args,out,NULL)==0);
    for(int k=0;k<4;k++)assert(out[k]==2);
    i=1; j=4; end=3;
    assert(rumoca_scalar_pure_0(args,out,NULL)==1);
    for(int k=0;k<4;k++)assert(out[k]==2);
    i=-0x1p63; j=0; end=i;
    assert(rumoca_scalar_pure_0(args,out,NULL)==0 && !memcmp(v,out,sizeof(v)));
    end=1;
    assert(rumoca_scalar_pure_0(args,out,NULL)==1);
    i=1; j=0; end=2;
    assert(rumoca_scalar_pure_0(args,out,NULL)==1);
    i=1; j=2; end=4;
    assert(rumoca_scalar_pure_1(args,out,NULL)==1);
    assert(rumoca_scalar_pure_0(args,out,NULL)==0);
    assert(out[0]==3 && out[1]==5 && out[2]==7 && out[3]==7);
    for (int stride=1; stride<=2; ++stride)
    for (int a=-1; a<=6; ++a)
    for (int b=-1; b<=6; ++b)
    for (int stop=-1; stop<=7; ++stop) {
        double ref[4];
        memcpy(ref,v,sizeof(v));
        int status=0;
        for (int n=0; n<3 && a+n<stop; ++n) {
            int src=b+stride*n, dst=a+n;
            if (src<1 || src>4 || dst<1 || dst>4) { status=1; break; }
            ref[dst-1]=ref[src-1];
        }
        i=a; j=b; end=stop;
        memcpy(out,v,sizeof(v));
        int actual=stride==1 ? rumoca_scalar_pure_0(args,out,NULL)
                             : rumoca_scalar_pure_1(args,out,NULL);
        assert(actual==status);
        assert(!memcmp(out,status?v:ref,sizeof(v)));
    }
    return 0;
}
"#,
    );
    super::super::assertion_carrier::compile_and_execute_with_flags(
        &source,
        &["-O2", "-Wrestrict"],
    );
}
