use super::*;
use solve::{ProgramTensorViewAxis, SolveBinaryOperator as Binary};

#[derive(Clone, Copy, PartialEq)]
enum Scale {
    /// An input scalar `s`.
    Input,
    /// `A[i, c]`, an element of the updated row itself, read without a divide.
    UpdatedRow,
}

/// `A[i, :] := A[i, :] - s * A[j, :]`; `observe_pivot` also returns
/// `A[j, :]`, which gives that row view a second reader and keeps every
/// register stored.
fn row_update(table: &mut Builder, key: u64, scale_of: Scale, observe_pivot: bool) -> Owner {
    let math = table.arithmetic();
    let real = solve::SolveScalarType::real(math);
    let tensor = |shape: &[u32]| solve::SolveValueType::tensor(real, shape.to_vec()).unwrap();
    let integer = solve::SolveValueType::scalar(solve::SolveScalarType::integer(math));
    let input = vec![
        tensor(&[3, 4]),
        integer.clone(),
        integer.clone(),
        solve::SolveValueType::scalar(real),
        integer,
    ];
    let mut result = vec![solve::SolvePureCallOutput::result(tensor(&[3, 4]))];
    if observe_pivot {
        result.push(solve::SolvePureCallOutput::result(tensor(&[4])));
    }
    let at = span(1700);
    table.add_owner(identity(key), input, result, at, |b, inputs, outputs| {
        let matrix = b.load(inputs[0], at)?;
        let updated = b.load(inputs[1], at)?;
        let pivot = b.load(inputs[2], at)?;
        let scale = match scale_of {
            Scale::Input => b.load(inputs[3], at)?,
            Scale::UpdatedRow => {
                let column = b.load(inputs[4], at)?;
                b.project_element_dynamic(matrix, &[updated, column], at)?
            }
        };
        let row = |index| {
            [
                ProgramTensorViewAxis::Index(index),
                ProgramTensorViewAxis::Span {
                    origin: 0,
                    extent: 4,
                },
            ]
        };
        let target = b.project_view(matrix, &row(updated), at)?;
        let source = b.project_view(matrix, &row(pivot), at)?;
        let scaled = b.scale(source, scale, at)?;
        let value = b.binary(Binary::Subtract, target, scaled, at)?;
        let result = b.update_view(matrix, value, &row(updated), at)?;
        b.store(outputs[0], result, at)?;
        if observe_pivot {
            b.store(outputs[1], source, at)?;
        }
        Ok(())
    })
}

#[test]
fn fused_row_updates_match_stored_registers_and_checked_rows() {
    let arithmetic = solve::SolveArithmeticProfile::construct(
        solve::SolveRealFormat::Binary64,
        solve::SolveIntegerDomain::FULL,
    );
    let table = solve::SolvePureCallTable::construct(arithmetic, |table| {
        row_update(table, 1700, Scale::Input, false)?;
        row_update(table, 1701, Scale::Input, true)?;
        row_update(table, 1702, Scale::UpdatedRow, false)?;
        row_update(table, 1703, Scale::UpdatedRow, true)?;
        Ok(())
    })
    .unwrap();
    let families = PureCallFamilies::new(&table).unwrap();
    let mut env = crate::codegen::create_environment();
    env.add_template("row_update", EMIT).unwrap();
    let mut source = env
        .get_template("row_update")
        .unwrap()
        .render(minijinja::context! { table => families.owners_value() })
        .unwrap();
    // Only the owners whose pivot row has one reader read both rows at `k`.
    assert_eq!(source.matches("*4+0+k]").count(), 4);
    source.push_str(
        r#"
int main(void) {
    double matrix[]={0.1,0.2,0.3,0.4, 1e16,-3.0,5.5,7.25, -0.0,1.0,2.0,3.0};
    double updated=2.0, pivot=1.0, scale=1.0/3.0, column=1.0;
    const double* args[]={matrix,&updated,&pivot,&scale,&column};
    double fused[12], stored[16];
    /* Owners 0 and 2 fuse; 1 and 3 keep every register stored. */
#define SAME(FUSE, STORE) \
    for (int same=0; same<2; ++same) for (column=1.0; column<=4.0; column+=1.0) { \
        pivot = same ? 2.0 : 1.0; \
        assert(FUSE(args,fused,NULL)==0); \
        assert(STORE(args,stored,NULL)==0); \
        assert(memcmp(fused,stored,12*sizeof(double))==0); \
    } \
    pivot=4.0; column=1.0; \
    assert(FUSE(args,fused,NULL)==1); \
    assert(STORE(args,stored,NULL)==1);
    SAME(rumoca_scalar_pure_0, rumoca_scalar_pure_1)
    SAME(rumoca_scalar_pure_2, rumoca_scalar_pure_3)
    return 0;
}
"#,
    );
    for lane in [None, Some("-DRMC_CUDA_NUMERIC_LANE")] {
        let mut flags = vec!["-O2", "-ffp-contract=off", "-DRMC_FMI_CALL_REAL_BITS=64"];
        flags.extend(lane);
        super::super::assertion_carrier::compile_and_execute_with_flags(&source, &flags);
    }
}
