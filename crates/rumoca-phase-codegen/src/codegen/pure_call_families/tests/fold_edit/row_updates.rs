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

/// One step of a directional elimination: `A[i, :] := A[i, :] - s * A[j, :]`
/// and its tangent `dA[i, :] := dA[i, :] - (s * dA[j, :] + ds * A[j, :])`,
/// issued as a forward lowering without common subexpressions issues them:
/// the tangent projects the pivot row of `A` again, and the update of `A`
/// comes first.
/// `observe_pivot` also returns `A[j, :]`, which keeps every register stored.
fn paired_row_update(table: &mut Builder, key: u64, observe_pivot: bool) -> Owner {
    let math = table.arithmetic();
    let real = solve::SolveScalarType::real(math);
    let tensor = |shape: &[u32]| solve::SolveValueType::tensor(real, shape.to_vec()).unwrap();
    let integer = solve::SolveValueType::scalar(solve::SolveScalarType::integer(math));
    let scalar = solve::SolveValueType::scalar(real);
    let input = vec![
        tensor(&[3, 4]),
        tensor(&[3, 4]),
        integer.clone(),
        integer,
        scalar.clone(),
        scalar,
    ];
    let mut result = vec![
        solve::SolvePureCallOutput::result(tensor(&[3, 4])),
        solve::SolvePureCallOutput::result(tensor(&[3, 4])),
    ];
    if observe_pivot {
        result.push(solve::SolvePureCallOutput::result(tensor(&[4])));
    }
    let at = span(1710);
    table.add_owner(identity(key), input, result, at, |b, inputs, outputs| {
        let matrix = b.load(inputs[0], at)?;
        let tangent = b.load(inputs[1], at)?;
        let updated = b.load(inputs[2], at)?;
        let pivot = b.load(inputs[3], at)?;
        let scale = b.load(inputs[4], at)?;
        let scale_tangent = b.load(inputs[5], at)?;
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
        let target_tangent = b.project_view(tangent, &row(updated), at)?;
        let source = b.project_view(matrix, &row(pivot), at)?;
        let source_tangent = b.project_view(tangent, &row(pivot), at)?;
        let source_again = b.project_view(matrix, &row(pivot), at)?;
        let scaled = b.scale(source, scale, at)?;
        let scaled_tangent = b.scale(source_tangent, scale, at)?;
        let carried = b.scale(source_again, scale_tangent, at)?;
        let change = b.binary(Binary::Add, scaled_tangent, carried, at)?;
        let value = b.binary(Binary::Subtract, target, scaled, at)?;
        let value_tangent = b.binary(Binary::Subtract, target_tangent, change, at)?;
        let result = b.update_view(matrix, value, &row(updated), at)?;
        let result_tangent = b.update_view(tangent, value_tangent, &row(updated), at)?;
        b.store(outputs[0], result, at)?;
        b.store(outputs[1], result_tangent, at)?;
        if observe_pivot {
            b.store(outputs[2], source, at)?;
        }
        Ok(())
    })
}

#[test]
fn paired_row_updates_share_one_loop_and_match_stored_registers() {
    let arithmetic = solve::SolveArithmeticProfile::construct(
        solve::SolveRealFormat::Binary64,
        solve::SolveIntegerDomain::FULL,
    );
    let table = solve::SolvePureCallTable::construct(arithmetic, |table| {
        paired_row_update(table, 1710, false)?;
        paired_row_update(table, 1711, true)?;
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
    // The fused owner's one local is the tangent row's value: its update
    // reads it after the update of `A`, so it reads `A` before that update
    // writes. The stored owner keeps every register.
    assert_eq!(source.matches("const double l").count(), 1, "{source}");
    source.push_str(
        r#"
int main(void) {
    double matrix[]={0.1,0.2,0.3,0.4, 1e16,-3.0,5.5,7.25, -0.0,1.0,2.0,3.0};
    double tangent[]={1.5,-2.0,0.25,3.0, 0.5,1e-3,-7.0,2.0, 4.0,-0.5,0.0,1.0};
    double updated=2.0, pivot=1.0, scale=1.0/3.0, scale_tangent=-0.7;
    const double* args[]={matrix,tangent,&updated,&pivot,&scale,&scale_tangent};
    double fused[24], stored[28];
    /* A pivot row equal to the updated row reads each element before it is written. */
    for (int same=0; same<2; ++same) for (updated=1.0; updated<=3.0; updated+=1.0) {
        pivot = same ? updated : (updated == 1.0 ? 3.0 : 1.0);
        assert(rumoca_scalar_pure_0(args,fused,NULL)==0);
        assert(rumoca_scalar_pure_1(args,stored,NULL)==0);
        assert(memcmp(fused,stored,24*sizeof(double))==0);
    }
    updated=2.0; pivot=4.0;
    assert(rumoca_scalar_pure_0(args,fused,NULL)==1);
    assert(rumoca_scalar_pure_1(args,stored,NULL)==1);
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

/// [`paired_row_update`] as the pass of a fold over every row `i`, with `A`
/// and `dA` carried, so each pass updates both in place and one pass updates
/// the pivot row itself.
fn carried_row_updates(table: &mut Builder, key: u64) -> Owner {
    let math = table.arithmetic();
    let real = solve::SolveScalarType::real(math);
    let matrix = solve::SolveValueType::tensor(real, vec![3, 4]).unwrap();
    let integer = solve::SolveValueType::scalar(solve::SolveScalarType::integer(math));
    let scalar = solve::SolveValueType::scalar(real);
    let input = vec![
        matrix.clone(),
        matrix.clone(),
        integer,
        scalar.clone(),
        scalar,
    ];
    let result = vec![
        solve::SolvePureCallOutput::result(matrix.clone()),
        solve::SolvePureCallOutput::result(matrix),
    ];
    let at = span(1720);
    table.add_owner(identity(key), input, result, at, |b, inputs, outputs| {
        let initial = [b.load(inputs[0], at)?, b.load(inputs[1], at)?];
        let captures = [
            b.load(inputs[2], at)?,
            b.load(inputs[3], at)?,
            b.load(inputs[4], at)?,
        ];
        let results = b.fold(
            super::direct::domain(1, 3),
            &initial,
            &captures,
            at,
            |b, carried, captures, binders, out| {
                let matrix = b.load(carried[0], at)?;
                let tangent = b.load(carried[1], at)?;
                let pivot = b.load(captures[0], at)?;
                let scale = b.load(captures[1], at)?;
                let scale_tangent = b.load(captures[2], at)?;
                let updated = b.load(binders[0], at)?;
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
                let target_tangent = b.project_view(tangent, &row(updated), at)?;
                let source = b.project_view(matrix, &row(pivot), at)?;
                let source_tangent = b.project_view(tangent, &row(pivot), at)?;
                let source_again = b.project_view(matrix, &row(pivot), at)?;
                let scaled = b.scale(source, scale, at)?;
                let scaled_tangent = b.scale(source_tangent, scale, at)?;
                let carried_change = b.scale(source_again, scale_tangent, at)?;
                let change = b.binary(Binary::Add, scaled_tangent, carried_change, at)?;
                let value = b.binary(Binary::Subtract, target, scaled, at)?;
                let value_tangent = b.binary(Binary::Subtract, target_tangent, change, at)?;
                let next = b.update_view(matrix, value, &row(updated), at)?;
                let next_tangent = b.update_view(tangent, value_tangent, &row(updated), at)?;
                b.store(out[0], next, at)?;
                b.store(out[1], next_tangent, at)
            },
        )?;
        b.store(outputs[0], results[0], at)?;
        b.store(outputs[1], results[1], at)
    })
}

#[test]
fn carried_paired_row_updates_read_the_pivot_row_before_writing_it() {
    let arithmetic = solve::SolveArithmeticProfile::construct(
        solve::SolveRealFormat::Binary64,
        solve::SolveIntegerDomain::FULL,
    );
    let table = solve::SolvePureCallTable::construct(arithmetic, |table| {
        carried_row_updates(table, 1720)?;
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
    assert_eq!(source.matches("const double l").count(), 1, "{source}");
    source.push_str(
        r#"
/* The program's order: copy every row, then write A, then write dA. */
static void reference(double* a, double* d, int pivot, double s, double ds) {
    for (int i=0; i<3; ++i) {
        double ai[4], di[4], ap[4], dp[4], again[4];
        for (int k=0; k<4; ++k) { ai[k]=a[i*4+k]; di[k]=d[i*4+k]; ap[k]=a[(pivot-1)*4+k]; dp[k]=d[(pivot-1)*4+k]; again[k]=ap[k]; }
        for (int k=0; k<4; ++k) a[i*4+k]=ai[k]-ap[k]*s;
        for (int k=0; k<4; ++k) d[i*4+k]=di[k]-(dp[k]*s+again[k]*ds);
    }
}
int main(void) {
    for (double pivot=1.0; pivot<=3.0; pivot+=1.0) {
        double matrix[]={0.1,0.2,0.3,0.4, 1e16,-3.0,5.5,7.25, -0.0,1.0,2.0,3.0};
        double tangent[]={1.5,-2.0,0.25,3.0, 0.5,1e-3,-7.0,2.0, 4.0,-0.5,0.0,1.0};
        double scale=1.0/3.0, scale_tangent=-0.7;
        const double* args[]={matrix,tangent,&pivot,&scale,&scale_tangent};
        double fused[24];
        assert(rumoca_scalar_pure_0(args,fused,NULL)==0);
        reference(matrix,tangent,(int)pivot,scale,scale_tangent);
        assert(memcmp(fused,matrix,12*sizeof(double))==0);
        assert(memcmp(fused+12,tangent,12*sizeof(double))==0);
    }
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

/// A fold whose pass writes `B[i, :] := A[i, :] * A[i, c]`: the carry `B`
/// leaves the pass as one row, and the row's value is a fused row update.
fn scaled_rows(table: &mut Builder, key: u64) -> Owner {
    let math = table.arithmetic();
    let real = solve::SolveScalarType::real(math);
    let matrix = solve::SolveValueType::tensor(real, vec![4, 4]).unwrap();
    let integer = solve::SolveValueType::scalar(solve::SolveScalarType::integer(math));
    let input = vec![matrix.clone(), matrix.clone(), integer];
    let result = vec![solve::SolvePureCallOutput::result(matrix)];
    let at = span(1730);
    table.add_owner(identity(key), input, result, at, |b, inputs, outputs| {
        let initial = [b.load(inputs[1], at)?];
        let captures = [b.load(inputs[0], at)?, b.load(inputs[2], at)?];
        let results = b.fold(
            super::direct::domain(1, 4),
            &initial,
            &captures,
            at,
            |b, carried, captures, binders, out| {
                let rows = b.load(carried[0], at)?;
                let source = b.load(captures[0], at)?;
                let column = b.load(captures[1], at)?;
                let updated = b.load(binders[0], at)?;
                let row = [
                    ProgramTensorViewAxis::Index(updated),
                    ProgramTensorViewAxis::Span {
                        origin: 0,
                        extent: 4,
                    },
                ];
                let scale = b.project_element_dynamic(source, &[updated, column], at)?;
                let source_row = b.project_view(source, &row, at)?;
                let value = b.scale(source_row, scale, at)?;
                let next = b.update_view(rows, value, &row, at)?;
                b.store(out[0], next, at)
            },
        )?;
        b.store(outputs[0], results[0], at)
    })
}

#[test]
fn a_fused_row_a_fold_returns_as_its_edit_is_written_into_it() {
    let arithmetic = solve::SolveArithmeticProfile::construct(
        solve::SolveRealFormat::Binary64,
        solve::SolveIntegerDomain::FULL,
    );
    let table = solve::SolvePureCallTable::construct(arithmetic, |table| {
        scaled_rows(table, 1730)?;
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
    // The row stays fused, and its edit takes the loop's element, not a
    // span copied from the value register the loop never stores.
    assert!(!source.contains("RmcFoldSpan* delta"), "{source}");
    assert_eq!(
        source.matches("const double element=").count(),
        1,
        "{source}"
    );
    source.push_str(
        r#"
int main(void) {
    for (double column=1.0; column<=4.0; column+=1.0) {
        double a[]={0.1,0.2,0.3,0.4, 1e16,-3.0,5.5,7.25, -0.0,1.0,2.0,3.0, 0.5,-0.25,1e-3,9.0};
        double b[16];
        for (int k=0; k<16; ++k) b[k]=-1.0-k;
        const double* args[]={a,b,&column};
        double result[16], expected[16];
        assert(rumoca_scalar_pure_0(args,result,NULL)==0);
        for (int i=0; i<4; ++i) for (int k=0; k<4; ++k)
            expected[i*4+k]=a[i*4+k]*a[i*4+(int)column-1];
        assert(memcmp(result,expected,16*sizeof(double))==0);
    }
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
