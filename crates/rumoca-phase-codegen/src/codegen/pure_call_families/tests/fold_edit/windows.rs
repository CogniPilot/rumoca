use super::*;
use solve::ProgramTensorViewAxis;

/// `A[s:s+2, 2:4]`, read (`update = false`) or overwritten with `-A[s:s+2, 2:4]`.
fn window(table: &mut Builder, key: u64, update: bool) -> Owner {
    let math = table.arithmetic();
    let real = solve::SolveScalarType::real(math);
    let tensor = |shape: &[u32]| solve::SolveValueType::tensor(real, shape.to_vec()).unwrap();
    let integer = solve::SolveValueType::scalar(solve::SolveScalarType::integer(math));
    let input = vec![tensor(&[6, 5]), integer];
    let result = vec![solve::SolvePureCallOutput::result(if update {
        tensor(&[6, 5])
    } else {
        tensor(&[3, 3])
    })];
    let at = span(1710);
    table.add_owner(identity(key), input, result, at, |b, inputs, outputs| {
        let matrix = b.load(inputs[0], at)?;
        let start = b.load(inputs[1], at)?;
        let axes = [
            ProgramTensorViewAxis::Window { start, extent: 3 },
            ProgramTensorViewAxis::Span {
                origin: 1,
                extent: 3,
            },
        ];
        let tile = b.project_view(matrix, &axes, at)?;
        let value = if update {
            let negated = b.unary(solve::SolveUnaryOperator::Negate, tile, at)?;
            b.update_view(matrix, negated, &axes, at)?
        } else {
            tile
        };
        b.store(outputs[0], value, at)
    })
}

#[test]
fn runtime_windows_read_and_write_checked_blocks() {
    let arithmetic = solve::SolveArithmeticProfile::construct(
        solve::SolveRealFormat::Binary64,
        solve::SolveIntegerDomain::FULL,
    );
    let table = solve::SolvePureCallTable::construct(arithmetic, |table| {
        window(table, 1710, false)?;
        window(table, 1711, true)?;
        Ok(())
    })
    .unwrap();
    let families = PureCallFamilies::new(&table).unwrap();
    let mut env = crate::codegen::create_environment();
    env.add_template("windows", EMIT).unwrap();
    let mut source = env
        .get_template("windows")
        .unwrap()
        .render(minijinja::context! { table => families.owners_value() })
        .unwrap();
    // The window's start is checked against the last start that fits: 6 - 3 + 1.
    assert!(source.contains(">4) return 1;"), "{source}");
    source.push_str(
        r#"
int main(void) {
    double matrix[30], start;
    for (int i=0; i<30; ++i) matrix[i]=i;
    const double* args[]={matrix,&start};
    double tile[9], updated[30];
    for (start=1.0; start<=4.0; start+=1.0) {
        int s=(int)start-1;
        assert(rumoca_scalar_pure_0(args,tile,NULL)==0);
        assert(rumoca_scalar_pure_1(args,updated,NULL)==0);
        for (int i=0; i<3; ++i) for (int j=0; j<3; ++j)
            assert(tile[i*3+j]==matrix[(s+i)*5+1+j]);
        for (int i=0; i<6; ++i) for (int j=0; j<5; ++j) {
            int inside = i>=s && i<s+3 && j>=1 && j<4;
            assert(updated[i*5+j]==(inside ? -matrix[i*5+j] : matrix[i*5+j]));
        }
    }
    start=0.0;
    assert(rumoca_scalar_pure_0(args,tile,NULL)==1);
    assert(rumoca_scalar_pure_1(args,updated,NULL)==1);
    start=5.0;
    assert(rumoca_scalar_pure_0(args,tile,NULL)==1);
    assert(rumoca_scalar_pure_1(args,updated,NULL)==1);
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
