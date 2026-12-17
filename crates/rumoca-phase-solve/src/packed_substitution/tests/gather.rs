use rumoca_core::native_body::NativeBody;
use rumoca_ir_solve::{SolveIntegerDomain, SolveOperation};

use super::*;

const BINARY32: SolveArithmeticProfile =
    SolveArithmeticProfile::construct(SolveRealFormat::Binary32, SolveIntegerDomain::FULL);
const WORDS: [i64; 3] = [0, (1 << 32) + 1, 2 << 32];

fn table(words: &[i64], reverse: bool) -> SolvePureCallTable {
    let at = Span::from_offsets(SourceId::from_source_name("packedFmaGather"), 1, 10);
    let real = SolveScalarType::real(BINARY32);
    let integer = SolveScalarType::integer(BINARY32);
    let array = |kind, width| SolveValueType::tensor(kind, vec![width]).unwrap();
    let identity = |id| SolvePureCallIdentity::issued(NonZeroU64::new(id).unwrap());
    let inputs = vec![array(real, 3), array(real, 2)];
    let outputs = vec![SolvePureCallOutput::result(array(real, 2))];
    SolvePureCallTable::construct_with_forms(
        BINARY32,
        rumoca_ir_solve::SolvePureCallForms::Primal,
        |table| {
            let leaf = table.add_owner(
                identity(1),
                vec![
                    inputs[0].clone(),
                    array(integer, 3),
                    array(integer, 3),
                    inputs[1].clone(),
                ],
                outputs.clone(),
                at,
                |body, inputs, outputs| gather_body(body, inputs, outputs, reverse, at),
            )?;
            table.add_owner(identity(2), inputs, outputs, at, |body, inputs, outputs| {
                let matrix = body.load(inputs[0], at)?;
                let x = body.load(inputs[1], at)?;
                let starts = integer_vector(body, &[0, 2, 3], at)?;
                let layout = integer_vector(body, words, at)?;
                let result = body.call(leaf, &[matrix, starts, layout, x], at)?;
                body.store(outputs[0], result[0], at)
            })?;
            Ok(())
        },
    )
    .unwrap()
}

fn gather_body<'p>(
    body: &mut TypedProgramBuilder<'p>,
    inputs: &[rumoca_ir_solve::ProgramSlot<'p>],
    outputs: &[rumoca_ir_solve::ProgramSlot<'p>],
    reverse: bool,
    at: Span,
) -> Result<(), SolveProgramConstructionError> {
    let matrix = body.load(inputs[0], at)?;
    let x = body.load(inputs[3], at)?;
    let zero = body.constant(SolveValue::real(BINARY32, 0.0), at)?;
    let mut result = Vec::new();
    for terms in [[(0, 0), (1, 1)].as_slice(), &[(2, 0)]] {
        let mut value = zero;
        let mut terms = terms.to_vec();
        if reverse {
            terms.reverse();
        }
        for (address, axis) in terms {
            let coefficient = body.project_element(matrix, vec![address], at)?;
            let component = body.project_element(x, vec![axis], at)?;
            value = body.native(
                NativeBody::FusedMultiplyAdd,
                &[coefficient, component, value],
                at,
            )?[0];
        }
        result.push(value);
    }
    let vector = body.construct_aggregate(&result, vec![2], at)?;
    body.store(outputs[0], vector, at)
}

fn integer_vector<'p>(
    body: &mut TypedProgramBuilder<'p>,
    values: &[i64],
    at: Span,
) -> Result<ProgramRegister<'p>, SolveProgramConstructionError> {
    let cells = values
        .iter()
        .map(|&value| body.constant(SolveValue::integer(BINARY32, value).unwrap(), at))
        .collect::<Result<Vec<_>, _>>()?;
    body.construct_aggregate(&cells, vec![cells.len() as u32], at)
}

fn proves(table: &SolvePureCallTable) -> Result<PackedFmaGather, PackedSubstitutionRefusal> {
    let outer = LiteralCallInputs::entry(table, table.owners()[1].id()).unwrap();
    let call = outer
        .site()
        .1
        .operations()
        .iter()
        .position(|op| matches!(op.operation(), SolveOperation::Call { .. }))
        .unwrap();
    PackedFmaGather::prove(&outer.call(call).unwrap())
}

#[test]
fn packed_fma_gather_requires_the_entered_addresses_and_rounding_order() {
    let exact = table(&WORDS, false);
    assert!(proves(&exact).is_ok());
    let unknown = LiteralCallInputs::entry(&exact, exact.owners()[0].id()).unwrap();
    assert!(matches!(
        PackedFmaGather::prove(&unknown),
        Err(PackedSubstitutionRefusal::Layout)
    ));
    assert!(matches!(
        proves(&table(&WORDS, true)),
        Err(PackedSubstitutionRefusal::Result)
    ));
    assert!(matches!(
        proves(&table(&[0, WORDS[1], 3 << 32], false)),
        Err(PackedSubstitutionRefusal::Layout)
    ));
    assert!(matches!(
        proves(&table(&[0, WORDS[1], WORDS[0]], false)),
        Err(PackedSubstitutionRefusal::Result)
    ));
}
