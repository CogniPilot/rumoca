//! SOLVE-C147: an entered call that only moves input cells.

use rumoca_ir_solve::{SolveIntegerDomain, SolveOperation};

use super::*;
use crate::packed_substitution::LiteralGather;

const BINARY32: SolveArithmeticProfile =
    SolveArithmeticProfile::construct(SolveRealFormat::Binary32, SolveIntegerDomain::FULL);

#[derive(Clone, Copy)]
enum Flip {
    Literal(bool),
    Runtime,
}

/// `out = flip ? {s[t[2]], s[t[1]]} : {s[t[1]], s[t[2]]}`, optionally
/// adding the two cells; the caller passes the literal table `{3, 1}`.
fn table(flip: Flip, add: bool) -> SolvePureCallTable {
    let at = Span::from_offsets(SourceId::from_source_name("literalGather"), 1, 10);
    let real = SolveScalarType::real(BINARY32);
    let integer = SolveScalarType::integer(BINARY32);
    let array = |kind, width| SolveValueType::tensor(kind, vec![width]).unwrap();
    let boolean = SolveValueType::scalar(SolveScalarType::Boolean);
    let identity = |id| SolvePureCallIdentity::issued(NonZeroU64::new(id).unwrap());
    let outputs = vec![SolvePureCallOutput::result(array(real, 2))];
    SolvePureCallTable::construct_with_forms(
        BINARY32,
        rumoca_ir_solve::SolvePureCallForms::Primal,
        |table| {
            let leaf = table.add_owner(
                identity(1),
                vec![array(real, 3), array(integer, 2), boolean.clone()],
                outputs.clone(),
                at,
                |body, inputs, outputs| {
                    let source = body.load(inputs[0], at)?;
                    let indices = body.load(inputs[1], at)?;
                    let flip = body.load(inputs[2], at)?;
                    let mut cells = Vec::new();
                    for position in 0..2 {
                        let index = body.project_element(indices, vec![position], at)?;
                        cells.push(body.project_element_dynamic(source, &[index], at)?);
                    }
                    let (first, second) = (cells[0], cells[1]);
                    let first = if add {
                        body.binary(Binary::Add, first, second, at)?
                    } else {
                        first
                    };
                    let one = body.select(flip, second, first, at)?;
                    let two = body.select(flip, first, second, at)?;
                    let result = body.construct_aggregate(&[one, two], vec![2], at)?;
                    body.store(outputs[0], result, at)
                },
            )?;
            table.add_owner(
                identity(2),
                vec![array(real, 3), boolean],
                outputs,
                at,
                |body, inputs, outputs| {
                    let source = body.load(inputs[0], at)?;
                    let flip = match flip {
                        Flip::Literal(value) => body.constant(SolveValue::boolean(value), at)?,
                        Flip::Runtime => body.load(inputs[1], at)?,
                    };
                    let cells = [3, 1].map(|value| {
                        body.constant(SolveValue::integer(BINARY32, value).unwrap(), at)
                    });
                    let cells = cells.into_iter().collect::<Result<Vec<_>, _>>()?;
                    let indices = body.construct_aggregate(&cells, vec![2], at)?;
                    let result = body.call(leaf, &[source, indices, flip], at)?;
                    body.store(outputs[0], result[0], at)
                },
            )?;
            Ok(())
        },
    )
    .unwrap()
}

fn prove(table: &SolvePureCallTable) -> Result<LiteralGather, PackedSubstitutionRefusal> {
    let outer = LiteralCallInputs::entry(table, table.owners()[1].id()).unwrap();
    let call = outer
        .site()
        .1
        .operations()
        .iter()
        .position(|op| matches!(op.operation(), SolveOperation::Call { .. }))
        .unwrap();
    LiteralGather::prove(&outer.call(call).unwrap())
}

fn addresses(proof: &LiteralGather) -> Vec<usize> {
    let plan = serde_json::to_value(proof).unwrap();
    serde_json::from_value(plan["tables"][0]["values"].clone()).unwrap()
}

#[test]
fn literal_tables_and_booleans_admit_a_cell_gather() {
    let plain = prove(&table(Flip::Literal(false), false)).unwrap();
    assert_eq!(addresses(&plain), [2, 0]);
    let flipped = prove(&table(Flip::Literal(true), false)).unwrap();
    assert_eq!(addresses(&flipped), [0, 2]);
}

#[test]
fn arithmetic_or_an_unknown_boolean_refuses_the_gather() {
    assert!(matches!(
        prove(&table(Flip::Literal(false), true)),
        Err(PackedSubstitutionRefusal::Result)
    ));
    assert!(matches!(
        prove(&table(Flip::Runtime, false)),
        Err(PackedSubstitutionRefusal::Layout)
    ));
}
