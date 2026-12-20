use std::num::NonZeroU64;

use rumoca_core::{
    IndexBinderProvenance, SourceId, Span, StructuredIndexBinder, StructuredIndexDomain,
};
use rumoca_ir_solve::{
    ProgramRegister, SolveArithmeticProfile, SolveProgramConstructionError, SolvePureCallIdentity,
    SolvePureCallOutput, SolveScalarType, SolveValue, SolveValueType, TypedProgramBuilder,
};

use super::*;

const PROFILE: SolveArithmeticProfile = SolveArithmeticProfile::BINARY64;

fn vector<'p>(
    builder: &mut TypedProgramBuilder<'p>,
    values: &[i64],
    at: Span,
) -> Result<ProgramRegister<'p>, SolveProgramConstructionError> {
    let elements = values
        .iter()
        .map(|&value| builder.constant(SolveValue::integer(PROFILE, value).unwrap(), at))
        .collect::<Result<Vec<_>, _>>()?;
    builder.construct_aggregate(&elements, vec![values.len() as u32], at)
}

fn table() -> SolvePureCallTable {
    let at = Span::from_offsets(SourceId::from_source_name("literal_call_inputs"), 1, 2);
    let integer = SolveScalarType::integer(PROFILE);
    let ends = SolveValueType::tensor(integer, vec![2]).unwrap();
    let columns = SolveValueType::tensor(integer, vec![3]).unwrap();
    let result = SolvePureCallOutput::result(ends.clone());
    let layout = vec![ends, columns];
    let identity = |id| SolvePureCallIdentity::issued(NonZeroU64::new(id).unwrap());
    SolvePureCallTable::construct(PROFILE, |table| {
        let leaf = table.add_owner(
            identity(1),
            layout.clone(),
            vec![result.clone()],
            at,
            |b, inputs, outputs| {
                let value = b.load(inputs[0], at)?;
                b.store(outputs[0], value, at)
            },
        )?;
        let parent = table.add_owner(
            identity(2),
            layout,
            vec![result.clone()],
            at,
            |b, inputs, outputs| {
                let ends = b.load(inputs[0], at)?;
                let columns = b.load(inputs[1], at)?;
                let domain = StructuredIndexDomain {
                    binders: vec![StructuredIndexBinder {
                        provenance: IndexBinderProvenance::Generated,
                        id: 0,
                        display_name: "i".into(),
                        lower: 1,
                        upper: 3,
                        step: 1,
                    }],
                };
                let values = b.fold(
                    domain,
                    &[ends],
                    &[ends, columns],
                    at,
                    |r, _, captures, _, out| {
                        let ends = r.load(captures[0], at)?;
                        let columns = r.load(captures[1], at)?;
                        let values = r.call(leaf, &[ends, columns], at)?;
                        r.store(out[0], values[0], at)
                    },
                )?;
                b.store(outputs[0], values[0], at)
            },
        )?;
        table.add_owner(
            identity(3),
            vec![],
            vec![result.clone()],
            at,
            |b, _, outputs| {
                let ends = vector(b, &[1, 3], at)?;
                let valid_columns = vector(b, &[1, 1, 2], at)?;
                let bad_columns = vector(b, &[1, 2, 2], at)?;
                let result = b.call(parent, &[ends, valid_columns], at)?;
                b.call(parent, &[ends, bad_columns], at)?;
                b.store(outputs[0], result[0], at)
            },
        )?;
        table.add_owner(identity(4), vec![], vec![result], at, |b, _, outputs| {
            let ends = vector(b, &[1, 3], at)?;
            b.store(outputs[0], ends, at)
        })?;
        Ok(())
    })
    .unwrap()
}

fn find(invocation: &LiteralCallInputs<'_>, matches: fn(&SolveOperation) -> bool) -> Vec<usize> {
    invocation
        .body
        .operations()
        .iter()
        .enumerate()
        .filter_map(|(index, node)| matches(node.operation()).then_some(index))
        .collect()
}

fn leaf<'a>(parent: &LiteralCallInputs<'a>) -> LiteralCallInputs<'a> {
    let folds = find(parent, |op| matches!(op, SolveOperation::Fold { .. }));
    let transition = parent
        .region(folds[0], LiteralInputRegion::FoldTransition)
        .unwrap();
    assert!(transition.input(0).is_none(), "the carried slot can change");
    let calls = find(&transition, |op| matches!(op, SolveOperation::Call { .. }));
    transition.call(calls[0]).unwrap()
}

#[test]
fn packed_tables_follow_exact_capture_path_and_refuse_detached_inputs() {
    let table = table();
    let root = LiteralCallInputs::entry(&table, table.owners()[2].id()).unwrap();
    let calls = find(&root, |op| matches!(op, SolveOperation::Call { .. }));
    let good = leaf(&root.call(calls[0]).unwrap());
    let bad = leaf(&root.call(calls[1]).unwrap());
    assert_eq!(good.site().0, bad.site().0);
    assert_eq!(good.input(0), Some(&[1, 3][..]));
    assert_eq!(good.input(1), Some(&[1, 1, 2][..]));
    assert_eq!(good.packed_ancestry(0, 1).unwrap().layout().rows(), 2);
    assert_eq!(bad.input(1), Some(&[1, 2, 2][..]));
    assert!(bad.packed_ancestry(0, 1).is_none());
    assert!(good.packed_ancestry(1, 0).is_none());

    let detached = LiteralCallInputs::entry(&table, table.owners()[1].id()).unwrap();
    let detached = leaf(&detached);
    assert!(detached.input(0).is_none());
    assert!(detached.input(1).is_none());
    assert!(detached.packed_ancestry(0, 1).is_none());
}

#[test]
fn scalar_row_ingress_traces_literals_and_refuses_runtime_storage() {
    use rumoca_ir_solve::LinearOp;
    let table = table();
    let mut row = vec![
        LinearOp::Const { dst: 0, value: 1.0 },
        LinearOp::Const { dst: 1, value: 3.0 },
        LinearOp::Move { dst: 2, src: 0 },
        LinearOp::Const { dst: 3, value: 1.0 },
        LinearOp::Const { dst: 4, value: 2.0 },
        LinearOp::PureCall {
            dst_start: 5,
            input_starts: vec![0, 2].into_boxed_slice(),
            site: table.owners()[1].call_site(),
        },
    ];
    let valid = LiteralCallInputs::scalar_call(&table, &row, 5).unwrap();
    assert!(leaf(&valid).packed_ancestry(0, 1).is_some());

    row[4] = LinearOp::LoadP { dst: 4, index: 0 };
    let dynamic = LiteralCallInputs::scalar_call(&table, &row, 5).unwrap();
    assert_eq!(dynamic.input(0), Some(&[1, 3][..]));
    assert!(dynamic.input(1).is_none());
    assert!(leaf(&dynamic).packed_ancestry(0, 1).is_none());

    row[4] = LinearOp::Const {
        dst: 4,
        value: -(i64::MIN as f64),
    };
    let overflow = LiteralCallInputs::scalar_call(&table, &row, 5).unwrap();
    assert!(overflow.input(1).is_none());
}

#[test]
fn scalar_row_ingress_proves_a_nullary_literal_result() {
    use rumoca_ir_solve::LinearOp;
    let table = table();
    let mut row = vec![
        LinearOp::PureCall {
            dst_start: 0,
            input_starts: Box::new([]),
            site: table.owners()[3].call_site(),
        },
        LinearOp::Const { dst: 2, value: 1.0 },
        LinearOp::Const { dst: 3, value: 1.0 },
        LinearOp::Const { dst: 4, value: 2.0 },
        LinearOp::PureCall {
            dst_start: 5,
            input_starts: Box::new([0, 2]),
            site: table.owners()[1].call_site(),
        },
    ];
    let valid = LiteralCallInputs::scalar_call(&table, &row, 4).unwrap();
    assert_eq!(valid.input(0), Some(&[1, 3][..]));

    if let LinearOp::PureCall { site, .. } = &mut row[0] {
        *site = table.owners()[2].call_site();
    }
    let computed = LiteralCallInputs::scalar_call(&table, &row, 4).unwrap();
    assert!(computed.input(0).is_none());
}
