use super::*;

fn selected<'p>(
    body: &mut crate::TypedProgramBuilder<'p>,
    condition: crate::ProgramRegister<'p>,
    values: &[i64],
) -> Result<crate::ProgramRegister<'p>, crate::SolveProgramConstructionError> {
    let elements = values
        .iter()
        .map(|&v| body.constant(SolveValue::integer(profile(), v).unwrap(), span(5)))
        .collect::<Result<Vec<_>, _>>()?;
    let dims = vec![values.len() as u32];
    let left = body.construct_aggregate(&elements, dims.clone(), span(6))?;
    let right = body.construct_aggregate(&elements, dims, span(6))?;
    body.select(condition, left, right, span(6))
}

fn calls(starts: &[i64], columns: &[i64]) -> SolvePureCallTable {
    let vector = |n| SolveValueType::tensor(SolveScalarType::integer(profile()), vec![n]).unwrap();
    let a = vector(starts.len() as u32);
    let b = vector(columns.len() as u32);
    let result = || vec![SolvePureCallOutput::result(a.clone())];
    SolvePureCallTable::construct(profile(), |table| {
        let callee = table.add_owner(
            identity(1),
            vec![a.clone(), b.clone()],
            result(),
            span(1),
            |body, inputs, outputs| {
                let v = body.load(inputs[0], span(2))?;
                body.store(outputs[0], v, span(3))
            },
        )?;
        table.add_owner(
            identity(2),
            vec![b, SolveValueType::scalar(SolveScalarType::Boolean)],
            result(),
            span(4),
            |body, inputs, outputs| {
                let condition = body.load(inputs[1], span(4))?;
                let mut tensors = [
                    selected(body, condition, starts)?,
                    selected(body, condition, columns)?,
                ];
                let fixed = body.emit_call(callee, &tensors, span(7))?;
                let dynamic = body.load(inputs[0], span(8))?;
                tensors[1] = body.select(condition, tensors[1], dynamic, span(8))?;
                body.emit_call(callee, &tensors, span(9))?;
                body.store(outputs[0], fixed.registers()[0], span(10))
            },
        )?;
        Ok(())
    })
    .unwrap()
}

#[test]
fn only_literal_calls_with_complete_parent_prefixes_admit_schedules() {
    let table = calls(&[1, 2, 4, 6], &[1, 1, 2, 1, 3]);
    let body = table.owners()[1].body();
    let site = body
        .operations()
        .iter()
        .position(|op| op.provenance() == span(7))
        .unwrap();
    let schedule = body.call_ancestry(site, 0, 1).unwrap();
    assert_eq!(schedule.levels(), &[vec![0], vec![1, 2]]);
    assert_eq!(schedule.layout().row(2), (3..5, &[0, 2][..]));
    assert!(body.call_ancestry(site, 1, 0).is_none());
    assert!(body.call_ancestry(site, 0, 2).is_none());
    for (index, _) in body.operations().iter().enumerate() {
        assert_eq!(body.call_ancestry(index, 0, 1).is_some(), index == site);
    }
}

#[test]
fn invalid_offsets_indices_and_incomplete_paths_decline() {
    for (starts, columns) in [
        ([0, 2, 4, 6], [1, 1, 2, 1, 3]),
        ([1, 2, 4, 7], [1, 1, 2, 1, 3]),
        ([1, 5, 4, 6], [1, 1, 2, 1, 3]),
        ([1, 2, 4, 6], [1, 1, 2, 0, 3]),
        ([1, 2, 4, 6], [1, 1, 2, 2, 3]),
        ([1, 2, 4, 6], [1, 1, 2, 3, 3]),
        ([1, 2, 4, 6], [1, 1, 2, 3, 1]),
        ([1, 2, 4, 6], [1, 1, 2, 1, 4]),
    ] {
        let table = calls(&starts, &columns);
        let body = table.owners()[1].body();
        assert!((0..body.operations().len()).all(|i| body.call_ancestry(i, 0, 1).is_none()));
    }
}
