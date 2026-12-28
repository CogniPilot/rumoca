//! Inlined reverse sweeps preserve the versions on each side of a slot write.
use super::*;

pub(super) fn snapshots() -> SolvePureCallTable {
    let ty = real_type(&[64]);
    let outputs = || {
        vec![
            SolvePureCallOutput::result(ty.clone()),
            SolvePureCallOutput::result(ty.clone()),
        ]
    };
    SolvePureCallTable::construct(profile(SolveRealFormat::Binary64), |table| {
        let child = table.add_owner(
            identity(1800),
            vec![ty.clone()],
            outputs(),
            span(1800),
            |b, inputs, outputs| {
                let local = b.declare_slot(
                    ty.clone(),
                    SolveStorageClass::MethodLocal,
                    SolveSlotAccess::ReadWrite,
                    span(1801),
                )?;
                let argument = b.load(inputs[0], span(1802))?;
                b.store(local, argument, span(1803))?;
                let old = b.load(local, span(1804))?;
                let x = b.project_element(old, vec![2], span(1805))?;
                let square = b.binary(SolveBinaryOperator::Multiply, x, x, span(1806))?;
                let index = integer(b, 1, 1807);
                let changed = b.update_element(old, square, &[index], span(1808))?;
                b.store(local, changed, span(1809))?;
                let fresh = b.load(local, span(1810))?;
                b.store(outputs[0], fresh, span(1811))?;
                b.store(outputs[1], old, span(1812))
            },
        )?;
        table.add_owner(
            identity(1813),
            vec![ty.clone()],
            outputs(),
            span(1813),
            |b, inputs, outputs| {
                let argument = b.load(inputs[0], span(1814))?;
                let results = b.call(child, &[argument], span(1815))?;
                b.store(outputs[0], results[0], span(1816))?;
                b.store(outputs[1], results[1], span(1817))
            },
        )?;
        Ok(())
    })
    .unwrap()
}

#[test]
fn inlined_slots_bind_values_without_materializing_tensor_copies() {
    let table = snapshots();
    let caller = &table.owners()[1];
    let reverse = caller.reverse().unwrap();
    assert_eq!(
        reverse.body().slots().len(),
        reverse.inputs().len() + reverse.outputs().len()
    );
    let mut x = [0.5; 64];
    x[2] = 3.;
    let mut expected = x;
    expected[0] = 9.;
    let mut bar = [6.; 64];
    bar[0] = 4.;
    bar[2] += 12.;
    let args = [
        real_value(&[64], &x),
        real_value(&[64], &[2.; 64]),
        real_value(&[64], &[4.; 64]),
    ];
    let values = eval_pure_call_reverse(&table, caller.id(), &args).unwrap();
    assert_eq!(elements(&values[0]), expected);
    assert_eq!(elements(&values[1]), x);
    assert_eq!(elements(&values[2]), bar);
    assert_dot_product_identity(
        &table,
        &[(&[64], &x, &[1.; 64])],
        &[(&[64], &[2.; 64]), (&[64], &[4.; 64])],
    );
}
