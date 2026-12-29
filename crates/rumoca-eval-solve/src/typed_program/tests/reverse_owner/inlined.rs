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

fn mapped_slices(overlap: bool, passthrough: bool) -> SolvePureCallTable {
    let arithmetic = profile(SolveRealFormat::Binary64);
    let index = SolveValueType::scalar(SolveScalarType::integer(arithmetic));
    SolvePureCallTable::construct(arithmetic, |table| {
        let child = table.add_owner(
            identity(1820),
            vec![real_type(&[2, 4]), index],
            vec![SolvePureCallOutput::result(real_type(&[2]))],
            span(1820),
            |b, inputs, outputs| {
                let x = b.load(inputs[0], span(1821))?;
                let i = b.load(inputs[1], span(1822))?;
                let axes = |origin| {
                    [
                        ProgramTensorViewAxis::Index(i),
                        ProgramTensorViewAxis::Span { origin, extent: 2 },
                    ]
                };
                let mut row = b.project_view(x, &axes(1), span(1823))?;
                if overlap {
                    let other = b.project_view(x, &axes(0), span(1824))?;
                    row = b.binary(SolveBinaryOperator::Add, row, other, span(1825))?;
                }
                b.store(outputs[0], row, span(1826))
            },
        )?;
        let mut results = vec![SolvePureCallOutput::result(real_type(&[3, 2]))];
        if passthrough {
            results.push(SolvePureCallOutput::result(real_type(&[2, 4])));
        }
        table.add_owner(
            identity(1827),
            vec![real_type(&[2, 4])],
            results,
            span(1827),
            |b, inputs, outputs| {
                let x = b.load(inputs[0], span(1828))?;
                let rows = b.map(
                    ordinal(3),
                    &[x],
                    real_type(&[2]),
                    span(1829),
                    |b, captures, _, output| {
                        let x = b.load(captures[0], span(1830))?;
                        let i = integer(b, 2, 1831);
                        let y = b.call(child, &[x, i], span(1832))?;
                        b.store(output, y[0], span(1833))
                    },
                )?;
                if passthrough {
                    b.store(outputs[1], x, span(1835))?;
                }
                b.store(outputs[0], rows, span(1834))
            },
        )?;
        Ok(())
    })
    .unwrap()
}

#[test]
fn an_inlined_gather_edits_the_running_adjoint_only_for_a_single_projection() {
    for overlap in [false, true] {
        let table = mapped_slices(overlap, false);
        let caller = &table.owners()[1];
        let reverse = caller.reverse().unwrap();
        let body = reverse
            .body()
            .operations()
            .iter()
            .find_map(|op| match op.operation() {
                SolveOperation::Fold { transition, .. } => Some(transition.body()),
                _ => None,
            })
            .unwrap();
        let full_add = body.operations().iter().any(|op| {
            matches!(op.operation(),
            SolveOperation::Binary { destination, .. }
                if body.register_types()[destination.index()].dimensions() == [2, 4])
        });
        assert_eq!(full_add, overlap);
        let x = [1., 2., 3., 4., 5., 6., 7., 8.];
        let seed = [1., 2., 3., 4., 5., 6.];
        let args = [real_value(&[2, 4], &x), real_value(&[3, 2], &seed)];
        let result = eval_pure_call_reverse(&table, caller.id(), &args).unwrap();
        let row = if overlap {
            [9., 21., 12., 0.]
        } else {
            [0., 9., 12., 0.]
        };
        assert_eq!(elements(&result[1]), [[0.; 4], row].concat());
        assert_dot_product_identity(&table, &[(&[2, 4], &x, &x)], &[(&[3, 2], &seed)]);
    }
}

#[test]
fn a_gather_with_a_preexisting_seed_keeps_the_full_ieee_addition() {
    let table = mapped_slices(false, true);
    let caller = &table.owners()[1];
    let args = [
        real_value(&[2, 4], &[1.; 8]),
        real_value(&[3, 2], &[1.; 6]),
        real_value(&[2, 4], &[-0.0; 8]),
    ];
    let result = eval_pure_call_reverse(&table, caller.id(), &args).unwrap();
    let bar = elements(&result[2]);
    assert_eq!(bar[0].to_bits(), 0.0f64.to_bits());
    assert_eq!(bar[5], 3.);
}
