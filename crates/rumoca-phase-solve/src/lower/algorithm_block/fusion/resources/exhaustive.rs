// SPDX-License-Identifier: Apache-2.0
//! SPEC_0037 L1 differential test of the deployed coordinate receipt.
//! Full Cartesian enumeration over rank 1–2, extents 1–8, signed constant
//! indices -1–9 and both element actions. This does not exercise arbitrary
//! Integer expressions, other ranks/widths, C execution or tool qualification.

use super::*;

#[derive(Debug, Clone, Copy)]
enum Action {
    Read,
    Update,
}

fn program(shape: &[u32], point: &[i64], action: Action) -> solve::TypedProgram {
    let arithmetic = SolveArithmeticProfile::BINARY64;
    let span = Span::from_offsets(rumoca_core::SourceId::from_source_name("index.alg"), 1, 2);
    solve::TypedProgram::construct(arithmetic, |builder| {
        let zero = builder.constant(SolveValue::real(arithmetic, 0.0), span)?;
        let array = builder.fill(zero, shape.to_vec(), span)?;
        let mut indices = Vec::new();
        for &coordinate in point {
            let integer = SolveValue::integer(arithmetic, coordinate).unwrap();
            indices.push(builder.constant(integer, span)?);
        }
        match action {
            Action::Read => builder.project_element_dynamic(array, &indices, span)?,
            Action::Update => builder.update_element(array, zero, &indices, span)?,
        };
        Ok(())
    })
    .unwrap()
}

// Construct the source points directly. No Solve intervals, flattened
// offsets or subscript predicates participate in this oracle.
fn points(extents: &[u32], first: i64) -> Vec<Vec<i64>> {
    let mut result = vec![Vec::new()];
    for &size in extents {
        let mut next = Vec::new();
        for prefix in result {
            for entry in first..first + i64::from(size) {
                let mut point = prefix.clone();
                point.push(entry);
                next.push(point);
            }
        }
        result = next;
    }
    result
}

fn compare(shape: &[u32], point: &[i64], action: Action, valid: bool) {
    let body = program(shape, point, action);
    let mut text = String::new();
    let accepted = record_indices(&mut text, &body).is_some();
    let case = (shape, point, action);
    assert!(!accepted || valid, "unsafe coordinate admitted: {case:?}");
    assert!(!valid || accepted, "valid constant refused: {case:?}");
    if accepted {
        let op = body.operations().len() - 1;
        let mut rows = text.lines();
        for (axis, (&index, &extent)) in point.iter().zip(shape).enumerate() {
            let row = format!("axis {op} {axis} {index} {index} {extent}");
            assert_eq!(rows.next(), Some(row.as_str()), "{case:?}");
        }
        assert_eq!(rows.next(), None, "{case:?}");
    }
}

#[test]
fn exhaustive_constant_coordinate_receipts() {
    let mut counts = [0_usize; 2];
    for rank in 1..=2 {
        let coordinates = points(&vec![11; rank], -1);
        for sizes in points(&vec![8; rank], 1) {
            let shape: Vec<_> = sizes
                .iter()
                .map(|&size| u32::try_from(size).unwrap())
                .collect();
            let legal = points(&shape, 1);
            for point in &coordinates {
                let valid = legal.contains(point);
                compare(&shape, point, Action::Read, valid);
                compare(&shape, point, Action::Update, valid);
                counts[usize::from(valid)] += 2;
            }
        }
    }
    // 2*(8*11 + 64*121) programs. Legal points per action: 36 + 36^2.
    assert_eq!(counts, [13_000, 2_664]);
}
