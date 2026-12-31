use crate::emit::{
    BinaryOp, LinearOp, compile_jacobian_rows, compile_selectable_residual_rows,
    lowered_program_bodies_on_this_thread,
};

fn pair(left: usize, right: usize, parameter: usize) -> Vec<LinearOp> {
    vec![
        LinearOp::LoadY {
            dst: 0,
            index: left,
        },
        LinearOp::LoadY {
            dst: 1,
            index: right,
        },
        LinearOp::LoadP {
            dst: 2,
            index: parameter,
        },
        LinearOp::Binary {
            dst: 3,
            op: BinaryOp::Sub,
            lhs: 0,
            rhs: 1,
        },
        LinearOp::StoreOutput { src: 3 },
        LinearOp::StoreOutput { src: 2 },
    ]
}

#[test]
fn arbitrary_slot_maps_preserve_every_load_and_original_bounds() {
    let rows = [
        pair(0, 0, 2), // only the first program aliases its two state inputs
        pair(1, 3, 0),
        pair(2, 4, 3), // independent y and p displacements
        pair(2, 5, 3), // different spacing
        pair(0, 2, 1), // backward displacement
    ];
    let before = lowered_program_bodies_on_this_thread();
    let compiled = compile_selectable_residual_rows(&rows, None).unwrap();
    assert_eq!(lowered_program_bodies_on_this_thread() - before, 1);
    let y = [1., 3., 7., 15., 31., 63.];
    let p = [11., 12., 13., 14.];
    let expected = [0., 13., -12., 11., -24., 14., -56., 14., -6., 12.];
    let mut out = [0.; 10];
    assert!(compiled.call(&y[..5], &p, 0., &mut out).is_err());
    assert!(compiled.call(&y, &p[..3], 0., &mut out).is_err());
    assert_eq!(out, [0.; 10]);
    compiled.call(&y, &p, 0., &mut out).unwrap();
    assert_eq!(out, expected);
    for (index, &value) in expected.iter().enumerate() {
        let selected = compiled
            .call_program_output((index / 2, index % 2), &y, &p, 0., &[])
            .unwrap();
        assert_eq!(selected, Some(value));
    }
}

#[test]
fn jacobian_slot_maps_are_independent_and_reset_between_calls() {
    let rows = [(0, 0, 0), (2, 1, 3), (1, 0, 2), (0, 0, 0)].map(|(y, p, v)| {
        let mut row = pair(y, y + 2, p);
        row.push(LinearOp::LoadSeed { dst: 4, index: v });
        row.push(LinearOp::StoreOutput { src: 4 });
        row
    });
    let before = lowered_program_bodies_on_this_thread();
    let compiled = compile_jacobian_rows(&rows).unwrap();
    assert_eq!(lowered_program_bodies_on_this_thread() - before, 1);
    let y = [1., 3., 7., 15., 31.];
    let p = [11., 12.];
    let seed = [-1., -2., -3., -4.];
    let mut out = [0.; 12];
    assert!(compiled.call(&y, &p, 0., &seed[..3], &mut out).is_err());
    compiled.call(&y, &p, 0., &seed, &mut out).unwrap();
    assert_eq!(
        out,
        [-6., 11., -1., -24., 12., -4., -12., 11., -3., -6., 11., -1.]
    );
    for (index, &value) in out.iter().enumerate() {
        let selected = compiled
            .call_program_output((index / 3, index % 3), &y, &p, 0., &seed, &[])
            .unwrap();
        assert_eq!(selected, value);
    }
}

#[test]
fn constant_keys_distinguish_signed_zero_and_nan_payloads() {
    let bits = [
        0f64.to_bits(),
        (-0f64).to_bits(),
        f64::NAN.to_bits(),
        f64::NAN.to_bits() + 1,
    ];
    let keys = bits.map(|bits| {
        let op = LinearOp::Const {
            dst: 0,
            value: f64::from_bits(bits),
        };
        super::Instruction::key(&op).unwrap()
    });
    for (i, key) in keys.iter().enumerate() {
        assert!(!keys[..i].contains(key));
    }
}
