// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Validate all reward terms and the full-clip object test on identical G1 transitions.
//! xtask stages the Rumoca rust-ode output as the sibling model module.

mod model;

use std::io::{self, Read};

const LANES: usize = 256;
const STEPS: usize = 656;
const INPUTS: usize = 706;
const OUTPUTS: usize = 13;
const ROW_BYTES: usize = (INPUTS + OUTPUTS) * 4;

fn score(row: &[u8], error: &mut [f64; OUTPUTS]) -> [bool; 2] {
    let mut params = model::DEFAULT_P;
    let mut cells = row
        .chunks_exact(4)
        .map(|bytes| f64::from(f32::from_le_bytes(bytes.try_into().unwrap())));
    for value in &mut params[2..] {
        *value = cells.next().unwrap();
    }
    let mut scores = [0.0; OUTPUTS];
    model::derivative_rhs(0.0, &[0.0; model::Y_LEN], &params, &mut scores).unwrap();
    let mut reference = [0.0; OUTPUTS];
    for (i, want) in reference.iter_mut().enumerate() {
        *want = cells.next().unwrap();
        let delta = (scores[i] - *want).abs();
        assert!(delta.is_finite(), "non-finite term {i}");
        error[i] = error[i].max(delta);
    }
    [reference, scores].map(|v| v[11] < 0.2 && v[12] < std::f64::consts::FRAC_PI_6)
}

fn main() -> io::Result<()> {
    assert_eq!(model::P_LEN, 2 + INPUTS);
    assert_eq!(model::DERIVATIVE_LEN, OUTPUTS);
    assert_eq!(model::p_slot("position"), Some(2));
    assert_eq!(model::p_slot("referenceBoxR"), Some(model::P_LEN - 9));
    let mut input = io::stdin().lock();
    let mut frame = vec![0; LANES * ROW_BYTES];
    let mut passed = [[true; 2]; LANES];
    let mut error = [0.0; OUTPUTS];
    for _ in 0..STEPS {
        input.read_exact(&mut frame)?;
        for (lane, row) in passed.iter_mut().zip(frame.chunks_exact(ROW_BYTES)) {
            let ok = score(row, &mut error);
            lane[0] &= ok[0];
            lane[1] &= ok[1];
        }
    }
    // Keep the original fall mask, independent of the two object tests.
    let mut alive = [0; LANES];
    input.read_exact(&mut alive)?;
    let mut expected = [0; 4];
    input.read_exact(&mut expected)?;
    assert_eq!(input.read(&mut [0])?, 0, "excess frames");
    let mut success = 0;
    for (pair, up) in passed.iter().zip(alive) {
        assert!(up <= 1);
        if up == 1 {
            assert_eq!(pair[0], pair[1], "different full-clip verdict");
            success += u32::from(pair[1]);
        }
    }
    println!(
        "{} transitions, {success}/{LANES} successes, max absolute errors {error:?}",
        STEPS * LANES
    );
    assert_eq!(success, u32::from_le_bytes(expected));
    assert!(error.iter().all(|e| *e <= 2e-5), "scoring disagreement");
    Ok(())
}
