// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Check the zero-row force branch missing from the permanent-friction captures.

use super::{CUstream, DOFS, Entry, Result, Source, contiguous, domain, exact};

// Cover mixed lanes and a partially filled final block even for single-world traces.
const WORLDS: usize = 24;

#[derive(Default)]
struct Probe {
    active: Vec<[u8; 4]>,
    smooth: Vec<[u8; 4]>,
    mass: Vec<[u8; 4]>,
    gradient: Vec<[u8; 4]>,
    scale: Vec<[u8; 4]>,
    expected: Vec<[u8; 4]>,
}

fn fixture(worlds: usize) -> Probe {
    let mut probe = Probe::default();
    for lane in 0..worlds {
        // Adjacent worlds share a warp at the 61-DOF boundary.
        let inactive = lane.is_multiple_of(2);
        let rows = if inactive { 0 } else { 1 + (lane % 3) as i32 };
        let delta = f32::EPSILON * (1 + lane % 8) as f32;
        let input = |x: f32| if inactive { f32::NAN } else { x }.to_le_bytes();
        probe.active.push(rows.to_le_bytes());
        probe.scale.push(input(1.0 + delta));
        for axis in 0..DOFS {
            // (1+d)(1-d) rounds to one if multiplied separately. A fused
            // subtraction retains the exactly representable signed d².
            let sign = if axis.is_multiple_of(2) { 1.0 } else { -1.0 };
            probe.smooth.push(input(axis as f32));
            probe.mass.push(input(axis as f32 + sign));
            probe.gradient.push(input(sign * (1.0 - delta)));
            let force = if inactive { 0.0 } else { sign * delta * delta };
            probe.expected.push(force.to_le_bytes());
        }
    }
    probe
}

pub(super) fn compare(source: &Source<'_>, candidate: &Entry, reference: &Entry) -> Result<()> {
    let n = WORLDS;
    let world = |ptr| contiguous(ptr, 4, &[n]);
    let dofs = |ptr| contiguous(ptr, 4, &[n, DOFS]);
    let probe = fixture(n);
    let inputs = [
        domain(&[n, DOFS], 1),
        world(source.upload(&probe.active, 0)?),
        dofs(source.upload(&probe.smooth, 0)?),
        dofs(source.upload(&probe.mass, 0)?),
        dofs(source.upload(&probe.gradient, 0)?),
        world(source.upload(&probe.scale, 0)?),
    ];
    let actual = source.output(n * DOFS)?;
    let expected = source.output(n * DOFS)?;
    let bind = |entry: &Entry, output| {
        let mut args = inputs.to_vec();
        args.push(dofs(output));
        Entry {
            module: entry.module,
            symbol: entry.symbol.clone(),
            args,
        }
    };
    let generated = bind(candidate, actual);
    let pinned = bind(reference, expected);
    let stages = [
        generated.stage(source, n * DOFS, &[])?,
        pinned.stage(source, n * DOFS, &[])?,
    ];
    // Both entries read the same private inputs and write disjoint NaN-filled buffers.
    let graph = unsafe { source.device.build_graph(&stages) }?;
    unsafe { graph.enqueue(CUstream::null()) }?;
    source.device.synchronize()?;
    let force = exact::<4>(source, "mixed recovery", actual, expected, n * DOFS)?;
    if let Some(i) = force.iter().zip(&probe.expected).position(|(a, b)| a != b) {
        return Err(format!(
            "mixed recovery world {} axis {} expected {:02x?}, got {:02x?}",
            i / DOFS,
            i % DOFS,
            probe.expected[i],
            force[i]
        )
        .into());
    }
    println!(
        "Newton mixed recovery: {} bitwise values, {} inactive worlds and {} active worlds",
        force.len(),
        n.div_ceil(2),
        n / 2
    );
    Ok(())
}

#[test]
fn inactive_worlds_require_positive_zero_and_active_worlds_require_fusion() {
    let probe = fixture(4);
    for i in 0..probe.expected.len() {
        let lane = i / DOFS;
        let scale = f32::from_le_bytes(probe.scale[lane]);
        let gradient = f32::from_le_bytes(probe.gradient[i]);
        let mass = f32::from_le_bytes(probe.mass[i]);
        let smooth = f32::from_le_bytes(probe.smooth[i]);
        if i32::from_le_bytes(probe.active[lane]) == 0 {
            assert!([scale, gradient, mass, smooth].into_iter().all(f32::is_nan));
            assert_eq!(probe.expected[i], [0; 4]);
        } else {
            let difference = mass - smooth;
            assert_eq!(difference - scale * gradient, 0.0);
            assert_eq!(
                (-scale).mul_add(gradient, difference).to_le_bytes(),
                probe.expected[i]
            );
        }
    }
}
