use anyhow::{Context, Result, ensure};

use crate::{Fmu, Status, load};

const INTERVAL: f64 = 0.125;

pub(crate) fn run(component: &str, token: &str, args: &[String]) -> Result<()> {
    let [input, state, held, count] = references(args)?;
    let outputs = [0, state, held, count];
    let mut sender = load(component, token)?;
    let mut receiver = load(component, token)?;
    let mut uninterrupted = load(component, token)?;

    let initial = save(&mut sender)?;
    ensure!(restore(&mut receiver, &initial)? == Status::Ok);
    enter_initialization(&mut sender)?;
    let initializing = save(&mut sender)?;
    ensure!(restore(&mut receiver, &initializing)? == Status::Ok);
    finish_initialization(&mut sender)?;
    finish_initialization(&mut receiver)?;
    enter_initialization(&mut uninterrupted)?;
    finish_initialization(&mut uninterrupted)?;

    for tick in 0..2 {
        advance(&mut sender, input, tick, 0.5)?;
        advance(&mut uninterrupted, input, tick, 0.5)?;
        advance(&mut receiver, input, tick, -0.25)?;
    }
    advance(&mut receiver, input, 2, -0.25)?;
    let before = save(&mut receiver)?;
    let captured = save(&mut sender)?;
    ensure!(captured == save(&mut uninterrupted)?);
    ensure!(before != captured);
    reject_partial_states(&mut receiver, &captured, &before)?;

    ensure!(restore(&mut receiver, &captured)? == Status::Ok);
    ensure!(save(&mut receiver)? == captured);
    ensure!(values(&mut receiver, &outputs)?[3] == 2.0_f64.to_bits());
    drop(sender);
    for tick in 2..8 {
        advance(&mut receiver, input, tick, tick as f64 * 0.25)?;
        advance(&mut uninterrupted, input, tick, tick as f64 * 0.25)?;
        let target = values(&mut receiver, &outputs)?;
        ensure!(target == values(&mut uninterrupted, &outputs)?);
        ensure!(target[3] == (tick as f64 + 1.0).to_bits());
    }

    // A retained byte image is reusable across independent evolutions.
    ensure!(restore(&mut receiver, &captured)? == Status::Ok);
    advance(&mut receiver, input, 2, 0.5)?;
    let first = values(&mut receiver, &outputs)?;
    ensure!(first[3] == 3.0_f64.to_bits());
    ensure!(restore(&mut receiver, &captured)? == Status::Ok);
    advance(&mut receiver, input, 2, -0.5)?;
    let diverged = values(&mut receiver, &outputs)?;
    ensure!(diverged[3] == 3.0_f64.to_bits());
    ensure!(diverged[1] != first[1]);
    println!("OK");
    Ok(())
}

fn references(args: &[String]) -> Result<[u32; 4]> {
    let [input, state, held, count] = args else {
        anyhow::bail!("expected input, state, held and count references");
    };
    Ok([
        input.parse()?,
        state.parse()?,
        held.parse()?,
        count.parse()?,
    ])
}

pub(crate) fn save(fmu: &mut Fmu) -> Result<Vec<u8>> {
    fmu.world
        .fmi_fmi3_co_simulation()
        .co_simulation_instance()
        .call_get_fmu_state(&mut fmu.store, fmu.instance)?
        .ok()
        .context("state capability did not capture")
}

pub(crate) fn restore(fmu: &mut Fmu, bytes: &[u8]) -> Result<Status> {
    Ok(fmu
        .world
        .fmi_fmi3_co_simulation()
        .co_simulation_instance()
        .call_set_fmu_state(&mut fmu.store, fmu.instance, &bytes.to_vec())?)
}

fn reject_partial_states(fmu: &mut Fmu, captured: &[u8], unchanged: &[u8]) -> Result<()> {
    ensure!(restore(fmu, &captured[..captured.len() - 1])? == Status::Error);
    let mut corrupt = captured.to_vec();
    let payload = corrupt.len() / 2;
    corrupt[payload] ^= 1;
    ensure!(restore(fmu, &corrupt)? == Status::Error);
    let mut foreign = captured.to_vec();
    let token_start = b"Rumoca-CS-state-v1:".len();
    foreign[token_start] ^= 1;
    resign(&mut foreign);
    ensure!(restore(fmu, &foreign)? == Status::Error);
    let first_field = captured
        .iter()
        .position(|&byte| byte == 0)
        .context("state identity has a terminator")?
        + 1;
    corrupt.copy_from_slice(captured);
    corrupt[first_field] = 2;
    resign(&mut corrupt);
    ensure!(restore(fmu, &corrupt)? == Status::Error);
    ensure!(save(fmu)? == unchanged);
    Ok(())
}

/// Give a forged image its own valid checksum, FNV-1a over everything before it, so the decoder's other checks
/// and not the checksum must refuse it.
pub(crate) fn resign(image: &mut [u8]) {
    let checksum = image.len() - 8;
    let mut hash = 14695981039346656037u64;
    for &byte in &image[..checksum] {
        hash = (hash ^ u64::from(byte)).wrapping_mul(1099511628211);
    }
    image[checksum..].copy_from_slice(&hash.to_le_bytes());
}

pub(crate) fn enter_initialization(fmu: &mut Fmu) -> Result<()> {
    let interface = fmu.world.fmi_fmi3_co_simulation().co_simulation_instance();
    ensure!(
        interface.call_enter_initialization_mode(
            &mut fmu.store,
            fmu.instance,
            None,
            0.0,
            Some(2.0)
        )? == Status::Ok
    );
    Ok(())
}

pub(crate) fn finish_initialization(fmu: &mut Fmu) -> Result<()> {
    let interface = fmu.world.fmi_fmi3_co_simulation().co_simulation_instance();
    ensure!(interface.call_exit_initialization_mode(&mut fmu.store, fmu.instance)? == Status::Ok);
    Ok(())
}

fn advance(fmu: &mut Fmu, input: u32, tick: usize, command: f64) -> Result<()> {
    let interface = fmu.world.fmi_fmi3_co_simulation().co_simulation_instance();
    ensure!(
        interface.call_set_float64(&mut fmu.store, fmu.instance, &[input], &[command])?
            == Status::Ok
    );
    let current = tick as f64 * INTERVAL;
    let result = interface
        .call_do_step(&mut fmu.store, fmu.instance, current, INTERVAL, false)?
        .map_err(|status| anyhow::anyhow!("DoStep from {current}: {status:?}"))?;
    ensure!(result.last_successful_time == current + INTERVAL);
    Ok(())
}

fn values(fmu: &mut Fmu, refs: &[u32]) -> Result<Vec<u64>> {
    let interface = fmu.world.fmi_fmi3_co_simulation().co_simulation_instance();
    Ok(interface
        .call_get_float64(&mut fmu.store, fmu.instance, refs)?
        .ok()
        .context("restored outputs")?
        .into_iter()
        .map(f64::to_bits)
        .collect())
}
