use anyhow::{Context, Result, ensure};

use crate::state_transfer::{enter_initialization, finish_initialization, restore, save};
use crate::{Fmu, Status, load};

/// String parameters are read, set and carried by a serialized state through
/// the WIT component, using the same C accessors as the native FMI 3 kernel.
pub(crate) fn run(component: &str, token: &str, args: &[String]) -> Result<()> {
    let [label, names, state] = references(args)?;
    let mut sender = load(component, token)?;
    ensure!(texts(&mut sender, &[label])? == ["start"]);
    ensure!(texts(&mut sender, &[names, label])? == ["left", "right", "start"]);

    enter_initialization(&mut sender)?;
    let renamed = "Überschrift ✓";
    ensure!(set(&mut sender, label, &[renamed])? == Status::Ok);
    ensure!(set(&mut sender, names, &["", "b"])? == Status::Ok);
    // A refused set leaves the value unchanged: an interior NUL has no C text,
    // and a short value list does not cover the array.
    ensure!(set(&mut sender, label, &["a\0b"])? == Status::Error);
    ensure!(set(&mut sender, names, &["only"])? == Status::Error);
    ensure!(texts(&mut sender, &[label, names])? == [renamed, "", "b"]);
    finish_initialization(&mut sender)?;

    let interface = sender
        .world
        .fmi_fmi3_co_simulation()
        .co_simulation_instance();
    interface
        .call_do_step(&mut sender.store, sender.instance, 0.0, 0.125, false)?
        .map_err(|status| anyhow::anyhow!("DoStep: {status:?}"))?;
    let captured = save(&mut sender)?;

    // A fresh instance takes the Strings, and the numeric state, from the bytes.
    let mut receiver = load(component, token)?;
    ensure!(texts(&mut receiver, &[label])? == ["start"]);
    ensure!(restore(&mut receiver, &captured)? == Status::Ok);
    ensure!(texts(&mut receiver, &[label, names])? == [renamed, "", "b"]);
    ensure!(real(&mut receiver, state)? == real(&mut sender, state)?);
    ensure!(save(&mut receiver)? == captured);
    // A cut image is refused by its checksum.
    ensure!(restore(&mut receiver, &captured[..captured.len() - 1])? == Status::Error);
    reject_forged_texts(&mut receiver, &captured, renamed, label, names)?;
    println!("OK strings");
    Ok(())
}

/// Re-signed images, so the text checks and not the checksum must refuse each one. A refused image leaves the
/// receiver's texts as they were.
fn reject_forged_texts(
    fmu: &mut Fmu,
    captured: &[u8],
    text: &str,
    label: u32,
    names: u32,
) -> Result<()> {
    let checksum = captured.len() - 8;
    let mut word = (text.len() as u64).to_le_bytes().to_vec();
    word.extend_from_slice(text.as_bytes());
    let at = captured
        .windows(word.len())
        .position(|window| window == word)
        .context("the label's length word and bytes in the image")?;
    let before = texts(fmu, &[label, names])?;

    // A length one past the bytes that remain before the checksum.
    let mut long = captured.to_vec();
    let remaining = (checksum - (at + 8)) as u64;
    long[at..at + 8].copy_from_slice(&(remaining + 1).to_le_bytes());
    // One byte more after the last text, before the checksum.
    let mut trailing = captured[..checksum].to_vec();
    trailing.push(b'x');
    trailing.extend_from_slice(&[0; 8]);
    // A NUL inside the text, at the same length.
    let mut nul = captured.to_vec();
    nul[at + 8] = 0;

    for (name, mut forged) in [("long", long), ("trailing", trailing), ("nul", nul)] {
        resign(&mut forged);
        ensure!(
            restore(fmu, &forged)? == Status::Error,
            "forged image {name} was accepted"
        );
        ensure!(
            texts(fmu, &[label, names])? == before,
            "forged image {name} changed the texts"
        );
    }
    Ok(())
}

/// The image's own checksum, FNV-1a over everything before it.
fn resign(image: &mut [u8]) {
    let checksum = image.len() - 8;
    let mut hash = 14695981039346656037u64;
    for &byte in &image[..checksum] {
        hash = (hash ^ u64::from(byte)).wrapping_mul(1099511628211);
    }
    image[checksum..].copy_from_slice(&hash.to_le_bytes());
}

fn references(args: &[String]) -> Result<[u32; 3]> {
    let [label, names, state] = args else {
        anyhow::bail!("expected label, names and state references");
    };
    Ok([label.parse()?, names.parse()?, state.parse()?])
}

fn texts(fmu: &mut Fmu, refs: &[u32]) -> Result<Vec<String>> {
    let interface = fmu.world.fmi_fmi3_co_simulation().co_simulation_instance();
    interface
        .call_get_string(&mut fmu.store, fmu.instance, refs)?
        .map_err(|status| anyhow::anyhow!("GetString: {status:?}"))
}

fn set(fmu: &mut Fmu, reference: u32, values: &[&str]) -> Result<Status> {
    let interface = fmu.world.fmi_fmi3_co_simulation().co_simulation_instance();
    let values: Vec<String> = values.iter().map(|value| (*value).to_owned()).collect();
    Ok(interface.call_set_string(&mut fmu.store, fmu.instance, &[reference], &values)?)
}

fn real(fmu: &mut Fmu, reference: u32) -> Result<u64> {
    let interface = fmu.world.fmi_fmi3_co_simulation().co_simulation_instance();
    let values = interface
        .call_get_float64(&mut fmu.store, fmu.instance, &[reference])?
        .ok()
        .context("state value")?;
    Ok(values[0].to_bits())
}
