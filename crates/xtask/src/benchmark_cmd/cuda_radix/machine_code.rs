//! Compare parameter layouts and linked instructions in single-entry CUDA cubins.

use anyhow::{Context, Result, bail, ensure};
use object::elf::{EM_CUDA, ET_EXEC, SHF_EXECINSTR};
use object::read::elf::{ElfFile64, FileHeader};
use object::{LittleEndian, Object, ObjectSection, SectionFlags};
use std::{fs, path::Path};

pub(super) mod convex;

struct Code<'a> {
    kernel: &'a str,
    flags: u32,
    abi_version: u8,
    parameters: Parameters,
    bytes: &'a [u8],
}

#[derive(PartialEq, Eq)]
struct Parameters {
    bank_offset: u16,
    bank_bytes: u16,
    descriptors: Vec<[u8; 12]>,
}

struct Attribute<'a> {
    format: u8,
    kind: u8,
    value: u16,
    data: &'a [u8],
}

fn attribute(attributes: &[u8]) -> Result<(Attribute<'_>, &[u8])> {
    let (&[format, kind, lo, hi], tail) = attributes
        .split_first_chunk::<4>()
        .context("truncated CUDA metadata attribute")?;
    let value = u16::from_le_bytes([lo, hi]);
    ensure!(
        (1..=4).contains(&format),
        "unknown CUDA metadata value format"
    );
    let length = if format == 4 { usize::from(value) } else { 0 };
    let (data, rest) = tail
        .split_at_checked(length)
        .context("truncated CUDA metadata payload")?;
    Ok((
        Attribute {
            format,
            kind,
            value,
            data,
        },
        rest,
    ))
}

fn parameters(mut attributes: &[u8]) -> Result<Parameters> {
    let mut descriptors = Vec::<[u8; 12]>::new();
    let mut bank = None;
    let mut bytes = None;
    while !attributes.is_empty() {
        let (
            Attribute {
                format,
                kind,
                value,
                data,
            },
            rest,
        ) = attribute(attributes)?;
        match (format, kind) {
            // EIATTR_PARAM_CBANK starts with a cubin-local symbol index.
            (4, 0x0a) => {
                let [_, _, _, _, base_lo, base_hi, size_lo, size_hi] = data else {
                    bail!("invalid CUDA parameter bank descriptor");
                };
                ensure!(bank.is_none(), "duplicate CUDA parameter bank");
                bank = Some((
                    u16::from_le_bytes([*base_lo, *base_hi]),
                    u16::from_le_bytes([*size_lo, *size_hi]),
                ));
            }
            (4, 0x17) => descriptors.push(
                data.try_into()
                    .context("invalid CUDA parameter descriptor")?,
            ),
            (3, 0x19) => {
                ensure!(
                    bytes.replace(value).is_none(),
                    "duplicate CUDA parameter bank size"
                );
            }
            _ => {}
        }
        attributes = rest;
    }
    let (bank_offset, bank_bytes) = bank.context("missing CUDA parameter bank")?;
    ensure!(
        bytes == Some(bank_bytes),
        "inconsistent CUDA parameter bank size"
    );
    let ordinal = |entry: &[u8; 12]| u16::from_le_bytes([entry[4], entry[5]]);
    descriptors.sort_unstable_by_key(ordinal);
    ensure!(
        !descriptors.is_empty()
            && descriptors
                .iter()
                .map(ordinal)
                .map(usize::from)
                .eq(0..descriptors.len()),
        "CUDA parameter ordinals must be contiguous and unique"
    );
    Ok(Parameters {
        bank_offset,
        bank_bytes,
        descriptors,
    })
}

fn code<'a>(artifact: &'a [u8], entry: Option<&str>) -> Result<Code<'a>> {
    let cubin = ElfFile64::<LittleEndian>::parse(artifact)?;
    let elf = cubin.elf_header();
    let endian = cubin.endian();
    ensure!(
        elf.e_machine(endian) == EM_CUDA && elf.e_type(endian) == ET_EXEC,
        "expected a linked CUDA executable"
    );
    let section = if let Some(entry) = entry {
        cubin
            .section_by_name(&format!(".text.{entry}"))
            .with_context(|| format!("missing executable entry {entry}"))?
    } else {
        let mut executable = cubin.sections().filter(|section| {
            matches!(section.flags(), SectionFlags::Elf { sh_flags } if sh_flags & u64::from(SHF_EXECINSTR) != 0)
        });
        let section = executable
            .next()
            .context("cubin has no executable section")?;
        ensure!(
            executable.next().is_none(),
            "machine-code audit expects one executable section containing the kernel and its helpers"
        );
        section
    };
    ensure!(
        section.relocations().next().is_none(),
        "machine-code audit requires resolved executable bytes"
    );
    let bytes = section.data()?;
    ensure!(!bytes.is_empty(), "cubin executable section is empty");
    let kernel = section
        .name()?
        .strip_prefix(".text.")
        .context("missing CUDA entry name")?;
    let metadata = cubin
        .section_by_name(&format!(".nv.info.{kernel}"))
        .context("missing CUDA entry metadata")?;
    Ok(Code {
        kernel,
        flags: elf.e_flags(endian),
        abi_version: elf.e_ident().abi_version,
        parameters: parameters(metadata.data()?)?,
        bytes,
    })
}

fn first_difference(reference: &[u8], candidate: &[u8]) -> Option<usize> {
    reference
        .iter()
        .zip(candidate)
        .position(|(a, b)| a != b)
        .or_else(|| {
            (reference.len() != candidate.len()).then(|| reference.len().min(candidate.len()))
        })
}

pub(super) fn compare(
    label: &str,
    reference: &Path,
    candidate: &Path,
    require_code: bool,
) -> Result<()> {
    let reference_artifact = fs::read(reference)?;
    let candidate_artifact = fs::read(candidate)?;
    let reference =
        code(&reference_artifact, None).with_context(|| reference.display().to_string())?;
    let candidate =
        code(&candidate_artifact, None).with_context(|| candidate.display().to_string())?;
    ensure!(
        reference.flags == candidate.flags && reference.abi_version == candidate.abi_version,
        "reference and candidate cubin targets or ELF ABI versions differ"
    );
    ensure!(
        reference.parameters == candidate.parameters,
        "{label} CUDA entry parameter layout differs"
    );
    println!(
        "{label} CUDA entry parameter layout matches ({} arguments, {} bytes)",
        candidate.parameters.descriptors.len(),
        candidate.parameters.bank_bytes
    );
    if !require_code {
        return Ok(());
    }
    if let Some(offset) = first_difference(reference.bytes, candidate.bytes) {
        let reference_len = reference.bytes.len();
        let candidate_len = candidate.bytes.len();
        bail!(
            "{label} machine code differs at byte {offset:#x} ({reference_len} reference bytes, {candidate_len} candidate bytes)"
        );
    }
    println!(
        "{label} machine code matches ({} bytes)",
        reference.bytes.len()
    );
    Ok(())
}

pub(super) fn compare_entry_layout(
    reference: &Path,
    reference_entry: &str,
    candidate: &Path,
    candidate_entry: &str,
) -> Result<()> {
    let reference_artifact =
        fs::read(reference).with_context(|| reference.display().to_string())?;
    let candidate_artifact =
        fs::read(candidate).with_context(|| candidate.display().to_string())?;
    let reference = code(&reference_artifact, Some(reference_entry))?;
    let candidate = code(&candidate_artifact, Some(candidate_entry))?;
    ensure!(
        reference.parameters == candidate.parameters,
        "{candidate_entry} CUDA entry parameter layout differs"
    );
    let descriptors = candidate.parameters.descriptors.len();
    let bank = candidate.parameters.bank_bytes;
    println!(
        "{candidate_entry} CUDA entry parameter layout matches ({descriptors} arguments, {bank} bytes)"
    );
    if let Some(offset) = first_difference(reference.bytes, candidate.bytes) {
        println!(
            "{candidate_entry} instruction section first differs at {offset:#x} (Warp {} bytes, Rumoca {} bytes)",
            reference.bytes.len(),
            candidate.bytes.len()
        );
    } else {
        println!(
            "{candidate_entry} instruction section matches ({} bytes)",
            candidate.bytes.len()
        );
    }
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::parameters;

    #[test]
    fn entry_metadata_keeps_parameter_order_and_rejects_a_short_record() {
        let mut info = vec![4, 0x0a, 8, 0, 12, 0, 0, 0, 0x60, 1, 8, 0, 3, 0x19, 8, 0];
        let first = [0, 0, 0, 0, 0, 0, 0, 0, 0, 0xf0, 0x11, 0];
        let second = [0, 0, 0, 0, 1, 0, 4, 0, 0, 0xf0, 0x11, 0];
        for descriptor in [&second, &first] {
            info.extend_from_slice(&[4, 0x17, 12, 0]);
            info.extend_from_slice(descriptor);
        }
        let layout = parameters(&info).expect("valid parameter metadata");
        assert_eq!(layout.bank_offset, 0x160);
        assert_eq!(layout.bank_bytes, 8);
        assert_eq!(layout.descriptors, vec![first, second]);
        info.pop();
        assert!(parameters(&info).is_err());
    }
}
