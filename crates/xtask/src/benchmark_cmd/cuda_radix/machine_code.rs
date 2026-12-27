//! Compare parameter layouts and linked CUDA instruction sections.

pub(super) mod convex;
mod diagnostic;

use anyhow::{Context, Result, bail, ensure};
use object::elf::{EM_CUDA, ET_EXEC, SHF_EXECINSTR};
use object::read::elf::{ElfFile64, FileHeader};
use object::{LittleEndian, Object, ObjectSection, SectionFlags};
use sha2::{Digest, Sha256};
use std::{fs, path::Path};

struct Code<'a> {
    kernel: &'a str,
    flags: u32,
    os_abi: u8,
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
        let section = cubin
            .section_by_name(&format!(".text.{entry}"))
            .with_context(|| format!("missing executable entry {entry}"))?;
        ensure!(
            matches!(section.flags(), SectionFlags::Elf { sh_flags } if sh_flags & u64::from(SHF_EXECINSTR) != 0),
            "CUDA entry {entry} is not executable"
        );
        section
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
        os_abi: elf.e_ident().os_abi,
        abi_version: elf.e_ident().abi_version,
        parameters: parameters(metadata.data()?)?,
        bytes,
    })
}

/// Fingerprint the resolved instruction bytes independently of source
/// paths, debug records and other executable metadata. A full module
/// fingerprint is still required because the constant data can differ.
pub(super) fn instruction_hash(path: &Path, entry: &str) -> Result<String> {
    let artifact = fs::read(path)?;
    let section = code(&artifact, Some(entry))?;
    Ok(format!("{:x}", Sha256::digest(section.bytes)))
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
    check_layout(label, &reference, &candidate)?;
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

/// Positional differences, including bytes or slots present on only one side.
/// A partially shared final slot counts once if its contents or length differ.
fn differing_chunks(reference: &[u8], candidate: &[u8], width: usize) -> usize {
    let left = reference.chunks(width);
    let right = candidate.chunks(width);
    left.len().abs_diff(right.len()) + left.zip(right).filter(|(a, b)| a != b).count()
}

#[derive(Debug, PartialEq, Eq)]
struct EntryDifferences {
    bytes: usize,
    sm86_slots: Option<usize>,
}

fn check_layout(label: &str, reference: &Code<'_>, candidate: &Code<'_>) -> Result<()> {
    ensure!(
        reference.flags == candidate.flags
            && reference.os_abi == candidate.os_abi
            && reference.abi_version == candidate.abi_version,
        "{label} cubin target or ELF ABI differs (reference flags {:#x}, ABI {:#x}/{}, candidate flags {:#x}, ABI {:#x}/{})",
        reference.flags,
        reference.os_abi,
        reference.abi_version,
        candidate.flags,
        candidate.os_abi,
        candidate.abi_version,
    );
    let layout = |entry: &Code<'_>| {
        (
            entry.parameters.descriptors.len(),
            entry.parameters.bank_bytes,
        )
    };
    let (ref_count, ref_size) = layout(reference);
    let (count, size) = layout(candidate);
    ensure!(
        reference.parameters == candidate.parameters,
        "{label} CUDA entry parameter layout differs (reference {ref_count} arguments, {ref_size} bytes, candidate {count} arguments, {size} bytes)"
    );
    println!("{label} CUDA entry parameter layout matches ({count} arguments, {size} bytes)");
    Ok(())
}

fn entry_differences(reference: &Code<'_>, candidate: &Code<'_>) -> Result<EntryDifferences> {
    check_layout(candidate.kernel, reference, candidate)?;
    // CUDA ELF ABI 8 moved the physical SM from the low byte of e_flags
    // to bits 8..15. Do not infer an instruction width for other targets.
    let sm86 = match reference.abi_version {
        7 => reference.flags & 0xff == 86,
        8 => (reference.flags >> 8) & 0xff == 86,
        _ => false,
    };
    Ok(EntryDifferences {
        bytes: differing_chunks(reference.bytes, candidate.bytes, 1),
        sm86_slots: sm86.then(|| differing_chunks(reference.bytes, candidate.bytes, 16)),
    })
}

pub(super) fn require_equal_entry(
    reference: &Path,
    reference_entry: &str,
    candidate: &Path,
    candidate_entry: &str,
) -> Result<()> {
    let differences = compare_entries(reference, reference_entry, candidate, candidate_entry)?;
    ensure!(
        differences.bytes == 0,
        "{candidate_entry} machine code differs from {reference_entry}"
    );
    Ok(())
}

pub(super) fn compare_entry_layout(
    reference: &Path,
    reference_entry: &str,
    candidate: &Path,
    candidate_entry: &str,
) -> Result<()> {
    compare_entries(reference, reference_entry, candidate, candidate_entry).map(|_| ())
}

fn compare_entries(
    reference: &Path,
    reference_entry: &str,
    candidate: &Path,
    candidate_entry: &str,
) -> Result<EntryDifferences> {
    let reference_artifact =
        fs::read(reference).with_context(|| reference.display().to_string())?;
    let candidate_artifact =
        fs::read(candidate).with_context(|| candidate.display().to_string())?;
    let reference = code(&reference_artifact, Some(reference_entry))?;
    let candidate = code(&candidate_artifact, Some(candidate_entry))?;
    let differences = entry_differences(&reference, &candidate)?;
    if let Some(offset) = first_difference(reference.bytes, candidate.bytes) {
        println!(
            "{candidate_entry} instruction section first differs at {offset:#x} (Warp {} bytes, Rumoca {} bytes)",
            reference.bytes.len(),
            candidate.bytes.len()
        );
        if differences.sm86_slots == Some(differences.bytes)
            && let Some((calls, size)) = diagnostic::matching_relocations(
                (&reference_artifact, reference.bytes),
                (&candidate_artifact, candidate.bytes),
            )
        {
            println!(
                "{candidate_entry} SM86 differences are confined to constant bank 4 operands at {calls} diagnostic call site(s). Relocations resolve to external vprintf and the same {size}-byte format string."
            );
        }
    } else {
        println!(
            "{candidate_entry} instruction section matches ({} bytes)",
            candidate.bytes.len()
        );
    }
    let bytes = differences.bytes;
    if let Some(slots) = differences.sm86_slots {
        println!(
            "{candidate_entry} has {bytes} differing bytes, {slots} changed 16-byte SM86 instruction slots"
        );
    } else {
        println!("{candidate_entry} has {bytes} differing bytes");
    }
    Ok(differences)
}

#[cfg(test)]
mod tests {
    use super::{
        Code, EntryDifferences, Parameters, entry_differences, first_difference, parameters,
    };

    fn entry(bytes: &[u8]) -> Code<'_> {
        Code {
            kernel: "test",
            flags: 0x0600_5604,
            os_abi: 0x41,
            abi_version: 8,
            parameters: Parameters {
                bank_offset: 0x160,
                bank_bytes: 8,
                descriptors: vec![[0; 12]],
            },
            bytes,
        }
    }

    #[test]
    fn named_entries_require_the_same_target_abi_and_parameter_layout() {
        let reference = entry(&[0; 16]);
        let mut other = entry(reference.bytes);
        other.flags = 0x0600_5004;
        assert!(entry_differences(&reference, &other).is_err());
        other.flags = reference.flags ^ (1 << 24);
        assert!(entry_differences(&reference, &other).is_err());
        other.flags = reference.flags;
        other.abi_version = 7;
        assert!(entry_differences(&reference, &other).is_err());
        other.abi_version = reference.abi_version;
        other.os_abi = 0;
        assert!(entry_differences(&reference, &other).is_err());
        other.os_abi = reference.os_abi;
        other.parameters.descriptors[0][6] = 4;
        assert!(entry_differences(&reference, &other).is_err());
    }

    #[test]
    fn multiple_byte_changes_per_slot_and_unequal_tails_count_in_both_directions() {
        let short = entry(&[0; 64]);
        let mut code = [0; 96];
        for i in [2, 3, 15, 16, 63] {
            code[i] = 1;
        }
        let long = entry(&code);
        for (left, right) in [(&short, &long), (&long, &short)] {
            assert_eq!(first_difference(left.bytes, right.bytes), Some(2));
            assert_eq!(
                entry_differences(left, right).unwrap(),
                EntryDifferences {
                    bytes: 37,
                    sm86_slots: Some(5),
                }
            );
        }
    }

    #[test]
    fn prefix_only_difference_counts_partial_and_missing_slots() {
        let short = entry(&[0; 17]);
        let long = entry(&[0; 33]);
        assert_eq!(first_difference(short.bytes, long.bytes), Some(17));
        assert_eq!(
            entry_differences(&short, &long).unwrap(),
            EntryDifferences {
                bytes: 16,
                sm86_slots: Some(2),
            }
        );
        assert_eq!(first_difference(short.bytes, short.bytes), None);
        assert_eq!(
            entry_differences(&short, &short).unwrap(),
            EntryDifferences {
                bytes: 0,
                sm86_slots: Some(0),
            }
        );
    }

    #[test]
    fn instruction_slot_width_requires_known_sm86_encoding() {
        for (abi_version, flags, slots) in [
            (7, 0x0056_0556, Some(1)),
            (8, 0x0600_5604, Some(1)),
            (7, 0x0600_5604, None),
            (8, 0x0056_0556, None),
            (8, 0x0600_5004, None),
            (9, 0x0600_5604, None),
        ] {
            let left = Code {
                abi_version,
                flags,
                ..entry(&[0; 16])
            };
            let right = Code {
                abi_version,
                flags,
                ..entry(&[1; 16])
            };
            assert_eq!(
                entry_differences(&left, &right).unwrap(),
                EntryDifferences {
                    bytes: 16,
                    sm86_slots: slots,
                }
            );
        }
    }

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
