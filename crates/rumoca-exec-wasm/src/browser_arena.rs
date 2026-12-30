//! Link an issued kernel to bounded per-invocation browser scratch.

use std::ops::Range;

use wasm_encoder::{Encode, EntityType, MemoryType, Module, RawSection, SectionId};
use wasmparser::{DataKind, ExternalKind, Parser, Payload, TypeRef};

use crate::emit::MathImport;

pub(crate) const ARENA_IMPORT: &str = "rumoca_private_arena";

pub(crate) struct BrowserArenaModule {
    pub(crate) bytes: Vec<u8>,
    pub(crate) pages: u32,
}

/// Only the browser engine sees these bytes. Portable artifacts keep the
/// original defined memory and the issuer's existing execution authority.
pub(crate) fn link_arena(
    bytes: &[u8],
) -> Result<Option<BrowserArenaModule>, wasmparser::BinaryReaderError> {
    let mut sections = Vec::new();
    let mut imports = None;
    let mut pages = None;
    for payload in Parser::new(0).parse_all(bytes) {
        let payload = payload?;
        match &payload {
            Payload::ImportSection(section) => {
                let Some(public) = public_memory_import(section.clone())? else {
                    return Ok(None);
                };
                imports = Some(public);
            }
            Payload::MemorySection(section) => {
                let Some(capacity) = fixed_arena_pages(section.clone())? else {
                    return Ok(None);
                };
                pages = Some(capacity);
            }
            Payload::ExportSection(section) if exports_private_memory(section.clone())? => {
                return Ok(None);
            }
            Payload::StartSection { .. } => return Ok(None),
            Payload::DataSection(data) if has_active_data(data.clone())? => {
                return Ok(None);
            }
            _ => {}
        }
        if let Some(section) = payload.as_section() {
            sections.push(section);
        }
    }
    let (Some(imports), Some(pages)) = (imports, pages) else {
        return Ok(None);
    };
    Ok(Some(BrowserArenaModule {
        bytes: link_sections(bytes, sections, imports, pages),
        pages,
    }))
}

/// Passive literal tables belong to the instance. Only an active segment
/// writes to memory during instantiation.
fn has_active_data(
    section: wasmparser::DataSectionReader<'_>,
) -> Result<bool, wasmparser::BinaryReaderError> {
    for segment in section {
        if !matches!(segment?.kind, DataKind::Passive) {
            return Ok(true);
        }
    }
    Ok(false)
}

/// Whether the module exports a memory other than the public one, index 0.
fn exports_private_memory(
    section: wasmparser::ExportSectionReader<'_>,
) -> Result<bool, wasmparser::BinaryReaderError> {
    for entry in section {
        let entry = entry?;
        if entry.kind == ExternalKind::Memory && entry.index != 0 {
            return Ok(true);
        }
    }
    Ok(false)
}

struct Imports {
    count: u32,
    entries: Range<usize>,
}

fn public_memory_import(
    section: wasmparser::ImportSectionReader<'_>,
) -> Result<Option<Imports>, wasmparser::BinaryReaderError> {
    let mut public = false;
    for entry in section.clone() {
        let entry = entry?;
        if entry.module != "env" {
            return Ok(None);
        }
        match entry.ty {
            TypeRef::Memory(ty) if !public && entry.name == "memory" && ordinary_memory(ty) => {
                public = true;
            }
            TypeRef::Func(_)
                if MathImport::ALL
                    .iter()
                    .any(|math| math.symbol() == entry.name) => {}
            _ => return Ok(None),
        }
    }
    Ok(public.then(|| Imports {
        count: section.count(),
        entries: section.original_position()..section.range().end,
    }))
}

fn ordinary_memory(ty: wasmparser::MemoryType) -> bool {
    !ty.memory64 && !ty.shared && ty.page_size_log2.is_none()
}

fn fixed_arena_pages(
    section: wasmparser::MemorySectionReader<'_>,
) -> Result<Option<u32>, wasmparser::BinaryReaderError> {
    if section.count() != 1 {
        return Ok(None);
    }
    let ty = section.into_iter().next().expect("one memory entry")?;
    Ok((ordinary_memory(ty)
        && ty.maximum == Some(ty.initial)
        && (1..=65_535).contains(&ty.initial))
    .then_some(ty.initial as u32))
}

fn link_sections(
    bytes: &[u8],
    sections: Vec<(u8, Range<usize>)>,
    imports: Imports,
    pages: u32,
) -> Vec<u8> {
    let mut import_payload = Vec::new();
    (imports.count + 1).encode(&mut import_payload);
    import_payload.extend_from_slice(&bytes[imports.entries]);
    "env".encode(&mut import_payload);
    ARENA_IMPORT.encode(&mut import_payload);
    EntityType::Memory(MemoryType {
        minimum: u64::from(pages),
        maximum: Some(u64::from(pages)),
        memory64: false,
        shared: false,
        page_size_log2: None,
    })
    .encode(&mut import_payload);
    let mut module = Module::new();
    for (id, range) in sections {
        let data = match id {
            id if id == u8::from(SectionId::Import) => &import_payload[..],
            id if id == u8::from(SectionId::Memory) => continue,
            _ => &bytes[range],
        };
        module.section(&RawSection { id, data });
    }
    module.finish()
}

#[cfg(test)]
mod tests;
