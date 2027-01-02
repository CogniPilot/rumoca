//! Minimal .bfbs (Binary FlatBuffer Schema) parser.
//!
//! A .bfbs file is itself a FlatBuffer whose schema is `reflection.fbs`.
//! We parse it using raw flatbuffer binary traversal — no generated code
//! or external flatbuffers crate needed.

use anyhow::{Context, Result, ensure};
use std::collections::{BTreeMap, BTreeSet};
use std::path::Path;

// ── BaseType enum (from reflection.fbs) ──────────────────────────────────

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
#[repr(u8)]
pub enum BaseType {
    None = 0,
    UType = 1,
    Bool = 2,
    Byte = 3,
    UByte = 4,
    Short = 5,
    UShort = 6,
    Int = 7,
    UInt = 8,
    Long = 9,
    ULong = 10,
    Float = 11,
    Double = 12,
    String = 13,
    Vector = 14,
    Obj = 15,
    Union = 16,
    Array = 17,
}

impl BaseType {
    fn from_u8(v: u8) -> Self {
        match v {
            0 => Self::None,
            1 => Self::UType,
            2 => Self::Bool,
            3 => Self::Byte,
            4 => Self::UByte,
            5 => Self::Short,
            6 => Self::UShort,
            7 => Self::Int,
            8 => Self::UInt,
            9 => Self::Long,
            10 => Self::ULong,
            11 => Self::Float,
            12 => Self::Double,
            13 => Self::String,
            14 => Self::Vector,
            15 => Self::Obj,
            16 => Self::Union,
            17 => Self::Array,
            _ => Self::None,
        }
    }

    /// Size in bytes of a scalar base type, or 0 for non-scalar.
    pub fn scalar_size(self) -> usize {
        match self {
            Self::Bool | Self::Byte | Self::UByte | Self::UType => 1,
            Self::Short | Self::UShort => 2,
            Self::Int | Self::UInt | Self::Float => 4,
            Self::Long | Self::ULong | Self::Double => 8,
            _ => 0,
        }
    }
}

// ── Parsed schema types ──────────────────────────────────────────────────

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct FieldType {
    pub base_type: BaseType,
    pub element: BaseType,
    /// Index into the schema's objects array (for Obj base_type).
    pub index: i32,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Field {
    pub name: String,
    pub field_type: FieldType,
    /// For tables: field id (vtable slot index, 0-based).
    /// For structs: byte offset within the struct.
    pub id: u16,
    pub offset: u16,
    // Exact reflection values. f64 equality would discard signed zero and
    // make identical NaN defaults compare unequal.
    default_integer: i64,
    default_real_bits: u64,
    optional: bool,
    pub(crate) required: bool,
    pub(crate) deprecated: bool,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Object {
    pub name: String,
    pub fields: Vec<Field>,
    pub is_struct: bool,
    pub minalign: i32,
    pub bytesize: i32,
}

impl Object {
    pub fn field_by_name(&self, name: &str) -> Option<&Field> {
        self.fields.iter().find(|f| f.name == name)
    }

    fn resolve_indices(&mut self, indices: &[usize]) -> Result<()> {
        self.fields.sort_unstable_by(|a, b| a.name.cmp(&b.name));
        ensure!(
            self.fields.windows(2).all(|w| w[0].name != w[1].name),
            "duplicate field in {}",
            self.name
        );
        for field in &mut self.fields {
            let ty = &mut field.field_type;
            if ty.base_type == BaseType::Obj || ty.element == BaseType::Obj {
                let index = usize::try_from(ty.index)?;
                ty.index = i32::try_from(
                    *indices
                        .get(index)
                        .context("reflected object index is out of range")?,
                )?;
            }
        }
        Ok(())
    }
}

#[derive(Debug, Clone)]
pub struct Schema {
    pub objects: Vec<Object>,
    pub file_ident: Option<String>,
    pub root_type: Option<String>,
}

impl Schema {
    pub fn object_by_name(&self, name: &str) -> Option<&Object> {
        self.objects.iter().find(|o| o.name == name)
    }
}

// ── Merged schema set from multiple .bfbs files ──────────────────────────

#[derive(Debug, Clone, Default)]
pub struct SchemaSet {
    pub(crate) objects: Vec<Object>,
    name_to_idx: BTreeMap<String, usize>,
    /// A file identifier belongs to its reflected root declaration only.
    root_idents: BTreeMap<String, Option<String>>,
}

impl SchemaSet {
    pub fn new() -> Self {
        Self::default()
    }

    pub fn load_bfbs(&mut self, path: &Path) -> Result<()> {
        let schema = parse_bfbs(&std::fs::read(path)?)?;
        self.merge(schema)
    }

    fn merge(&mut self, schema: Schema) -> Result<()> {
        // Resolve references into the future combined index without copying
        // or mutating the already admitted schemas. Only new objects are staged.
        let mut indices = Vec::with_capacity(schema.objects.len());
        let mut seen = BTreeSet::new();
        let mut next = self.objects.len();
        for object in &schema.objects {
            ensure!(
                seen.insert(object.name.as_str()),
                "duplicate reflected object {}",
                object.name
            );
            let index = self
                .name_to_idx
                .get(&object.name)
                .copied()
                .unwrap_or_else(|| {
                    let index = next;
                    next += 1;
                    index
                });
            indices.push(index);
        }
        if let Some(root) = &schema.root_type {
            ensure!(
                seen.contains(root.as_str()),
                "missing reflected root declaration"
            );
            if let Some(previous) = self.root_idents.get(root) {
                ensure!(
                    *previous == schema.file_ident,
                    "conflicting file identifier for {root}"
                );
            }
        }
        let mut staged = Vec::with_capacity(next - self.objects.len());
        for (index, mut object) in indices.iter().zip(schema.objects) {
            object.resolve_indices(&indices)?;
            if let Some(previous) = self.objects.get(*index) {
                ensure!(
                    *previous == object,
                    "conflicting object declaration {}",
                    object.name
                );
            } else {
                staged.push(object);
            }
        }
        for object in staged {
            self.name_to_idx
                .insert(object.name.clone(), self.objects.len());
            self.objects.push(object);
        }
        if let Some(root) = schema.root_type {
            self.root_idents.insert(root, schema.file_ident);
        }
        Ok(())
    }

    pub fn object_by_name(&self, name: &str) -> Option<&Object> {
        self.name_to_idx
            .get(name)
            .and_then(|&i| self.objects.get(i))
    }

    pub(crate) fn file_ident_for_root(&self, name: &str) -> Option<&str> {
        self.root_idents.get(name).and_then(Option::as_deref)
    }
}

// All unchecked wire offsets stop at this owner. Accessors check the complete
// byte range, including vtable/header and each indirect vector/string extent.
#[derive(Clone, Copy)]
pub(crate) struct WireTable<'a> {
    bytes: &'a [u8],
    table: usize,
    vtable: usize,
    vtable_size: usize,
    object_size: usize,
}

fn bytes_at<const N: usize>(buf: &[u8], offset: usize) -> Result<[u8; N]> {
    let end = offset.checked_add(N).context("wire offset overflow")?;
    Ok(buf
        .get(offset..end)
        .context("truncated wire field")?
        .try_into()?)
}

fn offset_at(buf: &[u8], offset: usize) -> Result<usize> {
    let delta = u32::from_le_bytes(bytes_at(buf, offset)?) as usize;
    ensure!(delta > 0, "zero indirect offset");
    let target = offset.checked_add(delta).context("wire offset overflow")?;
    ensure!(target < buf.len(), "indirect offset out of range");
    Ok(target)
}

impl<'a> WireTable<'a> {
    pub(crate) fn root(bytes: &'a [u8], identifier: Option<&str>) -> Result<Self> {
        if let Some(identifier) = identifier {
            ensure!(
                bytes.get(4..8) == Some(identifier.as_bytes()),
                "wire identifier mismatch"
            );
        }
        let root = offset_at(bytes, 0)?;
        ensure!(
            root >= if identifier.is_some() { 8 } else { 4 },
            "root overlaps wire prefix"
        );
        Self::new(bytes, root)
    }

    fn new(bytes: &'a [u8], table: usize) -> Result<Self> {
        let delta = i32::from_le_bytes(bytes_at(bytes, table)?);
        let vtable = usize::try_from(i64::try_from(table)? - i64::from(delta))
            .context("vtable offset out of range")?;
        let vtable_size = u16::from_le_bytes(bytes_at(bytes, vtable)?) as usize;
        let object_size = u16::from_le_bytes(bytes_at(bytes, vtable + 2)?) as usize;
        ensure!(
            vtable_size >= 4 && vtable_size.is_multiple_of(2),
            "invalid vtable length"
        );
        ensure!(object_size >= 4, "invalid table length");
        let vtable_end = vtable
            .checked_add(vtable_size)
            .context("vtable extent overflow")?;
        let table_end = table
            .checked_add(object_size)
            .context("table extent overflow")?;
        ensure!(
            vtable_end <= bytes.len() && table_end <= bytes.len(),
            "truncated table or vtable"
        );
        ensure!(
            vtable_end <= table || table_end <= vtable,
            "overlapping table and vtable"
        );
        Ok(Self {
            bytes,
            table,
            vtable,
            vtable_size,
            object_size,
        })
    }

    pub(crate) fn field(self, slot: usize, size: usize) -> Result<Option<usize>> {
        ensure!(slot >= 4 && slot.is_multiple_of(2), "invalid vtable slot");
        if slot >= self.vtable_size {
            return Ok(None);
        }
        let offset = u16::from_le_bytes(bytes_at(self.bytes, self.vtable + slot)?) as usize;
        if offset == 0 {
            return Ok(None);
        }
        ensure!(
            offset >= 4
                && offset
                    .checked_add(size)
                    .is_some_and(|end| end <= self.object_size),
            "field exceeds table extent"
        );
        Ok(Some(self.table + offset))
    }

    fn slot(self, field: usize, size: usize) -> Result<Option<usize>> {
        self.field(4 + field * 2, size)
    }

    fn scalar<const N: usize>(self, field: usize, default: [u8; N]) -> Result<[u8; N]> {
        match self.slot(field, N)? {
            Some(offset) => bytes_at(self.bytes, offset),
            None => Ok(default),
        }
    }

    fn flag(self, field: usize) -> Result<bool> {
        match self.scalar(field, [0])?[0] {
            0 => Ok(false),
            1 => Ok(true),
            _ => anyhow::bail!("invalid Boolean reflection flag"),
        }
    }

    fn nested(self, field: usize) -> Result<Option<Self>> {
        self.slot(field, 4)?
            .map(|at| Self::new(self.bytes, offset_at(self.bytes, at)?))
            .transpose()
    }

    fn string(self, field: usize) -> Result<Option<String>> {
        let Some(at) = self.slot(field, 4)? else {
            return Ok(None);
        };
        let start = offset_at(self.bytes, at)?;
        let len = u32::from_le_bytes(bytes_at(self.bytes, start)?) as usize;
        let end = (start + 4)
            .checked_add(len)
            .context("string extent overflow")?;
        let text = self.bytes.get(start + 4..end).context("truncated string")?;
        ensure!(self.bytes.get(end) == Some(&0), "unterminated wire string");
        Ok(Some(std::str::from_utf8(text)?.to_string()))
    }

    fn vector(self, field: usize) -> Result<Vec<Self>> {
        let Some(at) = self.slot(field, 4)? else {
            return Ok(Vec::new());
        };
        let start = offset_at(self.bytes, at)?;
        let count = u32::from_le_bytes(bytes_at(self.bytes, start)?) as usize;
        let data = start + 4;
        let size = count
            .checked_mul(4)
            .context("wire vector extent overflow")?;
        ensure!(
            data.checked_add(size)
                .is_some_and(|end| end <= self.bytes.len()),
            "truncated vector"
        );
        (0..count)
            .map(|i| Self::new(self.bytes, offset_at(self.bytes, data + i * 4)?))
            .collect()
    }
}

fn parse_type(table: WireTable<'_>) -> Result<FieldType> {
    Ok(FieldType {
        base_type: BaseType::from_u8(table.scalar(0, [0])?[0]),
        element: BaseType::from_u8(table.scalar(1, [0])?[0]),
        index: i32::from_le_bytes(table.scalar(2, (-1_i32).to_le_bytes())?),
    })
}

fn parse_field(table: WireTable<'_>) -> Result<Field> {
    Ok(Field {
        name: table.string(0)?.context("reflected field missing name")?,
        field_type: parse_type(table.nested(1)?.context("reflected field missing type")?)?,
        id: u16::from_le_bytes(table.scalar(2, [0; 2])?),
        offset: u16::from_le_bytes(table.scalar(3, [0; 2])?),
        default_integer: i64::from_le_bytes(table.scalar(4, [0; 8])?),
        default_real_bits: u64::from_le_bytes(table.scalar(5, [0; 8])?),
        deprecated: table.flag(6)?,
        required: table.flag(7)?,
        optional: table.flag(11)?,
    })
}

fn parse_object(table: WireTable<'_>) -> Result<Object> {
    Ok(Object {
        name: table.string(0)?.context("reflected object missing name")?,
        fields: table
            .vector(1)?
            .into_iter()
            .map(parse_field)
            .collect::<Result<_>>()?,
        is_struct: table.flag(2)?,
        minalign: i32::from_le_bytes(table.scalar(3, [0; 4])?),
        bytesize: i32::from_le_bytes(table.scalar(4, [0; 4])?),
    })
}

/// Read the reflection schema's declared root table (field 4), not its
/// namespace or first file identifier. Malformed wire evidence is rejected.
pub fn parse_bfbs(buf: &[u8]) -> Result<Schema> {
    let root = WireTable::root(buf, Some("BFBS"))?;
    let file_ident = root.string(2)?.filter(|s| !s.is_empty());
    if let Some(ident) = &file_ident {
        ensure!(
            ident.len() == 4 && ident.is_ascii(),
            "invalid reflected file identifier"
        );
    }
    let root_type = root
        .nested(4)?
        .map(|table| table.string(0))
        .transpose()?
        .flatten();
    ensure!(
        file_ident.is_none() || root_type.is_some(),
        "identifier without reflected root"
    );
    let objects = root
        .vector(0)?
        .into_iter()
        .map(parse_object)
        .collect::<Result<Vec<_>>>()?;
    ensure!(!objects.is_empty(), "empty reflection schema");
    Ok(Schema {
        objects,
        file_ident,
        root_type,
    })
}
