//! Dynamic FlatBuffer pack/unpack using schema reflection plus routing config.

use rumoca_signal_frame::SignalFrame;

use crate::bfbs::{BaseType, Field, Object, SchemaSet, WireTable};
use crate::config::{MessageConfig, RouteEntry};
use anyhow::{Context, ensure};
use std::collections::{BTreeMap, BTreeSet};

// ── Little-endian byte helpers ───────────────────────────────────────────

fn get_u8(buf: &[u8], off: usize) -> u8 {
    buf[off]
}
fn get_u16(buf: &[u8], off: usize) -> u16 {
    u16::from_le_bytes([buf[off], buf[off + 1]])
}
fn get_i32(buf: &[u8], off: usize) -> i32 {
    i32::from_le_bytes([buf[off], buf[off + 1], buf[off + 2], buf[off + 3]])
}
fn get_f32(buf: &[u8], off: usize) -> f32 {
    f32::from_le_bytes([buf[off], buf[off + 1], buf[off + 2], buf[off + 3]])
}
fn get_f64(buf: &[u8], off: usize) -> f64 {
    f64::from_le_bytes([
        buf[off],
        buf[off + 1],
        buf[off + 2],
        buf[off + 3],
        buf[off + 4],
        buf[off + 5],
        buf[off + 6],
        buf[off + 7],
    ])
}

fn put_u8(buf: &mut [u8], off: usize, v: u8) {
    buf[off] = v;
}
fn put_u16(buf: &mut [u8], off: usize, v: u16) {
    buf[off..off + 2].copy_from_slice(&v.to_le_bytes());
}
fn put_u32(buf: &mut [u8], off: usize, v: u32) {
    buf[off..off + 4].copy_from_slice(&v.to_le_bytes());
}
fn put_i32(buf: &mut [u8], off: usize, v: i32) {
    buf[off..off + 4].copy_from_slice(&v.to_le_bytes());
}
fn put_f32(buf: &mut [u8], off: usize, v: f32) {
    buf[off..off + 4].copy_from_slice(&v.to_le_bytes());
}
fn put_i64(buf: &mut [u8], off: usize, v: i64) {
    buf[off..off + 8].copy_from_slice(&v.to_le_bytes());
}
fn put_f64(buf: &mut [u8], off: usize, v: f64) {
    buf[off..off + 8].copy_from_slice(&v.to_le_bytes());
}

// ── Alignment helper ─────────────────────────────────────────────────────

fn align_up(offset: usize, align: usize) -> usize {
    (offset + align - 1) & !(align - 1)
}

// ── Unpack: read values from incoming flatbuffer ─────────────────────────

/// A precompiled instruction for reading one value from a flatbuffer.
#[derive(Debug, Clone)]
struct RouteOp {
    /// The variable name to store the result (from routing config).
    var: String,
    /// Scale factor to apply after reading.
    scale: f64,
    /// Vtable slot offset for the table field (e.g., 4 for id=0, 6 for id=1).
    vtable_slot: u16,
    /// If the field is a struct, the byte offset within that struct for the
    /// leaf scalar. If the field IS the scalar, this is 0.
    struct_byte_offset: u16,
    /// The scalar type to read.
    scalar_type: BaseType,
}

/// Reads a scalar value from a buffer at the given offset.
fn read_scalar(buf: &[u8], off: usize, base_type: BaseType) -> anyhow::Result<f64> {
    Ok(match base_type {
        BaseType::Bool => {
            let value = get_u8(buf, off);
            ensure!(value <= 1, "invalid Boolean wire value");
            f64::from(value)
        }
        BaseType::Byte => buf[off] as i8 as f64,
        BaseType::UByte | BaseType::UType => get_u8(buf, off) as f64,
        BaseType::Short => i16::from_le_bytes([buf[off], buf[off + 1]]) as f64,
        BaseType::UShort => get_u16(buf, off) as f64,
        BaseType::Int => get_i32(buf, off) as f64,
        BaseType::UInt => {
            u32::from_le_bytes([buf[off], buf[off + 1], buf[off + 2], buf[off + 3]]) as f64
        }
        BaseType::Long => {
            let value = i64::from_le_bytes(buf[off..off + 8].try_into()?);
            let real = value as f64;
            ensure!(
                real < 2_f64.powi(63) && real as i64 == value,
                "Integer wire value cannot be represented exactly as a signal"
            );
            real
        }
        BaseType::ULong => {
            let value = u64::from_le_bytes(buf[off..off + 8].try_into()?);
            let real = value as f64;
            ensure!(
                real < 2_f64.powi(64) && real as u64 == value,
                "unsigned wire value cannot be represented exactly as a signal"
            );
            real
        }
        BaseType::Float => get_f32(buf, off) as f64,
        BaseType::Double => get_f64(buf, off),
        _ => anyhow::bail!("unsupported wire scalar type"),
    })
}

/// Writes a scalar value to a buffer at the given offset.
fn write_scalar(buf: &mut [u8], off: usize, base_type: BaseType, val: f64) -> anyhow::Result<()> {
    validate_scalar_value(base_type, val)?;
    match base_type {
        BaseType::Bool => put_u8(buf, off, if val != 0.0 { 1 } else { 0 }),
        BaseType::Byte => put_u8(buf, off, val as i8 as u8),
        BaseType::UByte | BaseType::UType => put_u8(buf, off, val as u8),
        BaseType::Short => buf[off..off + 2].copy_from_slice(&(val as i16).to_le_bytes()),
        BaseType::UShort => put_u16(buf, off, val as u16),
        BaseType::Int => put_i32(buf, off, val as i32),
        BaseType::UInt => put_u32(buf, off, val as u32),
        BaseType::Long => put_i64(buf, off, val as i64),
        BaseType::ULong => buf[off..off + 8].copy_from_slice(&(val as u64).to_le_bytes()),
        BaseType::Float => put_f32(buf, off, val as f32),
        BaseType::Double => put_f64(buf, off, val),
        _ => anyhow::bail!("unsupported wire scalar type"),
    }
    Ok(())
}

fn validate_scalar_value(ty: BaseType, value: f64) -> anyhow::Result<()> {
    let range = match ty {
        BaseType::Bool => (0.0, 2.0),
        BaseType::Byte => (-128.0, 128.0),
        BaseType::UByte | BaseType::UType => (0.0, 256.0),
        BaseType::Short => (-32768.0, 32768.0),
        BaseType::UShort => (0.0, 65536.0),
        BaseType::Int => (-2_f64.powi(31), 2_f64.powi(31)),
        BaseType::UInt => (0.0, 2_f64.powi(32)),
        BaseType::Long => (-2_f64.powi(63), 2_f64.powi(63)),
        BaseType::ULong => (0.0, 2_f64.powi(64)),
        BaseType::Float => {
            ensure!((value as f32).is_finite(), "value exceeds Float32 domain");
            return Ok(());
        }
        BaseType::Double => return Ok(()),
        _ => anyhow::bail!("unsupported wire scalar type"),
    };
    ensure!(
        value.fract() == 0.0 && value >= range.0 && value < range.1,
        "value is outside routed scalar domain"
    );
    Ok(())
}

pub struct UnpackCodec {
    ops: Vec<RouteOp>,
    /// Size of the canonical all-inline encoding, for diagnostics only.
    expected_size: usize,
    file_ident: Option<String>,
    required: Vec<(usize, usize)>,
}

impl UnpackCodec {
    /// Compile an unpack codec from schema + routing config.
    ///
    /// `config.root_type` names the table. `config.route` maps field paths
    /// to logical signal names.
    pub fn compile(schema: &SchemaSet, config: &MessageConfig) -> anyhow::Result<Self> {
        let plan = RoutingPlan::compile(schema, config)?;
        let mut names = BTreeSet::new();
        for op in &plan.ops {
            ensure!(names.insert(&op.var), "duplicate routed value {}", op.var);
        }
        Ok(Self {
            ops: plan.ops,
            expected_size: plan.layout.total_size,
            required: plan.required,
            file_ident: plan.file_ident.map(str::to_owned),
        })
    }

    /// Expected packet size for this message type.
    pub fn expected_size(&self) -> usize {
        self.expected_size
    }

    /// Unpack a flatbuffer message into variable values.
    pub fn unpack(&self, buf: &[u8]) -> anyhow::Result<SignalFrame> {
        let table = WireTable::root(buf, self.file_ident.as_deref())?;
        for &(slot, size) in &self.required {
            ensure!(
                table.field(slot, size)?.is_some(),
                "required schema field absent"
            );
        }
        let mut values = SignalFrame::new();
        for op in &self.ops {
            let size = op.struct_byte_offset as usize + op.scalar_type.scalar_size();
            let field = table
                .field(op.vtable_slot as usize, size)?
                .with_context(|| format!("required routed field '{}' absent", op.var))?;
            let raw = read_scalar(buf, field + op.struct_byte_offset as usize, op.scalar_type)?;
            let value = raw * op.scale;
            ensure!(
                value.is_finite(),
                "non-finite routed value for '{}'",
                op.var
            );
            values.insert(op.var.clone(), value);
        }
        Ok(values)
    }
}

/// Compile a single field path (e.g., "motors.m0") into an RouteOp.
fn compile_route(
    schema: &SchemaSet,
    fields: &BTreeMap<&str, &Field>,
    field_path: &str,
    route: &RouteEntry,
) -> anyhow::Result<RouteOp> {
    let parts = split_field_path(field_path);

    if parts.is_empty() {
        anyhow::bail!("empty field path");
    }

    // First part: table field
    let table_field = fields
        .get(parts[0])
        .with_context(|| format!("unknown routed field '{}'", parts[0]))?;
    ensure!(
        !table_field.deprecated,
        "deprecated routed field '{field_path}'"
    );

    let vtable_slot = table_field.offset;
    validate_route(route)?;

    if parts.len() == 1 {
        // Direct scalar field on the table
        if table_field.field_type.base_type.scalar_size() == 0 {
            anyhow::bail!(
                "field path '{}' points to a struct/table, need a leaf scalar (e.g., '{}.fieldname')",
                field_path,
                field_path
            );
        }
        return Ok(RouteOp {
            var: route.name().to_string(),
            scale: route.scale(),
            vtable_slot,
            struct_byte_offset: 0,
            scalar_type: table_field.field_type.base_type,
        });
    }

    // Multi-part: table_field must be an Obj (struct)
    if table_field.field_type.base_type != BaseType::Obj {
        anyhow::bail!(
            "field '{}' is not a struct/table, cannot access sub-field '{}'",
            parts[0],
            parts[1]
        );
    }

    // Resolve the struct
    let struct_obj = schema
        .objects
        .get(table_field.field_type.index as usize)
        .ok_or_else(|| {
            anyhow::anyhow!("object index {} out of range", table_field.field_type.index)
        })?;

    if !struct_obj.is_struct {
        anyhow::bail!(
            "nested tables not supported in routing (field '{}' is a table, not a struct)",
            parts[0]
        );
    }

    // Walk remaining path through the struct
    let mut current_struct = struct_obj;
    let mut byte_offset: u16 = 0;

    for &part in &parts[1..parts.len() - 1] {
        let f = current_struct.field_by_name(part).ok_or_else(|| {
            anyhow::anyhow!(
                "field '{}' not found in struct {}",
                part,
                current_struct.name
            )
        })?;
        if f.field_type.base_type != BaseType::Obj {
            anyhow::bail!("field '{}' is a scalar, cannot descend further", part);
        }
        byte_offset = byte_offset
            .checked_add(f.offset)
            .context("nested struct offset overflow")?;
        current_struct = schema
            .objects
            .get(f.field_type.index as usize)
            .ok_or_else(|| anyhow::anyhow!("object index {} out of range", f.field_type.index))?;
        ensure!(current_struct.is_struct, "nested tables are not supported");
    }

    let leaf_name = parts[parts.len() - 1];
    let leaf_field = current_struct.field_by_name(leaf_name).ok_or_else(|| {
        anyhow::anyhow!(
            "field '{}' not found in struct {}",
            leaf_name,
            current_struct.name
        )
    })?;

    if leaf_field.field_type.base_type.scalar_size() == 0 {
        anyhow::bail!("field path '{}' ends at a struct, not a scalar", field_path);
    }

    byte_offset = byte_offset
        .checked_add(leaf_field.offset)
        .context("nested struct offset overflow")?;
    validate_leaf_extent(
        struct_obj,
        byte_offset as usize,
        leaf_field.field_type.base_type,
    )?;

    Ok(RouteOp {
        var: route.name().to_string(),
        scale: route.scale(),
        vtable_slot,
        struct_byte_offset: byte_offset,
        scalar_type: leaf_field.field_type.base_type,
    })
}

// ── Pack: build outgoing flatbuffer ──────────────────────────────────────

/// A precompiled instruction for writing one value into a flatbuffer.
#[derive(Debug, Clone)]
struct PackOp {
    /// The variable name to read from (from routing config).
    var: String,
    /// Scale factor: value is divided by this before writing (inverse of unpack).
    scale: f64,
    /// Absolute byte offset in the output buffer where this scalar goes.
    buf_offset: usize,
    /// The scalar type to write.
    scalar_type: BaseType,
}

pub struct PackCodec {
    /// Pre-filled template buffer (vtable, root offset, file_id all set).
    template: Vec<u8>,
    /// Write operations to fill in field values.
    ops: Vec<PackOp>,
}

impl PackCodec {
    /// Compile a pack codec from schema + routing config.
    ///
    /// Computes a fixed-size buffer layout for the message and builds a
    /// template with vtable and structural bytes pre-filled.
    pub fn compile(schema: &SchemaSet, config: &MessageConfig) -> anyhow::Result<Self> {
        let RoutingPlan {
            layout,
            file_ident,
            ops: routes,
            required,
        } = RoutingPlan::compile(schema, config)?;
        let mut template = vec![0u8; layout.total_size];
        put_u32(&mut template, 0, layout.table_off as u32);
        if let Some(fid) = file_ident {
            template[4..8].copy_from_slice(fid.as_bytes());
        }
        put_u16(&mut template, layout.vtable_off, layout.vtable_size as u16);
        put_u16(
            &mut template,
            layout.vtable_off + 2,
            layout.object_size as u16,
        );
        put_u32(
            &mut template,
            layout.table_off,
            (layout.table_off - layout.vtable_off) as u32,
        );

        // A zero vtable slot means absent. This preserves the receiver's
        // schema default or null, even when its default is nonzero. A routed
        // value is always present, including an explicitly routed zero.
        let mut ops = Vec::with_capacity(routes.len());
        for route in routes {
            let slot = usize::from(route.vtable_slot);
            let offset = *layout
                .positions
                .get(&slot)
                .context("routed slot not in layout")?;
            put_u16(
                &mut template,
                layout.vtable_off + slot,
                u16::try_from(offset)?,
            );
            ops.push(PackOp {
                var: route.var,
                scale: route.scale,
                buf_offset: layout.table_off + offset + usize::from(route.struct_byte_offset),
                scalar_type: route.scalar_type,
            });
        }
        for (slot, _) in required {
            ensure!(
                get_u16(&template, layout.vtable_off + slot) != 0,
                "required schema field has no route"
            );
        }

        Ok(Self { template, ops })
    }

    /// Pack variable values into a flatbuffer message.
    pub fn pack(&self, values: &SignalFrame) -> anyhow::Result<Vec<u8>> {
        let mut buf = self.template.clone();
        for op in &self.ops {
            let val = values
                .get(&op.var)
                .copied()
                .with_context(|| format!("required routed value '{}' absent", op.var))?;
            let scaled = val / op.scale;
            ensure!(
                scaled.is_finite(),
                "non-finite routed value for '{}'",
                op.var
            );
            write_scalar(&mut buf, op.buf_offset, op.scalar_type, scaled)?;
        }
        Ok(buf)
    }

    /// Size of the packed message.
    pub fn size(&self) -> usize {
        self.template.len()
    }
}

/// Compile one restricted inline FlatBuffer layout. Unsupported union,
/// variable-length or indirect table fields cannot masquerade as scalars.
struct TableLayout {
    vtable_off: usize,
    vtable_size: usize,
    table_off: usize,
    object_size: usize,
    total_size: usize,
    positions: BTreeMap<usize, usize>,
}

fn field_layout(schema: &SchemaSet, field: &Field) -> anyhow::Result<(usize, usize)> {
    if field.field_type.base_type == BaseType::Obj {
        let obj = schema
            .objects
            .get(usize::try_from(field.field_type.index)?)
            .context("reflected object index out of range")?;
        ensure!(obj.is_struct, "nested table fields are not supported");
        let align = usize::try_from(obj.minalign)?;
        let size = usize::try_from(obj.bytesize)?;
        ensure!(
            align.is_power_of_two()
                && align <= 64
                && size > 0
                && size <= u16::MAX as usize
                && size.is_multiple_of(align),
            "invalid inline struct size/alignment"
        );
        return Ok((align, size));
    }
    let size = field.field_type.base_type.scalar_size();
    ensure!(size > 0, "unsupported non-scalar field '{}'", field.name);
    Ok((size, size))
}

fn table_layout(
    schema: &SchemaSet,
    root: &Object,
    has_file_id: bool,
) -> anyhow::Result<TableLayout> {
    let mut fields: Vec<_> = root.fields.iter().collect();
    fields.sort_by_key(|f| f.id);
    let slots = fields.last().map_or(0, |f| usize::from(f.id) + 1);
    let vtable_size = 4 + slots * 2;
    ensure!(
        vtable_size <= u16::MAX as usize,
        "vtable exceeds wire width"
    );
    let vtable_off = if has_file_id { 8 } else { 4 };
    let mut cursor = 4;
    let mut max_align = 4;
    let mut previous = None;
    let mut positions = BTreeMap::new();
    for field in fields {
        ensure!(previous != Some(field.id), "duplicate reflected field id");
        previous = Some(field.id);
        ensure!(
            usize::from(field.offset) == 4 + usize::from(field.id) * 2,
            "inconsistent reflected vtable slot"
        );
        let (align, size) = field_layout(schema, field)?;
        max_align = max_align.max(align);
        cursor = align_up(cursor, align);
        positions.insert(usize::from(field.offset), cursor);
        cursor += size;
        ensure!(cursor <= u16::MAX as usize, "table exceeds wire width");
    }
    let object_size = align_up(cursor, max_align);
    ensure!(
        object_size <= u16::MAX as usize,
        "aligned table exceeds wire width"
    );
    let table_off = align_up(vtable_off + vtable_size, max_align);
    Ok(TableLayout {
        vtable_off,
        vtable_size,
        table_off,
        object_size,
        total_size: table_off + object_size,
        positions,
    })
}

fn validate_route(route: &RouteEntry) -> anyhow::Result<()> {
    ensure!(!route.name().is_empty(), "empty routed value name");
    ensure!(
        route.scale().is_finite() && route.scale() != 0.0,
        "invalid route scale"
    );
    Ok(())
}

fn validate_leaf_extent(root: &Object, offset: usize, ty: BaseType) -> anyhow::Result<()> {
    ensure!(
        root.is_struct
            && offset
                .checked_add(ty.scalar_size())
                .is_some_and(|end| end <= root.bytesize.max(0) as usize),
        "routed leaf exceeds its inline struct"
    );
    Ok(())
}

/// The two directions share one checked path resolver. No reflection or
/// name resolution is needed when processing an individual packet.
struct RoutingPlan<'a> {
    file_ident: Option<&'a str>,
    layout: TableLayout,
    ops: Vec<RouteOp>,
    required: Vec<(usize, usize)>,
}

impl<'a> RoutingPlan<'a> {
    fn compile(schema: &'a SchemaSet, config: &MessageConfig) -> anyhow::Result<Self> {
        let root = schema
            .object_by_name(&config.root_type)
            .with_context(|| format!("unknown root table '{}'", config.root_type))?;
        ensure!(
            !root.is_struct,
            "root type '{}' must be a table",
            config.root_type
        );
        let file_ident = schema.file_ident_for_root(&config.root_type);
        let layout = table_layout(schema, root, file_ident.is_some())?;
        let mut required = Vec::new();
        let mut fields = BTreeMap::new();
        for field in &root.fields {
            fields.insert(field.name.as_str(), field);
            if field.required {
                let (_, size) = field_layout(schema, field)?;
                required.push((usize::from(field.offset), size));
            }
        }
        let ops = config
            .route
            .iter()
            .map(|(path, route)| compile_route(schema, &fields, path, route))
            .collect::<anyhow::Result<_>>()?;
        Ok(Self {
            file_ident,
            layout,
            ops,
            required,
        })
    }
}

fn split_field_path(field_path: &str) -> Vec<&str> {
    let mut parts = Vec::new();
    let mut start = 0;
    for (idx, ch) in field_path.char_indices() {
        if ch == '.' {
            parts.push(&field_path[start..idx]);
            start = idx + 1;
        }
    }
    parts.push(&field_path[start..]);
    parts
}
