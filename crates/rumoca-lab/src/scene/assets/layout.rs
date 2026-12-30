//! Zero-copy GLB chunk and buffer-view ranges. Each layout is checked before
//! a renderer may request attribute data, including the final strided row.
use super::{Result, schema};
use serde_json::Value;
use std::ops::Range;

fn word(bytes: &[u8], i: usize) -> Result<usize> {
    let word = bytes.get(i..i + 4).ok_or("Truncated GLB header")?;
    Ok(u32::from_le_bytes(word.try_into().unwrap()) as usize)
}

pub(super) fn chunks(bytes: &[u8]) -> Result<(Value, Range<usize>)> {
    if !bytes.starts_with(b"glTF") || word(bytes, 4)? != 2 || word(bytes, 8)? != bytes.len() {
        return Err("Invalid GLB 2 header".into());
    }
    let mut metadata = None;
    let mut binary = None;
    let mut start = 12;
    while start < bytes.len() {
        let chunk = &bytes[start..];
        let length = word(chunk, 0)?;
        if length % 4 != 0 || chunk.len() < 8 || length > chunk.len() - 8 {
            return Err("Invalid GLB chunk length".into());
        }
        let range = start + 8..start + 8 + length;
        match &chunk[4..8] {
            b"JSON" if start == 12 => {
                metadata = Some(serde_json::from_slice(&bytes[range]).map_err(|e| e.to_string())?);
            }
            _ if start == 12 => return Err("Expected initial GLB JSON chunk".into()),
            b"JSON" => return Err("Duplicate GLB JSON chunk".into()),
            b"BIN\0" if binary.is_none() => binary = Some(range),
            b"BIN\0" => return Err("Duplicate GLB binary chunk".into()),
            _ => (),
        }
        start += 8 + length;
    }
    Ok((metadata.ok_or("Missing GLB JSON")?, binary.unwrap_or(0..0)))
}

pub(super) fn integer(v: &Value) -> Result<usize> {
    let n = v.as_u64().ok_or("Expected a glTF index or length")?;
    usize::try_from(n).map_err(|_| "glTF value exceeds address space".into())
}

pub(super) fn buffer_views(root: &Value, binary: &Range<usize>) -> Result<Vec<Range<usize>>> {
    let buffers = schema::array(root, "buffers")?;
    if buffers.is_empty() && binary.is_empty() && schema::array(root, "bufferViews")?.is_empty() {
        return Ok(Vec::new());
    }
    if buffers.len() != 1 || buffers[0].get("uri").is_some() {
        return Err("Expected one embedded glTF buffer".into());
    }
    let n = integer(&buffers[0]["byteLength"])?;
    if n > binary.len() || binary.len() - n > 3 {
        return Err("GLB buffer length differs from binary chunk".into());
    }
    schema::array(root, "bufferViews")?
        .iter()
        .map(|view| {
            let start = integer(&view["byteOffset"])?;
            let size = integer(&view["byteLength"])?;
            if integer(&view["buffer"])? != 0 || size == 0 || start > n || size > n - start {
                return Err("Buffer view outside GLB binary chunk".into());
            }
            let offset = binary.start + start;
            Ok(offset..offset + size)
        })
        .collect()
}

#[derive(Debug, Clone)]
pub(super) struct Layout {
    pub(super) count: usize,
    pub(super) size: usize,
    pub(super) component: usize,
    pub(super) normalized: bool,
    width: usize,
    stride: usize,
    start: usize,
}

impl Layout {
    pub(super) fn read(a: &Value, rows: &[Value], views: &[Range<usize>]) -> Result<Self> {
        if a.get("sparse").is_some() {
            return Err("Sparse glTF accessor is unsupported".into());
        }
        let view = integer(&a["bufferView"])?;
        let bytes = views.get(view).ok_or("Missing glTF buffer view")?;
        let (component, width, size) = schema::format(a)?;
        let count = integer(&a["count"])?;
        let offset = integer(&a["byteOffset"])?;
        let packed = width * size;
        let stride = match integer(&rows[view]["byteStride"])? {
            0 => packed,
            s if (4..=252).contains(&s) && s % 4 == 0 => s,
            _ => return Err("Invalid glTF byte stride".into()),
        };
        if count == 0
            || stride < packed
            || offset > bytes.len()
            || packed > bytes.len() - offset
            || count - 1 > (bytes.len() - offset - packed) / stride
        {
            return Err("Accessor outside glTF buffer view".into());
        }
        let normalized = a["normalized"] == true;
        if normalized && component >= 5125 {
            return Err("Invalid normalized glTF component".into());
        }
        Ok(Self {
            count,
            size,
            component,
            normalized,
            width,
            stride,
            start: bytes.start + offset,
        })
    }

    fn rows<'a>(&self, bytes: &'a [u8]) -> impl Iterator<Item = &'a [u8]> {
        bytes[self.start..].chunks(self.stride).take(self.count)
    }

    pub(super) fn values(&self, bytes: &[u8]) -> Vec<f32> {
        let mut result = Vec::with_capacity(self.count * self.size);
        if self.component == 5126 && self.stride == self.width * self.size {
            let end = self.start + self.count * self.stride;
            result.extend(
                bytes[self.start..end]
                    .chunks_exact(4)
                    .map(|c| f32::from_le_bytes(c.try_into().unwrap())),
            );
        } else {
            for row in self.rows(bytes) {
                for code in row.chunks_exact(self.width).take(self.size) {
                    result.push(self.decode(code));
                }
            }
        }
        result
    }

    fn decode(&self, code: &[u8]) -> f32 {
        let (value, scale) = match self.component {
            5120 => (code[0] as i8 as f32, 127.),
            5121 => (code[0] as f32, 255.),
            5122 => (i16::from_le_bytes(code.try_into().unwrap()) as f32, 32767.),
            5123 => (u16::from_le_bytes(code.try_into().unwrap()) as f32, 65535.),
            5125 => return u32::from_le_bytes(code.try_into().unwrap()) as f32,
            5126 => return f32::from_le_bytes(code.try_into().unwrap()),
            _ => unreachable!("validated GLB component"),
        };
        if self.normalized {
            (value / scale).max(-1.)
        } else {
            value
        }
    }

    pub(super) fn indices(&self, bytes: &[u8]) -> Result<Vec<u32>> {
        if self.normalized || self.size != 1 || !matches!(self.component, 5121 | 5123 | 5125) {
            return Err("Expected unsigned scalar glTF indices".into());
        }
        Ok(self
            .rows(bytes)
            .map(|row| match self.width {
                1 => row[0] as u32,
                2 => u16::from_le_bytes(row[..2].try_into().unwrap()) as u32,
                _ => u32::from_le_bytes(row[..4].try_into().unwrap()),
            })
            .collect())
    }
}
