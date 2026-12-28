// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Read MuJoCo's compiled model directly. No process, FFI or plugin loading.
//! Wire order adapted from MuJoCo 3.17.0 src/engine/engine_io.c and
//! include/mujoco/mjxmacro.h (Copyright 2021 DeepMind Technologies Limited,
//! Apache-2.0). Read bytes by value, never overlay a C struct on input memory.
use anyhow::{Context, Result, bail, ensure};
use std::collections::BTreeMap;

mod entity;
mod sensors;
mod training;

const LAYOUT: &str = include_str!("mjb/3.17.0.layout");
const MAGIC: i32 = 54321;
const VERSION: i32 = 3017000;

#[derive(Debug)]
struct Column<'a> {
    kind: &'static str,
    width: usize,
    data: &'a [u8],
}

/// Checked index into a double-precision, little-endian compiled model.
/// The version and complete set of dimensions are checked before borrowing any
/// array. Negative capacity sentinels do not denote array lengths.
#[derive(Debug)]
pub struct Model<'a> {
    fields: BTreeMap<&'static str, Column<'a>>,
    sizes: BTreeMap<&'static str, i64>,
    pub step: f64,
    pub gravity: [f64; 3],
    pub mean_inertia: f64,
    pub integrator: i32,
    pub cone: i32,
    pub solver: i32,
    pub disable_flags: i32,
    pub features: [u8; 3],
}

fn take<'a>(remaining: &mut &'a [u8], count: usize, name: &str) -> Result<&'a [u8]> {
    remaining
        .split_off(..count)
        .with_context(|| format!("truncated MJB at {name}, need {count} bytes"))
}

fn real(bytes: &[u8]) -> Result<f64> {
    let x = f64::from_le_bytes(bytes.try_into()?);
    ensure!(x.is_finite(), "non-finite value");
    Ok(x)
}

fn extent(token: &str, sizes: &BTreeMap<&str, i64>) -> Result<usize> {
    token.split('*').try_fold(1usize, |n, s| {
        let count = match sizes.get(s) {
            Some(&x) => usize::try_from(x).with_context(|| format!("invalid dimension {s}={x}"))?,
            None => s.parse::<usize>().context("invalid MJB layout")?,
        };
        n.checked_mul(count).context("dimension overflow")
    })
}

fn check_header(bytes: &mut &[u8], sizes: usize, fields: usize) -> Result<()> {
    let mut header = [0; 5];
    for v in &mut header {
        *v = i32::from_le_bytes(take(bytes, 4, "header")?.try_into()?);
    }
    ensure!(header[0] == MAGIC, "expected a little-endian MJB file");
    ensure!(
        header[3] == VERSION,
        "MJB version {} is unsupported, expected 3.17.0 ({VERSION}). Supply the original MJCF XML instead",
        header[3]
    );
    ensure!(header[1] == 8, "expected double-precision MJB scalars");
    ensure!(
        header[2] == sizes as i32 && header[4] == fields as i32,
        "incompatible MJB field counts"
    );
    Ok(())
}

fn columns<'a>(
    mut bytes: &'a [u8],
    sizes: &BTreeMap<&str, i64>,
    fields: std::str::Lines<'static>,
) -> Result<BTreeMap<&'static str, Column<'a>>> {
    let mut result = BTreeMap::new();
    let mut aligned = 0usize;
    for line in fields {
        let words: Vec<_> = line.split_whitespace().collect();
        let [name, kind, count, width] = words[..] else {
            bail!("bad MJB layout row")
        };
        let size = match kind {
            "u8" => 1,
            "i32" | "f32" => 4,
            "i64" | "f64" => 8,
            _ => bail!("invalid layout type {kind}"),
        };
        let width = extent(width, sizes)?;
        let n = extent(count, sizes)?
            .checked_mul(width)
            .and_then(|x| x.checked_mul(size))
            .with_context(|| format!("MJB field size overflow at {name}"))?;
        let data = take(&mut bytes, n, name)?;
        // Padding exists only in the in-memory buffer, never on the wire.
        aligned = aligned
            .checked_next_multiple_of(64)
            .and_then(|x| x.checked_add(n))
            .context("MJB buffer size overflow")?;
        result.insert(name, Column { kind, width, data });
    }
    ensure!(
        bytes.is_empty(),
        "trailing MJB data ({} bytes)",
        bytes.len()
    );
    ensure!(
        aligned.checked_add(63) == usize::try_from(sizes["nbuffer"]).ok()
            && aligned <= usize::MAX - 63,
        "MJB dimensions disagree with nbuffer"
    );
    Ok(result)
}

impl<'a> Model<'a> {
    pub fn read(mut bytes: &'a [u8]) -> Result<Self> {
        let mut layout = LAYOUT.lines();
        let names = layout
            .find(|s| !s.starts_with('#'))
            .context("empty MJB layout")?
            .split_whitespace();
        check_header(&mut bytes, names.clone().count(), layout.clone().count())?;
        let mut sizes = BTreeMap::new();
        for name in names {
            let value = i64::from_le_bytes(take(&mut bytes, 8, name)?.try_into()?);
            sizes.insert(name, value);
        }
        // 31 numbers and 13 integers padded to 8 bytes. The 158 four-byte
        // visualization settings precede the seven statistical values.
        let options = take(&mut bytes, 304, "options")?;
        take(&mut bytes, 632, "visual")?;
        let stats = take(&mut bytes, 56, "statistics")?;
        let features = take(&mut bytes, 3, "model flags")?.try_into()?;
        let int =
            |k: usize| i32::from_le_bytes(options[248 + 4 * k..252 + 4 * k].try_into().unwrap());
        let step = real(&options[..8])?;
        ensure!(step > 0., "MJB timestep must be positive");
        Ok(Self {
            fields: columns(bytes, &sizes, layout)?,
            sizes,
            step,
            gravity: [
                real(&options[56..64])?,
                real(&options[64..72])?,
                real(&options[72..80])?,
            ],
            mean_inertia: real(&stats[..8])?,
            integrator: int(0),
            cone: int(1),
            solver: int(3),
            disable_flags: int(8),
            features,
        })
    }

    pub fn size(&self, name: &str) -> Result<usize> {
        let &v = self
            .sizes
            .get(name)
            .with_context(|| format!("unknown MJB dimension {name}"))?;
        usize::try_from(v).with_context(|| format!("invalid MJB size {name}={v}"))
    }

    fn data(&self, name: &str, kind: &str, width: usize) -> Result<&'a [u8]> {
        let field = self
            .fields
            .get(name)
            .with_context(|| format!("unknown MJB array {name}"))?;
        ensure!(
            field.kind == kind && field.width == width,
            "expected {kind}[{width}] rows for {name}"
        );
        Ok(field.data)
    }

    pub fn reals<const N: usize>(&self, name: &str) -> Result<Vec<[f64; N]>> {
        ensure!(N > 0, "empty row");
        let mut rows = Vec::new();
        for row in self.data(name, "f64", N)?.chunks_exact(N * 8) {
            let mut out = [0.; N];
            for (value, bytes) in out.iter_mut().zip(row.as_chunks::<8>().0) {
                *value = real(bytes).with_context(|| format!("{name} row {}", rows.len()))?;
            }
            rows.push(out);
        }
        Ok(rows)
    }

    pub fn numbers(&self, name: &str) -> Result<Vec<f64>> {
        Ok(self.reals::<1>(name)?.into_iter().map(|[v]| v).collect())
    }

    pub fn ints(&self, name: &str, width: usize) -> Result<Vec<i32>> {
        Ok(self
            .data(name, "i32", width)?
            .as_chunks::<4>()
            .0
            .iter()
            .map(|v| i32::from_le_bytes(*v))
            .collect())
    }

    pub fn flags(&self, name: &str) -> Result<&'a [u8]> {
        self.data(name, "u8", 1)
    }

    pub fn names(&self, table: &str) -> Result<Vec<&'a str>> {
        let data = self.flags("names")?;
        self.ints(table, 1)?
            .into_iter()
            .map(|i| {
                let tail = data
                    .get(usize::try_from(i)?..)
                    .context("bad MJB string address")?;
                let nul = tail
                    .iter()
                    .position(|c| *c == 0)
                    .context("unterminated MJB string")?;
                Ok(std::str::from_utf8(&tail[..nul])?)
            })
            .collect()
    }

    pub fn keyframes(&self) -> Result<Vec<(&'a str, Vec<f64>)>> {
        let n = self.size("nq")?;
        ensure!(n > 0, "keyframes require at least one position");
        let names = self.names("name_keyadr")?;
        let chunks = self
            .data("key_qpos", "f64", n)?
            .chunks_exact(n.checked_mul(8).context("invalid nq")?);
        names
            .into_iter()
            .zip(chunks)
            .map(|(key, bytes)| {
                Ok((
                    key,
                    bytes
                        .as_chunks::<8>()
                        .0
                        .iter()
                        .map(|b| real(b))
                        .collect::<Result<_>>()?,
                ))
            })
            .collect()
    }
}
