//! Pack the measured Hipparcos table and NASA's linear EXR for sky renderers.
use crate::{Host, Outputs, current};
use anyhow::{Context, Result, ensure};
use flate2::read::GzDecoder;
use std::{
    fs,
    io::{BufRead, BufReader},
    path::Path,
};

const FOLDER: &str = "modelica/packs/RumPakStd/Resources/Astronomy";
const ARCHIVE: &str = "crates/rumoca-lab-codegen/data/heasarc_hipparcos-2022-02-05.tdat.gz";
const FIELDS: [&str; 7] = [
    "hip_number",
    "ra",
    "dec",
    "vmag",
    "bv_color",
    "pm_ra",
    "pm_dec",
];
const SOURCES: usize = 25_723;

fn star(columns: [&str; 7]) -> Result<(u32, [f32; 7])> {
    let hip = columns[0].parse::<u32>()?;
    ensure!((1..=120_404).contains(&hip), "invalid HIP number {hip}");
    let mut fields = [hip as f32, 0., 0., 0., 0.65, 0., 0.];
    for i in 1..7 {
        if i < 4 || !columns[i].is_empty() {
            fields[i] = columns[i].parse::<f64>()? as f32;
        }
    }
    ensure!(
        fields.iter().all(|value| value.is_finite()),
        "non-finite star data"
    );
    ensure!(
        (0.0..360.0).contains(&fields[1]) && fields[2].abs() <= 90.,
        "invalid position"
    );
    Ok((hip, fields))
}

// The TDAT header, not a hard-coded column position, defines each measurement.
fn columns(lines: &mut impl Iterator<Item = std::io::Result<String>>) -> Result<[usize; 7]> {
    let mut names = Vec::new();
    for line in lines {
        let line = line?;
        if line == "<DATA>" {
            let mut indices = [0; 7];
            for (index, name) in indices.iter_mut().zip(FIELDS) {
                *index = names
                    .iter()
                    .position(|n| n == name)
                    .with_context(|| format!("missing Hipparcos field {name}"))?;
            }
            return Ok(indices);
        }
        if let Some((name, _)) = line.strip_prefix("field[").and_then(|s| s.split_once(']')) {
            names.push(name.to_owned());
        }
    }
    anyhow::bail!("missing Hipparcos data")
}

fn catalog(reader: impl BufRead) -> Result<Vec<u8>> {
    let mut lines = reader.lines();
    let columns = columns(&mut lines)?;
    let width = columns.iter().copied().max().unwrap() + 1;
    let mut stars = Vec::with_capacity(SOURCES);
    let mut ended = false;
    for (index, line) in lines.enumerate() {
        let line = line?;
        if line == "<END>" {
            ended = true;
            continue;
        }
        ensure!(!ended, "extra rows after Hipparcos table");
        let row: Vec<_> = line.split('|').take(width).collect();
        ensure!(row.len() == width, "short Hipparcos row {}", index + 1);
        let selected = columns.map(|i| row[i].trim());
        let magnitude = selected[3];
        if magnitude.is_empty() || magnitude.parse::<f64>()? > 7.5 {
            continue;
        }
        stars.push(star(selected).with_context(|| format!("Hipparcos row {}", index + 1))?);
    }
    ensure!(ended, "incomplete Hipparcos table");
    stars.sort_unstable_by_key(|(hip, _)| *hip);
    let mut bytes = Vec::with_capacity(stars.len() * 28);
    let mut previous = 0;
    for (hip, fields) in stars {
        ensure!(hip != previous, "duplicate HIP {hip}");
        previous = hip;
        bytes.extend(fields.into_iter().flat_map(f32::to_le_bytes));
    }
    Ok(bytes)
}

// Average the whole footprint before upload. A single bilinear tap would
// let a bright star fill a large wedge at either celestial pole.
fn diffuse_texels(rgb: &[u8], width: usize, height: usize, cols: usize, rows: usize) -> Vec<u8> {
    let mut result = Vec::with_capacity(cols * rows * 3);
    for row in 0..rows {
        for col in 0..cols {
            let x = col * width / cols..(col + 1) * width / cols;
            let y = row * height / rows..(row + 1) * height / rows;
            result.extend(average_rgb(rgb, width, x, y));
        }
    }
    result
}

fn average_rgb(
    rgb: &[u8],
    width: usize,
    x: std::ops::Range<usize>,
    y: std::ops::Range<usize>,
) -> [u8; 3] {
    let mut sum = [0u32; 3];
    let count = (x.len() * y.len()) as u32;
    for row in y {
        let start = (row * width + x.start) * 3;
        for pixel in rgb[start..start + 3 * x.len()].as_chunks::<3>().0 {
            for (s, &v) in sum.iter_mut().zip(pixel) {
                *s += u32::from(v);
            }
        }
    }
    sum.map(|value| ((value + count / 2) / count) as u8)
}

fn atlas(source: &Path) -> Result<Vec<u8>> {
    // Both players sample the atlas as linear light. Quantize directly,
    // preserving the source orientation without an sRGB transfer function.
    let layer = exr::prelude::read_first_rgba_layer_from_file(
        source,
        |size, _| (size.width(), vec![0; size.area() * 3]),
        |(width, rgb), pos, (r, g, b, _): (f32, f32, f32, f32)| {
            let at = (pos.y() * *width + pos.x()) * 3;
            rgb[at..at + 3].copy_from_slice(&[r, g, b].map(|v| (v * 255.).round() as u8));
        },
    )?
    .layer_data;
    let (width, rgb) = layer.channel_data.pixels;
    ensure!(
        width == 4096 && layer.size.height() == 2048,
        "unexpected Deep Star Map resolution"
    );
    let diffuse = diffuse_texels(&rgb, width, layer.size.height(), 192, 96);
    let mut bytes = Vec::new();
    let mut encoder = png::Encoder::new(&mut bytes, 192, 96);
    encoder.set_color(png::ColorType::Rgb);
    encoder.set_depth(png::BitDepth::Eight);
    encoder.write_header()?.write_image_data(&diffuse)?;
    Ok(bytes)
}

pub(super) fn render(outputs: &Outputs) -> Result<()> {
    if outputs.host == Host::Bevy && std::env::var_os("CARGO_FEATURE_DESKTOP").is_none() {
        return Ok(());
    }
    let folder = outputs.root.join(FOLDER);
    let recipe = Path::new(env!("CARGO_MANIFEST_DIR")).join("src/astronomy.rs");
    let source = outputs.root.join(ARCHIVE);
    let filename = format!("{FOLDER}/hipparcos.bin");
    if outputs.tracked.is_some()
        || !current(&outputs.destination.join(&filename), &[&source, &recipe])
    {
        let stream = GzDecoder::new(fs::File::open(source)?);
        let bytes = catalog(BufReader::new(stream))?;
        ensure!(
            bytes.len() == SOURCES * 28,
            "expected {SOURCES} Hipparcos stars"
        );
        outputs.write(&filename, bytes)?;
    }
    if outputs.host != Host::View {
        let source = folder.join("starmap_2020_4k.exr");
        let filename = format!("{FOLDER}/starmap.png");
        if outputs.tracked.is_some()
            || !current(&outputs.destination.join(&filename), &[&source, &recipe])
        {
            outputs.write(&filename, atlas(&source)?)?;
        }
    }
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn diffuse_atlas_includes_the_last_texel_and_rounds_half_up() {
        let mut source = [0u8; 5 * 2 * 3];
        source[..3].copy_from_slice(&[2, 4, 0]);
        source[27..].copy_from_slice(&[0, 7, 255]);
        assert_eq!(diffuse_texels(&source, 5, 2, 2, 1), [1, 1, 0, 0, 1, 43]);
    }

    fn table(rows: &str) -> Result<Vec<u8>> {
        let header = "field[ra]\nfield[dec]\nfield[hip_number]\nfield[vmag]\nfield[bv_color]\nfield[pm_ra]\nfield[pm_dec]";
        let text = format!("<HEADER>\n{header}\n<DATA>\n{rows}\n<END>\n");
        catalog(text.as_bytes())
    }

    #[test]
    fn select_bright_stars_in_hip_order_and_default_missing_measurements() {
        let bytes =
            table("270|-14|2|7.5||-4|\n0|90|1|3.1|0.2||8.25\n0|0|5|7.51|||\n0|0|7||||").unwrap();
        let expected = [
            1.0_f32, 0., 90., 3.1, 0.2, 0., 8.25, 2., 270., -14., 7.5, 0.65, -4., 0.,
        ];
        assert_eq!(
            bytes,
            expected
                .into_iter()
                .flat_map(f32::to_le_bytes)
                .collect::<Vec<_>>()
        );
    }

    #[test]
    fn reject_ambiguous_or_invalid_catalogs() {
        let row = "30|42|1|7|||";
        assert!(table(&format!("{row}\n{row}")).is_err());
        assert!(catalog(b"<HEADER>\n<DATA>\n<END>".as_slice()).is_err());
        for invalid in ["NaN|42|1|7|||", "30|93|1|7|||", "30|42|1|7"] {
            assert!(table(invalid).is_err(), "{invalid}");
        }
    }
}
