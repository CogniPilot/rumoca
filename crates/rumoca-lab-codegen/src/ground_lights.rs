//! Bake the same compact lamp survey for the desktop and browser viewers.
mod runway;
mod scene;
pub(crate) use runway::row as survey_row;

use crate::Outputs;
use anyhow::{Context, Result, ensure};
use rumoca_compile::Session;
use serde_json::Value;
use std::collections::BTreeSet;
use std::fs;
use std::path::Path;

#[derive(Default)]
struct Survey(Vec<u8>);

impl Survey {
    fn push(
        &mut self,
        position: [f64; 3],
        rgb: u32,
        facing: [f64; 2],
        power: f64,
        circuit: i8,
    ) -> Result<()> {
        let point = position.map(|x| x as f32);
        ensure!(point.iter().all(|x| x.is_finite()), "Invalid lamp position");
        ensure!(
            facing.iter().all(|x| x.abs() <= 1.) && (0. ..=65.535).contains(&power),
            "Invalid lamp"
        );
        self.0.extend(point.into_iter().flat_map(f32::to_le_bytes));
        self.0.extend_from_slice(&rgb.to_be_bytes()[1..]);
        self.0.push(circuit as u8);
        self.0
            .extend(facing.map(|x| ((x * 127. + 0.5).floor() as i8) as u8));
        self.0
            .extend(((power * 1000.).round() as u16).to_le_bytes());
        Ok(())
    }

    // Use a stable selection of window tints and floors on each surveyed box.
    fn windows(
        &mut self,
        [east, north, up, width, depth, radius, heading]: [f64; 7],
    ) -> Result<()> {
        const TINTS: [u32; 5] = [0xffcd89, 0xffe4bd, 0xffaf63, 0xe1edff, 0xffe3a2];
        let cm = |x: f64| (x * 100. + 0.5).floor() as i32;
        let seed = (cm(east).wrapping_mul(214013) ^ cm(north).wrapping_mul(2531011)).unsigned_abs();
        if radius < 1.3 || (radius < 6. && seed.is_multiple_of(4)) {
            return Ok(());
        }
        let count = if radius > 7. {
            4
        } else if radius > 4. {
            2
        } else {
            1
        };
        let tint = TINTS[(seed >> 4) as usize % TINTS.len()];
        let power = 0.34 + 0.54 * f64::from((seed >> 3) % 127) / 127.;
        for k in 0..count {
            let side = (seed + k) % 4;
            let (sin, cos) = (heading + f64::from(side) * std::f64::consts::FRAC_PI_2).sin_cos();
            let (across, length) = if side.is_multiple_of(2) {
                (width, depth)
            } else {
                (depth, width)
            };
            let along = (f64::from((seed >> 5) % 103) / 103. - 0.5) * length;
            let offset = across + 0.16;
            let height = up - radius + (2. * radius - 0.4).min(2.6 + f64::from(k % 3) * 3.2);
            self.push(
                [
                    east + offset * cos - along * sin,
                    height,
                    -north - offset * sin - along * cos,
                ],
                tint,
                [cos, -sin],
                power,
                -1,
            )?;
        }
        Ok(())
    }

    fn districts(&mut self, path: &Path) -> Result<()> {
        let districts: Value = serde_json::from_slice(&fs::read(path)?)?;
        for tile in districts["tiles"]
            .as_array()
            .context("Missing district tiles")?
        {
            for row in tile["obstacles"]
                .as_array()
                .context("Missing building boxes")?
            {
                self.windows(serde_json::from_value(row.clone())?)?;
            }
        }
        Ok(())
    }
}

/// Terrain exports already filter obstacles and position each light at its
/// mesh diffuser. Preserve their published order and reject invalid records.
fn street_lights(bytes: Vec<u8>) -> Result<Vec<u8>> {
    let (rows, rest) = bytes.as_chunks::<20>();
    ensure!(
        !rows.is_empty() && rest.is_empty(),
        "Invalid street light atlas length"
    );
    for row in rows {
        let (position, _) = row[..12].as_chunks::<4>();
        ensure!(
            position
                .iter()
                .all(|bytes| f32::from_le_bytes(*bytes).is_finite())
                && row[15] == 255
                && row[16..18] == [0, 0]
                && u16::from_le_bytes([row[18], row[19]]) > 0,
            "Invalid street light record"
        );
    }
    Ok(bytes)
}

fn bake(outputs: &Outputs, directory: &Path, runways: &[runway::Runway]) -> Result<Vec<u8>> {
    let root = outputs.root.join(directory);
    let fixtures = root.join("street-lights.bin");
    if fixtures.is_file() {
        ensure!(
            runways.is_empty(),
            "A street light atlas cannot replace runway lighting"
        );
        return street_lights(fs::read(fixtures)?);
    }
    let manifest: Value = serde_json::from_slice(&fs::read(root.join("manifest.json"))?)?;
    let mut lights = Survey::default();
    if let Some(tiles) = manifest["tiles"].as_str() {
        lights.districts(&root.join(tiles))?;
    }
    if let Some(scene) = manifest["scene"].as_str() {
        let mesh = crate::meshes::scene_bytes(outputs, &directory.join(scene))?;
        let terrain = scene::read(&mesh, &mut lights)?;
        runway::place(&mut lights, runways, &terrain)?;
    } else {
        ensure!(runways.is_empty(), "Missing runway terrain");
    }
    ensure!(!lights.0.is_empty(), "Empty lamp survey");
    Ok(lights.0)
}

pub(super) fn generate(outputs: &Outputs, session: &mut Session, sites: &str) -> Result<()> {
    // Browser Bevy receives the published survey at runtime. Only the desktop
    // application includes it in its own build directory.
    if outputs.host == crate::Host::Bevy && std::env::var_os("CARGO_FEATURE_DESKTOP").is_none() {
        return Ok(());
    }
    let charts = session
        .compile_model_flat_strict_reachable_uncached_with_recovery("WorldCharts")
        .map_err(anyhow::Error::msg)?;
    let sites: Value = serde_json::from_str(sites)?;
    let mut names = BTreeSet::new();
    for (model, site) in sites.as_object().context("Invalid Earth sites")? {
        let atlas = site["groundLights"]
            .as_str()
            .context("Missing groundLights")?;
        if atlas.is_empty() {
            continue;
        }
        ensure!(
            atlas
                .bytes()
                .all(|byte| byte.is_ascii_alphanumeric() || b"_-".contains(&byte))
                && names.insert(atlas),
            "Invalid or duplicate lamp survey {atlas}"
        );
        let (pack, world) = crate::gui::world_resource_ids(model)?;
        let directory = Path::new("modelica/packs")
            .join(pack)
            .join("Worlds")
            .join(world)
            .join("Resources/Visualization");
        let runways = runway::on_chart(&charts, model)?;
        let bytes = bake(outputs, &directory, &runways)
            .with_context(|| format!("Build lamp survey for {model}"))?;
        outputs.write(
            &format!("packages/lab/viewer/ground-lights/{atlas}.bin"),
            bytes,
        )?;
    }
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn terrain_atlas_keeps_urban_lights_and_rejects_incomplete_or_nonfinite_rows() {
        let mut survey = Survey::default();
        survey
            .push([3., 205.56, -5.02], 0xffdeae, [0.; 2], 1.35, -1)
            .unwrap();
        assert_eq!(street_lights(survey.0.clone()).unwrap(), survey.0);
        assert!(street_lights(vec![]).is_err());
        assert!(street_lights(survey.0[1..].to_vec()).is_err());
        survey.0[4..8].copy_from_slice(&f32::NAN.to_le_bytes());
        assert!(street_lights(survey.0).is_err());
    }

    #[test]
    fn lamp_records_reject_invalid_values_and_match_both_renderers() {
        let mut survey = Survey::default();
        assert!(survey.push([f64::NAN; 3], 0, [0.; 2], 0.2, -1).is_err());
        survey
            .push([1., 2., -3.], 0xffdeae, [0., -1.], 1.35, -1)
            .unwrap();
        assert_eq!(survey.0.len(), 20);
        assert_eq!(&survey.0[12..], &[255, 222, 174, 255, 0, 129, 70, 5]);
    }
}
