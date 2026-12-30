use crate::geometry::{Building, Layer, Style};
use anyhow::{Result, ensure};
use serde::{Deserialize, Serialize};

#[derive(Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub(crate) struct Input {
    /// Index in this page's coarse contact array, replaced only by an active interior.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub proxy: Option<usize>,
    #[serde(default)]
    pub program: u8,
    /// Fitted civic roof height and rise over the terrace, in metres.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub court: Option<[f32; 2]>,
    /// Inscribed deck and entry grade for a mapped parking structure.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub garage: Option<crate::geometry::garage::Frame>,
    /// Map-only recipe, [measured height, storeys, roof rise]. Negative rise is unknown.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub mapped: Option<[f64; 3]>,
    pub seed: u64,
    pub district: [u8; 2],
    pub area: f64,
    pub outline: Vec<[f32; 2]>,
    pub holes: Vec<Vec<[f32; 2]>>,
    pub street: Option<[f32; 2]>,
    pub base: f32,
    pub roof: [f32; 3],
    pub features: [f64; 16],
}

/// Reproduce the same district directly in the player and in a fallback mesh.
pub(crate) fn generate(
    model: &crate::inference::Model,
    parcels: &[Input],
    near: bool,
) -> Result<Vec<u8>> {
    validate(parcels, near)?;
    generate_region(model, parcels, near, "lafayette")
}

// Large streamed pages expand only the nearest facades. Bound the coarse
// geometry as well as the number of buildings. Each ordinary corner adds
// roughly 300 bytes to a GLB. Domes and parking decks have independent meshes.
const FULL_DETAIL_LIMIT: usize = 2048;
const PAGE_LIMIT: usize = 4096;
const CORNER_LIMIT: usize = 32768;

fn corner_cost(p: &Input) -> usize {
    let count = p.outline.len() + p.holes.iter().map(Vec::len).sum::<usize>();
    count
        + if p.court.is_some() {
            4096
        } else if p.garage.is_some() {
            1024
        } else {
            0
        }
}

#[cfg(terrain_survey)]
pub(crate) fn fit_page(inputs: &mut Vec<Input>) {
    if inputs.len() > FULL_DETAIL_LIMIT {
        // Retain the same footprints at every LOD, including collision and
        // signage. Prefer mapped landmarks and major roofs to small sheds.
        inputs.sort_unstable_by(|a, b| {
            let landmark = |p: &Input| p.court.is_some() || p.garage.is_some() || p.program != 0;
            landmark(b)
                .cmp(&landmark(a))
                .then_with(|| b.area.total_cmp(&a.area))
                .then_with(|| a.seed.cmp(&b.seed))
        });
        let mut available = CORNER_LIMIT;
        let mut remaining = PAGE_LIMIT;
        inputs.retain(|input| {
            let cost = corner_cost(input);
            if remaining == 0 || cost > available {
                return false;
            }
            available -= cost;
            remaining -= 1;
            true
        });
    }
    inputs.sort_unstable_by_key(|p| p.seed);
}

fn validate(parcels: &[Input], full_detail: bool) -> Result<()> {
    let allowed = parcels.len() <= FULL_DETAIL_LIMIT
        || (!full_detail
            && parcels.len() <= PAGE_LIMIT
            && parcels.iter().map(corner_cost).sum::<usize>() <= CORNER_LIMIT);
    ensure!(
        allowed && parcels.windows(2).all(|pair| pair[0].seed < pair[1].seed),
        "Invalid district ordering or capacity"
    );
    Ok(())
}

/// One district GLB. A single footprint always owns both its near and far
/// representation. Prioritize a facade next to the observer even on long piers.
pub(crate) fn generate_near(
    model: &crate::inference::Model,
    parcels: &[Input],
    east: f64,
    south: f64,
    radius: f64,
) -> Result<Vec<u8>> {
    use geo::{Distance, Euclidean, Point};
    validate(parcels, false)?;
    ensure!(
        east.is_finite() && south.is_finite() && radius.is_finite() && radius >= 0.,
        "Invalid detail origin or radius"
    );
    let eye = Point::new(east, -south);
    let mut order = Vec::with_capacity(parcels.len());
    for input in parcels {
        ensure!(
            (3..=8192).contains(&input.outline.len()),
            "Invalid building outline"
        );
        let b = input.building("lafayette", input.profile(model)?);
        let distance = Euclidean.distance(&eye, &b.polygon());
        order.push((distance, b, input.garage, input.proxy));
    }
    order.sort_by(|a, b| a.0.total_cmp(&b.0).then(a.1.seed.cmp(&b.1.seed)));
    let mut mesh = crate::mesh::Mesh::default();
    let mut detailed = false;
    for (rank, (distance, b, garage, proxy)) in order.iter().enumerate() {
        let [enabled] = crate::rules::facade_detail::evaluate([
            *distance,
            radius,
            rank as f64,
            mesh.vertex_bytes() as f64,
        ]);
        let near = enabled > 0.;
        detailed |= near;
        mesh.set_detail(near);
        mesh.interiors.proxy = proxy.filter(|_| near);
        if let Some(frame) = garage {
            frame.render(&mut mesh.garages, near)?;
        } else {
            crate::geometry::building(&mut mesh, b, near);
        }
    }
    mesh.district_glb(detailed)
}

pub(crate) fn generate_region(
    model: &crate::inference::Model,
    parcels: &[Input],
    near: bool,
    region: &str,
) -> Result<Vec<u8>> {
    use crate::mesh::Mesh;
    let mut mesh = if near {
        Mesh::detailed()
    } else {
        Mesh::default()
    };
    for input in parcels {
        ensure!(
            (3..=8192).contains(&input.outline.len()),
            "Invalid building outline"
        );
        if let Some(frame) = input.garage {
            frame.render(&mut mesh.garages, near)?;
        } else {
            let heights = input.profile(model)?;
            crate::geometry::building(&mut mesh, &input.building(region, heights), near);
        }
    }
    mesh.district_glb(near)
}

impl Input {
    pub(crate) fn profile(&self, model: &crate::inference::Model) -> Result<[f64; 2]> {
        let Some([height, levels, rise]) = self.mapped else {
            return model.heights(self.features, true);
        };
        // No image on this page. Neutralize optical channels using the
        // weights' own training means while retaining all measured geometry.
        let mut features = self.features;
        features[4..].copy_from_slice(&model.mean[4..]);
        let [ridge, edge] = model.heights(features, true)?;
        Ok(crate::rules::mapped_roof::evaluate([
            ridge, edge, height, levels, rise,
        ]))
    }

    // The baked and on-demand paths differ only in where the profile comes
    // from. Preserve the same district and parcel variation at either LOD.
    pub(crate) fn building(&self, site: &str, profile: [f64; 2]) -> Building {
        let seed = self.seed.to_le_bytes();
        let (style, colors) = Style::select(
            site == "indianapolis",
            self.area,
            profile,
            self.district,
            [seed[2], seed[0]],
            self.program,
        );
        let mut building = Building {
            outline: self.outline.clone(),
            holes: self.holes.clone(),
            street: self.street,
            base: self.base,
            layer: if self.court.is_some() {
                Layer::Courthouse
            } else {
                Layer::Whole
            },
            height: self.court.map_or(profile[0] as f32, |h| h[0]),
            rise: self
                .court
                .map_or((profile[0] - profile[1]) as f32, |h| h[1]),
            roof: self.roof,
            style,
            colors,
            seed: self.seed,
        };
        if self.court.is_none() {
            crate::geometry::hangar::fit(&mut building, self.program);
            if let Some([height, levels, rise]) = self.mapped {
                if height > 0. || levels > 0. {
                    building.height = profile[0] as f32;
                }
                if rise >= 0. {
                    building.rise = (profile[0] - profile[1]) as f32;
                }
                building.rise = building.rise.min(0.48 * building.height);
            }
        }
        building
    }
}
