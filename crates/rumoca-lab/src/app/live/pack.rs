//! Read the existing placement pack. Its image and the control bindings must match exactly.
use serde::{Deserialize, Serialize};

#[derive(Deserialize)]
pub(super) struct Catalog {
    pub version: String,
    pub placements: Vec<Entry>,
}

#[derive(Deserialize, Serialize)]
#[serde(rename_all = "camelCase")]
pub(super) struct Entry {
    schema: u32,
    pub world: String,
    pub entity: String,
    pub spawn: String,
    pub position_enu: [f32; 3],
    pub preset: bool,
    pub links: Vec<String>,
    pub sha256: String,
    pub bytes: usize,
    pub has_controls: bool,
}

impl Entry {
    pub fn world_id(&self) -> &str {
        let Some((_, path)) = rumoca_core::split_first_top_level(&self.world) else {
            return &self.world;
        };
        let Some((_, world)) = rumoca_core::split_first_top_level(path) else {
            return &self.world;
        };
        rumoca_core::split_first_top_level(world).map_or(world, |(name, _)| name)
    }

    pub fn point(&self) -> [f32; 2] {
        [self.position_enu[0], self.position_enu[1]]
    }

    fn validate(&self) -> bool {
        self.schema == 1 && hex_id(&self.sha256, 64) && self.bytes != 0
            && self.position_enu.iter().all(|v| v.is_finite())
            && world_name(&self.world)
            && identifier(&self.entity) && identifier(&self.spawn)
    }
}

fn world_name(mut path: &str) -> bool {
    while let Some((name, rest)) = rumoca_core::split_first_top_level(path) {
        if !identifier(name) {
            return false;
        }
        path = rest;
    }
    identifier(path)
}

fn identifier(id: &str) -> bool {
    !id.is_empty() && id.bytes().all(|b| b.is_ascii_alphanumeric() || matches!(b, b'_' | b'-'))
}

fn hex_id(input: &str, length: usize) -> bool {
    input.len() == length && input.bytes().all(|b| b.is_ascii_hexdigit() && !b.is_ascii_uppercase())
}

#[derive(Default)]
#[cfg_attr(not(target_arch = "wasm32"), derive(clap::Args))]
pub(in crate::app) struct Selection {
    #[cfg(not(target_arch = "wasm32"))]
    #[arg(long, help = "Open a prepared session pack containing index.json")]
    pub sessions: Option<std::path::PathBuf>,
    #[cfg_attr(not(target_arch = "wasm32"), arg(long, requires = "sessions"))]
    pub world: Option<String>,
    #[cfg_attr(not(target_arch = "wasm32"), arg(long, requires = "sessions"))]
    pub entity: Option<String>,
    #[cfg_attr(not(target_arch = "wasm32"), arg(long, requires = "sessions"))]
    pub spawn: Option<String>,
}

impl Catalog {
    pub fn select(&self, requested: &Selection) -> Result<usize, String> {
        if !hex_id(&self.version, 16) || !self.placements.iter().all(Entry::validate) {
            return Err("Invalid placement pack".into());
        }
        self.placements.iter().position(|p| {
            requested.world.as_ref().is_none_or(|w| w == &p.world || w == p.world_id())
                && requested.entity.as_ref().is_none_or(|e| e == &p.entity)
                && requested.spawn.as_ref().is_none_or(|s| s == &p.spawn)
        }).ok_or_else(|| "No prepared session matches the requested world, entity and spawn point".into())
    }

    pub fn spawns(&self, selected: usize) -> impl Iterator<Item = (usize, &Entry)> {
        let target = &self.placements[selected];
        self.placements.iter().enumerate().filter(move |(_, p)| {
            p.world == target.world && p.entity == target.entity
        })
    }
}
