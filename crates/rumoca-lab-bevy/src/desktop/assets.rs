use bevy::{asset::RenderAssetUsages, mesh::PrimitiveTopology, prelude::*};
use rumoca_lab_bevy::Result;
use serde::Deserialize;
use serde_json::Value;
use std::{
    borrow::Cow,
    collections::BTreeMap,
    fs, io,
    path::{Component, Path},
};

#[derive(Deserialize)]
#[serde(rename_all = "camelCase")]
pub struct Rig {
    format: String,
    frame: String,
    pub body_names: Vec<String>,
    visuals: Vec<Visual>,
}

#[derive(Deserialize)]
pub struct Visual {
    pub body: usize,
    pub mesh: String,
    position: [f32; 3],
    quaternion: [f32; 4],
    scale: [f32; 3],
    color: [f32; 4],
}

pub struct Part {
    pub body: usize,
    pub mesh: Handle<Mesh>,
    pub material: Handle<StandardMaterial>,
    pub transform: Transform,
}

impl Visual {
    pub fn transform(&self) -> Transform {
        let [w, x, y, z] = self.quaternion;
        Transform::from_translation(self.position.into())
            .with_rotation(Quat::from_xyzw(x, y, z, w).normalize())
            .with_scale(self.scale.into())
    }
}

impl Rig {
    pub fn open(path: &Path) -> Result<Self> {
        let rig: Self = serde_json::from_slice(&fs::read(path)?)?;
        if rig.format != "rumoca.render.scene.v1" || rig.frame != "ENU" || rig.body_names.is_empty()
        {
            return Err(io::Error::other("Expected an ENU Rumoca render scene").into());
        }
        for visual in &rig.visuals {
            if !(1..=rig.body_names.len()).contains(&visual.body)
                || !Path::new(&visual.mesh)
                    .components()
                    .all(|p| matches!(p, Component::Normal(_)))
                || !visual.transform().to_matrix().is_finite()
            {
                return Err(
                    io::Error::other(format!("Invalid rig mesh binding {}", visual.mesh)).into(),
                );
            }
        }
        Ok(rig)
    }

    pub fn visual(&self, path: &str) -> Option<&Visual> {
        self.visuals.iter().find(|visual| visual.mesh == path)
    }

    pub fn load_parts(
        &self,
        root: &Path,
        hidden: &[String],
        meshes: &mut Assets<Mesh>,
        materials: &mut Assets<StandardMaterial>,
    ) -> Result<Vec<Part>> {
        let mut mesh_handles = BTreeMap::<&str, Handle<Mesh>>::new();
        let mut material_handles = BTreeMap::new();
        self.visuals
            .iter()
            .filter(|visual| !hidden.contains(&visual.mesh))
            .map(|visual| {
                let mesh = match mesh_handles.get(visual.mesh.as_str()) {
                    Some(mesh) => mesh.clone(),
                    None => {
                        let mesh = meshes.add(binary_stl(&fs::read(root.join(&visual.mesh))?)?);
                        mesh_handles.insert(&visual.mesh, mesh.clone());
                        mesh
                    }
                };
                let material = material_handles
                    .entry(visual.color.map(f32::to_bits))
                    .or_insert_with(|| {
                        let [r, g, b, a] = visual.color;
                        materials.add(StandardMaterial {
                            base_color: Color::linear_rgba(r, g, b, a),
                            alpha_mode: if a < 1.0 {
                                AlphaMode::Blend
                            } else {
                                AlphaMode::Opaque
                            },
                            perceptual_roughness: 0.55,
                            metallic: 0.18,
                            ..default()
                        })
                    })
                    .clone();
                Ok(Part {
                    body: visual.body - 1,
                    mesh,
                    material,
                    transform: visual.transform(),
                })
            })
            .collect()
    }
}

fn binary_stl(bytes: &[u8]) -> Result<Mesh> {
    let facets = bytes
        .get(84..)
        .ok_or_else(|| io::Error::other("Missing binary STL header"))?;
    let declared = u32::from_le_bytes(bytes[80..84].try_into()?) as usize;
    if facets.len() % 50 != 0 || facets.len() / 50 != declared {
        return Err(io::Error::other("Binary STL facet count does not match its payload").into());
    }
    let vec3 = |row: &[u8], start: usize| -> [f32; 3] {
        std::array::from_fn(|i| {
            let offset = start + 4 * i;
            f32::from_le_bytes(row[offset..offset + 4].try_into().unwrap())
        })
    };
    let mut positions = Vec::with_capacity(declared * 3);
    let mut normals = Vec::with_capacity(declared * 3);
    for facet in facets.chunks_exact(50) {
        normals.extend([vec3(facet, 0); 3]);
        positions.extend([vec3(facet, 12), vec3(facet, 24), vec3(facet, 36)]);
    }
    Ok(Mesh::new(
        PrimitiveTopology::TriangleList,
        RenderAssetUsages::default(),
    )
    .with_inserted_attribute(Mesh::ATTRIBUTE_POSITION, positions)
    .with_inserted_attribute(Mesh::ATTRIBUTE_NORMAL, normals))
}

// Installed packs take precedence over the desktop build's scenes and charts.
pub fn scene_bytes(path: &Path) -> io::Result<Cow<'static, [u8]>> {
    match fs::read(path) {
        Ok(bytes) => Ok(Cow::Owned(bytes)),
        Err(err) if err.kind() == io::ErrorKind::NotFound => {
            embedded(path).map(Cow::Borrowed).ok_or(err)
        }
        Err(err) => Err(err),
    }
}

fn embedded(path: &Path) -> Option<&'static [u8]> {
    const SCENES: &[(&str, &[u8])] = include!(concat!(env!("OUT_DIR"), "/pack-scenes.rs"));
    SCENES
        .iter()
        .find(|(name, _)| path.ends_with(name))
        .map(|(_, bytes)| *bytes)
}

pub fn scene_source<'a>(paths: &[&'a Path]) -> io::Result<&'a Path> {
    for &path in paths {
        if path.try_exists()? {
            return Ok(path);
        }
    }
    paths
        .iter()
        .copied()
        .find(|path| embedded(path).is_some())
        .ok_or_else(|| {
            io::Error::new(
                io::ErrorKind::NotFound,
                format!("Missing scene in {paths:?}"),
            )
        })
}

// Bevy decodes WebP images through the core texture source field. The sim's
// GLB declares them through EXT_texture_webp for the browser.
pub fn native_glb(bytes: Cow<'_, [u8]>) -> Result<Vec<u8>> {
    if bytes.get(..8) != Some(b"glTF\x02\0\0\0") || bytes.get(16..20) != Some(b"JSON") {
        return Err(io::Error::other("Expected a glTF 2 binary with a JSON chunk").into());
    }
    let length = u32::from_le_bytes(bytes[12..16].try_into()?) as usize;
    let end = 20usize
        .checked_add(length)
        .filter(|end| *end <= bytes.len())
        .ok_or_else(|| io::Error::other("Truncated GLB JSON chunk"))?;
    let mut document: Value = serde_json::from_slice(&bytes[20..end])?;
    let extension = "EXT_texture_webp";
    let mut converted = crate::instances::expand(&mut document, &bytes[end..])?;
    if let Some(textures) = document.get_mut("textures").and_then(Value::as_array_mut) {
        for texture in textures {
            let Some(extensions) = texture.get_mut("extensions").and_then(Value::as_object_mut)
            else {
                continue;
            };
            let Some(webp) = extensions.remove(extension) else {
                continue;
            };
            let source = webp
                .get("source")
                .and_then(Value::as_u64)
                .ok_or_else(|| io::Error::other("WebP texture has no image index"))?;
            texture["source"] = Value::from(source);
            converted = true;
        }
    }
    if !converted {
        return Ok(bytes.into_owned());
    }
    for key in ["extensionsUsed", "extensionsRequired"] {
        if let Some(extensions) = document.get_mut(key).and_then(Value::as_array_mut) {
            extensions.retain(|entry| entry.as_str() != Some(extension));
        }
    }
    let mut json = serde_json::to_vec(&document)?;
    json.resize(json.len().next_multiple_of(4), b' ');
    let length = u32::try_from(json.len())?;
    let total = u32::try_from(20 + json.len() + (bytes.len() - end))?;
    let mut output = Vec::with_capacity(total as usize);
    output.extend_from_slice(&bytes[..8]);
    output.extend_from_slice(&total.to_le_bytes());
    output.extend_from_slice(&length.to_le_bytes());
    output.extend_from_slice(b"JSON");
    output.extend(json);
    output.extend_from_slice(&bytes[end..]);
    Ok(output)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn desktop_embeds_primary_charts_and_respects_installed_images() -> Result<()> {
        let scratch = tempfile::tempdir()?;
        let packs = scratch.path().join("modelica/packs");
        let ocean = packs.join("RumPakStd/Worlds/Ocean/Resources/Visualization/chart.png");
        let city = packs.join("RumPakCities/Worlds/Indianapolis/Resources/Visualization/chart.jpg");
        assert!(scene_bytes(&ocean)?.starts_with(b"\x89PNG\r\n\x1a\n"));
        assert!(scene_bytes(&city)?.starts_with(&[0xff, 0xd8, 0xff]));
        let absent = ocean.with_file_name("optional-backdrop.png");
        assert_eq!(
            scene_bytes(&absent).unwrap_err().kind(),
            io::ErrorKind::NotFound
        );
        fs::create_dir_all(ocean.parent().unwrap())?;
        fs::write(&ocean, b"installed chart")?;
        assert_eq!(scene_bytes(&ocean)?.as_ref(), b"installed chart");
        Ok(())
    }

    #[test]
    fn city_textures_keep_their_original_images_and_binary_payload() -> Result<()> {
        let root = Path::new(env!("CARGO_MANIFEST_DIR")).join("../..");
        let bytes = fs::read(
            root.join("modelica/packs/RumPakStd/Worlds/City/Resources/Visualization/City.glb"),
        )?;
        let converted = native_glb(Cow::Borrowed(&bytes))?;
        let end = |glb: &[u8]| 20 + u32::from_le_bytes(glb[12..16].try_into().unwrap()) as usize;
        let original: Value = serde_json::from_slice(&bytes[20..end(&bytes)])?;
        let native: Value = serde_json::from_slice(&converted[20..end(&converted)])?;
        assert_eq!(native["images"], original["images"]);
        assert_eq!(&bytes[end(&bytes)..], &converted[end(&converted)..]);
        assert_eq!(native["extensionsRequired"], serde_json::json!([]));
        for (texture, source) in native["textures"]
            .as_array()
            .unwrap()
            .iter()
            .zip(original["textures"].as_array().unwrap())
        {
            assert_eq!(
                texture["source"],
                source["extensions"]["EXT_texture_webp"]["source"]
            );
        }
        Ok(())
    }
}
