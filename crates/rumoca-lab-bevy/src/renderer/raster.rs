mod fade;
mod foliage;
use super::{ParkedDetail, RASTER, RenderMode, WaterLevel, placed_sun, shader};
use bevy::gltf::{GltfExtras, GltfMaterialExtras, GltfMaterialName, GltfSceneExtras};
use bevy::{
    light::{NotShadowCaster, NotShadowReceiver},
    mesh::{MeshTag, MeshVertexAttribute, MeshVertexBufferLayoutRef, VertexAttributeValues},
    pbr::{
        ExtendedMaterial, Material, MaterialExtension, MaterialExtensionKey,
        MaterialExtensionPipeline,
    },
    prelude::*,
    render::render_resource::{
        RenderPipelineDescriptor, SpecializedMeshPipelineError, VertexFormat,
    },
    render::{render_resource::AsBindGroup, storage::ShaderBuffer},
    shader::ShaderRef,
};
pub use fade::SceneryFade;
use foliage::Key as SurfaceKey;
use std::collections::BTreeMap;

include!(concat!(
    env!("OUT_DIR"),
    "/crates/rumoca-lab-bevy/src/renderer/exposure.rs"
));

fn exposure(name: &str) -> f32 {
    SURFACES
        .iter()
        .position(|set| set.split('|').any(|key| name.contains(key)))
        .unwrap_or_default() as f32
}

#[derive(Asset, TypePath, AsBindGroup, Clone, Debug, Default)]
#[bind_group_data(SurfaceKey)]
struct Surface {
    #[uniform(100)]
    medium: Vec4,
    #[storage(101, read_only)]
    lamps: Handle<ShaderBuffer>,
    #[uniform(102)]
    detail: Vec4,
    #[texture(103)]
    #[sampler(104)]
    room_map: Option<Handle<Image>>,
    #[uniform(105)]
    tree: Vec4,
}

const ROOM_ANCHOR: MeshVertexAttribute =
    MeshVertexAttribute::new("RoomAnchor", 0x726f_6f6d, VertexFormat::Float32x3);

/// Keep the exporter's per-pane key through Bevy's glTF import.
pub fn scenery_gltf() -> bevy::gltf::GltfPlugin {
    // glTF's Semantic::Extras strips the leading underscore before Bevy looks up the name.
    bevy::gltf::GltfPlugin::default().add_custom_vertex_attribute("ROOM_ANCHOR", ROOM_ANCHOR)
}

// The standard forward vertex stage passes two UV sets. Keep the first for
// parallax, and project each repeated anchor once into the spare pair.
fn project_panes(mesh: &mut Mesh) {
    if mesh.contains_attribute(Mesh::ATTRIBUTE_UV_1) {
        return;
    }
    let Some(VertexAttributeValues::Float32x3(anchors)) = mesh.remove_attribute(ROOM_ANCHOR) else {
        return;
    };
    let mut channels = Vec::with_capacity(anchors.len());
    for group in anchors.chunk_by(|a, b| a == b) {
        let state = rumoca_lab::earth::room_lighting(group[0]);
        channels.extend(std::iter::repeat_n(state, group.len()));
    }
    mesh.insert_attribute(Mesh::ATTRIBUTE_UV_1, channels);
}

fn bind_panes(panes: Query<&Mesh3d, Added<GltfMaterialExtras>>, mut meshes: ResMut<Assets<Mesh>>) {
    for id in &panes {
        if meshes
            .get(id)
            .is_some_and(|m| m.try_contains_attribute(ROOM_ANCHOR).unwrap_or(false))
            && let Some(mut mesh) = meshes.get_mut(id)
        {
            project_panes(&mut mesh);
        }
    }
}

// Four beam triples, sky, deposited weather, sixteen room fixtures, seasonal cover and wind.
const SEASON: usize = 48;
const EYE: usize = SEASON + 1;
const WIND: usize = EYE + 1;
type SurfaceFrame = [Vec4; WIND + 1];
const EMPTY: SurfaceFrame = [Vec4::ZERO; WIND + 1];

#[derive(Component, serde::Deserialize)]
struct RoomLights {
    #[serde(rename = "roomLights")]
    fixtures: Vec<[f32; 8]>,
    #[serde(default, rename = "roomShelter")]
    shelter: f32,
}

fn bind_rooms(
    mut commands: Commands,
    roots: Query<(Entity, &GltfSceneExtras), Added<GltfSceneExtras>>,
) {
    for (entity, extras) in &roots {
        if let Ok(lights) = serde_json::from_str::<RoomLights>(&extras.value) {
            commands.entity(entity).insert(lights);
        }
    }
}

fn room_frame<'a>(next: &mut SurfaceFrame, eye: Vec3, rooms: impl Iterator<Item = &'a RoomLights>) {
    let mut sources: Vec<_> = rooms
        .flat_map(|group| {
            group
                .fixtures
                .iter()
                .map(|fixture| (*fixture, group.shelter))
        })
        .map(|(fixture, shelter)| {
            rumoca_lab::earth::room_source(eye.to_array(), fixture, next[13].y, shelter)
        })
        .filter(|light| light[3] > 0.)
        .collect();
    sources.sort_by(|a, b| a[7].total_cmp(&b[7]));
    next[15].x = sources.len().min(next[16..SEASON].len() / 2) as f32;
    for (pair, [x, y, z, r, red, green, blue, _]) in
        next[16..SEASON].chunks_exact_mut(2).zip(sources)
    {
        pair[0] = Vec4::new(x, y, z, r);
        pair[1] = Vec4::new(red, green, blue, 0.);
    }
}

#[derive(Resource)]
struct Lamps {
    buffer: Handle<ShaderBuffer>,
    last: SurfaceFrame,
    deposit: rumoca_lab::earth::SurfaceStore,
}

impl FromWorld for Lamps {
    fn from_world(world: &mut World) -> Self {
        let last = EMPTY;
        let buffer = world
            .resource_mut::<Assets<ShaderBuffer>>()
            .add(ShaderBuffer::from(last.to_vec()));
        Self {
            buffer,
            last,
            deposit: default(),
        }
    }
}

fn surface_frame(view: &crate::earth::EarthView) -> SurfaceFrame {
    let mut next = EMPTY;
    let frame = &view.frame;
    if let Some(sun) = placed_sun(frame) {
        let count = (frame[7].z as usize).min(crate::earth::BODY_BEAMS);
        next[0] = Vec4::new(count as f32, frame[6].x, f32::from(frame[62].w <= 0.5), 1.);
        next[1..1 + count * 3].copy_from_slice(&frame[18..18 + count * 3]);
        next[13] = sun.extend(frame[60].w);
        next[SEASON] = view.season;
        next[EYE] = frame[0];
        next[WIND] = Vec4::new(frame[6].y, frame[6].z, 0., 0.);
    }
    next
}

fn update_lamps(
    view: Res<crate::earth::EarthView>,
    rooms: Query<&RoomLights>,
    mut lamps: ResMut<Lamps>,
    mut buffers: ResMut<Assets<ShaderBuffer>>,
) {
    let mut next = surface_frame(&view);
    if next[0].w > 0.5 {
        let fall = view.frame[60].as_dvec4();
        next[14] = Vec4::from_array(lamps.deposit.advance(fall.w, fall.x, fall.y));
        room_frame(&mut next, view.frame[0].truncate(), rooms.iter());
    } else {
        lamps.deposit = default();
    }
    if lamps.last != next
        && let Some(mut buffer) = buffers.get_mut(&lamps.buffer)
    {
        *buffer = ShaderBuffer::from(next.to_vec());
        lamps.last = next;
    }
}

fn surface_medium(level: WaterLevel, source: &StandardMaterial) -> Vec4 {
    // Only depth-prepass surfaces receive the Earth pass at their own depth.
    let prepass = matches!(
        source.alpha_mode,
        AlphaMode::Opaque | AlphaMode::Mask(_) | AlphaMode::AlphaToCoverage
    ) && !source.reads_view_transmission_texture();
    let mut medium = level.medium();
    medium.z = f32::from(prepass);
    medium
}

impl MaterialExtension for Surface {
    fn fragment_shader() -> ShaderRef {
        RASTER.clone().into()
    }

    fn specialize(
        _: &MaterialExtensionPipeline,
        descriptor: &mut RenderPipelineDescriptor,
        _: &MeshVertexBufferLayoutRef,
        key: MaterialExtensionKey<Self>,
    ) -> Result<(), SpecializedMeshPipelineError> {
        if key.bind_group_data.0 {
            foliage::specialize(descriptor);
        } else if key.bind_group_data.1 {
            foliage::depth_mask(descriptor);
        }
        Ok(())
    }
}

type RasterMaterial = ExtendedMaterial<StandardMaterial, Surface>;

type Imported = (
    Entity,
    &'static MeshMaterial3d<StandardMaterial>,
    Option<&'static GltfMaterialName>,
    Option<&'static Scenery>,
    Has<MeshTag>,
    Has<SceneryFade>,
);

#[derive(Component, Clone, Copy, Default, serde::Deserialize)]
#[serde(default, rename_all = "camelCase")]
struct Scenery {
    car_detail: Option<u8>,
    tree_motion: u8,
    tree_detail: Option<foliage::Detail>,
    evergreen: bool,
    closed_window: bool,
    facade_grid: bool,
    casts_shadow: Option<bool>,
    receives_shadow: Option<bool>,
}

// Apply imported roles once, including on tiles which use the standard
// material while weather and window effects are inactive.
fn bind_scenery(
    mut commands: Commands,
    imported: Query<(Entity, &GltfMaterialExtras), Added<GltfMaterialExtras>>,
) {
    for (entity, extras) in &imported {
        let Ok(roles) = serde_json::from_str::<Scenery>(&extras.value) else {
            continue;
        };
        let mut mesh = commands.entity(entity);
        if let Some(level) = roles.car_detail {
            mesh.insert(ParkedDetail(level));
        }
        if roles.tree_motion != 0
            && let Some(detail) = roles.tree_detail
        {
            mesh.insert(crate::earth::tree_visibility(
                detail == foliage::Detail::Near,
            ));
        }
        if roles.casts_shadow == Some(false) {
            mesh.insert(NotShadowCaster);
        }
        if roles.receives_shadow == Some(false) {
            mesh.insert(NotShadowReceiver);
        }
        mesh.insert(roles);
    }
}

impl Surface {
    fn bind_source(&mut self, source: &StandardMaterial) {
        self.room_map = if self.detail.w > 0. {
            source.emissive_texture.clone()
        } else {
            None
        };
    }
}
type MaterialCache = BTreeMap<AssetId<StandardMaterial>, Option<Handle<RasterMaterial>>>;

// Carry linear RGB on each draw instance, so every crown in a forest can
// share one material. The fourth byte distinguishes black from no tint.
#[derive(serde::Deserialize)]
struct Tint {
    #[serde(rename = "instanceColor")]
    rgb: [f32; 3],
}

impl Tint {
    fn tag(&self) -> MeshTag {
        let [r, g, b] = self.rgb.map(|v| (v.clamp(0., 1.) * 255.).round() as u8);
        MeshTag::with_type::<Self>(u32::from_le_bytes([r, g, b, 255]))
    }
}

fn bind_instance_colors(
    mut commands: Commands,
    roots: Query<&GltfExtras>,
    meshes: Query<(Entity, &ChildOf), Added<Mesh3d>>,
) {
    for (entity, parent) in &meshes {
        if let Ok(extras) = roots.get(parent.parent())
            && let Ok(tint) = serde_json::from_str::<Tint>(&extras.value)
        {
            commands.entity(entity).insert(tint.tag());
        }
    }
}

#[derive(Component)]
struct Original(Handle<StandardMaterial>);

pub(super) fn install(app: &mut App) {
    foliage::install(app);
    let source = include_str!(concat!(
        env!("OUT_DIR"),
        "/packages/lab/generated/shaders/raster.wesl"
    ));
    shader(app, &RASTER, "rumoca-lab-bevy/raster.wesl", source);
    app.add_plugins(MaterialPlugin::<RasterMaterial>::default())
        .init_resource::<Lamps>()
        .add_systems(
            PostUpdate,
            bind_scenery
                .in_set(super::ScenerySync)
                .before(super::MaterialSync),
        )
        .add_systems(
            PostUpdate,
            (
                bind_instance_colors,
                fade::bind,
                bind_panes,
                bind_rooms,
                update_lamps,
                sync_surfaces,
            )
                .chain()
                .in_set(super::MaterialSync),
        );
}

fn sync_surfaces(
    mut commands: Commands,
    mode: Res<RenderMode>,
    level: Res<WaterLevel>,
    lamps: Res<Lamps>,
    standard: Query<Imported, With<Mesh3d>>,
    extended: Query<(Entity, &Original)>,
    sources: Res<Assets<StandardMaterial>>,
    mut materials: ResMut<Assets<RasterMaterial>>,
    mut caches: Local<[MaterialCache; 2]>,
    mut previous: Local<(bool, bool, bool)>,
    mut changes: MessageReader<AssetEvent<StandardMaterial>>,
) {
    let full = *mode == RenderMode::Raster || (*mode == RenderMode::Bevy && level.0.is_some());
    let film = lamps.last[14];
    let weather = *mode == RenderMode::Bevy
        && (film.x > 0. || film.y > 0. || lamps.last[SEASON] != Vec4::ZERO);
    let rooms = *mode == RenderMode::Bevy && lamps.last[15].x > 0.;
    let placed = *mode == RenderMode::Bevy && lamps.last[0].w > 0.;
    let changed = mode.is_changed() || level.is_changed() || *previous != (weather, rooms, placed);
    *previous = (weather, rooms, placed);
    if !full && changed {
        for (entity, original) in &extended {
            commands
                .entity(entity)
                .remove::<(MeshMaterial3d<RasterMaterial>, Original)>()
                .insert(MeshMaterial3d(original.0.clone()));
        }
        for cache in &mut *caches {
            cache.clear();
        }
    }
    if *mode == RenderMode::Ray {
        return;
    }
    if full && changed {
        for cache in &mut *caches {
            cache.retain(|_, item| item.is_some());
        }
    }

    if level.is_changed() {
        for (_, material) in materials.iter_mut() {
            let mut medium = surface_medium(*level, &material.base);
            medium.w = material.extension.medium.w;
            material.extension.medium = medium;
        }
    }
    for event in changes.read() {
        for cache in &mut *caches {
            match *event {
                AssetEvent::Modified { id } => {
                    if let Some(Some(key)) = cache.get(&id)
                        && let Some(mut material) = materials.get_mut(key)
                        && let Some(source) = sources.get(id)
                    {
                        let mut medium = surface_medium(*level, source);
                        medium.w = material.extension.medium.w;
                        material.extension.medium = medium;
                        material.extension.bind_source(source);
                        material.base = foliage::base(source, material.extension.tree);
                    }
                }
                AssetEvent::Removed { id } => {
                    cache.remove(&id);
                }
                _ => {}
            }
        }
    }
    for (entity, material, name, extras, tinted, fading) in &standard {
        let cache = &mut caches[usize::from(fading)];
        let foliage = extras.is_some_and(|s| s.tree_motion != 0);
        if !full && !weather && !rooms && !placed && !tinted && !foliage {
            continue;
        }
        let Some(source) = sources.get(&material.0) else {
            continue;
        };
        if (tinted || foliage) && matches!(cache.get(&material.id()), Some(None)) {
            cache.remove(&material.id());
        }
        let Some(raster) = cache.entry(material.id()).or_insert_with(|| {
            let mut medium = surface_medium(*level, source);
            let name = name.map(|n| n.0.to_ascii_lowercase()).unwrap_or_default();
            medium.w = exposure(&name);
            let room = ROOM.split('|').any(|key| name.starts_with(key));
            let pavement = medium.w > 0. && name.contains(ASPHALT);
            let scenery = extras.copied().unwrap_or_default();
            if !(full
                || foliage
                || tinted
                || (placed
                    && (scenery.closed_window
                        || scenery.facade_grid
                        || pavement
                        || medium.w == 2.))
                || (rooms && room)
                || (weather && medium.w > 0.))
            {
                return None;
            }
            let mut extension = Surface {
                medium,
                tree: foliage::parameters(scenery),
                lamps: lamps.buffer.clone(),
                detail: Vec4::new(
                    f32::from(pavement),
                    f32::from(room),
                    f32::from(scenery.evergreen),
                    f32::from(scenery.closed_window) - f32::from(scenery.facade_grid),
                ),
                room_map: None,
            };
            extension.tree.z = f32::from(fading);
            extension.bind_source(source);
            Some(materials.add(ExtendedMaterial {
                base: foliage::base(source, extension.tree),
                extension,
            }))
        }) else {
            continue;
        };
        commands
            .entity(entity)
            .remove::<MeshMaterial3d<StandardMaterial>>()
            .insert((Original(material.0.clone()), MeshMaterial3d(raster.clone())));
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn instance_tints_reuse_the_material_and_preserve_black_and_untinted_parts() {
        let mut app = App::new();
        app.add_systems(Update, bind_instance_colors);
        let material = MeshMaterial3d::<StandardMaterial>::default();
        let mut spawn = |value: &str| {
            let parent = app
                .world_mut()
                .spawn(GltfExtras {
                    value: value.into(),
                })
                .id();
            app.world_mut()
                .spawn((Mesh3d::default(), material.clone(), ChildOf(parent)))
                .id()
        };
        let crown = spawn(r#"{"instanceColor":[0.5,0.75,1]}"#);
        let paint = spawn(r#"{"instanceColor":[0,0,0]}"#);
        let bark = spawn("{}");
        app.update();
        let world = app.world();
        assert_eq!(
            world.get::<MeshTag>(crown).unwrap().value.to_le_bytes(),
            [128, 191, 255, 255]
        );
        assert_eq!(
            world.get::<MeshTag>(paint).unwrap().value.to_le_bytes(),
            [0, 0, 0, 255]
        );
        assert!(world.get::<MeshTag>(bark).is_none());
        for entity in [crown, paint, bark] {
            assert_eq!(
                world
                    .get::<MeshMaterial3d<StandardMaterial>>(entity)
                    .unwrap()
                    .id(),
                material.id()
            );
        }
    }

    #[test]
    fn imported_shadow_roles_survive_material_changes_and_leave_defaults_alone() {
        let mut app = App::new();
        app.add_systems(Update, bind_scenery);
        let mut spawn = |value: &str| {
            app.world_mut()
                .spawn(GltfMaterialExtras {
                    value: value.into(),
                })
                .id()
        };
        let ground = spawn(r#"{"castsShadow":false,"receivesShadow":true}"#);
        let lamp = spawn(r#"{"castsShadow":true,"receivesShadow":false}"#);
        let pane = spawn(r#"{"closedWindow":true}"#);
        let facade = spawn(r#"{"facadeGrid":true}"#);
        let car = spawn(r#"{"carDetail":0,"castsShadow":false}"#);
        app.update();
        app.world_mut()
            .entity_mut(ground)
            .insert(MeshMaterial3d::<StandardMaterial>::default());
        app.update();
        let world = app.world();
        assert!(world.entity(ground).contains::<NotShadowCaster>());
        assert!(!world.entity(ground).contains::<NotShadowReceiver>());
        assert!(!world.entity(lamp).contains::<NotShadowCaster>());
        assert!(world.entity(lamp).contains::<NotShadowReceiver>());
        assert!(!world.entity(pane).contains::<NotShadowCaster>());
        assert!(!world.entity(pane).contains::<NotShadowReceiver>());
        assert!(world.get::<Scenery>(pane).unwrap().closed_window);
        let grid = world.get::<Scenery>(facade).unwrap();
        assert!(grid.facade_grid && !grid.closed_window);
        assert!(world.entity(car).contains::<NotShadowCaster>());
        assert_eq!(world.get::<ParkedDetail>(car).unwrap().0, 0);
        assert!(!world.entity(ground).contains::<ParkedDetail>());
    }

    #[test]
    fn closed_panes_retain_one_room_state_across_both_triangles() {
        let mut mesh = Mesh::new(bevy::mesh::PrimitiveTopology::TriangleList, default());
        let first = [-100.5, 185.25, -6.];
        let second = [17., 194., 223.];
        mesh.insert_attribute(ROOM_ANCHOR, [[first; 6], [second; 6]].concat());
        project_panes(&mut mesh);
        let Some(VertexAttributeValues::Float32x2(channels)) = mesh.attribute(Mesh::ATTRIBUTE_UV_1)
        else {
            panic!("missing light channels")
        };
        let shade = rumoca_lab::earth::room_lighting;
        assert_ne!(shade(first), shade(second));
        assert_eq!(channels[..6], [shade(first); 6]);
        assert_eq!(channels[6..], [shade(second); 6]);
        assert!(!mesh.contains_attribute(ROOM_ANCHOR));
    }

    #[test]
    fn nearby_room_lights_are_packed_in_the_survey_frame() {
        let mut next = EMPTY;
        let rooms: RoomLights = serde_json::from_str(
            r#"{"roomLights":[[600,7,176,6,18,1,0.7,0.4],[2,7,173,6,18,1,0.7,0.4]]}"#,
        )
        .unwrap();
        next[13].y = -1.;
        room_frame(&mut next, Vec3::new(1., 171., -7.), [&rooms].into_iter());
        assert_eq!(next[15].x, 1.);
        assert_eq!(next[16], Vec4::new(2., 173., -7., 6.));
        assert_eq!(next[17].x, 18.);
    }

    #[test]
    fn surface_roles_leave_sheltered_materials_dry() {
        assert_eq!(exposure("asphalt"), 1.);
        assert_eq!(exposure("ground"), 2.);
        assert_eq!(exposure("lawn"), 2.);
        assert_eq!(exposure("naip natural color"), 2.);
        assert_eq!(exposure("indoor grass"), 0.);
        assert_eq!(exposure("shingles"), 3.);
        assert_eq!(exposure("deciduous canopy"), 4.);
        assert_eq!(exposure("needle sprays"), 4.);
        assert_eq!(exposure("canopy"), 0.);
        assert_eq!(exposure("interior concrete floor"), 0.);
        assert_eq!(exposure("cockpit metal"), 0.);
        assert_eq!(exposure("glass"), 0.);
    }

    #[test]
    fn weather_follows_the_active_eye_without_stale_sun_or_beams() {
        let mut view = crate::earth::EarthView::default();
        view.frame[1] = Vec4::new(0., 0.8, -0.6, 1.);
        view.frame[0] = Vec4::new(-52., 184., 274., 0.);
        view.frame[5].x = 1.;
        view.frame[6] = Vec4::new(350., -3., 2., 1.);
        view.frame[60].w = 17.;
        view.season = Vec4::new(0., 1., 0., 3200.);
        view.push_beam(Vec4::X, Vec4::Y, Vec4::Z);
        let above = surface_frame(&view);
        assert_eq!(above[0], Vec4::new(1., 350., 1., 1.));
        assert_eq!(&above[1..4], &[Vec4::X, Vec4::Y, Vec4::Z]);
        assert_eq!(above[13], Vec4::new(0., -0.6, -0.8, 17.));
        assert_eq!(above[SEASON], view.season);
        assert_eq!(above[EYE], view.frame[0]);
        assert_eq!(above[WIND], Vec4::new(-3., 2., 0., 0.));
        view.frame[62].w = 1.;
        view.frame[6].x = 800.;
        assert_eq!(surface_frame(&view)[0], Vec4::new(1., 800., 0., 1.));
        view.frame[1].w = 0.;
        assert_eq!(surface_frame(&view), EMPTY);
    }

    #[test]
    fn only_depth_prepass_materials_get_the_air_overlay() {
        let level = WaterLevel(Some(-2.));
        let mut material = StandardMaterial::default();
        for mode in [
            AlphaMode::Opaque,
            AlphaMode::Mask(0.5),
            AlphaMode::AlphaToCoverage,
        ] {
            material.alpha_mode = mode;
            assert_eq!(surface_medium(level, &material), Vec4::new(-2., 1., 1., 0.));
        }
        material.alpha_mode = AlphaMode::Blend;
        assert_eq!(surface_medium(level, &material), Vec4::new(-2., 1., 0., 0.));
    }
}
