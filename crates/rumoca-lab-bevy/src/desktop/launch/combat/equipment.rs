//! Reuse the submeshes of the same equipment scene as the web renderer.
use super::{Catalog, Picker, Runtime, Snapshot, enu, live, members};
use bevy::{gltf::GltfAssetLabel, prelude::*};
use rumoca_lab::traffic::formation::equipment;
use std::collections::BTreeMap;

#[derive(Default)]
struct Model {
    meshes: Vec<(Mesh3d, MeshMaterial3d<StandardMaterial>, Transform)>,
    instances: Vec<Entity>,
    used: usize,
}

impl Model {
    fn place(&mut self, commands: &mut Commands, t: Transform) {
        if let Some(&id) = self.instances.get(self.used) {
            commands.entity(id).insert(t);
        } else {
            let mut root = commands.spawn((t, Visibility::Inherited));
            for (mesh, material, local) in &self.meshes {
                root.with_child((mesh.clone(), material.clone(), *local));
            }
            self.instances.push(root.id());
        }
        self.used += 1;
    }
    fn finish(&mut self, commands: &mut Commands) {
        for id in self.instances.drain(self.used..) {
            commands.entity(id).try_despawn();
        }
        self.used = 0;
    }
}

#[derive(Default)]
pub(super) struct Stores {
    file: Option<Handle<WorldAsset>>,
    models: BTreeMap<String, Model>,
}

fn primitive(scene: &WorldAsset, mut entity: Entity) -> Option<(String, Transform)> {
    let mut local = Transform::IDENTITY;
    loop {
        if let Some(t) = scene.world.get::<Transform>(entity) {
            local = t.mul_transform(local);
        }
        if let Some(name) = scene.world.get::<Name>(entity)
            && matches!(
                name.as_str(),
                "AIM9X" | "Pylon" | "Cannon" | "CannonRound" | "Tracer"
            )
        {
            return Some((name.to_string(), local));
        }
        entity = scene.world.get::<ChildOf>(entity)?.parent();
    }
}

impl Stores {
    fn setup(&mut self, scene: &WorldAsset) {
        let Some(mut query) =
            QueryState::<(Entity, &Mesh3d, &MeshMaterial3d<StandardMaterial>)>::try_new(
                &scene.world,
            )
        else {
            return;
        };
        for (entity, mesh, material) in query.iter(&scene.world) {
            if let Some((part, t)) = primitive(scene, entity) {
                self.models.entry(part).or_default().meshes.push((
                    mesh.clone(),
                    material.clone(),
                    t,
                ));
            }
        }
    }
    fn place(&mut self, commands: &mut Commands, name: &str, t: Transform) {
        if let Some(model) = self.models.get_mut(name) {
            model.place(commands, t);
        }
    }
    fn finish(&mut self, commands: &mut Commands) {
        for model in self.models.values_mut() {
            model.finish(commands);
        }
    }

    fn mounted(&mut self, commands: &mut Commands, team: &Snapshot) {
        let gun = team.arena.mounts().first().copied();
        for (i, (aircraft, p)) in team.planes.iter().zip(team.arena.pilots()).enumerate() {
            let source = equipment::FleetEmitter {
                seat: i as f64,
                elapsed: team.arena.elapsed(),
                health: p.health.into(),
                flash: p.flash,
                mounted: gun.is_some().into(),
            }
            .project();
            if source.active <= 0. {
                continue;
            }
            if source.cannon > 0.
                && let Some(offset) = gun
                && let Ok(mut frame) = live::glb_pose(&aircraft.pose)
            {
                let point = Quat::from_rotation_y(-live::GLB_FORWARD) * enu(offset);
                frame.translation += frame.rotation * point;
                self.place(commands, "Cannon", frame);
            }
            for row in aircraft.body.carried {
                let mut names =
                    equipment::mounted(row[0], p.rack, p.components[0], p.components[1]).peekable();
                if names.peek().is_some()
                    && let Ok(t) = live::glb_pose(&row[1..])
                {
                    for name in names {
                        self.place(commands, name, t);
                    }
                }
            }
        }
        for shot in team.arena.pieces() {
            let mut t = Transform::from_translation(enu(shot.position));
            if let Some(direction) = enu(shot.direction).try_normalize() {
                t.rotation = Quat::from_rotation_arc(Vec3::NEG_Z, direction);
            }
            for name in equipment::airborne(shot.missile, shot.tracer) {
                self.place(commands, name, t);
            }
        }
    }
}

pub(super) fn draw(
    mut commands: Commands,
    s: Res<Picker>,
    c: Res<Catalog>,
    runtime: Res<Runtime>,
    server: Res<AssetServer>,
    scenes: Res<Assets<WorldAsset>>,
    mut stores: Local<Stores>,
) {
    let Some(team) = members(&s, &runtime).filter(|t| t.arena.armed()) else {
        if stores.file.is_some() {
            stores.finish(&mut commands);
            *stores = Stores::default();
        }
        return;
    };
    let Some(asset) = &c.entities[s.entity].match_asset else {
        return;
    };
    if stores.models.is_empty() {
        let file = stores
            .file
            .get_or_insert_with(|| server.load(GltfAssetLabel::Scene(0).from_asset(asset.clone())));
        if let Some(scene) = scenes.get(&*file) {
            stores.setup(scene);
        }
    }
    stores.mounted(&mut commands, team);
    stores.finish(&mut commands);
}
