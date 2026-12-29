//! Secondary, independently posed entities from the session's Render systems.
use super::live::Runtime;
use bevy::prelude::*;
use rumoca_adapter_bevy::EntityPose;
use rumoca_lab_bevy::Result;
use rumoca_lab::instances::Set;
use std::{fs, path::Path};

pub(super) fn stage(library: &Path, dir: &Path, set: Set) -> Result<()> {
    let model = set.package()?;
    let resource = library
        .join("Resources/Visualization")
        .join(model)
        .join(set.asset);
    let local = library
        .join(model)
        .join("Resources/Visualization")
        .join(set.asset);
    let source = if local.is_file() { local } else { resource };
    fs::write(
        dir.join(set.filename()),
        crate::assets::native_glb(&crate::assets::scene_bytes(&source)?)?,
    )?;
    Ok(())
}

#[derive(Default)]
pub(super) struct Groups {
    active: Vec<Set>,
    entities: Vec<Entity>,
}

impl Groups {
    fn bind(&mut self, commands: &mut Commands, assets: &AssetServer, sets: &[Set]) {
        if self.active == sets {
            return;
        }
        for id in self.entities.drain(..) {
            commands.entity(id).try_despawn();
        }
        self.active = sets.to_vec();
        for &set in sets {
            let scene = assets.load(GltfAssetLabel::Scene(0).from_asset(set.filename()));
            for slot in set.first..set.first + set.count {
                let id = commands
                    .spawn((
                        Name::new(format!("{} [{slot}]", set.path)),
                        WorldAssetRoot(scene.clone()),
                        Visibility::Hidden,
                        Transform::default(),
                    ))
                    .id();
                self.entities.push(id);
            }
        }
    }
}

pub(super) fn update(
    mut commands: Commands,
    runtime: Res<Runtime>,
    server: Res<AssetServer>,
    mut groups: Local<Groups>,
    mut objects: Query<(&mut Transform, &mut Visibility)>,
) {
    groups.bind(&mut commands, &server, &runtime.groups);
    for (id, row) in groups
        .entities
        .iter()
        .zip(runtime.instances.chunks_exact(8))
    {
        let Ok((mut transform, mut visible)) = objects.get_mut(*id) else {
            continue;
        };
        match EntityPose::from_enu_row(row[0], 1., &row[1..]).and_then(|p| p.transform()) {
            Ok(pose) if row[0] > 0. => {
                *transform = pose;
                *visible = Visibility::Inherited;
            }
            _ => *visible = Visibility::Hidden,
        }
    }
}
