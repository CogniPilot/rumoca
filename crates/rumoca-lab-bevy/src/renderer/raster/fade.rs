//! Preserve instance RGB while changing only the per-draw coverage byte.
use super::{MeshTag, Original, RasterMaterial};
use bevy::prelude::*;

#[derive(Component, Clone, Copy, Debug, PartialEq, Eq)]
pub struct SceneryFade(u8);

impl SceneryFade {
    pub fn new(mix: f32, outgoing: bool) -> Self {
        // Zero is untagged, 255 is a permanent tint. The two remaining
        // ranges carry identical thresholds and opposite sides of the cut.
        let cut = (mix.clamp(0., 1.) * 126.).round() as u8;
        Self(if outgoing { 128 + cut } else { 1 + cut })
    }
}

#[derive(Component)]
pub(super) struct Saved(Option<MeshTag>);

fn rebind(entity: &mut EntityCommands, original: Option<&Original>) {
    if let Some(source) = original {
        entity
            .remove::<(MeshMaterial3d<RasterMaterial>, Original)>()
            .insert(MeshMaterial3d(source.0.clone()));
    }
}

pub(super) fn bind(
    mut commands: Commands,
    mut changed: Query<
        (
            Entity,
            Ref<SceneryFade>,
            Option<&mut MeshTag>,
            Option<&Original>,
        ),
        Changed<SceneryFade>,
    >,
    mut removed: RemovedComponents<SceneryFade>,
    saved: Query<(&Saved, Option<&Original>), Without<SceneryFade>>,
) {
    for part in removed.read() {
        let Ok((before, original)) = saved.get(part) else {
            continue;
        };
        let mut mesh = commands.entity(part);
        rebind(&mut mesh, original);
        mesh.remove::<Saved>();
        if let Some(tag) = &before.0 {
            mesh.insert(tag.clone());
        } else {
            mesh.remove::<MeshTag>();
        }
    }
    for (part, mask, tag, original) in &mut changed {
        if mask.is_added() {
            let mut mesh = commands.entity(part);
            rebind(&mut mesh, original);
            mesh.insert(Saved(tag.as_deref().cloned()));
        }
        if let Some(mut tag) = tag {
            tag.value = (tag.value & 0xffffff) | (u32::from(mask.0) << 24);
        } else {
            let value = u32::from_le_bytes([255, 255, 255, mask.0]);
            commands
                .entity(part)
                .insert(MeshTag::with_type::<SceneryFade>(value));
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn complementary_thresholds_preserve_instance_tint_and_restore_the_absent_tag() {
        let mut app = App::new();
        app.add_systems(PostUpdate, bind);
        let tag = MeshTag::with_type::<Saved>(u32::from_le_bytes([0, 18, 49, 255]));
        let old = app
            .world_mut()
            .spawn((tag.clone(), SceneryFade::new(0., true)))
            .id();
        let new = app.world_mut().spawn(SceneryFade::new(0., false)).id();
        for mix in [0., 0.5, 1.] {
            for (part, outgoing) in [(old, true), (new, false)] {
                app.world_mut()
                    .entity_mut(part)
                    .insert(SceneryFade::new(mix, outgoing));
            }
            app.update();
            let bytes = |part| {
                app.world()
                    .get::<MeshTag>(part)
                    .unwrap()
                    .value
                    .to_le_bytes()
            };
            assert_eq!(bytes(old)[..3], [0, 18, 49]);
            assert_eq!(bytes(new)[..3], [255; 3]);
            assert_eq!(bytes(old)[3] - bytes(new)[3], 127);
            assert!((1..=127).contains(&bytes(new)[3]));
        }
        for part in [old, new] {
            app.world_mut().entity_mut(part).remove::<SceneryFade>();
        }
        app.update();
        assert_eq!(app.world().get::<MeshTag>(old), Some(&tag));
        assert!(app.world().get::<MeshTag>(new).is_none());
    }
}
