//! Tree primitives share a pipeline across instances. Their root basis comes
//! from Bevy's mesh buffer, including when the shadow camera is active.
use super::{Scenery, Surface, shader};
use bevy::{
    asset::uuid_handle, prelude::*, render::render_resource::RenderPipelineDescriptor,
    shader::Shader,
};

const TREE: Handle<Shader> = uuid_handle!("88e9b28d-94e4-471d-84b9-04624c25318a");

pub(super) fn install(app: &mut App) {
    let source = include_str!(concat!(
        env!("OUT_DIR"),
        "/packages/lab/generated/shaders/tree.wesl"
    ));
    shader(app, &TREE, "rumoca-lab-bevy/tree.wesl", source);
}

#[derive(Clone, Copy, PartialEq, Eq, Hash)]
pub(super) struct Key(pub bool, pub bool);

impl From<&Surface> for Key {
    fn from(surface: &Surface) -> Self {
        Self(surface.tree.x != 0., surface.tree.z != 0.)
    }
}

#[derive(Clone, Copy, Debug, PartialEq, Eq, serde::Deserialize)]
#[serde(rename_all = "lowercase")]
pub(super) enum Detail {
    Near,
    Far,
}

pub(super) fn parameters(scenery: Scenery) -> Vec4 {
    let detail = match scenery.tree_detail {
        Some(Detail::Near) => 1.,
        Some(Detail::Far) => -1.,
        None => 0.,
    };
    Vec4::new(scenery.tree_motion.into(), detail, 0., 0.)
}

pub(super) fn base(source: &StandardMaterial, tree: Vec4) -> StandardMaterial {
    let mut copy = source.clone();
    // Keep a fragment stage for opaque bark in depth-only shadow views.
    // Its only discard is the level-of-detail mask. Preserve leaf cutouts.
    if (tree.y != 0. || tree.z != 0.) && matches!(copy.alpha_mode, AlphaMode::Opaque) {
        copy.alpha_mode = AlphaMode::Mask(0.);
    }
    copy
}

pub(super) fn specialize(descriptor: &mut RenderPipelineDescriptor) {
    let vertex = &mut descriptor.vertex;
    vertex.shader = TREE.clone();
    let dither = "VISIBILITY_RANGE_DITHER".into();
    if !vertex.shader_defs.contains(&dither) {
        vertex.shader_defs.push(dither.clone());
    }
    if let Some(fragment) = &mut descriptor.fragment {
        if !fragment.shader_defs.contains(&dither) {
            fragment.shader_defs.push(dither);
        }
    }
    depth_mask(descriptor);
}

pub(super) fn depth_mask(descriptor: &mut RenderPipelineDescriptor) {
    if let Some(fragment) = &mut descriptor.fragment
        && descriptor
            .vertex
            .shader_defs
            .contains(&"PREPASS_PIPELINE".into())
        && !descriptor
            .vertex
            .shader_defs
            .contains(&"PREPASS_FRAGMENT".into())
    {
        fragment.shader = TREE.clone();
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use bevy::render::render_resource::FragmentState;

    #[test]
    fn keep_textured_leaf_alpha_and_enable_masked_depth_for_bark() {
        let bark = StandardMaterial::default();
        let leaf = StandardMaterial {
            alpha_mode: AlphaMode::Mask(0.42),
            ..default()
        };
        let params = |s| parameters(serde_json::from_str(s).unwrap());
        let stem = params(r#"{"treeMotion":1,"treeDetail":"near"}"#);
        let crown = params(r#"{"treeMotion":2,"treeDetail":"far"}"#);
        assert_eq!(stem, Vec4::new(1., 1., 0., 0.));
        assert_eq!(crown, Vec4::new(2., -1., 0., 0.));
        assert_eq!(base(&bark, stem).alpha_mode, AlphaMode::Mask(0.));
        assert_eq!(base(&leaf, crown).alpha_mode, leaf.alpha_mode);
        assert_eq!(base(&bark, params("{}")).alpha_mode, AlphaMode::Opaque);
        assert_eq!(
            base(&bark, params(r#"{"treeMotion":1}"#)).alpha_mode,
            AlphaMode::Opaque
        );
        assert!(!Key::from(&Surface::default()).0);
    }

    #[test]
    fn all_views_use_the_same_vertex_and_only_depth_only_views_replace_the_fragment() {
        for (prepass, targets) in [(false, false), (true, false), (true, true)] {
            let mut pass = RenderPipelineDescriptor::default();
            if prepass {
                pass.vertex.shader_defs.push("PREPASS_PIPELINE".into());
            }
            if targets {
                pass.vertex.shader_defs.push("PREPASS_FRAGMENT".into());
            }
            pass.fragment = Some(FragmentState {
                shader_defs: pass.vertex.shader_defs.clone(),
                ..default()
            });
            specialize(&mut pass);
            let fragment = pass.fragment.unwrap();
            assert_eq!(pass.vertex.shader, TREE);
            assert_eq!(fragment.shader == TREE, prepass && !targets);
            assert_eq!(pass.vertex.shader_defs, fragment.shader_defs);
            assert!(
                fragment
                    .shader_defs
                    .contains(&"VISIBILITY_RANGE_DITHER".into())
            );
        }
    }
}
