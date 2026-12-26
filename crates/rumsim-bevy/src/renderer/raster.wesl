import bevy_pbr::render::{
    forward_io::{VertexOutput, FragmentOutput},
    pbr_fragment::pbr_input_from_standard_material,
    pbr_functions::{alpha_discard, main_pass_post_lighting_processing},
    pbr_types::STANDARD_MATERIAL_FLAGS_UNLIT_BIT,
    mesh_view_bindings as bindings,
    mesh_view_types::DIRECTIONAL_LIGHT_FLAGS_SHADOWS_ENABLED_BIT,
    shadows::fetch_directional_shadow,
};

// MODEL_KERNELS

@fragment
fn fragment(in: VertexOutput, @builtin(front_facing) front: bool) -> FragmentOutput {
    let info = pbr_input_from_standard_material(in, front);
    let base = alpha_discard(info.material.flags, info.material.alpha_cutoff, info.material.base_color);
    var out: FragmentOutput;
    var color = base;
    if ((info.material.flags & STANDARD_MATERIAL_FLAGS_UNLIT_BIT) == 0u) {
        var facing = 0.0;
        if (bindings::lights.n_directional_lights > 0u) {
            let sun = bindings::lights.directional_lights[0];
            facing = dot(info.N, sun.direction_to_light);
            if ((sun.flags & DIRECTIONAL_LIGHT_FLAGS_SHADOWS_ENABLED_BIT) != 0u) {
                let view_z = (bindings::view.view_from_world * info.world_position).z;
                facing *= fetch_directional_shadow(0u, info.world_position, info.world_normal, view_z, info.frag_coord.xy);
            }
        }
        let lit = shade_modelica(base.rgb, info.N, facing, 0.0, info.world_position.xyz);
        color = vec4<f32>(lit + info.material.emissive.rgb, base.a);
    }
    out.color = main_pass_post_lighting_processing(info, color);
    return out;
}
