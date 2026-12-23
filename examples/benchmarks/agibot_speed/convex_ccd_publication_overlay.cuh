// SPDX-License-Identifier: Apache-2.0
// Contact material adapted from MuJoCo Warp 4.1.0, collision_core.py.
// Copyright 2025 The Newton Developers.

template<typename Value>
static CUDA_CALLABLE Value ccd_material_value(const wp::array_t<Value>& values, int world, int index)
{
    return *wp::address(values, world % values.shape[0], index);
}

static CUDA_CALLABLE void ccd_mix_material(
    const wp::array_t<wp::int32>& geom_condim, const wp::array_t<wp::int32>& geom_priority,
    const wp::array_t<wp::vec_t<2, wp::float32>>& geom_solref, const wp::array_t<wp::vec_t<5, wp::float32>>& geom_solimp,
    const wp::array_t<Vec3>& geom_friction, const wp::array_t<wp::float32>& geom_adhesion,
    const wp::vec_t<2, wp::int32>& geoms, int world, float* material)
{
    const int g1 = geoms[0], g2 = geoms[1];
    const int64_t priorities[2] = {*wp::address(geom_priority, g1), *wp::address(geom_priority, g2)};
    const int64_t dimensions[2] = {*wp::address(geom_condim, g1), *wp::address(geom_condim, g2)};
    const Vec3 friction[2] = {ccd_material_value(geom_friction, world, g1), ccd_material_value(geom_friction, world, g2)};
    const wp::vec_t<2, wp::float32> reference[2] = {
        ccd_material_value(geom_solref, world, g1), ccd_material_value(geom_solref, world, g2)};
    const wp::vec_t<5, wp::float32> impedance[2] = {
        ccd_material_value(geom_solimp, world, g1), ccd_material_value(geom_solimp, world, g2)};
    const float adhesion[2] = {ccd_material_value(geom_adhesion, world, g1), ccd_material_value(geom_adhesion, world, g2)};
    RMC_SUPPORT_EVAL_CHECKED(RMC_SUPPORT_CCD_GEOM_MATERIAL, material, RMC_SUPPORT_CCD_GEOM_MATERIAL_PREDICATES,
                             priorities, dimensions, friction[0].c, reference[0].c, impedance[0].c, adhesion);
}
