// SPDX-License-Identifier: Apache-2.0
// Geometry loads adapted from MuJoCo Warp 4.1.0, collision_core.py.
// Copyright 2025 The Newton Developers.

struct CcdMeshViews {
    wp::array_t<wp::int32> vertadr, vertnum, graphadr, polynum, polyadr;
    wp::array_t<Vec3> vert;
    wp::array_t<wp::int32> graph;
    wp::array_t<Vec3> polynormal;
    wp::array_t<wp::int32> polyvertadr, polyvertnum, polyvert, polymapadr, polymapnum, polymap;
};

static CUDA_CALLABLE void ccd_attach_mesh(RMC_SUPPORT_GEOM& geometry, int data, const CcdMeshViews& mesh)
{
    geometry.vertadr = data >= 0 ? *wp::address(mesh.vertadr, data) : -1;
    geometry.vertnum = data >= 0 ? *wp::address(mesh.vertnum, data) : -1;
    geometry.graphadr = data >= 0 ? *wp::address(mesh.graphadr, data) : -1;
    geometry.mesh_polynum = data >= 0 ? *wp::address(mesh.polynum, data) : -1;
    geometry.mesh_polyadr = data >= 0 ? *wp::address(mesh.polyadr, data) : -1;
    geometry.vert = mesh.vert;
    geometry.graph = mesh.graph;
    geometry.mesh_polynormal = mesh.polynormal;
    geometry.mesh_polyvertadr = mesh.polyvertadr;
    geometry.mesh_polyvertnum = mesh.polyvertnum;
    geometry.mesh_polyvert = mesh.polyvert;
    geometry.mesh_polymapadr = mesh.polymapadr;
    geometry.mesh_polymapnum = mesh.polymapnum;
    geometry.mesh_polymap = mesh.polymap;
}

static CUDA_CALLABLE RMC_SUPPORT_GEOM ccd_pair_geometry(
    int type, int index, int world, bool second_geometry, const wp::array_t<Vec3>& positions,
    const wp::array_t<wp::quat_t<wp::float32>>& orientations, const wp::array_t<Vec3>& sizes,
    const wp::array_t<wp::int32>& data_ids, const CcdMeshViews& mesh)
{
    RMC_SUPPORT_GEOM geometry{};
    geometry.pos = *wp::address(positions, world, index);
    geometry.size = ccd_material_value(sizes, world, index);
    const auto q = *wp::address(orientations, world, index);
    const float orientation[4] = {q[0], q[1], q[2], q[3]};
    RMC_SUPPORT_EVAL(RMC_SUPPORT_CCD_GEOM_ROTATION, &geometry.rot.data[0][0], orientation, &second_geometry);
    geometry.normal = geometry.rot.get_col(2);
    if (type == 7) ccd_attach_mesh(geometry, ccd_material_value(data_ids, world, index), mesh);
    geometry.index = -1;
    return geometry;
}
