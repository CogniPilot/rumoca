// SPDX-License-Identifier: Apache-2.0
// Face and witness geometry adapted from MuJoCo Warp 4.1.0, collision_gjk.py.
// Copyright 2025 The Newton Developers.

using FaceRotation = wp::mat_t<3, 3, float>;
using FaceWitnesses = wp::mat_t<4, 3, float>;
using FaceDistances = wp::vec_t<4, float>;

static CUDA_CALLABLE int generated_box_face(
    FaceRotation rotation, Vec3 origin, Vec3 extent, int face, bool box_pair, wp::array_t<Vec3> output)
{
    if (face < 0 || face >= 6) {
        return 0;
    }
    const int64_t face_index = face;
    FaceWitnesses points;
    RMC_SUPPORT_EVAL_CHECKED(RMC_SUPPORT_BOX_FACE, &points.data[0][0], RMC_SUPPORT_BOX_FACE_PREDICATES,
                             &rotation.data[0][0], origin.c, extent.c, &face_index, &box_pair);
    for (int i = 0; i < 4; ++i) {
        wp::array_store(output, i, wp::extract(points, i));
    }
    return 4;
}

static CUDA_CALLABLE int generated_mesh_face(
    FaceRotation rotation, Vec3 origin, int vertex_offset, int polygon_offset,
    wp::array_t<Vec3> vertices, wp::array_t<int> polygon_starts, wp::array_t<int> polygon_sizes,
    wp::array_t<int> polygon_vertices, int face, wp::array_t<Vec3> output)
{
    const int polygon = polygon_offset + face;
    const int start = *wp::address(polygon_starts, polygon);
    const int count = *wp::address(polygon_sizes, polygon);
    const bool round_first_component_x = false;
    for (int i = 0; i < count; ++i) {
        const int vertex = *wp::address(polygon_vertices, start + count - 1 - i);
        const Vec3 local = *wp::address(vertices, vertex_offset + vertex);
        Vec3 point;
        RMC_SUPPORT_EVAL(RMC_SUPPORT_FACE_VERTEX, point.c, &rotation.data[0][0], local.c, origin.c,
                         &round_first_component_x);
        wp::array_store(output, i, point);
    }
    return count;
}

static CUDA_CALLABLE void generated_manifold_margins(
    int count, FaceWitnesses& first, FaceWitnesses& second, FaceDistances& distances,
    Vec3 normal, float margin1, float margin2, float total_margin)
{
    if (margin1 == 0.0f && margin2 == 0.0f) {
        return;
    }
    for (int i = 0; i < count; ++i) {
        const Vec3 left = wp::extract(first, i);
        const Vec3 right = wp::extract(second, i);
        float result[7];
        RMC_SUPPORT_EVAL(RMC_SUPPORT_MANIFOLD_MARGINS, result, left.c, right.c, normal.c,
                         &distances[i], &margin1, &margin2, &total_margin);
        first.set_row(i, Vec3(result[0], result[1], result[2]));
        second.set_row(i, Vec3(result[3], result[4], result[5]));
        distances[i] = result[6];
    }
}
