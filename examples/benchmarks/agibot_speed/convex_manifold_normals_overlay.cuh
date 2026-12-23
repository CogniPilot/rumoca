// SPDX-License-Identifier: Apache-2.0
// Manifold normal arithmetic adapted from MuJoCo Warp 4.1.0, collision_gjk.py.
// Copyright 2025 The Newton Developers.

using NormalRotation = wp::mat_t<3, 3, float>;

static CUDA_CALLABLE Vec3 generated_candidate_rotation(NormalRotation rotation, Vec3 vector, int64_t round_x)
{
    Vec3 result;
    RMC_SUPPORT_EVAL(RMC_SUPPORT_ROTATE_NORMAL, result.c, &rotation.data[0][0], vector.c, &round_x);
    return result;
}

static CUDA_CALLABLE Vec3 generated_candidate_unit(Vec3 direction, bool round_x)
{
    Vec3 result;
    RMC_SUPPORT_EVAL(RMC_SUPPORT_UNIT_DIRECTION, result.c, direction.c, &round_x);
    return result;
}

static CUDA_CALLABLE Vec3 generated_box_edge_rotation(
    NormalRotation rotation, Vec3 vector, int64_t round_x, int64_t split_xy, int64_t split_z)
{
    Vec3 result;
    RMC_SUPPORT_EVAL(RMC_SUPPORT_BOX_EDGE_ROTATION, result.c, &rotation.data[0][0], vector.c,
                     &round_x, &split_xy, &split_z);
    return result;
}

static CUDA_CALLABLE int generated_box_normal_fallback(
    NormalRotation rotation, Vec3 direction, wp::array_t<Vec3> normals, wp::array_t<int> indices)
{
    float result[4];
    RMC_SUPPORT_EVAL(RMC_SUPPORT_BOX_NORMAL_FALLBACK, result, &rotation.data[0][0], direction.c);
    if (result[3] < 0.0f) {
        return 0;
    }
    wp::array_store(normals, 0, Vec3(result[0], result[1], result[2]));
    wp::array_store(indices, 0, static_cast<int>(result[3]));
    return 1;
}

static CUDA_CALLABLE void generated_capsule_edge(
    NormalRotation rotation, Vec3 origin, Vec3 size, Vec3 witness,
    wp::array_t<Vec3> normals, wp::array_t<Vec3> endpoints, int& count, Vec3& first)
{
    const Vec3 axis = rotation.get_col(2);
    wp::mat_t<2, 3, float> points;
    RMC_SUPPORT_EVAL(RMC_SUPPORT_CAPSULE_EDGE, &points.data[0][0], axis.c, origin.c, witness.c, &size[1]);
    wp::array_store(normals, 0, axis);
    wp::array_store(endpoints, 0, wp::extract(points, 1));
    count = 1;
    first = wp::extract(points, 0);
}
