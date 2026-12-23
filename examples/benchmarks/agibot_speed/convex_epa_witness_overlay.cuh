// SPDX-License-Identifier: Apache-2.0
// Rigid EPA witness reconstruction adapted from MuJoCo Warp 4.1.0, collision_gjk.py.
// Copyright 2025 The Newton Developers.

static CUDA_CALLABLE Vec3 epa_witness_vertex(const RMC_EPA_WITNESS_PT& polytope, int vertex)
{
    return wp::sub(*wp::address(polytope.vert, 2 * vertex), *wp::address(polytope.vert, 2 * vertex + 1));
}

static CUDA_CALLABLE void generated_epa_witness(
    const RMC_EPA_WITNESS_PT& polytope, int face_index, Vec3& first, Vec3& second,
    float& distance, bool& searched, bool& changed_face)
{
    auto face = RMC_EPA_WITNESS_FACE(*wp::address(polytope.face, face_index));
    const Vec3 normal = *wp::address(polytope.face_pr, face_index);
    Vec3 weights = RMC_EPA_WITNESS_AFFINE(epa_witness_vertex(polytope, face[0]),
                                         epa_witness_vertex(polytope, face[1]),
                                         epa_witness_vertex(polytope, face[2]), normal);
    float needs_face;
    RMC_SUPPORT_EVAL(RMC_SUPPORT_EPA_WITNESS_NEEDS_FACE, &needs_face, weights.c);
    searched = needs_face != 0.0f;
    changed_face = false;
    if (searched) {
        for (int index = 0; index < polytope.nface; ++index) {
            const int entry = *wp::address(polytope.face, index);
            if (index == face_index || RMC_EPA_WITNESS_DELETED(entry)) {
                continue;
            }
            const auto alternate = RMC_EPA_WITNESS_FACE(entry);
            const Vec3 a = epa_witness_vertex(polytope, alternate[0]);
            const Vec3 b = epa_witness_vertex(polytope, alternate[1]);
            const Vec3 c = epa_witness_vertex(polytope, alternate[2]);
            float ray[4];
            RMC_SUPPORT_EVAL(RMC_SUPPORT_EPA_WITNESS_RAY, ray, a.c, b.c, c.c, normal.c);
            if (ray[3] != 0.0f) {
                face = alternate;
                weights = Vec3(ray[0], ray[1], ray[2]);
                changed_face = true;
                break;
            }
        }
    }

    wp::mat_t<6, 3, wp::float32> vertices;
    for (int vertex = 0; vertex < 3; ++vertex) {
        vertices.set_row(2 * vertex, *wp::address(polytope.vert, 2 * face[vertex]));
        vertices.set_row(2 * vertex + 1, *wp::address(polytope.vert, 2 * face[vertex] + 1));
    }
    const float squared_depth = *wp::address(polytope.face_norm2, face_index);
    float result[7];
    RMC_SUPPORT_EVAL(RMC_SUPPORT_EPA_WITNESS_RESULT, result, &vertices.data[0][0], weights.c, &squared_depth);
    first = Vec3(result[0], result[1], result[2]);
    second = Vec3(result[3], result[4], result[5]);
    distance = result[6];
}

#ifdef RMC_AUDIT_EPA_WITNESS
extern "C" {
// Calls, mismatches, face searches, and accepted alternate faces.
__device__ unsigned int agibot_epa_witness_audit[4];
}

static CUDA_CALLABLE void audit_epa_witness(
    Vec3 actual_first, Vec3 actual_second, float actual_distance,
    Vec3 expected_first, Vec3 expected_second, float expected_distance, bool searched, bool changed_face)
{
    atomicAdd(agibot_epa_witness_audit, 1);
    if (searched) {
        atomicAdd(agibot_epa_witness_audit + 2, 1);
    }
    if (changed_face) {
        atomicAdd(agibot_epa_witness_audit + 3, 1);
    }
    bool differs = __float_as_uint(actual_distance) != __float_as_uint(expected_distance);
    for (int axis = 0; axis < 3; ++axis) {
        differs |= __float_as_uint(actual_first[axis]) != __float_as_uint(expected_first[axis]);
        differs |= __float_as_uint(actual_second[axis]) != __float_as_uint(expected_second[axis]);
    }
    if (differs) {
        atomicAdd(agibot_epa_witness_audit + 1, 1);
    }
}
#endif
