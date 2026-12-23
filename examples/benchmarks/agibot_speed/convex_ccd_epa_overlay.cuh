// SPDX-License-Identifier: Apache-2.0
// EPA phase dispatch adapted from MuJoCo Warp 4.1.0, collision_gjk.py.
// Copyright 2025 The Newton Developers.

static CUDA_CALLABLE void ccd_use_triangle(RMC_CCD_RESULT& result, const RMC_CCD_RESULT& triangle)
{
    result.simplex = triangle.simplex;
    result.simplex1 = triangle.simplex1;
    result.simplex2 = triangle.simplex2;
    result.simplex_index1 = triangle.simplex_index1;
    result.simplex_index2 = triangle.simplex_index2;
    result.dim = 3;
}

static CUDA_CALLABLE void ccd_seed_epa(
    RMC_CCD_POLYTOPE& polytope, RMC_CCD_RESULT& result,
    RMC_SUPPORT_GEOM left, RMC_SUPPORT_GEOM right, int type_left, int type_right)
{
    if (result.dim == 2 || result.dim == 4) {
        RMC_CCD_RESULT triangle;
        if (result.dim == 2) {
            RMC_CCD_SEGMENT(polytope, result.simplex, result.simplex1, result.simplex2,
                            result.simplex_index1, result.simplex_index2, left, right, type_left, type_right,
                            polytope, triangle);
        } else {
            RMC_CCD_TETRA(polytope, result.simplex, result.simplex1, result.simplex2,
                          result.simplex_index1, result.simplex_index2, polytope, triangle);
        }
        if (polytope.status == -1) ccd_use_triangle(result, triangle);
    }
    if (result.dim == 3) {
        polytope = RMC_CCD_TRIANGLE(polytope, result.dist, result.simplex, result.simplex1, result.simplex2,
                                    result.simplex_index1, result.simplex_index2, left, right, type_left, type_right);
    }
}

static CUDA_CALLABLE void ccd_epa_phase(
    float tolerance, int iterations, RMC_CCD_RESULT result, RMC_SUPPORT_GEOM left, RMC_SUPPORT_GEOM right,
    int type_left, int type_right, RMC_CCD_POLYTOPE polytope, bool warn_overflow, int world,
    wp::array_t<wp::int32> overflow, float& distance, int& count, Vec3& witness_left, Vec3& witness_right, int& face)
{
    ccd_seed_epa(polytope, result, left, right, type_left, type_right);
    if (polytope.status) {
        distance = result.dist;
        count = 1;
        witness_left = result.x1;
        witness_right = result.x2;
        face = -1;
        return;
    }

    const int64_t kinds[2] = {type_left, type_right};
    int epa_face;
    float epa_distance;
    RMC_CCD_EPA(tolerance, iterations, polytope, left, right, type_left, type_right,
                ccd_discrete_pair(kinds, left, right), warn_overflow, world, overflow,
                epa_distance, witness_left, witness_right, epa_face);
    const int64_t slot = epa_face;
    float contact[3];
    RMC_SUPPORT_EVAL(RMC_SUPPORT_CCD_EPA_CONTACT, contact, &epa_distance, &slot, kinds);
    distance = contact[0];
    count = static_cast<int>(contact[1]);
    face = static_cast<int>(contact[2]);
    if (!count) witness_left = witness_right = Vec3();
}
