// SPDX-License-Identifier: Apache-2.0
// CCD phase dispatch adapted from MuJoCo Warp 4.1.0, collision_gjk.py and collision_convex.py.
// Copyright 2025 The Newton Developers.

static CUDA_CALLABLE bool ccd_discrete_pair(
    const int64_t (&kinds)[2], const RMC_SUPPORT_GEOM& left, const RMC_SUPPORT_GEOM& right)
{
    const float margins[2] = {left.margin, right.margin};
    float discrete;
    RMC_SUPPORT_EVAL(RMC_SUPPORT_CCD_DISCRETE, &discrete, kinds, margins);
    return discrete != 0.0f;
}

enum class CcdGjkAction { ReturnWitness, Inflate, Retry, RunEpa };

static CUDA_CALLABLE CcdGjkAction ccd_gjk_action(const RMC_CCD_RESULT& result, float tolerance, bool shrunk)
{
    const int64_t dimension = result.dim;
    float action;
    RMC_SUPPORT_EVAL(RMC_SUPPORT_CCD_GJK_DECISION, &action, &result.dist, &tolerance,
                     &dimension, &result.separated, &shrunk);
    return static_cast<CcdGjkAction>(static_cast<int>(action));
}

static CUDA_CALLABLE void ccd_shrunk_geometry(
    const int64_t (&kinds)[2], RMC_SUPPORT_GEOM& left, RMC_SUPPORT_GEOM& right, wp::float32 (&inflation)[2])
{
    const float radii[2] = {left.size[0], right.size[0]};
    const float margins[2] = {left.margin, right.margin};
    float shrunk[6];
    RMC_SUPPORT_EVAL(RMC_SUPPORT_CCD_SHRINK_GEOMETRY, shrunk, kinds, radii, margins);
    left.size[0] = shrunk[0];
    right.size[0] = shrunk[1];
    left.margin = shrunk[2];
    right.margin = shrunk[3];
    inflation[0] = shrunk[4];
    inflation[1] = shrunk[5];
}

static CUDA_CALLABLE void ccd_restore_geometry(RMC_SUPPORT_GEOM& geometry, const RMC_SUPPORT_GEOM& original)
{
    geometry.size = original.size;
    geometry.margin = original.margin;
}

static CUDA_CALLABLE RMC_CCD_RESULT ccd_evaluate_gjk(
    float tolerance, int iterations, float cutoff, const int64_t (&kinds)[2], Vec3 start_left, Vec3 start_right,
    RMC_SUPPORT_GEOM& left, RMC_SUPPORT_GEOM& right)
{
    const int type_left = static_cast<int>(kinds[0]), type_right = static_cast<int>(kinds[1]);
    const auto result = RMC_CCD_GJK(tolerance, iterations, left, right, start_left, start_right,
                                   type_left, type_right, cutoff, ccd_discrete_pair(kinds, left, right));
    left.index = result.index1;
    right.index = result.index2;
    return result;
}

// The pinned CCD entries inline this phase into the per-pair kernel.
static CUDA_CALLABLE __forceinline__ bool ccd_gjk_phase(
    float tolerance, float cutoff, int iterations, int type_left, int type_right, Vec3 start_left, Vec3 start_right,
    RMC_SUPPORT_GEOM& left, RMC_SUPPORT_GEOM& right, RMC_CCD_RESULT& epa_seed,
    float& distance, Vec3& witness_left, Vec3& witness_right)
{
    const RMC_SUPPORT_GEOM original_left = left, original_right = right;
    const int64_t kinds[2] = {type_left, type_right};
    float inflation[2];
    ccd_shrunk_geometry(kinds, left, right, inflation);
    float cutoffs[3];
    RMC_SUPPORT_EVAL(RMC_SUPPORT_CCD_SHRINK_CUTOFF, cutoffs, &cutoff, inflation);
    if (cutoffs[2] != 0.0f) {
        const auto result = ccd_evaluate_gjk(tolerance, iterations, cutoffs[0], kinds, start_left, start_right, left, right);
        const auto action = ccd_gjk_action(result, tolerance, true);
        if (action != CcdGjkAction::Retry) {
            distance = result.dist;
            witness_left = result.x1;
            witness_right = result.x2;
            if (action == CcdGjkAction::Inflate) {
                RMC_CCD_INFLATE(result, left, right, type_left, type_right, inflation[0], inflation[1],
                                distance, witness_left, witness_right);
                epa_seed = result;
            }
            ccd_restore_geometry(left, original_left);
            ccd_restore_geometry(right, original_right);
            return false;
        }
        ccd_restore_geometry(left, original_left);
        ccd_restore_geometry(right, original_right);
        cutoff = cutoffs[1];
    }

    const auto result = ccd_evaluate_gjk(tolerance, iterations, cutoff, kinds, start_left, start_right, left, right);
    const bool needs_epa = ccd_gjk_action(result, tolerance, false) == CcdGjkAction::RunEpa;
    distance = result.dist;
    witness_left = result.x1;
    witness_right = result.x2;
    if (needs_epa) epa_seed = result;
    return needs_epa;
}

static CUDA_CALLABLE bool ccd_direct_manifold(float adjusted_distance, float margin, int64_t count, bool needs_epa)
{
    float build;
    RMC_SUPPORT_EVAL(RMC_SUPPORT_CCD_DIRECT_MANIFOLD, &build, &adjusted_distance, &margin, &count, &needs_epa);
    return build != 0.0f;
}
