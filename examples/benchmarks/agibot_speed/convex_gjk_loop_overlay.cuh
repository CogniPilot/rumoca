// SPDX-License-Identifier: Apache-2.0
// GJK control flow adapted from MuJoCo Warp 4.1.0, collision_gjk.py.
// Copyright 2025 The Newton Developers.
// Copyright 2026 CogniPilot Foundation.

using GjkMatrix = wp::mat_t<4, 3, wp::float32>;
using GjkWeights = wp::vec_t<4, wp::float32>;
using GjkIndices = wp::vec_t<4, wp::int32>;

static CUDA_CALLABLE RMC_GJK_RESULT generated_gjk(
    float tolerance, int iterations, RMC_SUPPORT_GEOM left, RMC_SUPPORT_GEOM right,
    Vec3 seed_left, Vec3 seed_right, int type_left, int type_right, float cutoff, bool discrete)
{
    RMC_GJK_RESULT result{};
    GjkMatrix& simplex = result.simplex;
    GjkMatrix& simplex_left = result.simplex1;
    GjkMatrix& simplex_right = result.simplex2;
    GjkIndices& indices_left = result.simplex_index1;
    GjkIndices& indices_right = result.simplex_index2;
    GjkWeights weights(1.0f, 0.0f, 0.0f, 0.0f);
    int active = 0;
    float initial[6];
    RMC_SUPPORT_EVAL(RMC_SUPPORT_GJK_INITIAL, initial, seed_left.c, seed_right.c, &tolerance, &discrete);
    Vec3 closest(initial[0], initial[1], initial[2]);
    float distance = initial[3];
    const float epsilon = initial[4];
    const float minimum = initial[5];
    float previous = 0.0f;

    for (int iteration = 0; iteration < iterations; ++iteration) {
        const int64_t count = active;
        float stalled;
        RMC_SUPPORT_EVAL(RMC_SUPPORT_GJK_STALLED, &stalled, &distance, &previous, &minimum, &count);
        if (stalled != 0.0f) {
            break;
        }
        RMC_SUPPORT_POINT a{}, b{};
        Vec3 direction;
        RMC_GJK_SEARCH(left, right, type_left, type_right, closest, distance, simplex, active, discrete, a, b, direction);
        simplex_left.set_row(active, a.point);
        simplex_right.set_row(active, b.point);
        wp::assign_inplace(indices_left, active, a.vertex_index);
        wp::assign_inplace(indices_right, active, b.vertex_index);
        left.index = a.cached_index;
        right.index = b.cached_index;

        const int64_t step = iteration;
        float support_state[4];
        RMC_SUPPORT_EVAL(RMC_SUPPORT_GJK_DECISION, support_state, direction.c, a.point.c, b.point.c,
                         &epsilon, &cutoff, &distance, &step);
        simplex.set_row(active, Vec3(support_state[0], support_state[1], support_state[2]));
        if (support_state[3] == 1.0f) {
            break;
        }
        if (support_state[3] == 2.0f) {
            RMC_GJK_RESULT cutoff_result{};
            cutoff_result.separated = true;
            cutoff_result.dist = 1e30f;
            cutoff_result.index1 = left.index;
            cutoff_result.index2 = right.index;
            return cutoff_result;
        }

        weights = generated_simplex_weights(active + 1, simplex, type_left == 3 && left.size[0] == 0.0f);
        active = 0;
        for (int vertex = 0; vertex < 4; ++vertex) {
            if (weights[vertex] == 0.0f) {
                continue;
            }
            simplex.set_row(active, wp::extract(simplex, vertex));
            simplex_left.set_row(active, wp::extract(simplex_left, vertex));
            simplex_right.set_row(active, wp::extract(simplex_right, vertex));
            indices_left[active] = indices_left[vertex];
            indices_right[active] = indices_right[vertex];
            weights[active] = weights[vertex];
            ++active;
        }
        if (active == 0) {
            break;
        }
        closest = RMC_GJK_COMBINE(active, weights, simplex);
        float norms[2];
        RMC_SUPPORT_EVAL(RMC_SUPPORT_GJK_ADVANCE, norms, closest.c, &distance, &step);
        previous = norms[0];
        distance = norms[1];
        if (active == 4) {
            break;
        }
    }

    result.x1 = active == 0 ? seed_left : RMC_GJK_COMBINE(active, weights, simplex_left);
    result.x2 = active == 0 ? seed_right : RMC_GJK_COMBINE(active, weights, simplex_right);
    if (distance > 0.0f) {
        Vec3 direction;
        RMC_SUPPORT_EVAL(RMC_SUPPORT_GJK_WITNESS_DIRECTION, direction.c, closest.c, &distance);
        const auto a = RMC_SUPPORT_SYMBOL(left, type_left, wp::neg(direction));
        const auto b = RMC_SUPPORT_SYMBOL(right, type_right, direction);
        float separated;
        RMC_SUPPORT_EVAL(RMC_SUPPORT_GJK_SEPARATION, &separated, closest.c, a.point.c, b.point.c);
        result.separated = separated != 0.0f;
    }
    const int64_t count = active;
    RMC_SUPPORT_EVAL(RMC_SUPPORT_GJK_DISTANCE, &result.dist, &distance, &count, &result.separated);
    result.dim = active;
    result.index1 = left.index;
    result.index2 = right.index;
    return result;
}

#ifdef RMC_AUDIT_GJK_LOOP
extern "C" {
// Calls, state mismatches, witness mismatches, and simplex mismatches.
__device__ unsigned int agibot_gjk_loop_audit[4];
}

static CUDA_CALLABLE bool gjk_word_differs(float a, float b)
{
    return __float_as_uint(a) != __float_as_uint(b);
}

static CUDA_CALLABLE void audit_gjk_loop(const RMC_GJK_RESULT& result, const RMC_GJK_RESULT& reference)
{
    atomicAdd(agibot_gjk_loop_audit, 1);
    if (result.dim != reference.dim || result.separated != reference.separated ||
        result.index1 != reference.index1 || result.index2 != reference.index2 ||
        gjk_word_differs(result.dist, reference.dist)) {
        atomicAdd(agibot_gjk_loop_audit + 1, 1);
    }
    bool differs = false;
    for (int i = 0; i < 3; ++i) {
        differs |= gjk_word_differs(result.x1[i], reference.x1[i]);
        differs |= gjk_word_differs(result.x2[i], reference.x2[i]);
    }
    if (differs) {
        atomicAdd(agibot_gjk_loop_audit + 2, 1);
    }
    differs = false;
    for (int i = 0; i < 4; ++i) {
        differs |= result.simplex_index1[i] != reference.simplex_index1[i];
        differs |= result.simplex_index2[i] != reference.simplex_index2[i];
        for (int axis = 0; axis < 3; ++axis) {
            differs |= gjk_word_differs(result.simplex.data[i][axis], reference.simplex.data[i][axis]);
            differs |= gjk_word_differs(result.simplex1.data[i][axis], reference.simplex1.data[i][axis]);
            differs |= gjk_word_differs(result.simplex2.data[i][axis], reference.simplex2.data[i][axis]);
        }
    }
    if (differs) {
        atomicAdd(agibot_gjk_loop_audit + 3, 1);
    }
}
#endif
