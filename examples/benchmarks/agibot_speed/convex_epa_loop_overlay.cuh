// SPDX-License-Identifier: Apache-2.0
// EPA control flow adapted from MuJoCo Warp 4.1.0, collision_gjk.py.
// Copyright 2025 The Newton Developers.

static CUDA_CALLABLE bool remove_epa_face(RMC_EPA_POLYTOPE& polytope, int index)
{
    const int deleted = RMC_EPA_DELETE_FACE(*wp::address(polytope.face, index));
    wp::array_store(polytope.face, index, deleted);
    const auto vertices = RMC_EPA_GET_FACE_VERTS(deleted);
    polytope.nhorizon = RMC_EPA_ADD_EDGE(polytope, vertices[0], vertices[1]);
    polytope.nhorizon = RMC_EPA_ADD_EDGE(polytope, vertices[1], vertices[2]);
    polytope.nhorizon = RMC_EPA_ADD_EDGE(polytope, vertices[2], vertices[0]);
    return polytope.nhorizon != -1;
}

static CUDA_CALLABLE void epa_horizon_overflow(
    const RMC_EPA_POLYTOPE& polytope, bool warn, int world, wp::array_t<wp::int32> overflow)
{
    if (warn) {
        printf("Warning: EPA horizon = %d isn't large enough.\n"
               "To disable the print warning: m.opt.warn_overflow &= ~mjw.OverflowType.EPA_HORIZON (or = 0 for all)\n",
               polytope.horizon.shape[0]);
    }
    wp::atomic_or(overflow, world, RMC_EPA_HORIZON_OVERFLOW);
}

static CUDA_CALLABLE bool epa_has_repeat(RMC_EPA_POLYTOPE polytope, int vertex)
{
    const int left = *wp::address(polytope.vert_index, 2 * vertex);
    const int right = *wp::address(polytope.vert_index, 2 * vertex + 1);
    for (int i = 0; i < polytope.nvert - 1; ++i) {
        if (*wp::address(polytope.vert_index, 2 * i) == left &&
            *wp::address(polytope.vert_index, 2 * i + 1) == right) {
            return true;
        }
    }
    return false;
}

static CUDA_CALLABLE int store_epa_box_support(
    const RMC_EPA_POLYTOPE& polytope, int slot, RMC_SUPPORT_GEOM geom, Vec3 direction)
{
    // In the pinned box–box EPA launch, the local direction rounds the Y product before contracting X and Z.
    const auto support = modelica_support(geom, 6, direction, true);
    wp::array_store(polytope.vert, slot, support.point);
    wp::array_store(polytope.vert_index, slot, support.vertex_index);
    return support.cached_index;
}

static CUDA_CALLABLE void generated_epa(
    float tolerance, int iterations, RMC_EPA_POLYTOPE polytope, RMC_SUPPORT_GEOM left, RMC_SUPPORT_GEOM right,
    int type_left, int type_right, bool discrete, bool warn, int world, wp::array_t<wp::int32> overflow,
    float& distance, Vec3& witness_left, Vec3& witness_right, int& index)
{
    float upper = 1e30f;
    float upper_squared = 1e30f;
    index = -1;
    int valid_faces = polytope.nface;
    iterations = wp::min(iterations, 1000);

    for (int iteration = 0; iteration < iterations; ++iteration) {
        const int previous_index = index;
        index = -1;
        float lower_squared = 1e30f;
        for (int face = 0; face < polytope.nface; ++face) {
            if (!RMC_EPA_IS_INVALID_FACE(*wp::address(polytope.face, face))) {
                const float squared_depth = *wp::address(polytope.face_norm2, face);
                if (squared_depth < lower_squared) {
                    lower_squared = squared_depth;
                    index = face;
                }
            }
        }
        if (lower_squared > upper_squared || index < 0) {
            index = previous_index;
            break;
        }
        if (lower_squared <= 0.0f) {
            break;
        }

        const int vertex = polytope.nvert;
        const Vec3 projection = *wp::address(polytope.face_pr, index);
        float search[4];
        RMC_SUPPORT_EVAL(RMC_SUPPORT_EPA_DIRECTION, search, projection.c, &lower_squared);
        const Vec3 direction(search[1], search[2], search[3]);
        if (type_left == 6 && type_right == 6) {
            left.index = store_epa_box_support(polytope, 2 * vertex, left, direction);
            right.index = store_epa_box_support(polytope, 2 * vertex + 1, right, wp::neg(direction));
        } else {
            RMC_EPA_SUPPORT(polytope, vertex, left, right, type_left, type_right, direction, left.index, right.index);
        }
        const Vec3 first = *wp::address(polytope.vert, 2 * vertex);
        const Vec3 second = *wp::address(polytope.vert, 2 * vertex + 1);
        ++polytope.nvert;

        float updated[6];
        RMC_SUPPORT_EVAL(RMC_SUPPORT_EPA_BOUNDS, updated, projection.c, first.c, second.c, search, &upper,
                         &upper_squared, &tolerance, &discrete);
        const Vec3 point(updated[0], updated[1], updated[2]);
        upper = updated[3];
        upper_squared = updated[4];
        if (updated[5] != 0.0f || (discrete && epa_has_repeat(polytope, vertex))) {
            break;
        }

        --valid_faces;
        if (!remove_epa_face(polytope, index)) {
            epa_horizon_overflow(polytope, warn, world, overflow);
            index = -1;
            break;
        }
        for (int face = 0; face < polytope.nface; ++face) {
            const int entry = *wp::address(polytope.face, face);
            if (RMC_EPA_IS_FACE_DELETED(entry)) {
                continue;
            }
            const Vec3 candidate = *wp::address(polytope.face_pr, face);
            const float squared_depth = *wp::address(polytope.face_norm2, face);
            float visible;
            RMC_SUPPORT_EVAL(RMC_SUPPORT_EPA_VISIBLE, &visible, candidate.c, point.c, &squared_depth);
            if (visible != 0.0f) {
                if (!RMC_EPA_IS_INVALID_FACE(entry)) {
                    --valid_faces;
                }
                if (!remove_epa_face(polytope, face)) {
                    epa_horizon_overflow(polytope, warn, world, overflow);
                    index = -1;
                    break;
                }
            }
        }

        for (int i = 0; i < polytope.nhorizon; ++i) {
            const auto edge = RMC_EPA_GET_EDGE(*wp::address(polytope.horizon, i));
            const float squared_depth = RMC_EPA_ATTACH_FACE(polytope, polytope.nface, vertex, edge[0], edge[1]);
            if (squared_depth == 0.0f) {
                index = -1;
                break;
            }
            const int face = polytope.nface++;
            float within_bounds;
            const float bounds[2] = {lower_squared, upper_squared};
            RMC_SUPPORT_EVAL(RMC_SUPPORT_EPA_WITHIN_BOUNDS, &within_bounds, &squared_depth, bounds);
            if (within_bounds != 0.0f) {
                ++valid_faces;
            } else {
                const int invalid = RMC_EPA_INVALIDATE_FACE(*wp::address(polytope.face, face));
                wp::array_store(polytope.face, face, invalid);
            }
        }
        if (valid_faces == 0 || index == -1) {
            break;
        }
        polytope.nhorizon = 0;
    }

    if (index > -1) {
        RMC_EPA_WITNESS(polytope, left, right, type_left, type_right, index, witness_left, witness_right, distance);
        return;
    }
    distance = 0.0f;
    witness_left = Vec3();
    witness_right = Vec3();
}
