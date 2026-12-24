// SPDX-License-Identifier: Apache-2.0
// Polygon clipping control flow adapted from MuJoCo Warp 4.1.0, collision_gjk.py.
// Copyright 2025 The Newton Developers.

using ClipWitnesses = wp::mat_t<4, 3, wp::float32>;
using ClipDistances = wp::vec_t<4, wp::float32>;

static CUDA_CALLABLE void publish_clip_witness(
    Vec3 point, Vec3 anchor, Vec3 normal, Vec3 direction, int index,
    ClipWitnesses& first, ClipWitnesses& second, ClipDistances& distances)
{
    float witness[7];
    RMC_SUPPORT_EVAL(RMC_SUPPORT_CLIP_WITNESS, witness, point.c, anchor.c, normal.c, direction.c);
    first.set_row(index, Vec3(witness[0], witness[1], witness[2]));
    second.set_row(index, Vec3(witness[3], witness[4], witness[5]));
    distances[index] = witness[6];
}

static CUDA_CALLABLE wp::vec_t<2, wp::int32> furthest_clip_pair(wp::array_t<Vec3> polygon, int count)
{
    wp::vec_t<2, wp::int32> endpoints(0, 1);
    float largest = 0.0f;
    for (int i = 0; i < count; ++i) {
        const Vec3 a = *wp::address(polygon, i);
        for (int j = i + 1; j < count; ++j) {
            const Vec3 difference = wp::sub(*wp::address(polygon, j), a);
            const float squared = support_projection(difference, difference);
            if (squared > largest) {
                largest = squared;
                endpoints[0] = i;
                endpoints[1] = j;
            }
        }
    }
    return endpoints;
}

static CUDA_CALLABLE void generated_polygon_clip(
    wp::array_t<Vec3> plane_normal, wp::array_t<float> plane_dist,
    wp::array_t<Vec3> face1, int nface1, wp::array_t<Vec3> face2, int nface2, Vec3 normal,
    Vec3 direction, float margin, wp::array_t<Vec3> polygon, wp::array_t<Vec3> clipped,
    int& count, ClipWitnesses& first, ClipWitnesses& second, ClipDistances& distances)
{
    first = ClipWitnesses();
    second = ClipWitnesses();
    distances = ClipDistances();
    count = 0;
    if (nface1 < 3) {
        return;
    }

    for (int edge = 0; edge < nface1; ++edge) {
        const Vec3 a = *wp::address(face1, edge);
        const Vec3 b = *wp::address(face1, (edge + 1) % nface1);
        float plane[4];
        RMC_SUPPORT_EVAL(RMC_SUPPORT_CLIP_PLANE, plane, a.c, b.c, normal.c);
        wp::array_store(plane_normal, edge, Vec3(plane[0], plane[1], plane[2]));
        wp::array_store(plane_dist, edge, plane[3]);
    }

    int polygon_count = nface2;
    for (int i = 0; i < polygon_count; ++i) {
        wp::array_store(polygon, i, *wp::address(face2, i));
    }
    for (int edge = 0; edge < nface1; ++edge) {
        const Vec3 anchor = *wp::address(face1, edge);
        const Vec3 plane = *wp::address(plane_normal, edge);
        const float offset = *wp::address(plane_dist, edge);
        int clipped_count = 0;
        for (int i = 0; i < polygon_count; ++i) {
            const Vec3 p = *wp::address(polygon, i);
            const Vec3 q = *wp::address(polygon, (i + 1) % polygon_count);
            float state[5];
            RMC_SUPPORT_EVAL(RMC_SUPPORT_CLIP_EDGE, state, anchor.c, plane.c, p.c, q.c, &offset);
            if (state[3] != 0.0f) {
                wp::array_store(clipped, clipped_count++, Vec3(state[0], state[1], state[2]));
            }
            if (state[4] != 0.0f) {
                wp::array_store(clipped, clipped_count++, q);
            }
        }
        const auto previous = polygon;
        polygon = clipped;
        clipped = previous;
        polygon_count = clipped_count;
    }

    const Vec3 anchor = *wp::address(face1, 0);
    int retained = 0;
    for (int i = 0; i < polygon_count; ++i) {
        const Vec3 point = *wp::address(polygon, i);
        float keep;
        RMC_SUPPORT_EVAL(RMC_SUPPORT_CLIP_MARGIN, &keep, point.c, anchor.c, normal.c, &margin);
        if (keep != 0.0f) {
            if (retained != i) {
                wp::array_store(polygon, retained, point);
            }
            ++retained;
        }
    }

    if (nface2 == 2 && retained > 2) {
        const auto endpoints = furthest_clip_pair(polygon, retained);
        count = 2;
        for (int i = 0; i < count; ++i) {
            publish_clip_witness(*wp::address(polygon, endpoints[i]), anchor, normal, direction,
                                 i, first, second, distances);
        }
    } else if (retained > 4) {
        const auto quad = RMC_CLIP_QUAD(polygon, retained);
        count = 4;
        for (int i = 0; i < count; ++i) {
            publish_clip_witness(*wp::address(polygon, quad[i]), anchor, normal, direction,
                                 i, first, second, distances);
        }
    } else {
        count = retained;
        for (int i = 0; i < count; ++i) {
            publish_clip_witness(*wp::address(polygon, i), anchor, normal, direction, i, first, second, distances);
        }
    }
}
