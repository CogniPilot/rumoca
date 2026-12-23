// SPDX-License-Identifier: Apache-2.0
// Mesh support traversal adapted from MuJoCo Warp 4.1.0, collision_gjk.py.
// Copyright 2025 The Newton Developers.

namespace {

#define RMC_SUPPORT_EVAL(owner, result, ...) \
    do { \
        const void* inputs[] = {__VA_ARGS__}; \
        void* outputs[] = {result}; \
        if (owner(inputs, outputs, nullptr RMC_TYPED_SAME) != 0) { \
            asm volatile ("trap;"); \
        } \
    } while (false)

#define RMC_SUPPORT_EVAL_CHECKED(owner, result, predicate_count, ...) \
    do { \
        const void* inputs[] = {__VA_ARGS__}; \
        void* outputs[1 + predicate_count] = {result}; \
        bool predicates[1 + predicate_count]; \
        for (int i = 0; i < predicate_count; ++i) { outputs[1 + i] = predicates + i; } \
        if (owner(inputs, outputs, nullptr RMC_TYPED_SAME) != 0) { asm volatile ("trap;"); } \
        for (int i = 0; i < predicate_count; ++i) { \
            if (!predicates[i]) { asm volatile ("trap;"); } \
        } \
    } while (false)

using Vec3 = wp::vec_t<3, wp::float32>;

__device__ float support_projection(const Vec3& a, const Vec3& b) {
    float distance;
    RMC_SUPPORT_EVAL(RMC_SUPPORT_PROJECT, &distance, a.c, b.c);
    return distance;
}

__device__ Vec3 mesh_support(const RMC_SUPPORT_GEOM& geom, const Vec3& direction, RMC_SUPPORT_POINT& result) {
    if (geom.graphadr == -1 || geom.vertnum < 10) {
        float best = -1e30f;
        Vec3 point;
        if (geom.index > -1) {
            result.cached_index = geom.index;
            point = *wp::address(geom.vert, geom.index);
            best = support_projection(point, direction);
        }
        for (int i = 0; i < geom.vertnum; ++i) {
            const int index = geom.vertadr + i;
            const Vec3 vertex = *wp::address(geom.vert, index);
            const float distance = support_projection(vertex, direction);
            if (distance > best) {
                best = distance;
                point = vertex;
                result.cached_index = index;
            }
        }
        result.vertex_index = result.cached_index - geom.vertadr;
        return point;
    }

    const int count = *wp::address(geom.graph, geom.graphadr);
    const int vertex_offsets = geom.graphadr + 2;
    const int vertex_ids = vertex_offsets + count;
    const int neighbors = vertex_ids + count;
    int selected = geom.index > -1 ? geom.index : 0;
    int previous = -1;
    const int initial = *wp::address(geom.graph, vertex_ids + selected);
    float best = support_projection(direction, *wp::address(geom.vert, geom.vertadr + initial));
    while (selected != previous) {
        previous = selected;
        int edge = *wp::address(geom.graph, vertex_offsets + selected);
        bool more = true;
        while (more) {
            int near[4];
            float distances[4];
            for (int lane = 0; lane < 4; ++lane) {
                near[lane] = *wp::address(geom.graph, neighbors + edge + lane);
            }
            for (int lane = 0; lane < 4; ++lane) {
                more = more && near[lane] >= 0;
                if (!more) {
                    near[lane] = -1;
                }
            }
            for (int lane = 0; lane < 4; ++lane) {
                const int local_index = near[lane] >= 0 ? near[lane] : 0;
                const int id = *wp::address(geom.graph, vertex_ids + local_index);
                distances[lane] = support_projection(direction, *wp::address(geom.vert, geom.vertadr + id));
            }
            for (int lane = 0; lane < 4; ++lane) {
                if (near[lane] >= 0 && distances[lane] > best) {
                    selected = near[lane];
                    best = distances[lane];
                }
            }
            edge += 4;
        }
    }
    result.cached_index = selected;
    result.vertex_index = *wp::address(geom.graph, vertex_ids + selected);
    return *wp::address(geom.vert, geom.vertadr + result.vertex_index);
}

__device__ RMC_SUPPORT_POINT modelica_support(RMC_SUPPORT_GEOM geom, int type, Vec3 direction,
                                             bool round_box_y_first = false) {
    RMC_SUPPORT_POINT result;
    result.vertex_index = -1;
    result.cached_index = -1;
    if (type == 2) {  // Sphere
        RMC_SUPPORT_EVAL(RMC_SUPPORT_SPHERE, result.point.c, geom.pos.c, direction.c, geom.size.c, &geom.margin);
        return result;
    }
    Vec3 local_direction;
    const bool capsule = type == 3;
    const bool round_y_first = capsule || type == 7 || (type == 6 && round_box_y_first);
    RMC_SUPPORT_EVAL(RMC_SUPPORT_LOCAL, local_direction.c, &geom.rot.data[0][0], direction.c, &round_y_first);
    Vec3 local_point;
    if (capsule) {
        RMC_SUPPORT_EVAL(RMC_SUPPORT_CAPSULE, local_point.c, local_direction.c, geom.size.c, geom.size.c + 1);
    } else if (type == 6) {  // Box
        float box[4];
        RMC_SUPPORT_EVAL(RMC_SUPPORT_BOX, box, geom.size.c, local_direction.c);
        local_point = Vec3(box[0], box[1], box[2]);
        result.vertex_index = static_cast<int>(box[3]);
    } else if (type == 7) {  // Mesh
        local_point = mesh_support(geom, local_direction, result);
    } else {
        asm volatile ("trap;");
    }
    RMC_SUPPORT_EVAL(RMC_SUPPORT_WORLD, result.point.c, &geom.rot.data[0][0], local_point.c, geom.pos.c,
                     direction.c, &geom.margin);
    return result;
}

}  // namespace

#ifdef RMC_AUDIT_CONVEX_SUPPORT
extern "C" {
// Calls, point mismatches, index mismatches, and the first witness for each shape.
__device__ unsigned int agibot_support_audit[8][40];
}
#endif

static CUDA_CALLABLE RMC_SUPPORT_POINT RMC_SUPPORT_SYMBOL(RMC_SUPPORT_GEOM geom, wp::int32 type, Vec3 direction) {
    const RMC_SUPPORT_POINT actual = modelica_support(geom, type, direction);
#ifdef RMC_AUDIT_CONVEX_SUPPORT
    const RMC_SUPPORT_POINT expected = reference_convex_support(geom, type, direction);
    unsigned int* audit = agibot_support_audit[type];
    atomicAdd(audit, 1);
    const bool point_differs = (__float_as_uint(expected.point[0]) != __float_as_uint(actual.point[0])
        || __float_as_uint(expected.point[1]) != __float_as_uint(actual.point[1])
        || __float_as_uint(expected.point[2]) != __float_as_uint(actual.point[2]));
    const bool index_differs = (expected.vertex_index != actual.vertex_index
        || expected.cached_index != actual.cached_index);
    if (point_differs) {
        atomicAdd(audit + 1, 1);
    }
    if (index_differs) {
        atomicAdd(audit + 2, 1);
    }
    if ((point_differs || index_differs) && atomicCAS(audit + 3, 0, 1) == 0) {
        audit[4] = actual.vertex_index;
        audit[5] = expected.vertex_index;
        audit[6] = actual.cached_index;
        audit[7] = expected.cached_index;
        audit[8] = geom.index;
        audit[9] = __float_as_uint(geom.margin);
        for (int i = 0; i < 3; ++i) {
            audit[10 + i] = __float_as_uint(actual.point[i]);
            audit[13 + i] = __float_as_uint(expected.point[i]);
            audit[16 + i] = __float_as_uint(direction[i]);
            audit[19 + i] = __float_as_uint(geom.size[i]);
            audit[22 + i] = __float_as_uint(geom.pos[i]);
            for (int j = 0; j < 3; ++j) {
                audit[25 + 3 * i + j] = __float_as_uint(geom.rot.data[i][j]);
            }
        }
    }
#endif
    return actual;
}
