// SPDX-License-Identifier: Apache-2.0
// Ordered manifold candidates adapted from MuJoCo Warp 4.1.0, collision_gjk.py.
// Copyright 2025 The Newton Developers.

using CandidateIds = wp::vec_t<3, int>;
using CandidateArray = wp::array_t<int>;
using CandidateVectors = wp::array_t<Vec3>;

struct MeshIncidence {
    CandidateArray starts;
    CandidateArray counts;
    CandidateArray ids;
};

enum class BoxEdgeRounding {
    box_box,
    box_mesh,
    standalone
};

static CUDA_CALLABLE Vec3 candidate_box_vertex(int64_t index, Vec3 extent)
{
    Vec3 vertex;
    RMC_SUPPORT_EVAL(RMC_SUPPORT_CANDIDATE_BOX_VERTEX, vertex.c, &index, extent.c);
    return vertex;
}

static CUDA_CALLABLE int generated_box_face_candidates(
    int dimension, CandidateIds feature, NormalRotation rotation, Vec3 direction,
    CandidateVectors normals, CandidateArray indices)
{
    if (dimension < 1 || dimension > 3) {
        return 0;
    }
    const int64_t vertices[] = {feature[0], feature[1], feature[2]};
    const int64_t count = dimension;
    Vec3 signs;
    RMC_SUPPORT_EVAL(RMC_SUPPORT_CANDIDATE_BOX_SIGNS, signs.c, vertices, &count);
    if (dimension == 3) {
        wp::array_store(normals, 0, generated_candidate_rotation(rotation, signs, 0));
    }
    int found = 0;
    for (int axis = 0; axis < 3; ++axis) {
        if (signs[axis] == 0.0f) {
            continue;
        }
        if (dimension < 3) {
            Vec3 local;
            local[axis] = signs[axis];
            wp::array_store(normals, found, generated_candidate_rotation(rotation, local, 0));
        }
        wp::array_store(indices, found, 2 * axis + (dimension < 3 && signs[axis] < 0.0f));
        ++found;
    }
    if (dimension == 3 && ((signs[0] + signs[1]) + signs[2]) == -1.0f) {
        wp::array_store(indices, 0, *wp::address(indices, 0) + 1);
    }
    if (dimension == 1 || (dimension == 2 && found >= 1 && found <= 2) || (dimension == 3 && found == 1)) {
        return found;
    }
    return generated_box_normal_fallback(rotation, direction, normals, indices);
}

// Keep the first two matches in nested traversal order, including repeated IDs.
static CUDA_CALLABLE int ordered_polygon_intersection(
    CandidateArray first, int first_start, int first_count,
    CandidateArray second, int second_start, int second_count, int* matches)
{
    int count = 0;
    for (int i = 0; i < first_count; ++i) {
        const int polygon = *wp::address(first, first_start + i);
        for (int j = 0; j < second_count; ++j) {
            if (polygon == *wp::address(second, second_start + j)) {
                matches[count++] = polygon;
                if (count == 2) {
                    return count;
                }
            }
        }
    }
    return count;
}

static CUDA_CALLABLE int generated_mesh_face_candidates(
    int dimension, CandidateIds feature, NormalRotation rotation, int vertex_offset, int polygon_offset,
    CandidateVectors polygon_normals, MeshIncidence incidence, CandidateVectors normals, CandidateArray indices)
{
    if (dimension < 1 || dimension > 3) {
        return 0;
    }
    const int v1 = vertex_offset + feature[0];
    int start = *wp::address(incidence.starts, v1);
    int count = *wp::address(incidence.counts, v1);
    int common[2] = {};
    CandidateArray selected = incidence.ids;
    if (dimension >= 2) {
        const int v2 = vertex_offset + feature[1];
        count = ordered_polygon_intersection(incidence.ids, start, count, incidence.ids,
            *wp::address(incidence.starts, v2), *wp::address(incidence.counts, v2), common);
        selected = CandidateArray(common, 2);
        start = 0;
    }
    if (dimension == 3 && count > 0) {
        const int v3 = vertex_offset + feature[2];
        int triangle[2] = {};
        count = ordered_polygon_intersection(selected, start, count, incidence.ids,
            *wp::address(incidence.starts, v3), *wp::address(incidence.counts, v3), triangle);
        if (count > 0) {
            common[0] = triangle[0];
            count = 1;
        }
    }
    for (int slot = 0; slot < count; ++slot) {
        const int polygon = *wp::address(selected, start + slot);
        const Vec3 local = *wp::address(polygon_normals, polygon_offset + polygon);
        wp::array_store(normals, slot, generated_candidate_rotation(rotation, local, 0));
        wp::array_store(indices, slot, polygon);
    }
    return count;
}

static CUDA_CALLABLE Vec3 rotate_box_edge_corner(
    NormalRotation rotation, Vec3 extent, int vertex, int slot, BoxEdgeRounding rounding)
{
    const Vec3 local = candidate_box_vertex(vertex, extent);
    if (rounding == BoxEdgeRounding::box_mesh) {
        return generated_box_edge_rotation(rotation, local, 0, 0, 0);
    }
    // Slot order is the starting corner, the second feature corner, then its three neighbors.
    const int round_x[5] = {0, 0, 0, 7, 0};
    const int split_xy[5] = {7, 0, 0, 0, 7};
    const int split_z[5] = {7, 0, 7, 7, 0};
    const int standalone_split_z[5] = {7, 0, 4, 1, 0};
    return generated_box_edge_rotation(rotation, local, round_x[slot], split_xy[slot],
        rounding == BoxEdgeRounding::standalone ? standalone_split_z[slot] : split_z[slot]);
}

static CUDA_CALLABLE void store_edge_candidate(
    int slot, Vec3 first, Vec3 second, CandidateVectors normals, CandidateVectors endpoints)
{
    wp::array_store(endpoints, slot, second);
    wp::array_store(normals, slot, generated_candidate_unit(wp::sub(second, first), false));
}

static CUDA_CALLABLE void generated_box_edge_candidates(
    int dimension, NormalRotation rotation, Vec3 origin, Vec3 extent, int first_index, int second_index,
    CandidateVectors normals, CandidateVectors endpoints, int& count, Vec3& first, BoxEdgeRounding rounding)
{
    first = wp::add(rotate_box_edge_corner(rotation, extent, first_index, 0, rounding), origin);
    count = 0;
    if (dimension == 2) {
        const Vec3 second = wp::add(rotate_box_edge_corner(rotation, extent, second_index, 1, rounding), origin);
        store_edge_candidate(0, first, second, normals, endpoints);
        count = 1;
    } else if (dimension == 1) {
        for (int axis = 0; axis < 3; ++axis) {
            const int neighbor = first_index ^ (1 << axis);
            const Vec3 second = wp::add(rotate_box_edge_corner(rotation, extent, neighbor, axis + 2, rounding), origin);
            store_edge_candidate(axis, first, second, normals, endpoints);
        }
        count = 3;
    }
}

static CUDA_CALLABLE Vec3 mesh_edge_vertex(NormalRotation rotation, Vec3 origin, CandidateVectors vertices, int index)
{
    return wp::add(generated_candidate_rotation(rotation, *wp::address(vertices, index), 0), origin);
}

static CUDA_CALLABLE void generated_mesh_edge_candidates(
    int dimension, NormalRotation rotation, Vec3 origin, int vertex_offset, int polygon_offset,
    CandidateVectors vertices, MeshIncidence incidence, MeshIncidence polygons, int first_index, int second_index,
    CandidateVectors normals, CandidateVectors endpoints, int& count, Vec3& first)
{
    const int vertex = vertex_offset + first_index;
    first = mesh_edge_vertex(rotation, origin, vertices, vertex);
    count = 0;
    if (dimension == 2) {
        const Vec3 second = mesh_edge_vertex(rotation, origin, vertices, vertex_offset + second_index);
        store_edge_candidate(0, first, second, normals, endpoints);
        count = 1;
    } else if (dimension == 1) {
        const int start = *wp::address(incidence.starts, vertex);
        count = *wp::address(incidence.counts, vertex);
        for (int slot = 0; slot < count; ++slot) {
            const int polygon = polygon_offset + *wp::address(incidence.ids, start + slot);
            const int polygon_start = *wp::address(polygons.starts, polygon);
            const int polygon_size = *wp::address(polygons.counts, polygon);
            for (int j = 0; j < polygon_size; ++j) {
                if (*wp::address(polygons.ids, polygon_start + j) == first_index) {
                    const int previous = j == 0 ? polygon_size - 1 : j - 1;
                    const int neighbor = *wp::address(polygons.ids, polygon_start + previous);
                    const Vec3 second = mesh_edge_vertex(rotation, origin, vertices, vertex_offset + neighbor);
                    store_edge_candidate(slot, first, second, normals, endpoints);
                }
            }
        }
    }
}
