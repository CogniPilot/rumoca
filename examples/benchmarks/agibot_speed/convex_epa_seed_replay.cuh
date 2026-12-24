// SPDX-License-Identifier: Apache-2.0

template<int dimension>
static CUDA_CALLABLE void replay_seed(const wp::vec3* cases, int count, unsigned int* output)
{
    const int index = blockIdx.x * blockDim.x + threadIdx.x;
    if (index >= count) return;
    const wp::vec3* points = cases + 4 * index;

    GJK_RESULT simplex{};
    simplex.dim = 1 + index % 4;
    for (int i = 0; i < 4; ++i) {
        simplex.simplex.set_row(i, points[i]);
        const wp::vec3 anchor(i * 0.125f, -0.25f, 0.5f);
        simplex.simplex1.set_row(i, wp::add(points[i], anchor));
        simplex.simplex2.set_row(i, anchor);
        simplex.simplex_index1[i] = 2 * i + 1;
        simplex.simplex_index2[i] = 2 * i + 2;
    }

    constexpr int vertex_count = dimension == 4 ? 8 : 10;
    constexpr int face_count = dimension == 4 ? 4 : 6;
    constexpr int record_words = dimension == 4 ? 128 : 146;
    wp::vec3 vertices[vertex_count]{};
    int vertex_ids[vertex_count]{};
    int faces[6] = {-1, -1, -1, -1, -1, -1};
    wp::vec3 projections[6]{};
    float depths[6] = {-1, -1, -1, -1, -1, -1};
    POLYTOPE seed{};
    seed.vert = wp::array_t<wp::vec3>(vertices, vertex_count);
    seed.vert_index = wp::array_t<int>(vertex_ids, vertex_count);
    seed.face = wp::array_t<int>(faces, face_count);
    seed.face_pr = wp::array_t<wp::vec3>(projections, face_count);
    seed.face_norm2 = wp::array_t<float>(depths, face_count);
    POLYTOPE expanded;
    GJK_RESULT replacement{};
    if (dimension == 4) {
        TETRA_SEED(seed, simplex.simplex, simplex.simplex1, simplex.simplex2, simplex.simplex_index1,
                   simplex.simplex_index2, expanded, replacement);
    } else {
        GEOM left{}, right{};
        // For a sphere at the origin, unit-radius support exposes the seed direction directly.
        left.size[0] = 1.0f;
        right.size[0] = 1.0f;
        if (dimension == 3 && index == 0) {
            left.size[0] = right.size[0] = 0.0f;
        }
        if (dimension == 3 && index == 1) {
            left.pos[2] = -2.0f;
        }
        if (dimension == 2) {
            SEGMENT_SEED(seed, simplex.simplex, simplex.simplex1, simplex.simplex2, simplex.simplex_index1,
                         simplex.simplex_index2, left, right, 2, 2, expanded, replacement);
        } else {
            const float distance = index % 2 == 0 ? 0.0f : 0.25f;
            expanded = TRIANGLE_SEED(seed, distance, simplex.simplex, simplex.simplex1, simplex.simplex2,
                                     simplex.simplex_index1, simplex.simplex_index2, left, right, 2, 2);
        }
    }

    unsigned int* record = output + record_words * index;
    *record++ = unsigned(expanded.status);
    *record++ = unsigned(expanded.nvert);
    *record++ = unsigned(expanded.nface);
    for (int axis = 0; axis < 3; ++axis) *record++ = __float_as_uint(expanded.center[axis]);
    for (int i = 0; i < face_count; ++i) {
        *record++ = unsigned(faces[i]);
        for (int axis = 0; axis < 3; ++axis) *record++ = __float_as_uint(projections[i][axis]);
        *record++ = __float_as_uint(depths[i]);
    }
    for (int i = 0; i < vertex_count; ++i) {
        *record++ = unsigned(vertex_ids[i]);
        for (int axis = 0; axis < 3; ++axis) *record++ = __float_as_uint(vertices[i][axis]);
    }
    for (int i = 0; i < 4; ++i) {
        *record++ = unsigned(replacement.simplex_index1[i]);
        *record++ = unsigned(replacement.simplex_index2[i]);
        for (int axis = 0; axis < 3; ++axis) {
            *record++ = __float_as_uint(replacement.simplex.data[i][axis]);
            *record++ = __float_as_uint(replacement.simplex1.data[i][axis]);
            *record++ = __float_as_uint(replacement.simplex2.data[i][axis]);
        }
    }

    const int face = SIMPLEX_FACE(simplex, seed.vert, seed.vert_index, seed.face);
    *record++ = unsigned(face);
    *record++ = unsigned(faces[0]);
    for (int i = 0; i < 6; ++i) {
        *record++ = unsigned(vertex_ids[i]);
        for (int axis = 0; axis < 3; ++axis) *record++ = __float_as_uint(vertices[i][axis]);
    }
}

extern "C" __global__ void replay_epa_segment(const wp::vec3* cases, int count, unsigned int* output)
{
    replay_seed<2>(cases, count, output);
}

extern "C" __global__ void replay_epa_triangle(const wp::vec3* cases, int count, unsigned int* output)
{
    replay_seed<3>(cases, count, output);
}

extern "C" __global__ void replay_epa_tetrahedron(const wp::vec3* cases, int count, unsigned int* output)
{
    replay_seed<4>(cases, count, output);
}
