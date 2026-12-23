// SPDX-License-Identifier: Apache-2.0
// EPA seeding adapted from MuJoCo Warp 4.1.0, collision_gjk.py.
// Copyright 2025 The Newton Developers.

using EpaSimplex = wp::mat_t<4, 3, wp::float32>;
using EpaVertexIds = wp::vec_t<4, wp::int32>;

static CUDA_CALLABLE void write_epa_vertex_pair(
    wp::array_t<Vec3> vertices, wp::array_t<wp::int32> ids, int slot,
    const EpaSimplex& left, const EpaSimplex& right,
    const EpaVertexIds& left_ids, const EpaVertexIds& right_ids, int vertex)
{
    wp::array_store(vertices, 2 * slot, wp::extract(left, vertex));
    wp::array_store(vertices, 2 * slot + 1, wp::extract(right, vertex));
    wp::array_store(ids, 2 * slot, left_ids[vertex]);
    wp::array_store(ids, 2 * slot + 1, right_ids[vertex]);
}

struct EpaSeedFace {
    int first;
    int second;
    int third;
};

struct EpaSeedFaces {
    float vertices[6][3];

    CUDA_CALLABLE explicit EpaSeedFaces(int64_t count)
    {
        RMC_SUPPORT_EVAL(RMC_SUPPORT_EPA_SEED_FACES, &vertices[0][0], &count);
    }

    CUDA_CALLABLE EpaSeedFace operator[](int slot) const
    {
        const float* face = vertices[slot];
        return {static_cast<int>(face[0]), static_cast<int>(face[1]), static_cast<int>(face[2])};
    }
};

template<typename Polytope, typename GjkResult>
static CUDA_CALLABLE void rebuild_epa_simplex(const Polytope& polytope, EpaSeedFace face, GjkResult& result)
{
    result = {};
    const int indices[3] = {face.first, face.second, face.third};
    for (int i = 0; i < 3; ++i) {
        const int vertex = 2 * indices[i];
        result.simplex1.set_row(i, *wp::address(polytope.vert, vertex));
        result.simplex2.set_row(i, *wp::address(polytope.vert, vertex + 1));
        result.simplex_index1[i] = *wp::address(polytope.vert_index, vertex);
        result.simplex_index2[i] = *wp::address(polytope.vert_index, vertex + 1);
    }
    RMC_SUPPORT_EVAL(RMC_SUPPORT_EPA_REBUILD_SIMPLEX, &result.simplex.data[0][0],
                     &result.simplex1.data[0][0], &result.simplex2.data[0][0]);
}

template<typename Polytope>
static CUDA_CALLABLE void write_epa_simplex(
    Polytope& polytope, int count, const EpaSimplex& left, const EpaSimplex& right,
    const EpaVertexIds& left_ids, const EpaVertexIds& right_ids)
{
    for (int vertex = 0; vertex < count; ++vertex) {
        write_epa_vertex_pair(polytope.vert, polytope.vert_index, vertex, left, right, left_ids, right_ids, vertex);
    }
}

template<typename Polytope>
static CUDA_CALLABLE void write_epa_center(Polytope& polytope, const EpaSimplex& simplex, int64_t count)
{
    RMC_SUPPORT_EVAL(RMC_SUPPORT_EPA_SEED_CENTER, polytope.center.c, &simplex.data[0][0], &count);
}

template<typename Polytope>
static CUDA_CALLABLE wp::mat_t<5, 3, wp::float32> epa_seed_points(
    const Polytope& polytope, const EpaSimplex& simplex, int count)
{
    wp::mat_t<5, 3, wp::float32> points;
    for (int i = 0; i < count; ++i) points.set_row(i, wp::extract(simplex, i));
    for (int i = count; i < 5; ++i) {
        points.set_row(i, wp::sub(*wp::address(polytope.vert, 2 * i), *wp::address(polytope.vert, 2 * i + 1)));
    }
    return points;
}

template<typename Polytope>
static CUDA_CALLABLE int attach_epa_seed_face(Polytope& polytope, EpaSeedFace face, int64_t count, int64_t slot)
{
    const float depth = RMC_EPA_SEED_ATTACH(polytope, static_cast<int>(slot), face.first, face.second, face.third);
    float status;
    RMC_SUPPORT_EVAL(RMC_SUPPORT_EPA_SEED_BOUNDARY, &status, &depth, &count, &slot);
    return static_cast<int>(status);
}

template<typename Polytope, typename Geom, typename GjkResult>
static CUDA_CALLABLE void seed_epa_segment(
    Polytope& polytope, GjkResult& replacement, const EpaSimplex& simplex,
    const EpaSimplex& left, const EpaSimplex& right, const EpaVertexIds& left_ids, const EpaVertexIds& right_ids,
    Geom geom_left, Geom geom_right, int type_left, int type_right)
{
    write_epa_center(polytope, simplex, 2);
    const Vec3 first = wp::extract(simplex, 0), second = wp::extract(simplex, 1);
    wp::mat_t<3, 3, wp::float32> directions;
    RMC_SUPPORT_EVAL(RMC_SUPPORT_EPA_SEGMENT_DIRECTIONS, &directions.data[0][0], first.c, second.c);
    write_epa_simplex(polytope, 2, left, right, left_ids, right_ids);
    for (int i = 0; i < 3; ++i) {
        int left_cache, right_cache;
        RMC_EPA_SEED_SUPPORT(polytope, i + 2, geom_left, geom_right, type_left, type_right,
                             wp::extract(directions, i), left_cache, right_cache);
    }

    const EpaSeedFaces faces(2);
    for (int slot = 0; slot < 6; ++slot) {
        const EpaSeedFace face = faces[slot];
        polytope.status = attach_epa_seed_face(polytope, face, 2, slot);
        if (polytope.status) {
            rebuild_epa_simplex(polytope, face, replacement);
            return;
        }
    }
    const auto points = epa_seed_points(polytope, simplex, 2);
    float status;
    RMC_SUPPORT_EVAL(RMC_SUPPORT_EPA_SEGMENT_STATUS, &status, &points.data[0][0]);
    polytope.status = static_cast<int>(status);
    if (!polytope.status) {
        polytope.nvert = 5;
        polytope.nface = 6;
    }
}

template<typename Polytope, typename Geom>
static CUDA_CALLABLE void seed_epa_triangle(
    Polytope& polytope, float distance, const EpaSimplex& simplex,
    const EpaSimplex& left, const EpaSimplex& right, const EpaVertexIds& left_ids, const EpaVertexIds& right_ids,
    Geom geom_left, Geom geom_right, int type_left, int type_right)
{
    write_epa_center(polytope, simplex, 3);
    float direction[4];
    RMC_SUPPORT_EVAL(RMC_SUPPORT_EPA_TRIANGLE_NORMAL, direction, &simplex.data[0][0]);
    if (direction[3] != 0.0f) {
        polytope.status = 2;
        return;
    }
    write_epa_simplex(polytope, 3, left, right, left_ids, right_ids);
    const Vec3 normal(direction[0], direction[1], direction[2]);
    int left_cache, right_cache;
    RMC_EPA_SEED_SUPPORT(polytope, 3, geom_left, geom_right, type_left, type_right,
                         wp::neg(normal), left_cache, right_cache);
    RMC_EPA_SEED_SUPPORT(polytope, 4, geom_left, geom_right, type_left, type_right,
                         normal, left_cache, right_cache);
    const auto points = epa_seed_points(polytope, simplex, 3);
    float status;
    RMC_SUPPORT_EVAL_CHECKED(RMC_SUPPORT_EPA_TRIANGLE_STATUS, &status, RMC_SUPPORT_EPA_TRIANGLE_STATUS_PREDICATES,
                             &points.data[0][0], &distance);
    polytope.status = static_cast<int>(status);
    if (polytope.status) return;

    const EpaSeedFaces faces(3);
    for (int slot = 0; slot < 6; ++slot) {
        polytope.status = attach_epa_seed_face(polytope, faces[slot], 3, slot);
        if (polytope.status) return;
    }
    polytope.nvert = 5;
    polytope.nface = 6;
}

template<typename Polytope, typename GjkResult>
static CUDA_CALLABLE void seed_epa_tetra(
    Polytope& polytope, GjkResult& replacement, const EpaSimplex& simplex,
    const EpaSimplex& left, const EpaSimplex& right, const EpaVertexIds& left_ids, const EpaVertexIds& right_ids)
{
    write_epa_center(polytope, simplex, 4);
    write_epa_simplex(polytope, 4, left, right, left_ids, right_ids);

    EpaSeedFace closest{};
    float nearest = 0.0f;
    const EpaSeedFaces faces(4);
    for (int64_t slot = 0; slot < 4; ++slot) {
        const EpaSeedFace face = faces[slot];
        const float depth = RMC_EPA_SEED_ATTACH(polytope, static_cast<int>(slot), face.first, face.second, face.third);
        float decision[2];
        RMC_SUPPORT_EVAL(RMC_SUPPORT_EPA_TETRA_FACE_CHOICE, decision, &depth, &nearest, &slot);
        if (decision[0] != 0.0f) {
            polytope.status = -1;
            rebuild_epa_simplex(polytope, face, replacement);
            return;
        }
        if (decision[1] != 0.0f) {
            nearest = depth;
            closest = face;
        }
    }

    float status;
    RMC_SUPPORT_EVAL(RMC_SUPPORT_EPA_TETRA_STATUS, &status, &simplex.data[0][0], &nearest);
    polytope.status = static_cast<int>(status);
    if (polytope.status == 0) {
        polytope.nvert = 4;
        polytope.nface = 4;
    } else if (polytope.status == -1) {
        rebuild_epa_simplex(polytope, closest, replacement);
    }
}
