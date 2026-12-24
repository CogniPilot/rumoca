// SPDX-License-Identifier: Apache-2.0
// Manifold scheduling adapted from MuJoCo Warp 4.1.0, collision_gjk.py.
// Copyright 2025 The Newton Developers.

constexpr int manifold_capsule = 3;
constexpr int manifold_box = 6;
constexpr int manifold_mesh = 7;
using ManifoldPair = wp::vec_t<2, int>;

struct ManifoldSide {
    const RMC_SUPPORT_GEOM& geom;
    int type;
    CandidateArray indices;
    CandidateVectors normals;
    CandidateVectors face;
    CandidateIds feature;
    Vec3 anchor;
    int dimension{};
    int normal_count{};
};

struct ManifoldMesh {
    CandidateVectors vertices;
    CandidateVectors normals;
    MeshIncidence incidence;
    MeshIncidence polygons;
};

struct ManifoldScratch {
    CandidateVectors polygon;
    CandidateVectors clipped;
    CandidateVectors plane_normals;
    wp::array_t<float> plane_distances;
    CandidateVectors edges;
    CandidateVectors endpoints;
};

static CUDA_CALLABLE void recover_manifold_feature(
    ManifoldSide& side, CandidateIds face, CandidateArray vertex_indices, CandidateVectors vertices, int offset)
{
    NormalRotation positions;
    RMC_MANIFOLD_FEATURE(face, vertex_indices, vertices, offset, side.dimension, side.feature, positions);
    side.anchor = wp::extract(positions, 0);
}

static CUDA_CALLABLE int find_manifold_normals(ManifoldSide& side, const ManifoldMesh& mesh, Vec3 direction)
{
    const auto& geom = side.geom;
    if (side.type == manifold_box) {
        return generated_box_face_candidates(side.dimension, side.feature, geom.rot, direction,
                                             side.normals, side.indices);
    }
    if (side.type == manifold_mesh) {
        return generated_mesh_face_candidates(side.dimension, side.feature, geom.rot, geom.vertadr,
                                              geom.mesh_polyadr, mesh.normals, mesh.incidence,
                                              side.normals, side.indices);
    }
    return 0;
}

static CUDA_CALLABLE int find_manifold_edges(
    ManifoldSide& side, const ManifoldMesh& mesh, const ManifoldScratch& scratch, Vec3 witness, bool box_pair)
{
    const auto& geom = side.geom;
    int count = 0;
    if (side.type == manifold_box) {
        const auto rounding = box_pair ? BoxEdgeRounding::box_box : BoxEdgeRounding::box_mesh;
        generated_box_edge_candidates(side.dimension, geom.rot, geom.pos, geom.size, side.feature[0], side.feature[1],
                                     scratch.edges, scratch.endpoints, count, side.anchor, rounding);
    } else if (side.type == manifold_mesh) {
        generated_mesh_edge_candidates(side.dimension, geom.rot, geom.pos, geom.vertadr, geom.mesh_polyadr, geom.vert,
                                      mesh.incidence, mesh.polygons, side.feature[0], side.feature[1],
                                      scratch.edges, scratch.endpoints, count, side.anchor);
    } else if (side.type == manifold_capsule) {
        generated_capsule_edge(geom.rot, geom.pos, geom.size, witness,
                              scratch.edges, scratch.endpoints, count, side.anchor);
    }
    return count;
}

static CUDA_CALLABLE int recover_manifold_side(
    const ManifoldSide& side, const ManifoldMesh& mesh, const ManifoldScratch& scratch,
    int face_position, int edge_position, bool is_edge, bool box_pair)
{
    if (is_edge) {
        wp::array_store(side.face, 0, side.anchor);
        wp::array_store(side.face, 1, *wp::address(scratch.endpoints, edge_position));
        return 2;
    }
    const int face = *wp::address(side.indices, face_position);
    const auto& geom = side.geom;
    if (side.type == manifold_box) {
        return generated_box_face(geom.rot, geom.pos, geom.size, face, box_pair, side.face);
    }
    if (side.type == manifold_mesh) {
        return generated_mesh_face(geom.rot, geom.pos, geom.vertadr, geom.mesh_polyadr, mesh.vertices,
                                   mesh.polygons.starts, mesh.polygons.counts, mesh.polygons.ids, face, side.face);
    }
    return 0;
}

static CUDA_CALLABLE void generated_manifold_contact(
    ManifoldSide left, ManifoldSide right, ManifoldScratch scratch, CandidateVectors epa_vertices,
    CandidateArray epa_indices, int epa_face, Vec3 x1, Vec3 x2, float distance,
    int& count, FaceWitnesses& first, FaceWitnesses& second, FaceDistances& distances)
{
    count = 1;
    first = FaceWitnesses();
    second = FaceWitnesses();
    distances = FaceDistances();
    first.set_row(0, x1);
    second.set_row(0, x2);
    distances[0] = distance;

    const auto& mesh_geom = left.type == manifold_mesh ? left.geom : right.geom;
    const ManifoldMesh mesh = {mesh_geom.vert, mesh_geom.mesh_polynormal,
        {mesh_geom.mesh_polymapadr, mesh_geom.mesh_polymapnum, mesh_geom.mesh_polymap},
        {mesh_geom.mesh_polyvertadr, mesh_geom.mesh_polyvertnum, mesh_geom.mesh_polyvert}};
    const CandidateIds face(epa_face & 0x3ff, (epa_face >> 10) & 0x3ff, (epa_face >> 20) & 0x3ff);
    recover_manifold_feature(left, face, epa_indices, epa_vertices, 0);
    recover_manifold_feature(right, face, epa_indices, epa_vertices, 1);
    const Vec3 direction = wp::sub(x2, x1);
    const Vec3 opposite = wp::neg(direction);
    left.normal_count = find_manifold_normals(left, mesh, opposite);
    right.normal_count = find_manifold_normals(right, mesh, direction);

    const bool box_pair = left.type == manifold_box && right.type == manifold_box;
    int found;
    ManifoldPair match;
    RMC_MANIFOLD_ALIGN_FACES(left.normals, left.normal_count, right.normals, right.normal_count, direction, found, match);
    int edge_side = -1;
    if (!found) {
        const int64_t geometry_counts[] = {left.dimension, right.dimension, left.normal_count, right.normal_count};
        float plan[4], limits[2];
        RMC_SUPPORT_EVAL(RMC_SUPPORT_EDGE_TRIALS, plan, geometry_counts, &box_pair);
        RMC_SUPPORT_EVAL(RMC_SUPPORT_FEATURE_TOLERANCES, limits, direction.c);
        for (int trial = 0; trial < static_cast<int>(plan[0]); ++trial) {
            const bool test_left = (trial == 0) != (plan[1] != 0.0f);
            if (plan[test_left ? 2 : 3] == 0.0f) {
                continue;
            }
            // Keep each side's mutable view tied to its own storage.
            const int edges = test_left ? find_manifold_edges(left, mesh, scratch, x1, box_pair)
                                        : find_manifold_edges(right, mesh, scratch, x2, box_pair);
            const float tolerance = trial == 0 ? 1e-15f : limits[0];
            RMC_MANIFOLD_ALIGN_EDGE(scratch.edges, edges, test_left ? right.normals : left.normals,
                                    test_left ? right.normal_count : left.normal_count,
                                    test_left ? direction : opposite, tolerance, found, match);
            if (found) {
                edge_side = test_left ? 0 : 1;
                break;
            }
        }
        if (!found) {
            return;
        }
    }

    const int i = match[0], j = match[1];
    const int nleft = recover_manifold_side(left, mesh, scratch, edge_side == 1 ? j : i, i, edge_side == 0, box_pair);
    const int nright = recover_manifold_side(right, mesh, scratch, j, i, edge_side == 1, box_pair);
    const float margins[] = {left.geom.margin, right.geom.margin};
    const bool capsule[] = {left.type == manifold_capsule, right.type == manifold_capsule};
    float uninflated[3];
    RMC_SUPPORT_EVAL(RMC_SUPPORT_UNINFLATED_MARGINS, uninflated, margins, capsule);

    const bool swapped = edge_side == 0;
    const Vec3 plane = swapped ? *wp::address(right.normals, j) : *wp::address(left.normals, edge_side == 1 ? j : i);
    const Vec3 witness_direction = edge_side != -1 ? wp::neg(plane) : *wp::address(right.normals, j);
    const Vec3 normal = edge_side == 0 ? witness_direction : edge_side == 1 ? plane : wp::neg(witness_direction);
    // The clipper always writes reference and incident witnesses in clip order.
    FaceWitnesses reference, incident;
    FaceDistances clipped_distances;
    int nclipped;
    generated_polygon_clip(scratch.plane_normals, scratch.plane_distances,
                           swapped ? right.face : left.face, swapped ? nright : nleft,
                           swapped ? left.face : right.face, swapped ? nleft : nright,
                           plane, witness_direction, uninflated[2], scratch.polygon, scratch.clipped,
                           nclipped, reference, incident, clipped_distances);
    if (nclipped > 0) {
        count = nclipped;
        first = swapped ? incident : reference;
        second = swapped ? reference : incident;
        distances = clipped_distances;
        generated_manifold_margins(count, first, second, distances,
                                   normal, uninflated[0], uninflated[1], uninflated[2]);
    }
}
