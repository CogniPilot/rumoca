using ProbeRotation = wp::mat_t<3, 3, float>;

static CUDA_CALLABLE void publish_normal_probe(float*& output, int count, int slots,
                                              const wp::vec3* normals, const int* indices)
{
    *output++ = count;
    for (int i = 0; i < slots; ++i) {
        for (int axis = 0; axis < 3; ++axis) *output++ = normals[i][axis];
        *output++ = indices[i];
    }
}

static CUDA_CALLABLE void publish_edge_probe(float*& output, int count, int slots, wp::vec3 first,
                                            const wp::vec3* normals, const wp::vec3* endpoints)
{
    *output++ = count;
    for (int axis = 0; axis < 3; ++axis) *output++ = first[axis];
    for (int i = 0; i < slots; ++i) {
        for (int axis = 0; axis < 3; ++axis) *output++ = normals[i][axis];
        for (int axis = 0; axis < 3; ++axis) *output++ = endpoints[i][axis];
    }
}

static CUDA_CALLABLE void replay_candidate_normals(
    ProbeRotation rotation, wp::vec3 origin, wp::vec3 extent, const wp::vec3* sample,
    int case_index, float* output)
{
    const int dim = 1 + case_index % 3;
    const wp::vec_t<3, int> box_ids(case_index % 8, (case_index / 3) % 8, (case_index / 7) % 8);
    const wp::vec3 axis = rotation.get_col((case_index / 2) % 3);
    const wp::vec3 direction = wp::mul(case_index & 1 ? -1.0f : 1.0f, axis);
    wp::vec3 box_normals[3] = {};
    int box_indices[3] = {};
    int count = PROBE_BOX_NORMALS(dim, box_ids, rotation, direction,
                                 wp::array_t<wp::vec3>(box_normals, 3), wp::array_t<int>(box_indices, 3));
    publish_normal_probe(output, count, 3, box_normals, box_indices);

    wp::vec3 fallback_normal[1] = {};
    int fallback_index[1] = {};
    count = PROBE_BOX_FALLBACK(rotation, direction, wp::array_t<wp::vec3>(fallback_normal, 1),
                              wp::array_t<int>(fallback_index, 1));
    publish_normal_probe(output, count, 1, fallback_normal, fallback_index);

    wp::vec3 polygon_normals[4] = {sample[16], sample[17], sample[9], sample[10]};
    int map_starts[4] = {0, 3, 6, 9};
    int map_sizes[4] = {3, 3, 3, 3};
    int polygon_map[12] = {0, 1, 2, 0, 1, 3, 0, 2, 3, 1, 2, 3};
    if (case_index % 11 == 0) {
        map_sizes[1] = 0;
    }
    if (case_index % 13 == 0) {
        polygon_map[1] = polygon_map[0];
    }
    if (case_index & 2) {
        polygon_map[0] = 2;
        polygon_map[2] = 0;
    }
    const auto starts = wp::array_t<int>(map_starts, 4);
    const auto sizes = wp::array_t<int>(map_sizes, 4);
    const auto map = wp::array_t<int>(polygon_map, 12);
    wp::vec3 mesh_normals[3] = {};
    int mesh_indices[3] = {};
    count = PROBE_MESH_NORMALS(dim, wp::vec_t<3, int>(0, 1, 2), rotation, 0, 0,
                               wp::array_t<wp::vec3>(polygon_normals, 4), starts, sizes, map,
                               wp::array_t<wp::vec3>(mesh_normals, 3), wp::array_t<int>(mesh_indices, 3));
    publish_normal_probe(output, count, 3, mesh_normals, mesh_indices);

    wp::vec3 first;
    wp::vec3 box_edge_normals[3] = {}, box_endpoints[3] = {};
    PROBE_BOX_EDGES(dim, rotation, origin, extent, box_ids[0], box_ids[1],
                   wp::array_t<wp::vec3>(box_edge_normals, 3), wp::array_t<wp::vec3>(box_endpoints, 3), count, first);
    publish_edge_probe(output, count, 3, first, box_edge_normals, box_endpoints);

    wp::vec3 vertices[4] = {sample[8], sample[9], sample[10], sample[11]};
    int polygon_starts[4] = {0, 3, 6, 9};
    int polygon_sizes[4] = {3, 3, 3, 3};
    int polygon_vertices[12] = {0, 1, 2, 0, 3, 1, 0, 2, 3, 1, 3, 2};
    if (case_index & 1) {
        polygon_vertices[0] = 1;
        polygon_vertices[1] = 2;
        polygon_vertices[2] = 0;
    }
    wp::vec3 mesh_edge_normals[3] = {}, mesh_endpoints[3] = {};
    PROBE_MESH_EDGES(dim, rotation, origin, 0, 0, wp::array_t<wp::vec3>(vertices, 4),
                    wp::array_t<int>(polygon_starts, 4), wp::array_t<int>(polygon_sizes, 4),
                    wp::array_t<int>(polygon_vertices, 12), starts, sizes, map, 0, 1,
                    wp::array_t<wp::vec3>(mesh_edge_normals, 3), wp::array_t<wp::vec3>(mesh_endpoints, 3), count, first);
    publish_edge_probe(output, count, 3, first, mesh_edge_normals, mesh_endpoints);

    wp::vec3 capsule_normal[1] = {}, capsule_end[1] = {};
    PROBE_CAPSULE_EDGE(rotation, origin, extent, sample[1], wp::array_t<wp::vec3>(capsule_normal, 1),
                      wp::array_t<wp::vec3>(capsule_end, 1), count, first);
    publish_edge_probe(output, count, 1, first, capsule_normal, capsule_end);
}

static CUDA_CALLABLE void replay_manifold_plan(int case_index, float* output)
{
    const int64_t counts[4] = {1 + case_index % 3, 3 - (case_index / 3) % 3,
                               (case_index / 9) % 4, 1 + (case_index / 36) % 4};
    const bool box_pair = (case_index & 1) != 0;
    const float margins[2] = {0.03125f * (case_index % 17), 0.25f + 0.017f * (case_index % 13)};
    const bool capsule[2] = {(case_index & 1) == 0, (case_index & 2) != 0};
#ifdef RMC_SUPPORT_EDGE_TRIALS
    RMC_SUPPORT_EVAL(RMC_SUPPORT_EDGE_TRIALS, output, counts, &box_pair);
    RMC_SUPPORT_EVAL(RMC_SUPPORT_UNINFLATED_MARGINS, output + 4, margins, capsule);
#else
    output[0] = box_pair ? 1.0f : 2.0f;
    output[1] = (counts[1] < counts[0] || counts[3] == 0) && counts[1] < 3 && counts[2] > 0;
    output[2] = counts[0] < 3 && counts[3] > 0;
    output[3] = counts[1] < 3 && counts[2] > 0;
    output[4] = capsule[0] ? 0.0f : 0.5f * margins[0];
    output[5] = capsule[1] ? 0.0f : 0.5f * margins[1];
    output[6] = output[4] + output[5];
#endif
}
