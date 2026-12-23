// SPDX-License-Identifier: Apache-2.0
// Feature selection adapted from MuJoCo Warp 4.1.0, collision_gjk.py.
// Copyright 2025 The Newton Developers.

// _feature_dim
    for (int i = 0; i < 3; ++i) {
        const int slot = 2 * var_face[i] + var_offset;
        ret_1[i] = *wp::address(var_vert_index, slot);
        ret_2.set_row(i, *wp::address(var_vert, slot));
    }
    const int64_t first = ret_1[0], second = ret_1[1], third = ret_1[2];
    float order;
    RMC_SUPPORT_EVAL(RMC_SUPPORT_FEATURE_ORDER, &order, &first, &second, &third);
    ret_0 = static_cast<int>(order);
    if (ret_0 < 0) {
        ret_0 = -ret_0;
        ret_1[1] = ret_1[2];
        ret_2.set_row(1, wp::extract(ret_2, 2));
    }

// _aligned_faces
    float limits[2];
    RMC_SUPPORT_EVAL(RMC_SUPPORT_FEATURE_TOLERANCES, limits, var_dir.c);
    float best = limits[1];
    ret_0 = 0;
    ret_1 = wp::vec_t<2, wp::int32>();
    for (int i = 0; i < var_len1; ++i) {
        const Vec3 first = *wp::address(var_vert1, i);
        if (support_projection(first, var_dir) >= -limits[0]) {
            continue;
        }
        for (int j = 0; j < var_len2; ++j) {
            const Vec3 second = *wp::address(var_vert2, j);
            if (support_projection(second, var_dir) <= limits[0]) {
                continue;
            }
            const float score = support_projection(first, second);
            if (score < best) {
                best = score;
                ret_0 = 1;
                ret_1[0] = i;
                ret_1[1] = j;
            }
        }
    }

// _aligned_face_edge
    for (int i = 0; i < var_nface; ++i) {
        const Vec3 normal = *wp::address(var_face, i);
        if (support_projection(normal, var_dir) <= var_dir_tol) {
            continue;
        }
        for (int j = 0; j < var_nedge; ++j) {
            wp::mat_t<2, 3, float> directions;
            directions.set_row(0, *wp::address(var_edge, j));
            directions.set_row(1, normal);
            float aligned;
            RMC_SUPPORT_EVAL(RMC_SUPPORT_FEATURE_EDGE, &aligned, &directions.data[0][0]);
            if (aligned != 0.0f) {
                ret_0 = 1;
                ret_1 = wp::vec_t<2, wp::int32>(j, i);
                return;
            }
        }
    }
    ret_0 = 0;
    ret_1 = wp::vec_t<2, wp::int32>();
