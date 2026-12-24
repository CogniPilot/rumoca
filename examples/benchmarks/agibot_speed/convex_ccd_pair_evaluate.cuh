// SPDX-License-Identifier: Apache-2.0
// Pair evaluation adapted from MuJoCo Warp 4.1.0, collision_convex.py.
// Copyright 2025 The Newton Developers.
// Copyright 2026 CogniPilot Foundation.

static CUDA_CALLABLE bool ccd_reserve_workspace(
    wp::array_t<wp::int32> requests, int capacity, int world, wp::array_t<wp::int32> overflow, int& slot)
{
    slot = wp::atomic_add(requests, RMC_CCD_WORKSPACE_ID, 1);
    if (slot < capacity) return true;
#if RMC_CCD_WARN_WORKSPACE
    printf("Warning: CCD overflow - please increase naccdmax beyond %u\n"
           "To disable the print warning: m.opt.warn_overflow &= ~mjw.OverflowType.CCD (or = 0 for all)\n",
           capacity);
#endif
    wp::atomic_or(overflow, world, RMC_CCD_WORKSPACE_OVERFLOW);
    return false;
}

// Pair evaluator body.
    const int64_t sensor = var_pairid[1];
    const Vec3 origin = var_geom1.pos;
    float placement[4];
    RMC_SUPPORT_EVAL(RMC_SUPPORT_CCD_PAIR_ORIGIN, placement, origin.c, var_geom2.pos.c, &var_gap, &sensor);
    var_geom1.pos = Vec3();
    var_geom2.pos = Vec3(placement[0], placement[1], placement[2]);
    var_geom1.margin = var_geom2.margin = var_margin;
    const float tolerance = *wp::address(var_opt_ccd_tolerance, var_worldid % var_opt_ccd_tolerance.shape[0]);

    // EPA and the manifold consume the geometry updated by GJK in this pair.
    bool needs_epa;
    float inflated_distance;
    int contacts;
    Vec3 left, right;
    RMC_CCD_RESULT seed;
    RMC_CCD_PAIR_GJK(tolerance, placement[3], RMC_CCD_GJK_ITERATIONS, var_geom1, var_geom2,
                     RMC_CCD_TYPE_LEFT, RMC_CCD_TYPE_RIGHT, var_geom1.pos, var_geom2.pos,
                     needs_epa, inflated_distance, contacts, left, right, seed);

    int slot = -1, face = -1;
    if (needs_epa) {
        if (!ccd_reserve_workspace(var_nccd_in, var_naccdmax_in, var_worldid, var_overflow_out, slot)) return;
        RMC_CCD_PAIR_EPA(tolerance, RMC_CCD_EPA_ITERATIONS, seed, var_geom1, var_geom2, RMC_CCD_TYPE_LEFT, RMC_CCD_TYPE_RIGHT,
                         wp::view(var_epa_vert_in, slot), wp::view(var_epa_vert_index_in, slot),
                         wp::view(var_epa_face_in, slot), wp::view(var_epa_pr_in, slot), wp::view(var_epa_norm2_in, slot),
                         wp::view(var_epa_horizon_in, slot), RMC_CCD_WARN_HORIZON, var_worldid, var_overflow_out,
                         inflated_distance, contacts, left, right, face);
    }

    float separation[2];
    RMC_SUPPORT_EVAL(RMC_SUPPORT_CCD_PAIR_DISTANCE, separation, &inflated_distance, &var_margin, &var_gap, &sensor);
    if (separation[1] == 0.0f) return;
    wp::mat_t<4, 3, wp::float32> witness_left, witness_right;
    witness_left.set_row(0, left);
    witness_right.set_row(0, right);
    wp::vec_t<4, wp::float32> distance(inflated_distance, 0.0f, 0.0f, 0.0f);

#if RMC_CCD_MULTICONTACT
    if (ccd_direct_manifold(separation[0], var_margin, seed.dim, needs_epa)) {
        if (!ccd_reserve_workspace(var_nccd_in, var_naccdmax_in, var_worldid, var_overflow_out, slot)) return;
        face = RMC_CCD_PAIR_SIMPLEX_FACE(seed, wp::view(var_epa_vert_in, slot),
                                        wp::view(var_epa_vert_index_in, slot), wp::view(var_epa_face_in, slot));
    }
    if ((RMC_CCD_TYPE_LEFT == 7 && var_geom1.mesh_polyadr < 0) || (RMC_CCD_TYPE_RIGHT == 7 && var_geom2.mesh_polyadr < 0)) {
        face = -1;
    }
    if (face > -1) {
        RMC_CCD_PAIR_MANIFOLD(
            wp::view(var_multiccd_polygon_in, slot), wp::view(var_multiccd_clipped_in, slot),
            wp::view(var_multiccd_pnormal_in, slot), wp::view(var_multiccd_pdist_in, slot),
            wp::view(var_multiccd_idx1_in, slot), wp::view(var_multiccd_idx2_in, slot),
            wp::view(var_multiccd_n1_in, slot), wp::view(var_multiccd_n2_in, slot),
            wp::view(var_multiccd_edge_in, slot), wp::view(var_multiccd_endvert_in, slot),
            wp::view(var_multiccd_face1_in, slot), wp::view(var_multiccd_face2_in, slot),
            wp::view(var_epa_vert_in, slot), wp::view(var_epa_vert_index_in, slot),
            *wp::address(var_epa_face_in, slot, face), left, right, distance[0], var_geom1, var_geom2,
            RMC_CCD_TYPE_LEFT, RMC_CCD_TYPE_RIGHT, contacts, witness_left, witness_right, distance);
    }
#endif

    int dimension;
    wp::vec_t<5, wp::float32> friction, impedance;
    wp::vec_t<2, wp::float32> reference, reference_friction;
    float adhesion;
    RMC_CCD_PAIR_MATERIAL(
        var_geom_condim, var_geom_priority, var_geom_solref, var_geom_solimp, var_geom_friction, var_geom_adhesion,
        var_pair_dim, var_pair_solref, var_pair_solreffriction, var_pair_solimp, var_pair_adhesion, var_pair_friction,
        var_geoms, var_pairid[0], var_worldid, dimension, friction, reference, reference_friction, impedance, adhesion);
    const Vec3 first_left = wp::extract(witness_left, 0), first_right = wp::extract(witness_right, 0);
    const auto frame = RMC_CCD_PAIR_FRAME(separation[0] <= var_margin ? wp::sub(first_left, first_right)
                                                                     : wp::sub(first_right, first_left));
    for (int i = 0; i < contacts; ++i) {
        const Vec3 wi_left = wp::extract(witness_left, i), wi_right = wp::extract(witness_right, i);
        const float depth = distance[i];
        float position[4];
        RMC_SUPPORT_EVAL(RMC_SUPPORT_CCD_POSITION, position, wi_left.c, wi_right.c, origin.c, &depth, &var_margin);
        RMC_CCD_PAIR_WRITE(var_naconmax_in, i, position[0], Vec3(position[1], position[2], position[3]), frame,
                           var_margin, var_gap, dimension, friction, reference, reference_friction, impedance,
                           adhesion, var_geoms, var_pairid, var_worldid, var_contact_dist_out, var_contact_pos_out,
                           var_contact_frame_out, var_contact_includemargin_out, var_contact_friction_out,
                           var_contact_solref_out, var_contact_solreffriction_out, var_contact_solimp_out,
                           var_contact_dim_out, var_contact_geom_out, var_contact_efc_address_out, var_contact_worldid_out,
                           var_contact_type_out, var_contact_geomcollisionid_out, var_contact_adhesion_out, var_nacon_out);
    }
