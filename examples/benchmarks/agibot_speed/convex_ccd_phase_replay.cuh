// SPDX-License-Identifier: Apache-2.0

template<int type_left>
static CUDA_CALLABLE void replay_ccd_phase(const wp::vec3* samples, int count, unsigned int* output)
{
    const int index = blockIdx.x * blockDim.x + threadIdx.x;
    if (index >= count) return;
    const wp::vec3* sample = samples + 5 * index;
    CCD_TEST_GEOM left{}, right{};
    left.rot = right.rot = wp::identity<3, wp::float32>();
    left.size = wp::vec3(0.5f, 0.4f, 0.5f);
    right.size = wp::vec3(0.4f, 0.5f, 0.6f);
    left.margin = sample[0][0];
    right.margin = sample[0][1];
    left.index = right.index = -1;
    right.pos = sample[1];

    CCD_TEST_GJK_RESULT seed;
    bool needs_epa;
    int contacts;
    float distance;
    wp::vec3 first, second;
#ifdef RMC_CCD_PRIVATE_GJK_GEOMETRY
    const CCD_TEST_GEOM& restored_left = left;
    const CCD_TEST_GEOM& restored_right = right;
    CCD_TEST_GJK_PHASE(1e-6f, sample[0][2], 35, left, right, type_left, 6, left.pos, right.pos,
                       needs_epa, distance, contacts, first, second, seed);
#else
    CCD_TEST_GEOM restored_left, restored_right;
    CCD_TEST_GJK_PHASE(1e-6f, sample[0][2], 35, left, right, type_left, 6, left.pos, right.pos,
                       needs_epa, distance, contacts, first, second, seed, restored_left, restored_right);
#endif
    unsigned int* words = output + CCD_TEST_PHASE_WORDS * index;
    *words++ = needs_epa;
    *words++ = static_cast<unsigned int>(contacts);
    *words++ = __float_as_uint(distance);
    for (int axis = 0; axis < 3; ++axis) *words++ = __float_as_uint(first[axis]);
    for (int axis = 0; axis < 3; ++axis) *words++ = __float_as_uint(second[axis]);
    *words++ = static_cast<unsigned int>(seed.dim);
    *words++ = static_cast<unsigned int>(seed.index1);
    *words++ = static_cast<unsigned int>(seed.index2);
    *words++ = seed.separated;
    *words++ = __float_as_uint(restored_left.size[0]);
    *words++ = __float_as_uint(restored_left.margin);
    *words++ = static_cast<unsigned int>(restored_left.index);
    *words++ = __float_as_uint(restored_right.size[0]);
    *words++ = __float_as_uint(restored_right.margin);
    *words++ = static_cast<unsigned int>(restored_right.index);
    *words++ = __float_as_uint(seed.dist);
    for (int axis = 0; axis < 3; ++axis) {
        *words++ = __float_as_uint(seed.x1[axis]);
        *words++ = __float_as_uint(seed.x2[axis]);
    }
    for (int vertex = 0; vertex < 4; ++vertex) {
        *words++ = static_cast<unsigned int>(seed.simplex_index1[vertex]);
        *words++ = static_cast<unsigned int>(seed.simplex_index2[vertex]);
        for (int axis = 0; axis < 3; ++axis) {
            *words++ = __float_as_uint(seed.simplex.data[vertex][axis]);
            *words++ = __float_as_uint(seed.simplex1.data[vertex][axis]);
            *words++ = __float_as_uint(seed.simplex2.data[vertex][axis]);
        }
    }
}

extern "C" __launch_bounds__(64, 8) __global__ void replay_ccd_sphere(
    const wp::vec3* samples, int count, unsigned int* output)
{
    replay_ccd_phase<2>(samples, count, output);
}

extern "C" __launch_bounds__(64, 8) __global__ void replay_ccd_capsule(
    const wp::vec3* samples, int count, unsigned int* output)
{
    replay_ccd_phase<3>(samples, count, output);
}

extern "C" __launch_bounds__(64, 8) __global__ void replay_ccd_box(
    const wp::vec3* samples, int count, unsigned int* output)
{
    replay_ccd_phase<6>(samples, count, output);
}

extern "C" __launch_bounds__(64, 8) __global__ void replay_ccd_inflate(
    const wp::vec3* samples, int count, unsigned int* output)
{
    const int index = blockIdx.x * blockDim.x + threadIdx.x;
    if (index >= count) return;
    const auto* sample = samples + 5 * index;
    CCD_TEST_GJK_RESULT witness{};
    witness.x1 = sample[2];
    witness.x2 = sample[3];
    witness.dist = sample[4][0];
    CCD_TEST_GEOM left{}, right{};
    float distance;
    wp::vec3 first, second;
    CCD_TEST_INFLATE(witness, left, right, 2, 6, sample[4][1], sample[4][2], distance, first, second);
    unsigned int* words = output + CCD_TEST_INFLATION_WORDS * index;
    *words++ = __float_as_uint(distance);
    for (int axis = 0; axis < 3; ++axis) *words++ = __float_as_uint(first[axis]);
    for (int axis = 0; axis < 3; ++axis) *words++ = __float_as_uint(second[axis]);
}
