// SPDX-License-Identifier: Apache-2.0

extern "C" __launch_bounds__(64, 8) __global__ void replay_ccd_frame(const Vec3* inputs, int count, float* output)
{
    const int index = blockIdx.x * blockDim.x + threadIdx.x;
    if (index >= count) return;
    const auto frame = CCD_TEST_FRAME(inputs[index]);
    for (int i = 0; i < 3; ++i) {
        for (int j = 0; j < 3; ++j) output[9 * index + 3 * i + j] = frame.data[i][j];
    }
}

using CcdTestVec2 = wp::vec_t<2, wp::float32>;
using CcdTestVec5 = wp::vec_t<5, wp::float32>;

template<typename T>
static CUDA_CALLABLE wp::array_t<T> material_row(T (&values)[2])
{
    return wp::array_t<T>(values, 1, 2);
}

extern "C" __launch_bounds__(64, 8) __global__ void replay_ccd_material(const Vec3* inputs, int count, float* output)
{
    const int index = blockIdx.x * blockDim.x + threadIdx.x;
    if (index >= count) return;
    const auto input = inputs[index];
    int dims[2] = {3, 6};
    int priorities[2] = {index % 3, 1};
    Vec3 friction[2] = {Vec3(0.25f, -0.0002f, input[0]), Vec3(input[1], 0.000005f, 0.00001f)};
    CcdTestVec2 reference[2] = {CcdTestVec2(input[0], 0.02f), CcdTestVec2(input[1], input[2])};
    CcdTestVec2 reference_friction[2] = {CcdTestVec2(0.01f, 0.22f), CcdTestVec2(0.02f, 0.88f)};
    CcdTestVec5 impedance[2], pair_friction[2];
    for (int i = 0; i < 5; ++i) {
        impedance[0][i] = 0.2f * (input[i % 3] + static_cast<float>(i));
        impedance[1][i] = 0.2f * (input[(i + 1) % 3] + static_cast<float>(i));
        pair_friction[0][i] = -0.3f + 0.15f * static_cast<float>(i);
        pair_friction[1][i] = 0.08f * static_cast<float>(i);
    }
    float adhesion[2] = {input[0], input[2]};
    const int pair = index % 4 < 2 ? index % 4 : -1;
    int dim;
    float force;
    CcdTestVec5 material_friction, material_impedance;
    CcdTestVec2 material_reference, material_reference_friction;
    CCD_TEST_MATERIAL(wp::array_t<int>(dims, 2), wp::array_t<int>(priorities, 2),
                      material_row(reference), material_row(impedance), material_row(friction), material_row(adhesion),
                      wp::array_t<int>(dims, 2), material_row(reference), material_row(reference_friction),
                      material_row(impedance), material_row(adhesion), material_row(pair_friction), wp::vec2i(0, 1),
                      pair, index, dim, material_friction, material_reference, material_reference_friction,
                      material_impedance, force);
    float* record = output + 16 * index;
    *record++ = static_cast<float>(dim);
    *record++ = force;
    for (int i = 0; i < 5; ++i) *record++ = material_friction[i];
    for (int i = 0; i < 2; ++i) *record++ = material_reference[i];
    for (int i = 0; i < 2; ++i) *record++ = material_reference_friction[i];
    for (int i = 0; i < 5; ++i) *record++ = material_impedance[i];
}

template<typename T>
static CUDA_CALLABLE wp::array_t<T> contact_field(unsigned int* word)
{
    return wp::array_t<T>(reinterpret_cast<T*>(word), 1);
}

extern "C" __launch_bounds__(64, 8) __global__ void replay_ccd_write(const Vec3* inputs, int count, unsigned int* output)
{
    const int index = blockIdx.x * blockDim.x + threadIdx.x;
    if (index >= count) return;
    unsigned int* record = output + 43 * index;
    for (int i = 0; i < 43; ++i) record[i] = 0x3f800000;
    record[1] = index % 11 == 0 ? 1 : 0;
    const auto input = inputs[index];
    const float distance = 0.09f * input[0];
    const float margin = 0.025f, gap = 0.04f, adhesion = index % 2 == 0 ? 0.125f : 0.0f;
    const wp::vec2i ids(index % 3 - 2, index % 5 == 0 ? 7 : -1);
    CcdTestVec5 friction, impedance;
    for (int i = 0; i < 5; ++i) {
        friction[i] = 0.125f * static_cast<float>(i);
        impedance[i] = input[i % 3];
    }

    const int active = CCD_TEST_WRITE(
        1, index % 6, distance, input, wp::identity<3, wp::float32>(), margin, gap, 3, friction,
        CcdTestVec2(0.02f, 0.8f), CcdTestVec2(0.01f, 0.7f), impedance, adhesion, wp::vec2i(7, 12), ids, index,
        contact_field<float>(record + 2), contact_field<Vec3>(record + 3),
        contact_field<wp::mat33>(record + 6), contact_field<float>(record + 15),
        contact_field<CcdTestVec5>(record + 16), contact_field<CcdTestVec2>(record + 21),
        contact_field<CcdTestVec2>(record + 23), contact_field<CcdTestVec5>(record + 25),
        contact_field<int>(record + 30), contact_field<wp::vec2i>(record + 31),
        wp::array_t<int>(reinterpret_cast<int*>(record + 33), 1, 6), contact_field<int>(record + 39),
        contact_field<int>(record + 40), contact_field<int>(record + 41), contact_field<float>(record + 42),
        contact_field<int>(record + 1));
    record[0] = static_cast<unsigned int>(active);
}
