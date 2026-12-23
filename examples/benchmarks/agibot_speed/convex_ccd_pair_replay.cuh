// SPDX-License-Identifier: Apache-2.0

extern "C" __launch_bounds__(64, 8) __global__ void replay_ccd_pair(const wp::vec_t<4, wp::float32>* inputs,
                                                                  int count, float* output)
{
    const int index = blockIdx.x * blockDim.x + threadIdx.x;
    if (index >= count) return;
    const auto values = inputs[index];
    float* record = output + 2 * index;
    float geom_margin[4] = {values[0], values[1], values[2], values[3]};
    float geom_gap[6] = {values[1], values[2], values[3], values[0], 0.25f, 0.5f};
    float pair_margin[2] = {values[3], values[2]};
    float pair_gap[4] = {0.0625f, 0.125f, values[1], values[0]};
    const int pair = index % 3 - 1;
    CCD_TEST_MARGIN(wp::array_t<float>(geom_margin, 2, 2), wp::array_t<float>(geom_gap, 3, 2),
                     wp::array_t<float>(pair_margin, 1, 2), wp::array_t<float>(pair_gap, 2, 2),
                     wp::vec2i(0, 1), pair, index, record[0], record[1]);
}
