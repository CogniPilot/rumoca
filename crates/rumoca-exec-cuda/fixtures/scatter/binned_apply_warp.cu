// SPDX-License-Identifier: Apache-2.0
// Buffer layout and launch bounds derived from NVIDIA Warp 1.20.1, deterministic.cu.
// Copyright (c) 2026 NVIDIA CORPORATION & AFFILIATES. All rights reserved.
// Copyright 2026 CogniPilot Foundation.

#ifndef RMC_BINNED_ACCUMULATOR_DEFINED
struct BinnedAccumulator {
    float primary[3], carries[3];
};
#endif

static __device__ void apply_binned(
    int run, const BinnedAccumulator* aggregates, float* destination)
{
    const auto& aggregate = aggregates[run];
    const int64_t exponent = (__float_as_uint(aggregate.primary[0]) >> 23) & 255u;
    float terms[6];
    const void* prepare_inputs[] = {aggregate.primary, &exponent};
    void* prepare_outputs[] = {terms};
    if (RMC_BINNED_PREPARE(prepare_inputs, prepare_outputs, nullptr RMC_TYPED_SAME)) {
        asm volatile ("trap;");
    }
    const double primary_first = aggregate.primary[0];
    double residues[3], carries[3], units[3];
    for (int slot = 0; slot < 3; ++slot) {
        residues[slot] = terms[slot];
        carries[slot] = aggregate.carries[slot];
        units[slot] = terms[slot + 3];
    }
    const void* round_inputs[] = {&primary_first, residues, carries, units, &exponent};
    double decoded;
    void* round_outputs[] = {&decoded};
    if (wide::RMC_BINNED_ROUND(round_inputs, round_outputs, nullptr RMC_TYPED_SAME)) {
        asm volatile ("trap;");
    }
    const float contribution = static_cast<float>(decoded);
    const void* inputs[] = {destination, &contribution};
    float value;
    void* outputs[] = {&value};
    if (RMC_BINNED_APPLY(inputs, outputs, nullptr RMC_TYPED_SAME)) {
        asm volatile ("trap;");
    }
    *destination = value;
}

#ifndef RMC_BINNED_APPLY_DEVICE_ONLY
extern "C" __global__ void rumoca_apply_binned_float_scalar(
    const int* unique_dests, const BinnedAccumulator* aggregates, const int* num_runs,
    float* dest_array, int dest_size)
{
    const int64_t run = static_cast<int64_t>(blockIdx.x) * blockDim.x + threadIdx.x;
    if (run >= *num_runs) return;
    const int destination = unique_dests[run];
    if (destination < 0 || destination >= dest_size) return;
    apply_binned(static_cast<int>(run), aggregates, dest_array + destination);
}

extern "C" __global__ void rumoca_apply_binned_float_component(
    const int* unique_dests, const BinnedAccumulator* aggregates, const int* num_runs,
    float* dest_array, int dest_size, int components, int component)
{
    const int64_t run = static_cast<int64_t>(blockIdx.x) * blockDim.x + threadIdx.x;
    if (run >= *num_runs) return;
    const int destination = unique_dests[run];
    if (destination < 0 || destination >= dest_size) return;
    apply_binned(static_cast<int>(run), aggregates,
                 dest_array + static_cast<int64_t>(destination) * components + component);
}
#endif
