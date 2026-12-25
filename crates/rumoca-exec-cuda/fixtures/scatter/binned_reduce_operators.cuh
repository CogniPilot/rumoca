// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

static __device__ float odd_float(float value)
{
    const int64_t bits = __float_as_uint(value);
    const void* inputs[] = {&bits};
    int64_t odd;
    void* outputs[] = {&odd};
    if (word::RMC_BINNED_ODD(inputs, outputs, nullptr RMC_TYPED_SAME)) asm volatile ("trap;");
    return __uint_as_float(static_cast<uint32_t>(odd));
}

// The checked owner provides the normalization flag, encoding and carry delta.
// This bridge moves the words between Integer storage and the Binary32 ABI.
static __device__ void normalize(const float* unnormalized, float* result)
{
    if (unnormalized[6] == 0) {
        for (int i = 0; i < 6; ++i) result[i] = unnormalized[i];
        return;
    }
    for (int i = 0; i < 3; ++i) {
        const int64_t bits = __float_as_uint(unnormalized[i]);
        const void* inputs[] = {&bits};
        int64_t normalized[2];
        void* outputs[] = {normalized};
        if (word::RMC_BINNED_NORMALIZE(inputs, outputs, nullptr RMC_TYPED_SAME)) asm volatile ("trap;");
        result[i] = __uint_as_float(static_cast<uint32_t>(normalized[0]));
        const void* carry_in[] = {unnormalized + i + 3, normalized + 1};
        void* carry_out[] = {result + i + 3};
        if (RMC_BINNED_CARRY(carry_in, carry_out, nullptr RMC_TYPED_SAME)) asm volatile ("trap;");
    }
}

static __device__ void deposit(float value, float* result)
{
    const uint32_t bits = __float_as_uint(value);
    const int64_t field = (bits >> 23) & 255u;
    const int64_t fraction = bits & 0x7fffffu;
    float seed[6], lane[2], primary[2];
    const void* setup[] = {&value, &field, &fraction};
    void* setup_out[] = {seed};
    if (RMC_BINNED_INIT(setup, setup_out, nullptr RMC_TYPED_SAME)) asm volatile ("trap;");

    const float first_odd = odd_float(seed[4]);
    const void* first_args[] = {seed + 5, &first_odd, seed, seed + 3};
    void* lane_out[] = {lane};
    if (RMC_BINNED_LANE(first_args, lane_out, nullptr RMC_TYPED_SAME)) asm volatile ("trap;");
    primary[0] = lane[0];

    const float remaining = lane[1];
    const float second_odd = odd_float(remaining);
    const float one = 1;
    const void* second_args[] = {&remaining, &second_odd, seed + 1, &one};
    if (RMC_BINNED_LANE(second_args, lane_out, nullptr RMC_TYPED_SAME)) asm volatile ("trap;");
    primary[1] = lane[0];

    const float final_odd = odd_float(lane[1]);
    const void* finish_args[] = {&value, primary, &final_odd, seed, &field};
    bool predicates[1 + RMC_BINNED_FINISH_PREDICATES];
    float unnormalized[7];
    void* finish_out[1 + RMC_BINNED_FINISH_PREDICATES] = {unnormalized};
    for (int i = 0; i < RMC_BINNED_FINISH_PREDICATES; ++i) finish_out[i + 1] = predicates + i;
    if (RMC_BINNED_FINISH(finish_args, finish_out, nullptr RMC_TYPED_SAME)) asm volatile ("trap;");
    for (int i = 0; i < RMC_BINNED_FINISH_PREDICATES; ++i) {
        if (!predicates[i]) asm volatile ("trap;");
    }
    normalize(unnormalized, result);
}

static __device__ void merge(const float* left, const float* right, float* result)
{
    const int64_t left_field = (__float_as_uint(left[0]) >> 23) & 255u;
    const int64_t right_field = (__float_as_uint(right[0]) >> 23) & 255u;
    const void* inputs[] = {left, right, &left_field, &right_field};
    bool predicates[1 + RMC_BINNED_MERGE_PREDICATES];
    float unnormalized[7];
    void* outputs[1 + RMC_BINNED_MERGE_PREDICATES] = {unnormalized};
    for (int i = 0; i < RMC_BINNED_MERGE_PREDICATES; ++i) outputs[i + 1] = predicates + i;
    if (RMC_BINNED_MERGE(inputs, outputs, nullptr RMC_TYPED_SAME)) asm volatile ("trap;");
    for (int i = 0; i < RMC_BINNED_MERGE_PREDICATES; ++i) {
        if (!predicates[i]) asm volatile ("trap;");
    }
    normalize(unnormalized, result);
}
