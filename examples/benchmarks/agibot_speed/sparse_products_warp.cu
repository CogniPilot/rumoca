// SPDX-License-Identifier: Apache-2.0
// Launch and gather schedules adapted from MuJoCo Warp 4.1.0, support.py and solver.py.
// Copyright 2025 The Newton Developers.

namespace {
constexpr int dofs = 61;
constexpr int mass_entries = 654;

__device__ float dot_term(float coefficient, float coordinate, float previous) {
    const void* inputs[] = {&coefficient, &coordinate, &previous};
    float value;
    void* outputs[] = {&value};
    if (RMC_PRODUCT_DOT_TERM(inputs, outputs, nullptr RMC_TYPED_SAME) != 0) {
        asm volatile("trap;");
    }
    return value;
}

__device__ float dot_result(float accumulated, float reference, bool subtract_reference) {
    const void* inputs[] = {&accumulated, &reference, &subtract_reference};
    float value;
    void* outputs[] = {&value};
    if (RMC_PRODUCT_JACOBIAN_RESULT(inputs, outputs, nullptr RMC_TYPED_SAME) != 0) {
        asm volatile("trap;");
    }
    return value;
}
}

extern "C" __global__ void Agibot089ResidentMassProduct(
    const int64_t* row_offset, const uint64_t* gather, const float* mass, const float* vector,
    const bool* skip, float* result, unsigned worlds)
{
    const unsigned lane = blockIdx.x * blockDim.x + threadIdx.x;
    if (lane >= worlds * dofs) {
        return;
    }
    const int world = lane / dofs;
    if (skip != nullptr && skip[world]) {
        return;
    }
    const int row = lane % dofs;
    const float* mass_row = mass + world * mass_entries;
    const float* coordinates = vector + world * dofs;
    const int start = static_cast<int>(row_offset[row]);
    const int end = static_cast<int>(row_offset[row + 1]);
    float value = 0.0f;
    for (int index = start; index < end; ++index) {
        const uint64_t entry = gather[index];
        const auto column = static_cast<uint32_t>(entry);
        const auto mass_address = static_cast<uint32_t>(entry >> 32);
        value = dot_term(mass_row[mass_address], coordinates[column], value);
    }
    result[lane] = value;
}

extern "C" __global__ void Agibot089ResidentJacobianProduct(
    const int* active, const int* count, const int* address, const int* column, const float* coefficients,
    const float* reference, const float* vector, const bool* skip, float* result,
    unsigned worlds, int capacity, int stride, int coefficient_stride, bool subtract_reference)
{
    const unsigned lane = blockIdx.x * blockDim.x + threadIdx.x;
    if (lane >= worlds * stride) {
        return;
    }
    const int world = lane / stride;
    if (skip[world]) {
        return;
    }
    const int rows = active[world] < capacity ? active[world] : capacity;
    const float* values = vector + world * dofs;
    const int data_offset = world * coefficient_stride;
    for (int row = lane % stride; row < rows; row += stride) {
        const int index = world * capacity + row;
        const int start = data_offset + address[index];
        float value = 0.0f;
        for (int entry = start; entry < start + count[index]; ++entry) {
            value = dot_term(coefficients[entry], values[column[entry]], value);
        }
        const float target = subtract_reference ? reference[index] : 0.0f;
        result[index] = dot_result(value, target, subtract_reference);
    }
}
