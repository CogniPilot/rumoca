// SPDX-License-Identifier: Apache-2.0
// Row scheduling adapted from MuJoCo Warp 4.1.0, constraint.py.
// Copyright 2025 The Newton Developers.

extern "C" __global__ __launch_bounds__(256)
void Agibot089ContactUpdate(
    const float* timestep, const float* impedance_ratio, const float* body_weight, const int* geom_body,
    int timestep_count, int ratio_count, int weight_count, int bodies, bool reference_safe,
    const int* ne, const int* nf, const int* nl, const int* nefc, const float* jacobian_velocity,
    const float* contact_distance, const int* contact_dimension, const float* contact_margin, const int* contact_geom,
    const float* contact_friction, const float* contact_ref, const float* contact_impedance, int stride, int capacity,
    int* type, const int* id, float* position, float* margin, float* diagonal, float* velocity, float* reference,
    float* friction_loss, int* status, unsigned char* workspace, unsigned worlds)
{
    const unsigned worker = blockIdx.x * blockDim.x + threadIdx.x;
    const unsigned world = worker / stride;
    if (world >= worlds)
        return;
    const unsigned lane = worker % stride;
    const int first = ne[world] + nf[world] + nl[world] + lane;
    const int end = nefc[world] < capacity ? nefc[world] : capacity;
    const unsigned row_base = world * capacity;
    const float* weight = body_weight + 2 * bodies * (world % weight_count);
    unsigned char* work = workspace + worker * RMC_CONTACT_WORK_BYTES;
    for (int row = first; row < end; row += stride) {
        const unsigned efc = row_base + row;
        const int contact = id[efc];
        if (contact < 0)
            continue;
        const int first_body = geom_body[contact_geom[2 * contact]];
        const int second_body = geom_body[contact_geom[2 * contact + 1]];
        const float inverse_weight = weight[2 * first_body] + weight[2 * second_body];
        const bool pyramidal = contact_dimension[contact] > 1;
        const void* inputs[] = {
            contact_distance + contact, contact_margin + contact, jacobian_velocity + efc, &inverse_weight,
            contact_friction + 5 * contact, impedance_ratio + world % ratio_count,
            timestep + world % timestep_count, contact_ref + 2 * contact, contact_impedance + 5 * contact,
            &pyramidal, &reference_safe,
        };
        float values[3];
        void* outputs[] = {values};
        const int failure = RMC_CONTACT_ROW(inputs, outputs, nullptr, work);
        if (failure) {
            atomicExch(status + world, -1);
            continue;
        }
        type[efc] = pyramidal ? RMC_CONTACT_PYRAMIDAL : RMC_CONTACT_FRICTIONLESS;
        position[efc] = values[2];
        margin[efc] = contact_margin[contact];
        diagonal[efc] = values[0];
        velocity[efc] = jacobian_velocity[efc];
        reference[efc] = values[1];
        friction_loss[efc] = 0.0f;
    }
}
