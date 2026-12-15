/* Compiled in the same translation unit as the generated CUDA entry. */
#include "resident.h"

static bool rmc_cuda_port_valid(const RmcFmi3CudaPort *port, size_t lanes, size_t element_size) {
    if (!port->reference_count) return port->value_count == 0;
    return port->references && port->values && port->value_count &&
        port->value_count <= port->lane_stride && port->lane_stride <= SIZE_MAX / element_size / lanes;
}

static fmi3Status rmc_cuda_write_inputs(ModelInstance *instance, const RmcFmi3CudaBuffers *buffers,
                                      size_t lane) {
    const RmcFmi3CudaPort *port = &buffers->real_inputs;
    fmi3Status status = fmi3OK;
    if (port->reference_count) {
        const fmi3Float64 *values = (const fmi3Float64 *)port->values + lane * port->lane_stride;
        status = fmi3SetFloat64(instance, port->references, port->reference_count, values, port->value_count);
        if (status > fmi3Warning) return status;
    }
    port = &buffers->boolean_inputs;
    if (port->reference_count) {
        const fmi3Boolean *values = (const fmi3Boolean *)port->values + lane * port->lane_stride;
        fmi3Status written = fmi3SetBoolean(instance, port->references, port->reference_count, values, port->value_count);
        if (written > status) status = written;
    }
    return status;
}

static fmi3Status rmc_cuda_read_outputs(ModelInstance *instance, const RmcFmi3CudaBuffers *buffers,
                                      size_t lane, fmi3Status status) {
    const RmcFmi3CudaPort *port = &buffers->real_outputs;
    if (port->reference_count) {
        fmi3Float64 *values = (fmi3Float64 *)port->values + lane * port->lane_stride;
        fmi3Status read = fmi3GetFloat64(instance, port->references, port->reference_count, values, port->value_count);
        if (read > status) status = read;
        if (status > fmi3Warning) return status;
    }
    port = &buffers->boolean_outputs;
    if (port->reference_count) {
        fmi3Boolean *values = (fmi3Boolean *)port->values + lane * port->lane_stride;
        fmi3Status read = fmi3GetBoolean(instance, port->references, port->reference_count, values, port->value_count);
        if (read > status) status = read;
    }
    return status;
}

void rmc_fmi3_step_resident_v1(void *instances, double current, double dt, int *statuses, int count,
                              const RmcFmi3CudaBuffers *buffers) {
    const size_t lane = (size_t)__nvvm_read_ptx_sreg_ctaid_x() * __nvvm_read_ptx_sreg_ntid_x()
                      + __nvvm_read_ptx_sreg_tid_x();
    if (count <= 0 || lane >= (size_t)count || __nvvm_read_ptx_sreg_tid_y() || __nvvm_read_ptx_sreg_tid_z() ||
        __nvvm_read_ptx_sreg_ctaid_y() || __nvvm_read_ptx_sreg_ctaid_z()) return;
    if (statuses[lane] > fmi3Warning) return;
    ModelInstance *instance = (ModelInstance *)instances + lane;
    if (!buffers || instance->logger || instance->environment ||
        __nvvm_read_ptx_sreg_ntid_y() != 1 || __nvvm_read_ptx_sreg_ntid_z() != 1 ||
        __nvvm_read_ptx_sreg_nctaid_y() != 1 || __nvvm_read_ptx_sreg_nctaid_z() != 1 ||
        !rmc_cuda_port_valid(&buffers->real_inputs, (size_t)count, sizeof(fmi3Float64)) ||
        !rmc_cuda_port_valid(&buffers->boolean_inputs, (size_t)count, sizeof(fmi3Boolean)) ||
        !rmc_cuda_port_valid(&buffers->real_outputs, (size_t)count, sizeof(fmi3Float64)) ||
        !rmc_cuda_port_valid(&buffers->boolean_outputs, (size_t)count, sizeof(fmi3Boolean))) {
        statuses[lane] = fmi3Error;
        return;
    }
    rmc_cuda_bind_workspace(instances, (size_t)count, lane);
    const fmi3Status written = rmc_cuda_write_inputs(instance, buffers, lane);
    fmi3Status status = written;
    if (status <= fmi3Warning) {
        status = rmc_cuda_do_step(instance, current, dt);
        if (status <= fmi3Warning) {
            status = rmc_cuda_read_outputs(instance, buffers, lane, status > written ? status : written);
        }
    }
    instance->rmc_workspace = NULL;
    statuses[lane] = status;
}
