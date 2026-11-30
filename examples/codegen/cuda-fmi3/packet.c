/* Compiled in the same translation unit as the generated CUDA entry. */
#include "packet.h"

static fmi3Status rmc_packet_run(ModelInstance *instance, bool input,
                               const RmcFmi3PacketRun *run, const fmi3ValueReference *refs,
                               fmi3Float64 *reals, fmi3Boolean *flags) {
    if (!refs || run->logical > 1) return fmi3Error;
    const fmi3ValueReference *references = refs + run->first_ref;
    if (run->logical) {
        if (!flags) return fmi3Error;
        fmi3Boolean *values = flags + run->first_value;
        return input ? fmi3SetBoolean(instance, references, run->ref_count, values, run->value_count)
                     : fmi3GetBoolean(instance, references, run->ref_count, values, run->value_count);
    }
    if (!reals) return fmi3Error;
    fmi3Float64 *values = reals + run->first_value;
    return input ? fmi3SetFloat64(instance, references, run->ref_count, values, run->value_count)
                 : fmi3GetFloat64(instance, references, run->ref_count, values, run->value_count);
}

static fmi3Status rmc_packet_runs(ModelInstance *instance, bool input, const RmcFmi3PacketRun *runs,
                                 uint32_t first, uint32_t count, const fmi3ValueReference *refs,
                                 fmi3Float64 *reals, fmi3Boolean *flags, fmi3Status status) {
    if (count && (!runs || first > UINT32_MAX - (count - 1))) return fmi3Error;
    for (uint32_t i = 0; i < count; ++i) {
        const fmi3Status accessed = rmc_packet_run(instance, input, runs + first + i, refs, reals, flags);
        if (accessed > fmi3Warning) return accessed;
        if (accessed > status) status = accessed;
    }
    return status;
}

__attribute__((noinline)) static void rmc_advance_packet(void *instances, double current, double dt,
                                                         int *statuses, int count, unsigned lane,
                                                         const RmcFmi3PacketLane *packet,
                                                         const RmcFmi3PacketRun *runs,
                                                         const fmi3ValueReference *refs,
                                                         fmi3Float64 *reals, fmi3Boolean *flags) {
    ModelInstance *instance = (ModelInstance *)instances + lane;
    if (!packet || instance->logger || instance->environment) {
        statuses[lane] = fmi3Error;
        return;
    }
    const RmcFmi3PacketLane *ports = packet + lane;
    const fmi3Status written = rmc_packet_runs(instance, true, runs, ports->input_start,
        ports->input_count, refs, reals, flags, fmi3OK);
    if (written > fmi3Warning) {
        statuses[lane] = written;
        return;
    }
    rmc_step_lane(instances, current, dt, statuses, count, lane);
    const fmi3Status advanced = statuses[lane];
    if (advanced > fmi3Warning) return;
    statuses[lane] = rmc_packet_runs(instance, false, runs, ports->output_start,
        ports->output_count, refs, reals, flags, advanced > written ? advanced : written);
}

#ifdef RMC_CUDA_RETAIN_PACKET_STATUS
#define RMC_PACKET_ENTRY rmc_fmi3_packet_sequence_v1
#else
#define RMC_PACKET_ENTRY rmc_fmi3_packet_threads_v1
#endif

void RMC_PACKET_ENTRY(void *instances, double current, double dt, int *statuses, int count,
                      const RmcFmi3PacketLane *lanes, const RmcFmi3PacketRun *runs,
                      const fmi3ValueReference *refs, fmi3Float64 *reals, fmi3Boolean *flags) {
    const size_t lane = (size_t)__nvvm_read_ptx_sreg_ctaid_x() * __nvvm_read_ptx_sreg_ntid_x()
                      + __nvvm_read_ptx_sreg_tid_x();
    if (count <= 0 || lane >= (size_t)count || __nvvm_read_ptx_sreg_tid_y() || __nvvm_read_ptx_sreg_tid_z() ||
        __nvvm_read_ptx_sreg_ctaid_y() || __nvvm_read_ptx_sreg_ctaid_z()) return;
#ifdef RMC_CUDA_RETAIN_PACKET_STATUS
    const int prior = statuses[lane];
    if (prior > fmi3Warning) return;
#endif
    if (__nvvm_read_ptx_sreg_ntid_y() != 1 || __nvvm_read_ptx_sreg_ntid_z() != 1 ||
        __nvvm_read_ptx_sreg_nctaid_y() != 1 || __nvvm_read_ptx_sreg_nctaid_z() != 1) {
        statuses[lane] = fmi3Error;
        return;
    }
    rmc_advance_packet(instances, current, dt, statuses, count, (unsigned)lane, lanes, runs, refs, reals, flags);
#ifdef RMC_CUDA_RETAIN_PACKET_STATUS
    if (prior > statuses[lane]) statuses[lane] = prior;
#endif
}

#undef RMC_PACKET_ENTRY
