/* Compiled in the same translation unit as the generated CUDA entry. */
#include "packet.h"

#ifdef RMC_WORLD_LANES
void rmc_lanes_follow(void);
void rmc_lanes_finish(void);
#endif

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
    rmc_cuda_bind_workspace(instances, (size_t)count, lane);
    const fmi3Status written = rmc_packet_runs(instance, true, runs, ports->input_start,
        ports->input_count, refs, reals, flags, fmi3OK);
    fmi3Status status = written;
    if (status <= fmi3Warning) {
        status = rmc_cuda_do_step(instance, current, dt);
        if (status <= fmi3Warning) {
            status = rmc_packet_runs(instance, false, runs, ports->output_start,
                ports->output_count, refs, reals, flags, status > written ? status : written);
        }
    }
    instance->rmc_workspace = NULL;
    statuses[lane] = status;
}

#ifdef RMC_CUDA_PACKET_WORKERS
#define RMC_PACKET_ENTRY rmc_fmi3_packet_workers_v1
#elif defined( RMC_CUDA_RETAIN_PACKET_STATUS)
#define RMC_PACKET_ENTRY rmc_fmi3_packet_sequence_v1
#else
#define RMC_PACKET_ENTRY rmc_fmi3_packet_threads_v1
#endif

void RMC_PACKET_ENTRY(void *instances, double current, double dt, int *statuses, int count,
                      const RmcFmi3PacketLane *lanes, const RmcFmi3PacketRun *runs,
                      const fmi3ValueReference *refs, fmi3Float64 *reals, fmi3Boolean *flags) {
    const size_t width = __nvvm_read_ptx_sreg_ntid_x();
    const size_t thread = (size_t)__nvvm_read_ptx_sreg_ctaid_x() * width + __nvvm_read_ptx_sreg_tid_x();
#ifdef RMC_WORLD_LANES
    /* A group of lanes owns one world: lane 0 runs the step, and every lane
       of the group evaluates the step's lane-scheduled expression programs. */
    const size_t worker = thread / RMC_WORLD_LANES;
    if (width % RMC_WORLD_LANES) return;
#elif defined(RMC_SPMD_LANES)
    /* EXPERIMENT: every lane of the group runs the world's whole step. */
    const size_t worker = thread / RMC_SPMD_LANES;
    if (width % RMC_SPMD_LANES) return;
#ifndef RMC_SPMD_BLOCK
#define RMC_SPMD_BLOCK 32
#endif
    extern __attribute__((address_space(3))) volatile unsigned rmc_spmd_inside[RMC_SPMD_BLOCK / RMC_SPMD_LANES];
    if (width > RMC_SPMD_BLOCK) return;
    rmc_spmd_inside[__nvvm_read_ptx_sreg_tid_x() / RMC_SPMD_LANES] = 0;
    __asm__ volatile("bar.warp.sync 0xffffffff;" ::: "memory");
#else
    const size_t worker = thread;
#ifdef RMC_SHARED_ARENA_DEVICE
    { extern void rmc_arena_init(void); rmc_arena_init(); }
#endif
#endif
    if (count <= 0 || worker >= (size_t)count || __nvvm_read_ptx_sreg_tid_y() || __nvvm_read_ptx_sreg_tid_z() ||
        __nvvm_read_ptx_sreg_ctaid_y() || __nvvm_read_ptx_sreg_ctaid_z()) return;
#ifdef RMC_WORLD_LANES
    if (thread % RMC_WORLD_LANES) {
        rmc_lanes_follow();
        return;
    }
#endif
    const bool valid = __nvvm_read_ptx_sreg_ntid_y() == 1 && __nvvm_read_ptx_sreg_ntid_z() == 1 &&
        __nvvm_read_ptx_sreg_nctaid_y() == 1 && __nvvm_read_ptx_sreg_nctaid_z() == 1;
#ifdef RMC_CUDA_PACKET_WORKERS
    const size_t workers = (size_t)__nvvm_read_ptx_sreg_nctaid_x() * width;
    /* Only the logical world changes between calls. The arena stays with
       this CUDA thread, and the solver releases its frames before returning. */
    for (size_t lane = worker; lane < (size_t)count; lane += workers) {
        if (valid) rmc_advance_packet(instances, current, dt, statuses, count, (unsigned)lane,
            lanes, runs, refs, reals, flags);
        else statuses[lane] = fmi3Error;
    }
#else
#ifdef RMC_CUDA_RETAIN_PACKET_STATUS
    const int prior = statuses[worker];
    if (prior <= fmi3Warning) {
#endif
    if (valid) rmc_advance_packet(instances, current, dt, statuses, count, (unsigned)worker,
        lanes, runs, refs, reals, flags);
    else statuses[worker] = fmi3Error;
#ifdef RMC_CUDA_RETAIN_PACKET_STATUS
    if (prior > statuses[worker]) statuses[worker] = prior;
    }
#endif
#ifdef RMC_WORLD_LANES
    rmc_lanes_finish();
#endif
#endif
}

#undef RMC_PACKET_ENTRY
