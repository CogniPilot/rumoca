/* Hardware regression for TimedCrossing.mo. Link against the same FMU sources. */
#include <cuda.h>
#include <errno.h>
#include <math.h>
#include <stdio.h>
#include <stdint.h>
#include <stdlib.h>
#include <string.h>
#include "model.h"
#include "packet.h"
#include "resident.h"

#ifndef RMC_INLINE_KEEP
#error "Build the coupled fixture and all host units with -DRMC_FMI3_INLINE_FACTORS"
#endif
_Static_assert(sizeof(((ModelInstance*)0)->rmc_keep_d) > sizeof(double *),
               "the coupled test must transfer retained factors");

#define GPU(call) do { \
    CUresult result = (call); \
    if (result != CUDA_SUCCESS) { \
        const char *message = 0; \
        cuGetErrorString(result, &message); \
        fprintf(stderr, "%s: %s\n", #call, message); \
        exit(1); \
    } \
} while (0)

static void check_fmi(fmi3Status status) {
    if (status > fmi3Warning) {
        fprintf(stderr, "FMI status %d\n", status);
        exit(1);
    }
}

static void bind_global(CUmodule module, const char *name, const void *value, size_t size) {
    CUdeviceptr address;
    size_t exported;
    GPU(cuModuleGetGlobal(&address, &exported, module, name));
    if (size != exported) exit(2);
    GPU(cuMemcpyHtoD(address, value, size));
}

enum { N = 2 };
static const fmi3ValueReference port_refs[] = {1, 2, 3, 4, 7, 5, 6};

typedef struct {
    double rates[N][2];
    double observations[N][16];
    fmi3Boolean flags[N][2];
    fmi3Boolean observed_flags[N][2];
} TimedPorts;

static void verify_values(int lane, double start, double dt, const double *host,
                          const double *gpu, const double *expected, size_t count) {
    printf("lane %d t %.3f position %.9g ticks %.9g crossing %.9g\n",
           lane, start + dt, gpu[0], gpu[1], gpu[2]);
    for (size_t column = 0; column < count; ++column) {
        if (!isfinite(host[column]) || !isfinite(gpu[column]) ||
            fabs(gpu[column] - host[column]) > 1e-10 ||
            fabs(host[column] - expected[column]) > 1e-7) {
            fprintf(stderr, "column %zu expected %.12g CPU %.12g GPU %.12g\n",
                    column, expected[column], host[column], gpu[column]);
            exit(1);
        }
    }
}

enum ResidentMode { FixedPorts, LanePackets, WorkerPackets };

static void check_resident(CUfunction kernel, CUdeviceptr instances, CUdeviceptr results,
                           ModelInstance *const *cpu, enum ResidentMode mode, bool retain_packet_status) {
    const unsigned threads = mode == WorkerPackets ? 1 : 32;
    CUdeviceptr data, config, refs, device_runs = 0;
    TimedPorts ports = {.rates = {{1}, {2}}, .flags = {{true}, {false}}};
    GPU(cuMemAlloc(&data, sizeof ports));
    GPU(cuMemAlloc(&refs, sizeof port_refs));
    GPU(cuMemcpyHtoD(data, &ports, sizeof ports));
    GPU(cuMemcpyHtoD(refs, port_refs, sizeof port_refs));
    CUdeviceptr rates = data + offsetof(TimedPorts, rates);
    CUdeviceptr observations = data + offsetof(TimedPorts, observations);
    CUdeviceptr flags = data + offsetof(TimedPorts, flags);
    CUdeviceptr observed_flags = data + offsetof(TimedPorts, observed_flags);
    /* Reference 7 expands to twelve values. Keep it after the first three
       outputs in device memory. */
    const fmi3ValueReference *observed = port_refs + 1;
    const fmi3ValueReference *flag_refs = port_refs + 5;
    RmcFmi3CudaBuffers buffers = {
        .real_inputs = {(const void *)refs, (void *)rates, 1, 1, 0},
        .boolean_inputs = {(const void *)(refs + 5 * sizeof(*port_refs)), (void *)flags, 1, 1, 2},
        .real_outputs = {(const void *)(refs + sizeof(*port_refs)), (void *)observations, 4, 15, 16},
        .boolean_outputs = {(const void *)(refs + 6 * sizeof(*port_refs)), (void *)observed_flags, 1, 1, 2},
    };
    double start = 0, dt = .02;
    int count = N, status[N];
    void *args[] = {&instances, &start, &dt, &results, &count, &config,
                    &device_runs, &refs, &rates, &flags};
    GPU(cuMemsetD32(results, fmi3OK, N));
    if (mode != FixedPorts) {
        RmcFmi3PacketLane lanes[N];
        RmcFmi3PacketRun runs[4 * N];
        for (unsigned lane = 0; lane < N; ++lane) {
            const unsigned first = 4 * lane;
            lanes[lane] = (RmcFmi3PacketLane){first, 2, first + 2, 2};
            runs[first] = (RmcFmi3PacketRun){0, 1, 2 * lane, 0, 0};
            runs[first + 1] = (RmcFmi3PacketRun){5, 1, 2 * lane, 1, 1};
            runs[first + 2] = (RmcFmi3PacketRun){1, 4, 2 * N + 16 * lane, 15, 0};
            runs[first + 3] = (RmcFmi3PacketRun){6, 1, 2 * N + 2 * lane, 1, 1};
        }
        GPU(cuMemAlloc(&config, sizeof lanes));
        GPU(cuMemAlloc(&device_runs, sizeof runs));
        GPU(cuMemcpyHtoD(config, lanes, sizeof lanes));
        GPU(cuMemcpyHtoD(device_runs, runs, sizeof runs));
        // Reject an incorrectly sized input before advancing either lane.
        GPU(cuLaunchKernel(kernel, 1, 1, 1, threads, 1, 1, 0, NULL, args, NULL));
        GPU(cuMemcpyDtoH(status, results, sizeof status));
        for (int lane = 0; lane < N; ++lane) {
            if (status[lane] != fmi3Error) exit(1);
            runs[4 * lane].value_count = 1;
        }
        GPU(cuMemcpyHtoD(device_runs, runs, sizeof runs));
        if (mode == WorkerPackets) {
            /* Valid packets on an invalid grid must fail without advancing. */
            GPU(cuMemsetD32(results, fmi3OK, N));
            GPU(cuLaunchKernel(kernel, 1, 2, 1, threads, 1, 1, 0, NULL, args, NULL));
            GPU(cuMemcpyDtoH(status, results, sizeof status));
            for (int lane = 0; lane < N; ++lane) {
                if (status[lane] != fmi3Error) exit(1);
            }
        }
        if (retain_packet_status) {
            /* A valid packet cannot restart lanes that failed an earlier launch. */
            GPU(cuLaunchKernel(kernel, 1, 1, 1, threads, 1, 1, 0, NULL, args, NULL));
            GPU(cuMemcpyDtoH(status, results, sizeof status));
            for (int lane = 0; lane < N; ++lane)
                if (status[lane] != fmi3Error) exit(1);
        }
    } else {
        GPU(cuMemAlloc(&config, sizeof buffers));
        /* Repairing the invalid row stride only must leave failed lanes stopped. */
        for (int rejected = 0; rejected < 2; ++rejected) {
            buffers.real_inputs.lane_stride = rejected ? 2 : 0;
            GPU(cuMemcpyHtoD(config, &buffers, sizeof buffers));
            GPU(cuLaunchKernel(kernel, 1, 1, 1, 32, 1, 1, 0, NULL, args, NULL));
            GPU(cuMemcpyDtoH(status, results, sizeof status));
            for (int lane = 0; lane < N; ++lane) {
                if (status[lane] != fmi3Error) exit(1);
            }
        }
    }

    GPU(cuMemsetD32(results, fmi3OK, N));
    if (retain_packet_status) GPU(cuMemsetD32(results, fmi3Warning, 1));
    GPU(cuLaunchKernel(kernel, 1, 1, 1, threads, 1, 1, 0, NULL, args, NULL));
    /* Feed each lane's position back as its rate. Swap Boolean outputs to
       generate a distinct input for the next launch. No host read intervenes. */
    for (int lane = 0; lane < N; ++lane) {
        GPU(cuMemcpyDtoDAsync(rates + lane * sizeof ports.rates[0],
                            observations + lane * sizeof ports.observations[0],
                            sizeof(double), NULL));
        GPU(cuMemcpyDtoDAsync(flags + lane * sizeof ports.flags[0],
                            observed_flags + (1 - lane) * sizeof ports.observed_flags[0],
                            sizeof(fmi3Boolean), NULL));
    }
    start += dt;
    GPU(cuLaunchKernel(kernel, 1, 1, 1, threads, 1, 1, 0, NULL, args, NULL));
    GPU(cuMemcpyDtoH(status, results, sizeof status));
    if (retain_packet_status && (status[0] != fmi3Warning || status[1] != fmi3OK)) exit(1);
    GPU(cuMemcpyDtoH(&ports, data, sizeof ports));
    for (int lane = 0; lane < N; ++lane) {
        check_fmi(status[lane]);
        bool event = false, terminate = false, early = false;
        double last, first_position, host[15];
        fmi3Boolean flag = lane == 0, observed_flag;
        check_fmi(fmi3SetBoolean(cpu[lane], flag_refs, 1, &flag, 1));
        check_fmi(fmi3DoStep(cpu[lane], 0, dt, true, &event, &terminate, &early, &last));
        check_fmi(fmi3GetFloat64(cpu[lane], observed, 1, &first_position, 1));
        check_fmi(fmi3SetFloat64(cpu[lane], port_refs, 1, &first_position, 1));
        flag = !flag;
        check_fmi(fmi3SetBoolean(cpu[lane], flag_refs, 1, &flag, 1));
        check_fmi(fmi3DoStep(cpu[lane], start, dt, true, &event, &terminate, &early, &last));
        check_fmi(fmi3GetFloat64(cpu[lane], observed, 4, host, 15));
        check_fmi(fmi3GetBoolean(cpu[lane], flag_refs + 1, 1, &observed_flag, 1));
        double expected[15] = {(lane + 1) * dt * (1 + dt), 4, .011 / (lane + 1)};
        for (int column = 3; column < 15; ++column) expected[column] = (lane + 1) * dt;
        verify_values(lane, start, dt, host, ports.observations[lane], expected, 15);
        if (ports.observed_flags[lane][0] != flag || flag != observed_flag ||
            ports.observations[lane][15] != 0 || ports.observed_flags[lane][1]) exit(1);
    }
}

int main(int argc, char **argv) {
    if (argc != 3 && argc != 4) {
        fprintf(stderr, "Usage: check-timed ENSEMBLE.cubin INSTANTIATION_TOKEN [WORKSPACE_BYTES]\n");
        return 2;
    }
    int count = N;
    size_t stride = 64 * 1024;
    if (argc == 4) {
        char *end;
        errno = 0;
        unsigned long long bytes = strtoull(argv[3], &end, 10);
        if (argv[3][0] < '0' || argv[3][0] > '9' || *end || errno ||
            bytes < 256 || bytes % 256 || bytes > SIZE_MAX / N) {
            fprintf(stderr, "Workspace must be a lane stride of at least 256 bytes, aligned to 256\n");
            return 2;
        }
        stride = (size_t)bytes;
    }
    const fmi3ValueReference rate_ref = port_refs[0];
    const fmi3ValueReference *observed = port_refs + 1;
    ModelInstance *cpu[N], copy[N];
    CUdevice device;
    CUcontext context;
    CUmodule module;
    CUfunction step;
    CUdeviceptr arena, instances, results;
    GPU(cuInit(0));
    GPU(cuDeviceGet(&device, 0));
    GPU(cuCtxCreate_v2(&context, 0, device));
    GPU(cuModuleLoad(&module, argv[1]));
    const CUresult sequence_step = cuModuleGetFunction(&step, module, "rmc_fmi3_packet_sequence_v1");
    const bool retain_packet_status = sequence_step == CUDA_SUCCESS;
    if (!retain_packet_status && sequence_step != CUDA_ERROR_NOT_FOUND) GPU(sequence_step);
    enum ResidentMode mode = retain_packet_status ? LanePackets : WorkerPackets;
    CUresult resident_step = retain_packet_status ? sequence_step : cuModuleGetFunction(&step, module, "rmc_fmi3_packet_workers_v1");
    if (resident_step == CUDA_ERROR_NOT_FOUND) {
        mode = LanePackets;
        resident_step = cuModuleGetFunction(&step, module, "rmc_fmi3_packet_threads_v1");
    }
    if (resident_step == CUDA_ERROR_NOT_FOUND) {
        mode = FixedPorts;
        resident_step = cuModuleGetFunction(&step, module, "rmc_fmi3_step_resident_v1");
    }
    bool block_step = false;
    if (resident_step != CUDA_SUCCESS) {
        if (resident_step != CUDA_ERROR_NOT_FOUND) GPU(resident_step);
        CUresult lookup = cuModuleGetFunction(&step, module, "rmc_fmi3_step_block");
        block_step = lookup == CUDA_SUCCESS;
        if (!block_step) {
            if (lookup != CUDA_ERROR_NOT_FOUND) GPU(lookup);
            GPU(cuModuleGetFunction(&step, module, "rmc_fmi3_step"));
        }
    }
    CUdeviceptr token_address, size_address;
    size_t token_length, size_length;
    unsigned long long device_size;
    GPU(cuModuleGetGlobal(&size_address, &size_length, module, "rmc_fmi3_instance_bytes"));
    if (size_length != sizeof device_size) return 2;
    GPU(cuMemcpyDtoH(&device_size, size_address, sizeof device_size));
    if (device_size != sizeof(ModelInstance)) return 2;
    size_t model_workspace_bytes = 0;
#if defined(RMC_WORKSPACE_BYTES)
    unsigned long long device_workspace_bytes;
    GPU(cuModuleGetGlobal(&size_address, &size_length, module, "rmc_fmi3_workspace_bytes"));
    if (size_length != sizeof device_workspace_bytes) return 2;
    GPU(cuMemcpyDtoH(&device_workspace_bytes, size_address, sizeof device_workspace_bytes));
    if (device_workspace_bytes != RMC_WORKSPACE_BYTES) return 2;
    if (device_workspace_bytes > (SIZE_MAX - sizeof copy) / count) return 2;
    model_workspace_bytes = (size_t)device_workspace_bytes;
#endif

    GPU(cuModuleGetGlobal(&token_address, &token_length, module, "rmc_fmi3_token"));
    if (token_length != strlen(argv[2]) + 1) return 2;
    char *token = malloc(token_length);
    if (!token) return 2;
    GPU(cuMemcpyDtoH(token, token_address, token_length));
    if (memcmp(token, argv[2], token_length) != 0) return 2;
    free(token);
    CUdeviceptr workspace_address;
    CUresult workspace = cuModuleGetGlobal(&workspace_address, NULL, module, "rmc_scratch");
    if (workspace == CUDA_SUCCESS) {
        const size_t slots = mode == WorkerPackets ? 1 : (size_t)count;
        GPU(cuMemAlloc(&arena, slots * stride));
        GPU(cuMemsetD8(arena, 0, slots * stride));
        bind_global(module, "rmc_scratch", &arena, sizeof arena);
        bind_global(module, "rmc_stride", &stride, sizeof stride);
    } else if (workspace == CUDA_ERROR_NOT_FOUND) {
        if (argc == 4) {
            fprintf(stderr, "CUDA-local scratch uses the device stack. Omit WORKSPACE_BYTES.\n");
            return 2;
        }
        GPU(cuCtxSetLimit(CU_LIMIT_STACK_SIZE, 64 * 1024));
    } else {
        GPU(workspace);
    }
    CUdeviceptr lanes_address;
    CUresult grouped = cuModuleGetGlobal(&lanes_address, NULL, module, "rmc_group_lanes");
    if (grouped != CUDA_ERROR_NOT_FOUND) {
        GPU(grouped);
        const uint64_t lanes = count;
        bind_global(module, "rmc_group_lanes", &lanes, sizeof lanes);
    }
    GPU(cuMemAlloc(&instances, sizeof copy + (size_t)count * model_workspace_bytes));
    if (model_workspace_bytes)
        GPU(cuMemsetD8(instances + sizeof copy, 0, (size_t)count * model_workspace_bytes));
    GPU(cuMemAlloc(&results, sizeof(int) * count));
    for (int lane = 0; lane < count; ++lane) {
        cpu[lane] = fmi3InstantiateCoSimulation("clock", argv[2], NULL, false,
            false, false, false, NULL, 0, NULL, NULL, NULL);
        if (!cpu[lane]) return 2;
        check_fmi(fmi3EnterInitializationMode(cpu[lane], false, 0, 0, false, 0));
        double rate = lane + 1;
        check_fmi(fmi3SetFloat64(cpu[lane], &rate_ref, 1, &rate, 1));
        check_fmi(fmi3ExitInitializationMode(cpu[lane]));
        copy[lane] = *cpu[lane];
#if defined(RMC_WORKSPACE_BYTES)
        copy[lane].rmc_workspace = NULL;
#endif
        /* Start the GPU with no valid factor key. Its first step must build
           the factor locally; the CPU reference keeps its host cache. */
        memset(copy[lane].rmc_keep_s, 0, sizeof copy[lane].rmc_keep_s);
        memset(copy[lane].rmc_keep_d, 0xa5, sizeof copy[lane].rmc_keep_d);
    }
    if (resident_step == CUDA_SUCCESS) {
        GPU(cuMemcpyHtoD(instances, copy, sizeof copy));
        check_resident(step, instances, results, cpu, mode, retain_packet_status);
        for (int lane = 0; lane < count; ++lane) fmi3FreeInstance(cpu[lane]);
        GPU(cuCtxDestroy(context));
        return 0;
    }
    double dt = .02;
    double start = 0.0;
    /* Exercise a padded grid with storage only for the active worlds. */
    const unsigned blocks = block_step ? count + 1 : 1;
    const unsigned threads = block_step ? 33 : 32;
    void *args[] = {&instances, &start, &dt, &results, &count};
    /* A host-only environment must be rejected before any diagnostic can run. */
    copy[0].environment = &copy[0];
    GPU(cuMemcpyHtoD(instances, copy, sizeof copy));
    GPU(cuLaunchKernel(step, blocks, 1, 1, threads, 1, 1, 0, NULL, args, NULL));
    int rejected;
    GPU(cuMemcpyDtoH(&rejected, results, sizeof rejected));
    if (rejected != fmi3Error) return 2;
    copy[0].environment = NULL;
    GPU(cuMemcpyHtoD(instances, copy, sizeof copy));
    if (block_step) {
        GPU(cuMemsetD32(results, fmi3OK, count));
        GPU(cuLaunchKernel(step, count, 1, 1, 32, 1, 1, 0, NULL, args, NULL));
        int invalid_shape[N];
        GPU(cuMemcpyDtoH(invalid_shape, results, sizeof invalid_shape));
        for (int lane = 0; lane < count; ++lane)
            if (invalid_shape[lane] != fmi3Error) return 2;
    }
    for (int i = 0; i < 2; ++i) {
        if (i == 1 && workspace == CUDA_SUCCESS) {
            /* Both bindings must be visible to the next launch. */
            CUdeviceptr previous = arena;
            stride += 256;
            GPU(cuMemAlloc(&arena, count * stride));
            GPU(cuMemsetD8(arena, 0, count * stride));
            bind_global(module, "rmc_scratch", &arena, sizeof arena);
            bind_global(module, "rmc_stride", &stride, sizeof stride);
            GPU(cuMemFree(previous));
        }
        start = i * dt;
        GPU(cuLaunchKernel(step, blocks, 1, 1, threads, 1, 1, 0, NULL, args, NULL));
        int status[N];
        GPU(cuMemcpyDtoH(status, results, sizeof status));
        GPU(cuMemcpyDtoH(copy, instances, sizeof copy));
        for (int lane = 0; lane < count; ++lane) {
            bool event = false, terminate = false, early = false;
            double last, host[3], gpu[3];
            check_fmi(status[lane]);
            if (!copy[lane].rmc_keep_s[0]) {
                fprintf(stderr, "CUDA lane %d left the first factor key unbound\n", lane);
                return 1;
            }
            check_fmi(fmi3DoStep(cpu[lane], start, dt, true, &event, &terminate, &early, &last));
            check_fmi(fmi3GetFloat64(cpu[lane], observed, 3, host, 3));
            check_fmi(fmi3GetFloat64(&copy[lane], observed, 3, gpu, 3));
            double expected[] = {(lane + 1) * (start + dt), (i + 1) * 2, .011 / (lane + 1)};
            verify_values(lane, start, dt, host, gpu, expected, 3);
        }
    }
    for (int lane = 0; lane < count; ++lane) fmi3FreeInstance(cpu[lane]);
    GPU(cuCtxDestroy(context));
    return 0;
}
