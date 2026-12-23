// SPDX-License-Identifier: Apache-2.0
#include "layout.h"
#include <algorithm>
#include <cmath>
#include <cstdlib>
#include <cstring>
#include <cstdio>
#include <dlfcn.h>
#include <stdexcept>
#include <string>
#include <time.h>
#include <vector>

#ifdef AGIBOT_CUDA
#include <cuda.h>
#endif

namespace {
constexpr int steps = 24;
constexpr int repetitions = 10;
constexpr double step = 0.005;

double cpu_time_us() {
    timespec time{};
    if (clock_gettime(CLOCK_THREAD_CPUTIME_ID, &time))
        throw std::runtime_error("cannot read the thread CPU clock");
    return time.tv_sec * 1.e6 + time.tv_nsec * 1.e-3;
}

using Refresh = void (*)(double, double*, const double*, int*, int, int, int);

template<class Function>
Function symbol(void* library, const char* name) {
    auto address = dlsym(library, name);
    if (!address) throw std::runtime_error(dlerror());
    return reinterpret_cast<Function>(address);
}

struct Plant {
    void* library;
    std::vector<double> p, initial, workspace;
    Refresh refresh;

    explicit Plant(const char* path)
        : library(dlopen(path, RTLD_NOW)), p(p_count), initial(y_count),
          workspace((workspace_bytes + sizeof(double) - 1) / sizeof(double)) {
        if (!library) throw std::runtime_error(dlerror());
        auto attach = symbol<void (*)(void*)>(library,
            "AgibotVelocityTraining_typed_workspace_attach");
        auto starts = symbol<void (*)(double*, double*, int, int, int)>(library,
            "AgibotVelocityTraining_load_starts_batch");
        auto initialize = symbol<void (*)(double,double*,double*,int*,int,int,int)>(library,
            "AgibotVelocityTraining_initialize_batch");
        refresh = symbol<Refresh>(library, "AgibotVelocityTraining_refresh_batch");
        attach(workspace.data());
        starts(initial.data(), p.data(), y_count, p_count, 1);
        int status = -1;
        initialize(0, initial.data(), p.data(), &status, y_count, p_count, 1);
        if (status) throw std::runtime_error("Modelica initialization failed");
        std::copy_n(initial.data() + reset_position, 58, initial.data() + position);
        std::fill_n(initial.data() + velocity, 57, 0.);
    }

    std::vector<double> run_host(double* elapsed) const {
        auto y = initial;
        int status = 0;
        const double start = cpu_time_us();
        for (int i = 0; i < steps && status == 0; ++i) {
            refresh(i*step, y.data(), p.data(), &status, y_count, p_count, 1);
            std::copy_n(y.data() + next_position, 58, y.data() + position);
            std::copy_n(y.data() + next_velocity, 57, y.data() + velocity);
        }
        if (status) throw std::runtime_error("CPU step failed");
        *elapsed = (cpu_time_us() - start) / steps;
        return y;
    }
};

#ifdef AGIBOT_CUDA
void check_cuda(CUresult status, const char* action) {
    if (status == CUDA_SUCCESS) return;
    const char* message = nullptr;
    cuGetErrorString(status, &message);
    throw std::runtime_error(std::string(action) + ": " + (message ? message : "CUDA driver failure"));
}

#define check(action) check_cuda((action), #action)

struct GpuReplay {
    CUcontext context{};
    CUstream stream{};
    CUmodule module{};
    CUdeviceptr y{}, p{}, status{}, workspace{};
    void* input_staging{};
    CUgraphExec executable{};
    CUgraphExec serial_reference{};
    CUevent start{}, end{};
    unsigned threads = 32;

    GpuReplay(const Plant& plant, const char* path, const std::string& mode) {
        CUdevice device;
        check(cuInit(0));
        check(cuDeviceGet(&device, 0));
        check(cuDevicePrimaryCtxRetain(&context, device));
        check(cuCtxSetCurrent(context));
        check(cuStreamCreate(&stream, CU_STREAM_NON_BLOCKING));
        check(cuModuleLoad(&module, path));
        check(cuMemAlloc(&y, sizeof(double)*y_count));
        check(cuMemAlloc(&p, sizeof(double)*p_count));
        check(cuMemAlloc(&status, sizeof(int)*steps));
        check(cuMemAlloc(&workspace, workspace_bytes));
        check(cuMemAllocHost(&input_staging, sizeof(double)*(y_count + p_count)));
        auto* initial = static_cast<double*>(input_staging);
        std::copy(plant.initial.begin(), plant.initial.end(), initial);
        std::copy(plant.p.begin(), plant.p.end(), initial + y_count);
        CUfunction attach, refresh;
        check(cuModuleGetFunction(&attach, module, "AgibotVelocityTraining_typed_workspace_attach"));
        std::vector<CUfunction> refresh_launches;
        if (mode == "--staged") {
            threads = 1;
            if (refresh_stage_count == 0) throw std::runtime_error("missing refresh stages");
            for (unsigned ordinal = 0; ordinal < refresh_stage_count; ++ordinal) {
                const auto name = "AgibotVelocityTraining_refresh_stage_" + std::to_string(ordinal);
                check(cuModuleGetFunction(&refresh, module, name.c_str()));
                refresh_launches.push_back(refresh);
            }
        } else {
            const CUresult cooperative = mode == "--serial" ? CUDA_ERROR_NOT_FOUND :
                cuModuleGetFunction(&refresh, module, "AgibotVelocityTraining_refresh_warp_batch");
            if (cooperative == CUDA_ERROR_NOT_FOUND) {
                threads = 1;
                check(cuModuleGetFunction(&refresh, module, "AgibotVelocityTraining_refresh_batch"));
            } else {
                check(cooperative);
            }
            refresh_launches.push_back(refresh);
        }
        void* init[] = {&workspace};
        check(cuLaunchKernel(attach,1,1,1,1,1,1,0,stream,init,nullptr));
        check(cuMemcpyHtoDAsync(p, initial + y_count, sizeof(double)*p_count, stream));
        check(cuStreamSynchronize(stream));
        executable = capture(refresh_launches, threads);
        if (mode == "--staged") {
            check(cuModuleGetFunction(&refresh, module, "AgibotVelocityTraining_refresh_batch"));
            serial_reference = capture({refresh}, 1);
        }
        check(cuEventCreate(&start, CU_EVENT_DEFAULT));
        check(cuEventCreate(&end, CU_EVENT_DEFAULT));
    }

    ~GpuReplay() {
        cuStreamSynchronize(stream);
        cuMemFreeHost(input_staging);
    }

    CUgraphExec capture(const std::vector<CUfunction>& launches, unsigned block_threads) {
        check(cuStreamBeginCapture(stream, CU_STREAM_CAPTURE_MODE_THREAD_LOCAL));
        int count = 1, y_pitch = y_count, p_pitch = p_count;
        for (int i = 0; i < steps; ++i) {
            double time = i*step;
            CUdeviceptr step_status = status + sizeof(int)*i;
            void* arguments[] = {&time,&y,&p,&step_status,&y_pitch,&p_pitch,&count};
            for (auto launch : launches) {
                check(cuLaunchKernel(launch,1,1,1,block_threads,1,1,0,stream,arguments,nullptr));
            }
            check(cuMemcpyDtoDAsync(y + sizeof(double)*position,
                y + sizeof(double)*next_position, sizeof(double)*58, stream));
            check(cuMemcpyDtoDAsync(y + sizeof(double)*velocity,
                y + sizeof(double)*next_velocity, sizeof(double)*57, stream));
        }
        CUgraph graph;
        check(cuStreamEndCapture(stream, &graph));
        CUgraphExec captured;
        check(cuGraphInstantiate(&captured, graph, 0));
        check(cuGraphDestroy(graph));
        return captured;
    }

    std::vector<double> run(double* elapsed, CUgraphExec reference = {}) {
        check(cuMemcpyHtoDAsync(y, input_staging, sizeof(double)*y_count, stream));
        check(cuEventRecord(start, stream));
        check(cuGraphLaunch(reference ? reference : executable, stream));
        check(cuEventRecord(end, stream));
        check(cuEventSynchronize(end));
        float milliseconds;
        check(cuEventElapsedTime(&milliseconds, start, end));
        *elapsed = milliseconds*1000. / steps;
        int result[steps];
        check(cuMemcpyDtoH(result, status, sizeof(result)));
        for (int value : result)
            if (value) throw std::runtime_error("CUDA step failed");
        std::vector<double> output(y_count);
        check(cuMemcpyDtoH(output.data(), y, sizeof(double)*y_count));
        return output;
    }
};
#endif

bool valid(const std::vector<double>& state) {
    return std::all_of(state.begin(), state.end(), [](double cell) {return std::isfinite(cell);});
}
}

int main(int argc, char** argv) {
    try {
#ifdef AGIBOT_CUDA
        const std::string mode = argc == 4 ? argv[3] : "";
        if (argc != 3 && !(argc == 4 && (mode == "--serial" || mode == "--staged")))
            throw std::runtime_error("expected host library, cubin and optional --serial or --staged");
#else
        if (argc != 2) throw std::runtime_error("expected host library");
#endif
        const Plant plant(argv[1]);
        double ignored;
        const auto expected = plant.run_host(&ignored);
        if (!valid(expected)) throw std::runtime_error("nonfinite CPU state");
#ifdef AGIBOT_CUDA
        GpuReplay gpu(plant, argv[2], mode);
        const auto baseline = gpu.serial_reference ? gpu.run(&ignored, gpu.serial_reference)
                                                   : std::vector<double>{};
#endif
        std::vector<double> samples;
        for (int i = 0; i < repetitions + 2; ++i) {
            double elapsed;
#ifdef AGIBOT_CUDA
            const auto state = gpu.run(&elapsed);
            const auto difference = std::mismatch(baseline.begin(), baseline.end(), state.begin(),
                [](const double& left, const double& right) {
                    return std::memcmp(&left, &right, sizeof(left)) == 0;
                });
            if (difference.first != baseline.end()) {
                std::fprintf(stderr, "CUDA coordinate %zu: ordinary %a, staged %a\n",
                    static_cast<size_t>(difference.first - baseline.begin()),
                    *difference.first, *difference.second);
                throw std::runtime_error("ordinary and staged CUDA states differ");
            }
            for (int cell = position; cell < velocity + 57; ++cell) {
                if (std::abs(state[cell] - expected[cell]) > 1e-9)
                    throw std::runtime_error("generated CPU and CUDA state differ");
            }
#else
            const auto state = plant.run_host(&elapsed);
#endif
            if (!valid(state)) throw std::runtime_error("nonfinite state");
            if (i >= 2) samples.push_back(elapsed);
        }
        unsigned threads = 1;
#ifdef AGIBOT_CUDA
        threads = gpu.threads;
#endif
        std::printf("{\"steps\":%d,\"threads_per_world\":%u,\"samples_us\":[", steps, threads);
        for (size_t i = 0; i < samples.size(); ++i)
            std::printf("%s%.9f", i == 0 ? "" : ",", samples[i]);
        std::puts("]}");
        return 0;
    } catch (const std::exception& error) {
        std::fprintf(stderr, "%s\n", error.what());
        return 1;
    }
}
