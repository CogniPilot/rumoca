#include <cuda.h>
#include "layout.h"
#include <algorithm>
#include <array>
#include <cassert>
#include <cstdio>
#include <cmath>
#include <chrono>
#include <cstdlib>
#include <string>
#include <vector>
#include <utility>

static void check(CUresult result, const char* operation) {
    if (result == CUDA_SUCCESS) return;
    const char* message = nullptr;
    cuGetErrorString(result, &message);
    std::fprintf(stderr, "%s: %s\n", operation, message);
    std::exit(1);
}
#define C(operation) check(operation, #operation)

int main(int argc, char** argv) {
    assert(argc == 7);
    constexpr int ticks = 24;
    constexpr int trials = 12;
    int worlds = std::atoi(argv[5]);
    int block = 32;
    int grid = (worlds + block - 1) / block;
    int ystride = y_stride, pstride = p_stride;
    double timestep = step_size;
    double initial_time = 0;
    std::string prefix = argv[2];
    C(cuInit(0));
    CUdevice device;
    C(cuDeviceGet(&device, 0));
    CUcontext context;
    C(cuCtxCreate(&context, 0, device));
    CUmodule model, actions;
    C(cuModuleLoad(&model, argv[1]));
    C(cuModuleLoad(&actions, argv[3]));
    auto function = [&](const char* suffix) {
        CUfunction value;
        C(cuModuleGetFunction(&value, model, (prefix + suffix).c_str()));
        return value;
    };
    CUfunction load = function("_load_starts_batch");
    CUfunction init = function("_initialize_batch");
    CUfunction tick = function("_clock_tick_batch");
    CUfunction set_actions;
    C(cuModuleGetFunction(&set_actions, actions, "set_actions"));
    // The typed functions keep their arrays in a per-world workspace, attached
    // once before any other kernel runs.
    CUdeviceptr workspace;
    C(cuMemAlloc(&workspace, typed_workspace_bytes * worlds));
    {
        void* args[] = {&workspace};
        C(cuLaunchKernel(function("_typed_workspace_attach"), 1, 1, 1, 1, 1, 1, 0, nullptr, args, nullptr));
        C(cuCtxSynchronize());
    }
    CUdeviceptr y, p, passes, status, dcommands;
    C(cuMemAlloc(&y, sizeof(double) * worlds * ystride));
    C(cuMemAlloc(&p, sizeof(double) * worlds * pstride));
    C(cuMemAlloc(&passes, sizeof(int) * worlds));
    C(cuMemAlloc(&status, sizeof(int) * worlds));
    std::array<float, ticks * 15> commands;
    FILE* input = std::fopen(argv[4], "rb");
    assert(input && std::fread(commands.data(), sizeof(float), commands.size(), input) == commands.size());
    std::fclose(input);
    C(cuMemAlloc(&dcommands, sizeof(commands)));
    C(cuMemcpyHtoD(dcommands, commands.data(), sizeof(commands)));
    CUstream stream;
    C(cuStreamCreate(&stream, CU_STREAM_DEFAULT));
    if constexpr (workspace_bytes_per_world > 0) {
        CUdeviceptr workspace;
        C(cuMemAlloc(&workspace, workspace_bytes_per_world * worlds));
        CUfunction attach = function("_typed_workspace_attach");
        void* attach_args[] = {&workspace};
        C(cuLaunchKernel(attach, 1, 1, 1, 1, 1, 1, 0, stream, attach_args, nullptr));
    }
    auto launch = [&](CUfunction entry, void** args) {
        C(cuLaunchKernel(entry, grid, 1, 1, block, 1, 1, 0, stream, args, nullptr));
    };
    auto reset = [&]() {
        void* load_args[] = { &y, &p, &ystride, &pstride, &worlds };
        void* init_args[] = { &initial_time, &y, &p, &status, &ystride, &pstride, &worlds };
        launch(load, load_args);
        launch(init, init_args);
        C(cuStreamSynchronize(stream));
    };
    reset();
    auto read_status = [&](CUdeviceptr address, bool initialization) {
        std::vector<int> values(worlds);
        C(cuMemcpyDtoH(values.data(), address, sizeof(int) * worlds));
        if (std::any_of(values.begin(), values.end(), [&](int value) {
            return initialization ? value != 0 : value < 0;
        })) std::abort();
    };
    read_status(status, true);
    FILE* trace = std::fopen(argv[6], "wb");
    assert(trace);
    auto advance = [&](int step) {
        double time = (step + 1) * timestep;
        void* action_args[] = { &p, &worlds, &dcommands, &step };
        void* tick_args[] = { &time, &y, &p, &passes, &ystride, &pstride, &worlds };
        launch(set_actions, action_args);
        launch(tick, tick_args);
    };
    for (int step = 0; step < ticks; ++step) {
        advance(step);
        C(cuStreamSynchronize(stream));
        read_status(passes, false);
        for (auto [slot, width] : {std::pair{position_slot, 22}, std::pair{velocity_slot, 21}}) {
            std::vector<double> observed(worlds * width);
            CUDA_MEMCPY2D copy{};
            copy.srcMemoryType = CU_MEMORYTYPE_DEVICE;
            copy.srcDevice = p + slot * sizeof(double);
            copy.srcPitch = pstride * sizeof(double);
            copy.dstMemoryType = CU_MEMORYTYPE_HOST;
            copy.dstHost = observed.data();
            copy.dstPitch = width * sizeof(double);
            copy.WidthInBytes = copy.dstPitch;
            copy.Height = worlds;
            C(cuMemcpy2D(&copy));
            for (int cell = 0; cell < width; ++cell) {
                const double value = observed[cell];
                for (int world = 1; world < worlds; ++world) {
                    if (observed[world * width + cell] != value) {
                        std::fprintf(stderr, "Trace differs in world %d at tick %d, slot %d\n",
                                     world, step, slot + cell);
                        return 1;
                    }
                }
                const float narrow = static_cast<float>(value);
                assert(std::isfinite(narrow) && std::fwrite(&narrow, sizeof(narrow), 1, trace) == 1);
            }
        }
    }
    std::fclose(trace);
    reset();
    C(cuStreamBeginCapture(stream, CU_STREAM_CAPTURE_MODE_GLOBAL));
    for (int step = 0; step < ticks; ++step) advance(step);
    CUgraph graph;
    CUgraphExec executable;
    C(cuStreamEndCapture(stream, &graph));
    C(cuGraphInstantiate(&executable, graph, 0));
    const auto warmup = std::chrono::steady_clock::now() + std::chrono::milliseconds(250);
    while (std::chrono::steady_clock::now() < warmup) {
        reset();
        C(cuGraphLaunch(executable, stream));
        C(cuStreamSynchronize(stream));
    }
    CUevent begin, end;
    C(cuEventCreate(&begin, 0));
    C(cuEventCreate(&end, 0));
    for (int trial = 0; trial < trials; ++trial) {
        reset();
        C(cuEventRecord(begin, stream));
        C(cuGraphLaunch(executable, stream));
        C(cuEventRecord(end, stream));
        C(cuEventSynchronize(end));
        float ms = 0;
        C(cuEventElapsedTime(&ms, begin, end));
        if (trial >= 2) std::printf("%d\t%.5f\n", trial, ms * 1000 / ticks);
    }
    C(cuCtxDestroy(context));
}
