#include <cuda.h>
#include <algorithm>
#include <array>
#include <cassert>
#include <chrono>
#include <cstdio>
#include <cstdlib>
#include <cstring>
#include <string>
#include <vector>

static void check(CUresult result, const char* operation) {
    if (result == CUDA_SUCCESS) return;
    const char* message = nullptr;
    cuGetErrorString(result, &message);
    std::fprintf(stderr, "%s: %s\n", operation, message);
    std::exit(1);
}
#define C(operation) check(operation, #operation)
extern "C" CUresult CUDAAPI cuProfilerStart();
extern "C" CUresult CUDAAPI cuProfilerStop();

int main(int argc, char** argv) {
    if (argc != 7) {
        std::fprintf(stderr, "Usage: %s CUBIN MODEL COMMANDS WORLDS FULL_TRACE STATE_TRACE\n", argv[0]);
        return 2;
    }
    const int ticks = 24;
    const int trials = 10;
    int worlds = std::atoi(argv[4]);
    double initial_time = 0;
    const std::string prefix = argv[2];
    C(cuInit(0));
    CUdevice device;
    C(cuDeviceGet(&device, 0));
    CUcontext context;
    C(cuCtxCreate(&context, 0, device));
    CUmodule module;
    C(cuModuleLoad(&module, argv[1]));
    CUdeviceptr abi_symbol;
    size_t bytes;
    std::array<int, 4> abi;
    C(cuModuleGetGlobal(&abi_symbol, &bytes, module, "rmc_replay_abi"));
    assert(bytes == sizeof(abi));
    C(cuMemcpyDtoH(abi.data(), abi_symbol, bytes));
    int ystride = abi[0];
    int pstride = abi[1];
    const int first_output = abi[2];
    const int contacts_slot = abi[3];
    assert(worlds > 0 && ystride > 0 && first_output >= 0 && pstride >= first_output + 64);
    assert(contacts_slot >= 0 && contacts_slot < pstride);
    auto function = [&](const char* suffix) {
        CUfunction value;
        C(cuModuleGetFunction(&value, module, (prefix + suffix).c_str()));
        return value;
    };
    CUfunction load = function("_load_starts_batch");
    CUfunction init = function("_initialize_batch");
    CUfunction tick = function("_clock_tick_batch");
    CUfunction sequence = function("_clock_sequence_batch");
    CUfunction set_actions = function("_set_replay_actions");
    CUdeviceptr stride_symbol, tasks_symbol, tasks;
    unsigned long long stride;
    C(cuModuleGetGlobal(&stride_symbol, &bytes, module, "rmc_trial_pose_stride"));
    assert(bytes == sizeof(stride));
    C(cuMemcpyDtoH(&stride, stride_symbol, bytes));
    C(cuModuleGetGlobal(&tasks_symbol, &bytes, module, "rmc_trial_pose_tasks"));
    assert(bytes == sizeof(tasks));
    C(cuMemAlloc(&tasks, worlds * stride));
    C(cuMemcpyHtoD(tasks_symbol, &tasks, bytes));

    CUdeviceptr y, p, status, dcommands;
    C(cuMemAlloc(&y, sizeof(double) * worlds * ystride));
    C(cuMemAlloc(&p, sizeof(double) * worlds * pstride));
    C(cuMemAlloc(&status, sizeof(int) * worlds));
    std::vector<float> commands(ticks * 15);
    FILE* input = std::fopen(argv[3], "rb");
    assert(input && std::fread(commands.data(), sizeof(float), commands.size(), input) == commands.size());
    std::fclose(input);
    std::vector<double> batch(ticks * worlds * 15);
    for (int i = 0; i < ticks; ++i)
        for (int w = 0; w < worlds; ++w)
            std::copy_n(commands.data() + i * 15, 15, batch.data() + (i * worlds + w) * 15);
    C(cuMemAlloc(&dcommands, batch.size() * sizeof(double)));
    C(cuMemcpyHtoD(dcommands, batch.data(), batch.size() * sizeof(double)));
    CUstream stream;
    C(cuStreamCreate(&stream, CU_STREAM_DEFAULT));
    std::vector<int> result(worlds);
    auto check_status = [&](int expected) {
        C(cuMemcpyDtoH(result.data(), status, sizeof(int) * worlds));
        const auto bad = std::find_if(result.begin(), result.end(), [=](int value) { return value != expected; });
        if (bad != result.end()) {
            std::fprintf(stderr, "world %td returned %d, expected %d\n", bad - result.begin(), *bad, expected);
            std::exit(1);
        }
    };
    auto reset = [&]() {
        int grid = (worlds + 31) / 32;
        void* load_args[] = { &y, &p, &ystride, &pstride, &worlds };
        void* init_args[] = { &initial_time, &y, &p, &status, &ystride, &pstride, &worlds };
        C(cuLaunchKernel(load, grid, 1, 1, 32, 1, 1, 0, stream, load_args, nullptr));
        C(cuLaunchKernel(init, grid, 1, 1, 32, 1, 1, 0, stream, init_args, nullptr));
        C(cuMemsetD8Async(tasks, 0, worlds * stride, stream));
        C(cuStreamSynchronize(stream));
        check_status(0);
    };
    auto launch = [&](int count, int start) {
        CUdeviceptr action = dcommands + start * worlds * 15 * sizeof(double);
        void* args[] = { &p, &pstride, &action, &count, &worlds, &status };
        C(cuLaunchKernel(sequence, worlds, 1, 1, 32, 1, 1, 0, stream, args, nullptr));
    };
    auto set_tick_actions = [&](int step, int count) {
        CUdeviceptr action = dcommands + step * worlds * 15 * sizeof(double);
        void* action_args[] = { &p, &pstride, &action, &count };
        C(cuLaunchKernel(set_actions, (count + 31) / 32, 1, 1, 32, 1, 1, 0, stream, action_args, nullptr));
    };
    auto clock_tick = [&](int step, int count) {
        double time = (step + 1) * 0.005;
        void* tick_args[] = { &time, &y, &p, &status, &ystride, &pstride, &count };
        C(cuLaunchKernel(tick, count, 1, 1, 32, 1, 1, 0, stream, tick_args, nullptr));
        C(cuStreamSynchronize(stream));
    };
    reset();
    const double active_contact = 1.0;
    C(cuMemcpyHtoD(p + contacts_slot * sizeof(double), &active_contact, sizeof(active_contact)));
    std::vector<double> before(pstride), after(pstride);
    C(cuMemcpyDtoH(before.data(), p, sizeof(double) * pstride));
    clock_tick(0, 1);
    C(cuMemcpyDtoH(result.data(), status, sizeof(int)));
    C(cuMemcpyDtoH(after.data(), p, sizeof(double) * pstride));
    assert(result[0] == -1);
    assert(std::memcmp(before.data(), after.data(), sizeof(double) * pstride) == 0);
    CUevent begin, end;
    C(cuEventCreate(&begin, 0));
    C(cuEventCreate(&end, 0));
    auto warmup_end = std::chrono::steady_clock::now() + std::chrono::milliseconds(250);
    do {
        reset();
        launch(ticks, 0);
        C(cuStreamSynchronize(stream));
    } while (std::chrono::steady_clock::now() < warmup_end);
    if (std::getenv("RUMOCA_PROFILE")) {
        reset();
        C(cuProfilerStart());
        launch(ticks, 0);
        C(cuStreamSynchronize(stream));
        C(cuProfilerStop());
        return 0;
    }
    for (int trial = 0; trial < trials; ++trial) {
        reset();
        C(cuEventRecord(begin, stream));
        launch(ticks, 0);
        C(cuEventRecord(end, stream));
        C(cuEventSynchronize(end));
        check_status(0);
        float ms;
        C(cuEventElapsedTime(&ms, begin, end));
        std::printf("%d\t%.5f\n", trial, ms * 1000 / ticks);
    }
    std::array<double, 64> final_state;
    C(cuMemcpyDtoH(final_state.data(), p + first_output * sizeof(double), sizeof(final_state)));
    reset();
    FILE* output = std::fopen(argv[5], "wb");
    FILE* state_output = std::fopen(argv[6], "wb");
    assert(output && state_output);
    std::vector<double> all_slots(worlds * pstride);
    for (int step = 0; step < ticks; ++step) {
        set_tick_actions(step, worlds);
        clock_tick(step, worlds);
        check_status(1);
        C(cuMemcpyDtoH(all_slots.data(), p, sizeof(double) * all_slots.size()));
        for (int world = 1; world < worlds; ++world)
            assert(std::memcmp(all_slots.data() + first_output, all_slots.data() + world * pstride + first_output,
                               sizeof(final_state)) == 0);
        if (step + 1 == ticks)
            assert(std::memcmp(final_state.data(), all_slots.data() + first_output, sizeof(final_state)) == 0);
        for (int i = 0; i < 64; ++i) {
            float value = static_cast<float>(all_slots[first_output + i]);
            assert(std::fwrite(&value, sizeof(value), 1, output) == 1);
            if (i < 43) assert(std::fwrite(&value, sizeof(value), 1, state_output) == 1);
        }
    }
    std::fclose(output);
    std::fclose(state_output);
    C(cuCtxDestroy(context));
}
