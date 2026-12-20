// SPDX-License-Identifier: Apache-2.0
#include <cuda.h>
#include <algorithm>
#include <array>
#include <cmath>
#include <cstdio>
#include <cstdlib>
#include <vector>

static void checked(CUresult result) {
  if (result == CUDA_SUCCESS) return;
  const char* message = nullptr;
  cuGetErrorString(result, &message);
  std::fprintf(stderr, "%s\n", message);
  std::exit(1);
}

struct Kernel {
  CUmodule module;
  CUfunction function;
  CUdeviceptr output;
};

static Kernel load(const char* file, const char* name, size_t bytes) {
  Kernel kernel{};
  checked(cuModuleLoad(&kernel.module, file));
  checked(cuModuleGetFunction(&kernel.function, kernel.module, name));
  checked(cuMemAlloc(&kernel.output, bytes));
  return kernel;
}

int main(int argc, char** argv) {
  if (argc != 4) return 2;
  constexpr int worlds = 16384;
  constexpr int iterations = 120;
  constexpr int repeats = 7;
  constexpr int block = 128;
  int count = worlds;
  int yStride = std::atoi(argv[3]);
  int outStride = 12;
  int pStride = 1;
  if (yStride < outStride) return 2;
  size_t outputBytes = worlds*outStride*sizeof(double);
  CUdevice device;
  CUcontext context;
  CUdeviceptr input, parameters;
  CUevent begin, end;
  checked(cuInit(0));
  checked(cuDeviceGet(&device, 0));
  checked(cuCtxCreate(&context, 0, device));
  checked(cuMemAlloc(&input, worlds*yStride*sizeof(double)));
  checked(cuMemAlloc(&parameters, worlds*pStride*sizeof(double)));
  checked(cuMemsetD8(parameters, 0, worlds*pStride*sizeof(double)));
  checked(cuEventCreate(&begin, CU_EVENT_DEFAULT));
  checked(cuEventCreate(&end, CU_EVENT_DEFAULT));

  std::vector<double> initial(worlds*yStride);
  for (int world = 0; world < worlds; ++world) {
    for (int state = 0; state < 12; ++state) {
      initial[world*yStride+state] = 0.002*((world*13+state*7)%101)-0.1;
    }
  }
  checked(cuMemcpyHtoD(input, initial.data(), initial.size()*sizeof(double)));
  std::array<Kernel,2> kernels{
    load(argv[1], "FloatingAdjointBench_Tangent_derivative_rhs_batch", outputBytes),
    load(argv[2], "FloatingAdjointBench_Ambient_derivative_rhs_batch", outputBytes)
  };

  auto launch = [&](Kernel& kernel) {
    double time = 0;
    void* args[] = {&time,&input,&parameters,&kernel.output,&yStride,&pStride,&outStride,&count};
    checked(cuLaunchKernel(kernel.function,worlds/block,1,1,block,1,1,0,nullptr,args,nullptr));
  };
  std::vector<double> tangent(worlds*outStride), ambient(worlds*outStride);
  for (auto& kernel : kernels) {
    for (int run = 0; run < 20; ++run) launch(kernel);
  }
  checked(cuMemcpyDtoH(tangent.data(),kernels[0].output,outputBytes));
  checked(cuMemcpyDtoH(ambient.data(),kernels[1].output,outputBytes));
  double error = 0.0;
  double magnitude = 0.0;
  for (size_t i = 0; i < tangent.size(); ++i) {
    if (!std::isfinite(tangent[i]) || !std::isfinite(ambient[i])) return 3;
    error = std::max(error,std::abs(tangent[i]-ambient[i]));
    magnitude = std::max(magnitude,std::abs(tangent[i]));
  }
  if (!(error < 1e-10 && magnitude > 0.1)) {
    std::fprintf(stderr,"Gradient mismatch %.12g, magnitude %.12g\n",error,magnitude);
    return 4;
  }
  std::array<std::vector<float>,2> samples;
  for (int trial = 0; trial < repeats; ++trial) {
    for (int offset = 0; offset < 2; ++offset) {
      const int model = (trial+offset)%2;
      checked(cuEventRecord(begin, nullptr));
      for (int run = 0; run < iterations; ++run) launch(kernels[model]);
      checked(cuEventRecord(end, nullptr));
      checked(cuEventSynchronize(end));
      float milliseconds;
      checked(cuEventElapsedTime(&milliseconds, begin, end));
      samples[model].push_back(milliseconds*1000/iterations);
      std::printf("Trial %d %s %.4f us\n",trial+1,model ? "ambient" : "tangent",samples[model].back());
    }
  }
  for (auto& model : samples) std::sort(model.begin(),model.end());
  const float tangentTime = samples[0][repeats/2];
  const float ambientTime = samples[1][repeats/2];
  std::printf("Max gradient difference %.12g\n",error);
  std::printf("Tangent %.4f us, ambient %.4f us, speed ratio %.4fx\n",
    tangentTime,ambientTime,ambientTime/tangentTime);
  checked(cuCtxDestroy(context));
}
