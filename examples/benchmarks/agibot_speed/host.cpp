// SPDX-License-Identifier: Apache-2.0
// Build the serial checked CUDA owner as ordinary C++ for the CPU comparison
// and GPU initialization. The generated source supplies all physics.
#define __device__
#define __global__
#define __host__
#define __constant__
#define __launch_bounds__(...)
struct Dim { unsigned x, y, z; };
static constexpr Dim blockIdx{0, 0, 0};
static constexpr Dim threadIdx{0, 0, 0};
static constexpr Dim blockDim{1, 1, 1};
static constexpr Dim gridDim{1, 1, 1};

#include "AgibotVelocityTraining_ode.cu"
