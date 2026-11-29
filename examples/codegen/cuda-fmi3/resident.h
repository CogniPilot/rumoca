#ifndef RMC_FMI3_CUDA_RESIDENT_H
#define RMC_FMI3_CUDA_RESIDENT_H

#include <stddef.h>
#include "fmi3PlatformTypes.h"

typedef struct {
    const fmi3ValueReference *references;
    void *values;
    size_t reference_count;
    size_t value_count;
    size_t lane_stride;
} RmcFmi3CudaPort;

typedef struct {
    RmcFmi3CudaPort real_inputs;
    RmcFmi3CudaPort boolean_inputs;
    RmcFmi3CudaPort real_outputs;
    RmcFmi3CudaPort boolean_outputs;
} RmcFmi3CudaBuffers;

#ifdef __cplusplus
static_assert(sizeof(RmcFmi3CudaPort) == 40 && sizeof(RmcFmi3CudaBuffers) == 160,
              "resident CUDA ABI requires 64-bit pointers and sizes");
#else
_Static_assert(sizeof(RmcFmi3CudaPort) == 40 && sizeof(RmcFmi3CudaBuffers) == 160,
               "resident CUDA ABI requires 64-bit pointers and sizes");
#endif

#endif
