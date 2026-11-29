#include "Probe_functions.h"
typedef threadData_t Kernel;

static int kernel_init(Kernel *kernel) {
    (void)kernel;
    MMC_INIT(0);
    return 1;
}

static double gap(Kernel *kernel, int box, const double *a) {
    if (box)
        return omc_BenchKernels_sphereBox(kernel, a[0], a[1], a[2], a[3], a[4],
                                           a[5], a[6], a[7], a[8], a[9]);
    return omc_BenchKernels_sphereSphere(kernel, a[0], a[1], a[2], a[3], a[4],
                                          a[5], a[6], a[7]);
}

static void kernel_free(Kernel *kernel) { (void)kernel; }
