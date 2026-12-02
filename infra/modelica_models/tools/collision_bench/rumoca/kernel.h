#include <math.h>
#include <string.h>
#include "fmi3Functions.h"
#include "query_refs.h"

typedef struct { fmi3Instance pair[2]; } Kernel;

static int initialize_pair(fmi3Instance *k, int box) {
    *k = fmi3InstantiateModelExchange("gap", query_token, NULL,
                                    fmi3False, fmi3False, NULL, NULL);
    const double data[11] = {0, 0, 0, 1, 0, 0, 0, 1, 1, 1, box};
    if (!*k || fmi3SetFloat64(*k, &input_ref, 1, data, 11) != fmi3OK ||
        fmi3EnterInitializationMode(*k, fmi3False, 0, 0, fmi3False, 0) != fmi3OK ||
        fmi3ExitInitializationMode(*k) != fmi3OK) return 0;
    fmi3Boolean again = fmi3True, terminate, nominals, states, scheduled;
    fmi3Float64 next;
    while (again) {
        if (fmi3UpdateDiscreteStates(*k, &again, &terminate, &nominals, &states, &scheduled, &next) != fmi3OK ||
            terminate) return 0;
    }
    return fmi3EnterContinuousTimeMode(*k) == fmi3OK;
}

static int kernel_init(Kernel *k) {
    return initialize_pair(&k->pair[0], 0) && initialize_pair(&k->pair[1], 1);
}

static double gap(Kernel *k, int box, const double *a) {
    fmi3Float64 data[11], result;
    memcpy(data, a, 10 * sizeof(*a));
    data[10] = box;
    if (fmi3SetFloat64(k->pair[box], &input_ref, 1, data, 11) != fmi3OK ||
        fmi3GetFloat64(k->pair[box], &output_ref, 1, &result, 1) != fmi3OK) return NAN;
    return result;
}

static void kernel_free(Kernel *k) {
    fmi3FreeInstance(k->pair[0]);
    fmi3FreeInstance(k->pair[1]);
}
