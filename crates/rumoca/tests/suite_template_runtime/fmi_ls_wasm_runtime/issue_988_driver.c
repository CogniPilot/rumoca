#include "model.h"
#include <assert.h>
#include <math.h>

static void check_values(fmi3Instance instance, double time)
{
    fmi3ValueReference k = @K@;
    fmi3ValueReference x = @X@;
    fmi3Int64 values[2] = {0};
    fmi3Float64 state = NAN;
    assert(fmi3GetInt64(instance, &k, 1, values, 2) == fmi3OK);
    assert(values[0] == 19 && values[1] == -8);
    assert(fmi3GetFloat64(instance, &x, 1, &state, 1) == fmi3OK);
    assert(fabs(state - time) < 1e-10);
}

int main(void)
{
    fmi3Instance instance = fmi3InstantiateCoSimulation(
        "issue-988", "@TOKEN@", "", false, false, false, false, NULL, 0, NULL, NULL, NULL);
    assert(instance);
    assert(fmi3EnterInitializationMode(instance, false, 0.0, 0.0, true, 1.0) == fmi3OK);
    fmi3ValueReference id = @ID@;
    const fmi3Int64 values[2] = {19, -8};
    assert(fmi3SetInt64(instance, &id, 1, values, 2) == fmi3OK);
    assert(fmi3ExitInitializationMode(instance) == fmi3OK);
    check_values(instance, 0.0);
    fmi3Boolean event, terminated, early;
    fmi3Float64 last;
    assert(fmi3DoStep(instance, 0.0, 0.1, false, &event, &terminated, &early, &last) == fmi3OK);
    assert(!terminated && !early && fabs(last - 0.1) < 1e-10);
    check_values(instance, 0.1);
    fmi3FreeInstance(instance);
    return 0;
}
