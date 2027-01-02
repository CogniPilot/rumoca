#include <assert.h>
#include <math.h>
#include <stdlib.h>
#include "model.h"

#ifdef TEST_FMI2
#include "fmi2Functions.h"
typedef fmi2ValueReference Ref;
typedef fmi2Component Handle;
static int refuse_allocation;
static size_t outstanding;
static void* allocate(size_t n, size_t bytes) {
    if (refuse_allocation) return NULL;
    void* data = calloc(n,bytes);
    if (data) ++outstanding;
    return data;
}
static void release(void* data) {
    if (data) { assert(outstanding); --outstanding; }
    free(data);
}
static void log_message(fmi2ComponentEnvironment env, fmi2String name, fmi2Status status,
                        fmi2String category, fmi2String message, ...) {
    (void)env; (void)name; (void)status; (void)category; (void)message;
}
#define EVENT fmi2EnterEventMode
static void continuous(Handle m) {
    fmi2EventInfo info;
    do { assert(!fmi2NewDiscreteStates(m, &info) && !info.terminateSimulation); }
    while (info.newDiscreteStatesNeeded);
    assert(!fmi2EnterContinuousTimeMode(m));
}
static Handle start(void) {
    fmi2CallbackFunctions f = {0};
    f.logger = log_message; f.allocateMemory = allocate; f.freeMemory = release;
    Handle m = fmi2Instantiate("mixed", fmi2ModelExchange, "@TOKEN@", "file:///tmp/", &f, 0, 0);
    assert(m && !fmi2SetupExperiment(m, 0, 0, 0, 0, 0));
    assert(!fmi2EnterInitializationMode(m) && !fmi2ExitInitializationMode(m));
    continuous(m);
    return m;
}
#define SET_TIME fmi2SetTime
#define SET_STATES fmi2SetContinuousStates
#define GET(m,vr,n,out) fmi2GetReal(m,vr,n,out)
#define FREE fmi2FreeInstance
#else
#include "fmi3Functions.h"
typedef fmi3ValueReference Ref;
typedef fmi3Instance Handle;
#define EVENT fmi3EnterEventMode
static void continuous(Handle m) {
    fmi3Boolean more, stop, nom, states, next;
    double t;
    do { assert(!fmi3UpdateDiscreteStates(m, &more, &stop, &nom, &states, &next, &t) && !stop); }
    while (more);
    assert(!fmi3EnterContinuousTimeMode(m));
}
static Handle start(void) {
    Handle m = fmi3InstantiateModelExchange("mixed", "@TOKEN@", NULL, 0, 0, NULL, NULL);
    assert(m && !fmi3EnterInitializationMode(m, 0, 0, 0, 0, 0));
    assert(!fmi3ExitInitializationMode(m));
    continuous(m);
    return m;
}
#define SET_TIME fmi3SetTime
#define SET_STATES fmi3SetContinuousStates
#define GET(m,vr,n,out) fmi3GetFloat64(m,vr,n,out,n)
#define FREE fmi3FreeInstance
#endif

/* Strictly increasing on the real line. The independent positive root is
   bracketed by zero and x+t for every trial in this driver. */
static double expected_z(double rhs) {
    double lo = 0.0, hi = rhs;
    for (int i=0; i<60; ++i) {
        double mid = (lo + hi) * 0.5;
        if (mid + 0.01*mid*mid*mid < rhs) lo = mid; else hi = mid;
    }
    return (lo + hi) * 0.5;
}

int main(void) {
    Handle m = start();
    Ref order[] = {@D@, @DX@, @Z@, @D@, @X@, @T@};
    for (int trial=0; trial<2; ++trial) {
        if (trial) { assert(!EVENT(m)); continuous(m); }
        double t = trial ? 0.002 : 0.001, x = trial ? 0.75 : 1.25;
        assert(!SET_TIME(m,t) && !SET_STATES(m,&x,1));
        double z = expected_z(x+t);
        double oracle[] = {2*z,-z/(1-t),z,2*z,x,t};
        for (size_t shift=0; shift<6; ++shift) {
            Ref refs[33]; double result[33];
            for (size_t k=0; k<33; ++k) refs[k] = order[(k+shift)%6];
            const size_t sizes[] = {1,2,6,33};
            for (size_t j=0; j<4; ++j) {
                size_t n = sizes[j];
                assert(!GET(m,refs,n,result));
                for (size_t k=0; k<n; ++k) assert(fabs(result[k]-oracle[(k+shift)%6]) < 1e-9);
            }
        }
    }
    /* A late failure must not publish the earlier, valid output. */
    assert(!SET_TIME(m,1.0));
    Ref singular[] = {@D@,@DX@};
    double pair[] = {-7,-8};
    assert(GET(m,singular,2,pair) != 0);
    assert(pair[0] == -7 && pair[1] == -8);
    FREE(m);
#ifdef TEST_FMI2
    assert(!outstanding);
    m = start();
    Ref large[33]; double scratch[33];
    for (size_t i=0; i<33; ++i) { large[i] = @D@; scratch[i] = -1; }
    refuse_allocation = 1;
    assert(!GET(m,large,33,scratch)); /* A stable observation borrows storage. */
    assert(!GET(m,singular,2,pair)); /* Short mixed reads use inline storage. */
    large[32] = @DX@;
    for (size_t i=0; i<33; ++i) scratch[i] = -1;
    assert(GET(m,large,33,scratch) != 0);
    for (size_t i=0; i<33; ++i) assert(scratch[i] == -1);
    refuse_allocation = 0;
    FREE(m);
    assert(!outstanding);
#endif
    m = start();
    Ref bad[] = {@D@,@DX@,999};
    double out[3] = {-7,-8,-9};
    assert(GET(m,bad,3,out) != 0);
    assert(out[0] == -7 && out[1] == -8 && out[2] == -9);
    FREE(m);
    return 0;
}
