/* Test-only interface for the pinned parity.c input stream. The column-major
 * copies belong to the host driver, outside the measured call and target ELF. */
#include <stdint.h>

typedef struct {
    float A[15][15], G[15][12], Q[12][12], dt, samplePeriod, P[15][15];
    uint32_t rumoca_galec_error_signal_status;
} DiscreteProcessCovarianceState;

static float a[225], g[180], q[144], p[225];

#ifdef CASADI
static const float *arguments[ARG_COUNT];
static float *results[RESULT_COUNT];
#if WORK_COUNT > 0
static float work[WORK_COUNT];
#else
static float *const work = 0;
#endif
#if INTEGER_COUNT != 0
#error "unexpected CasADi integer workspace"
#endif
#elif defined(LOOP)
static float work[6][225];
extern void loop_dpc(const float *, const float *, const float *, float, float *, float [6][225]);
#else
extern void symforce_dpc(const float *, const float *, const float *, float, float *);
#endif

static void DiscreteProcessCovariance_startup(DiscreteProcessCovarianceState *block) {
    for (int i = 0; i < 15; ++i) {
        for (int j = 0; j < 15; ++j) {
            a[j * 15 + i] = block->A[i][j];
            if (j < 12) {
                g[j * 15 + i] = block->G[i][j];
                if (i < 12) {
                    q[j * 12 + i] = block->Q[i][j];
                }
            }
        }
    }
#ifdef CASADI
    arguments[0] = a;
    arguments[1] = g;
    arguments[2] = q;
    arguments[3] = &block->dt;
    results[0] = p;
#endif
}

static void DiscreteProcessCovariance_dostep(DiscreteProcessCovarianceState *block) {
#ifdef CASADI
    block->rumoca_galec_error_signal_status = CASADI(arguments, results, 0, work, 0);
#elif defined(LOOP)
    loop_dpc(a, g, q, block->dt, p, work);
#else
    symforce_dpc(a, g, q, block->dt, p);
#endif
}

static void collect(DiscreteProcessCovarianceState *block) {
    for (int i = 0; i < 15; ++i) {
        for (int j = 0; j < 15; ++j) {
            block->P[i][j] = p[j * 15 + i];
        }
    }
}
