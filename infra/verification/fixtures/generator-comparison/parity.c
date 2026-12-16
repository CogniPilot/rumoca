/* Binary32 parity driver for GeneratorComparison.DiscreteProcessCovariance.
 *
 * Feeds the generated block 64 fixed input sets from a linear congruential
 * generator and writes every output element's raw bytes to stdout, in order.
 * The gate hashes those bytes; the same inputs given to the CasADi 3.7.2 MX
 * code for the same equations produce the same bytes. Changing anything here
 * changes the pinned inputs, so the pinned digests must change with it. */
#include <stdint.h>
#include <stdio.h>
#include <string.h>
#include "GeneratorComparison_DiscreteProcessCovariance.h"

static uint32_t seed = 12345u;

static float uniform(void) {
    seed = seed * 1664525u + 1013904223u;
    return ((float)(seed >> 8) / 16777216.0f) * 2.0f - 1.0f;
}

int main(void) {
    static DiscreteProcessCovarianceState block;
    for (int run = 0; run < 64; ++run) {
        memset(&block, 0, sizeof block);
        for (int i = 0; i < 15; ++i) {
            for (int j = 0; j < 15; ++j) {
                block.A[i][j] = 0.5f * uniform();
            }
        }
        for (int i = 0; i < 15; ++i) {
            for (int j = 0; j < 12; ++j) {
                block.G[i][j] = uniform();
            }
        }
        for (int i = 0; i < 12; ++i) {
            for (int j = 0; j < 12; ++j) {
                block.Q[i][j] = (i == j) ? 0.1f + 0.05f * (uniform() + 1.0f) : 0.0f;
            }
        }
        block.dt = 0.01f;
        block.samplePeriod = 0.01f;
        DiscreteProcessCovariance_startup(&block);
        DiscreteProcessCovariance_dostep(&block);
        if (block.rumoca_galec_error_signal_status != 0u) {
            fprintf(stderr, "run %d raised status %u\n", run, (unsigned)block.rumoca_galec_error_signal_status);
            return 1;
        }
        if (fwrite(block.P, sizeof block.P, 1, stdout) != 1) {
            return 1;
        }
    }
    return 0;
}
