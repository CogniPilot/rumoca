/* Host-only binary32 MatchedAD differential. Keep all words opaque to I/O. */
#include <float.h>
#include <stdint.h>
#include <stdio.h>
#include <string.h>
#include <MatchedAD.h>

int main(void) {
    MatchedADState state = {0};
    uint32_t input[8];
    if (sizeof(float) != 4 || FLT_RADIX != 2 || FLT_MANT_DIG != 24 ||
        FLT_MAX_EXP != 128 || sizeof state.x != 12 ||
        sizeof state.direction != 12 || sizeof state.seed != 8 ||
        sizeof state.y != 8 || sizeof state.J != 24 ||
        sizeof state.tangent != 8 || sizeof state.pullback != 12) {
        return 1;
    }
    MatchedAD_startup(&state);
    if (state.rumoca_galec_error_signal_status != 0u) {
        return 2;
    }
    /* Force the output initializer to overwrite both stale data and status. */
    state.rumoca_galec_error_signal_status = UINT32_MAX;
    memset(state.y, 1, sizeof state.y);
    memset(state.J, 1, sizeof state.J);
    memset(state.tangent, 1, sizeof state.tangent);
    memset(state.pullback, 1, sizeof state.pullback);
    MatchedAD_initialize_states_and_outputs(&state);
    const uint32_t zero[6] = {0};
    if (state.rumoca_galec_error_signal_status != 0u ||
        memcmp(state.y, zero, sizeof state.y) ||
        memcmp(state.J, zero, sizeof state.J) ||
        memcmp(state.tangent, zero, sizeof state.tangent) ||
        memcmp(state.pullback, zero, sizeof state.pullback)) {
        return 6;
    }
    for (;;) {
        size_t n = fread(input, 1u, sizeof input, stdin);
        if (n == 0u && feof(stdin) && !ferror(stdin)) {
            return fflush(stdout) == 0 ? 0 : 3;
        }
        if (n != sizeof input) {
            return 4;
        }
        memcpy(state.x, input, sizeof state.x);
        memcpy(state.direction, input + 3, sizeof state.direction);
        memcpy(state.seed, input + 6, sizeof state.seed);
        /* A stale nonzero public mask must never survive a successful call. */
        state.rumoca_galec_error_signal_status = UINT32_MAX;
        MatchedAD_dostep(&state);
        uint32_t output[14];
        memcpy(output, state.y, sizeof state.y);
        memcpy(output + 2, state.J, sizeof state.J);
        memcpy(output + 8, state.tangent, sizeof state.tangent);
        memcpy(output + 10, state.pullback, sizeof state.pullback);
        output[13] = state.rumoca_galec_error_signal_status;
        if (fwrite(output, sizeof output, 1u, stdout) != 1u) {
            return 5;
        }
    }
}
