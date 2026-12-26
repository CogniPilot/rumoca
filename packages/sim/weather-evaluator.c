// SPDX-License-Identifier: Apache-2.0
#include "Rumoca_Weather_Sample_ode.h"

enum { input_count = 10, output_count = 9 };
static double inputs[input_count], outputs[output_count];

__attribute__((export_name("weather_inputs"))) double *weather_inputs(void) { return inputs; }
__attribute__((export_name("weather_outputs"))) double *weather_outputs(void) { return outputs; }

__attribute__((export_name("weather_evaluate"))) int weather_evaluate(void)
{
    static const char *const in[input_count] = {
        "east", "north", "rain", "snow", "low", "middle", "high", "utc", "latitude", "longitude"};
    static const char *const out[output_count] = {
        "speed", "bearing", "snowMix", "precipitationGain", "cloudCover", "storm", "sunEast", "sunNorth", "sunUp"};
    double p[RUMOCA_RUMOCA_WEATHER_SAMPLE_P_LEN], y[RUMOCA_RUMOCA_WEATHER_SAMPLE_Y_LEN] = {0};
    for (int i = 0; i < input_count; ++i) {
        const int slot = Rumoca_Weather_Sample_p_slot(in[i]);
        if (slot < 0) return 1;
        p[slot] = inputs[i];
    }
    if (Rumoca_Weather_Sample_refresh_algebraics(0.0, y, p)) return 1;
    for (int i = 0; i < output_count; ++i) {
        const int slot = Rumoca_Weather_Sample_y_slot(out[i]);
        if (slot < 0) return 1;
        outputs[i] = y[slot];
    }
    return 0;
}
