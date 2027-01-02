/* Independent C99 implementation of the two fixed-parameter load models. */
#include <math.h>
void step(const float *x, float *y) {
#if WIDTH == 4
    float sum = 0.35f;
    for (int i = 0; i < 4; ++i) {
        const float a = fabsf(x[i]);
        const float b = a > 1.0f ? 1.0f : a;
        sum += 13.0f * (b * b * b);
    }
    *y = sum;
#else
    const float q = x[0] < 0.0f ? 0.0f : x[0] > 1.0f ? 1.0f : x[0];
    const float r = 1.0f - q;
    const float r3 = r * r * r;
    const float r6 = r3 * r3;
    const float q3 = q * q * q;
    const float cell = 3.25f + 0.34f * (1.0f - r6*r6*r6) + 0.36f*q + 0.25f*(q3*q3);
    const float ohms = 0.028f * (1.0f + 0.85f*r3);
    const float volts = 4.0f*cell - ohms*(x[1] < 0.0f ? 0.0f : x[1]);
    *y = volts < 0.0f ? 0.0f : volts;
#endif
}
