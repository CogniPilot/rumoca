/* Independent, fixed-bound C99 implementation of the pinned equations.
 * Column-major buffers, caller-supplied scratch (six 15 x 15 matrices).
 * Preserve the source order, including scaling the square before multiplying. */
static void product(const float *a, const float *b, float *out,
                    int inner, int columns, int transpose_b) {
    for (int j = 0; j < columns; ++j) {
        for (int i = 0; i < 15; ++i) {
            float sum = 0.0f;
            for (int k = 0; k < inner; ++k) {
                sum += a[i + 15 * k] * b[transpose_b ? j + columns * k : k + inner * j];
            }
            out[i + 15 * j] = sum;
        }
    }
}

static void transform(const float *t, const float *q, float *out, int n, float *tmp) {
    product(t, q, tmp, n, n, 0);
    product(tmp, t, out, n, 15, 1);
}

static void transition(const float *a, float dt, float *t,
                       float *scaled, float *square, float *third) {
    for (int k = 0; k < 225; ++k) {
        scaled[k] = a[k] * dt;
    }
    product(scaled, scaled, square, 15, 15, 0);
    for (int k = 0; k < 225; ++k) {
        t[k] = ((k % 16 == 0) ? 1.0f : 0.0f) + scaled[k] + 0.5f * square[k];
        square[k] *= 1.0f / 6.0f;
    }
    product(square, scaled, third, 15, 15, 0);
    for (int k = 0; k < 225; ++k) {
        t[k] += third[k];
    }
}

void loop_dpc(const float *a, const float *g, const float *q, float dt,
              float *p, float work[6][225]) {
    float *noise = work[0], *t = work[1], *half = work[2], *full = work[3];
    transform(g, q, noise, 12, work[4]);
    transition(a, dt * 0.5f, t, work[3], work[4], work[5]);
    transform(t, noise, half, 15, work[4]);
    transition(a, dt, t, work[3], work[4], work[5]);
    transform(t, noise, full, 15, work[4]);
    for (int k = 0; k < 225; ++k) {
        t[k] = (dt / 6.0f) * (noise[k] + 4.0f * half[k] + full[k]);
    }
    for (int i = 0; i < 15; ++i) {
        for (int j = 0; j < 15; ++j) {
            p[i + j * 15] = 0.5f * (t[i + j * 15] + t[j + i * 15]);
        }
    }
}
