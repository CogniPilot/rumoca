/* Closed-form control. Storage order: y, row-major J, J d, J^T w. */
int step(const float *a, float *z) {
    const float *x = a, *d = a + 3, *w = a + 6;
    z[0] = x[0] * x[1] + x[2];
    z[1] = x[1] * x[2] - x[0];
    z[2] = x[1]; z[3] = x[0]; z[4] = 1.0f;
    z[5] = -1.0f; z[6] = x[2]; z[7] = x[1];
    z[8] = x[1] * d[0] + x[0] * d[1] + d[2];
    z[9] = x[2] * d[1] + x[1] * d[2] - d[0];
    z[10] = x[1] * w[0] - w[1];
    z[11] = x[0] * w[0] + x[2] * w[1];
    z[12] = w[0] + x[1] * w[1];
    return 0;
}
