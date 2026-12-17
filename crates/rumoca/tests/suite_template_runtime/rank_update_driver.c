#include <assert.h>

enum { rows = 7 };

static int64_t sequential(double factor[rows * rows], double work[rows], bool add) {
    int64_t rank = rows;
    for (int column = 0; column < rows; ++column) {
        const double entry = work[column];
        if (entry == 0.0) continue;
        const int diagonal = column * (rows + 1);
        const double old = factor[diagonal];
        double pivot = old * old + (add ? entry * entry : (-entry) * entry);
        if (!(pivot >= 1e-15)) {
            pivot = 1e-15;
            --rank;
        }
        const double root = sqrt(pivot);
        const double cosine = root / old;
        const double inverse_cosine = 1.0 / cosine;
        const double sine = entry / old;
        const double signed_sine = add ? sine : -sine;
        factor[diagonal] = root;
        for (int row = column + 1; row < rows; ++row) {
            const int at = row * rows + column;
            const double next = (factor[at] + signed_sine * work[row]) * inverse_cosine;
            factor[at] = next;
            work[row] = cosine * work[row] - sine * next;
        }
    }
    return rank;
}

int main(void) {
    // The first column changes work[1] from signed zero to nonzero.
    const double factor[rows * rows] = {
        2, 4, 5, 6, 7, 8, 9,
        1, 2, 8, 9, 10, 11, 12,
        0, 1, 2, 11, 12, 13, 14,
        1, 0, 1, 2, 14, 15, 16,
        0, 1, 0, 1, 2, 16, 17,
        1, 0, 1, 0, 1, 2, 18,
        0, 1, 0, 1, 0, 1, 2,
    };
    const double vector[rows] = {1, -0.0, 0.5, 0, 0.25, 0, 0.125};
    for (int mode = 0; mode <= 1; ++mode) {
        const bool add = mode;
        double reference[rows * rows], work[rows], output[rows * rows];
        memcpy(reference, factor, sizeof(reference));
        memcpy(work, vector, sizeof(work));
        const int64_t rank = sequential(reference, work, add);
        assert(reference[rows + 1] != 2.0);

        assert(ENTRY(factor, vector, &add, output, false, NULL) == rank);
        assert(memcmp(output, reference, sizeof(output)) == 0);
        assert(ENTRY(factor, vector, &add, output, true, NULL) == rank);
        assert(memcmp(output, reference, sizeof(output)) == 0);
        memcpy(output, factor, sizeof(output));
        assert(ENTRY(output, vector, &add, output, false, NULL) == rank);
        assert(memcmp(output, reference, sizeof(output)) == 0);
        assert(ENTRY(factor, vector, &add, NULL, false, NULL) == rank);
        assert(ENTRY(factor, vector, &add, NULL, true, NULL) == rank);

        memcpy(output, factor, sizeof(output));
        assert(ENTRY(output, vector, &add, output, true, NULL) == rank);
        assert(memcmp(output, reference, sizeof(output)) == 0);
        memcpy(work, vector, sizeof(work));
        const int64_t next_rank = sequential(reference, work, add);
        double private_work[rows];
        memcpy(private_work, vector, sizeof(vector));
        assert(ENTRY(output, private_work, &add, output, true, private_work) == next_rank);
        assert(memcmp(output, reference, sizeof(output)) == 0);
        assert(memcmp(private_work, work, sizeof(work)) == 0);
    }
    return 0;
}
