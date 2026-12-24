// SPDX-License-Identifier: Apache-2.0

#if defined(RMC_AUDIT_CONVEX_SUPPORT) && !defined(RMC_SIMPLEX_AUDIT_DEFINED)
#define RMC_SIMPLEX_AUDIT_DEFINED
extern "C" {
// Calls, mismatches, count, simplex, input weights, actual result, reference result.
__device__ unsigned int agibot_simplex_audit[2][27];
}

template <unsigned Size>
__device__ void audit_simplex(
    int operation, wp::int32 count, const wp::mat_t<4, 3, wp::float32>& vertices,
    const wp::vec_t<4, wp::float32>& weights, const wp::vec_t<Size, wp::float32>& actual,
    const wp::vec_t<Size, wp::float32>& expected)
{
    auto row = agibot_simplex_audit[operation];
    atomicAdd(row, 1);
    bool differs = false;
    for (unsigned i = 0; i < Size; ++i) {
        differs |= __float_as_uint(actual[i]) != __float_as_uint(expected[i]);
    }
    if (differs && atomicAdd(row + 1, 1) == 0) {
        row[2] = count;
        for (unsigned i = 0; i < 4; ++i) {
            for (unsigned j = 0; j < 3; ++j) {
                row[3 + 3 * i + j] = __float_as_uint(vertices.data[i][j]);
            }
            row[15 + i] = __float_as_uint(weights[i]);
            if (i < Size) {
                row[19 + i] = __float_as_uint(actual[i]);
                row[23 + i] = __float_as_uint(expected[i]);
            }
        }
    }
}
#endif

#ifdef RMC_SIMPLEX_REPLACE_WEIGHTS
static CUDA_CALLABLE wp::vec_t<4, wp::float32> generated_simplex_weights(
    wp::int32 count, wp::mat_t<4, 3, wp::float32> simplex, bool capsule_without_radius)
{
    wp::vec_t<4, wp::float32> result;
    const int64_t n = count;
    RMC_SUPPORT_EVAL_CHECKED(RMC_SUPPORT_SUBDISTANCE, result.c, RMC_SUPPORT_SUBDISTANCE_PREDICATES,
                             &n, &simplex.data[0][0], &capsule_without_radius);
#ifdef RMC_AUDIT_CONVEX_SUPPORT
    audit_simplex(0, count, simplex, {}, result, reference_simplex_weights(count, simplex));
#endif
    return result;
}

static CUDA_CALLABLE wp::vec_t<4, wp::float32> RMC_SIMPLEX_WEIGHTS(
    wp::int32 count, wp::mat_t<4, 3, wp::float32> simplex)
{
    return generated_simplex_weights(count, simplex, false);
}
#endif

#ifdef RMC_SIMPLEX_REPLACE_WITNESS
static CUDA_CALLABLE wp::vec_t<3, wp::float32> RMC_SIMPLEX_WITNESS(
    wp::int32 count, wp::vec_t<4, wp::float32> weights, wp::mat_t<4, 3, wp::float32> simplex)
{
    wp::vec_t<3, wp::float32> result;
    const int64_t n = count;
    RMC_SUPPORT_EVAL(RMC_SUPPORT_VERTEX_SUM, result.c, &n, weights.c, &simplex.data[0][0]);
#ifdef RMC_AUDIT_CONVEX_SUPPORT
    audit_simplex(1, count, simplex, weights, result, reference_simplex_witness(count, weights, simplex));
#endif
    return result;
}
#endif
