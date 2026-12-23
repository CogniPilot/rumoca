// SPDX-License-Identifier: Apache-2.0

#ifdef RMC_AUDIT_CONVEX_SUPPORT
extern "C" {
// Calls, mismatches, first triangle and point, then the actual and expected weights.
__device__ unsigned int agibot_affine_audit[20];
}
#endif

static CUDA_CALLABLE Vec3 RMC_AFFINE_COORDINATES(Vec3 a, Vec3 b, Vec3 c, Vec3 point)
{
    Vec3 result;
    RMC_SUPPORT_EVAL_CHECKED(RMC_SUPPORT_AFFINE, result.c, RMC_SUPPORT_AFFINE_PREDICATES,
                             a.c, b.c, c.c, point.c);
#ifdef RMC_AUDIT_CONVEX_SUPPORT
    const Vec3 reference = reference_affine_coordinates(a, b, c, point);
    atomicAdd(agibot_affine_audit, 1);
    bool differs = false;
    for (int i = 0; i < 3; ++i) {
        differs |= __float_as_uint(result[i]) != __float_as_uint(reference[i]);
    }
    if (differs && atomicAdd(agibot_affine_audit + 1, 1) == 0) {
        for (int i = 0; i < 3; ++i) {
            agibot_affine_audit[2 + i] = __float_as_uint(a[i]);
            agibot_affine_audit[5 + i] = __float_as_uint(b[i]);
            agibot_affine_audit[8 + i] = __float_as_uint(c[i]);
            agibot_affine_audit[11 + i] = __float_as_uint(point[i]);
            agibot_affine_audit[14 + i] = __float_as_uint(result[i]);
            agibot_affine_audit[17 + i] = __float_as_uint(reference[i]);
        }
    }
#endif
    return result;
}
