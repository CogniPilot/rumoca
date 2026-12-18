#define isnan(x) __builtin_isnan(x)
#define isfinite(x) __builtin_isfinite(x)
#define isinf(x) __builtin_isinf(x)
#define INFINITY __builtin_inf()
#define NAN __builtin_nan("")
#define fabs __builtin_fabs
#define fmax __builtin_fmax
#define fmin __builtin_fmin
#define fma __builtin_fma
#define fmaf __builtin_fmaf
#define sqrt __builtin_sqrt
#define trunc __builtin_trunc
#define floor __builtin_floor
#define ceil __builtin_ceil
#define signbit __builtin_signbit
#define copysign __builtin_copysign
#define exp __nv_exp
#define log __nv_log
#define sin __nv_sin
#define cos __nv_cos
#define tanh __nv_tanh
#define tan __nv_tan
#define asin __nv_asin
#define acos __nv_acos
#define atan __nv_atan
#define atan2 __nv_atan2
#define sinh __nv_sinh
#define cosh __nv_cosh
#define pow __nv_pow
#define fmod __nv_fmod
#define log10 __nv_log10
#define nextafter __nv_nextafter
#define round __builtin_round

#define fabsf __builtin_fabsf
#define sqrtf __builtin_sqrtf
#define truncf __builtin_truncf
#define floorf __builtin_floorf
#define ceilf __builtin_ceilf
#define sinf __nv_sinf
#define cosf __nv_cosf
#define tanf __nv_tanf
#define asinf __nv_asinf
#define acosf __nv_acosf
#define atanf __nv_atanf
#define atan2f __nv_atan2f
#define sinhf __nv_sinhf
#define coshf __nv_coshf
#define tanhf __nv_tanhf
#define expf __nv_expf
#define logf __nv_logf
#define log10f __nv_log10f
#define powf __nv_powf

double exp(double), log(double), log10(double);
double sin(double), cos(double), tan(double), asin(double), acos(double), tanh(double);
double atan2(double, double), pow(double, double), fmod(double, double), nextafter(double, double);

/* These libdevice functions have no errno side effects. Make that visible
   to Clang at the call sites, before linking the library. */
double atan(double) __attribute__((const));
double sinh(double) __attribute__((const));
double cosh(double) __attribute__((const));
float sinf(float) __attribute__((const));
float cosf(float) __attribute__((const));
float tanf(float) __attribute__((const));
float asinf(float) __attribute__((const));
float acosf(float) __attribute__((const));
float atanf(float) __attribute__((const));
float atan2f(float, float) __attribute__((const));
float sinhf(float) __attribute__((const));
float coshf(float) __attribute__((const));
float tanhf(float) __attribute__((const));
float expf(float) __attribute__((const));
float logf(float) __attribute__((const));
float log10f(float) __attribute__((const));
float powf(float, float) __attribute__((const));
