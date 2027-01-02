// The measured C++ unit. The C driver supplies column-major float arrays.
#include "symforce_dpc.h"

static_assert(EIGEN_WORLD_VERSION == 3 && EIGEN_MAJOR_VERSION == 4 && EIGEN_MINOR_VERSION == 1,
              "the comparison pins Eigen 3.4.1");

extern "C" void symforce_dpc(const float *a, const float *g, const float *q, float dt, float *p) {
    using A = Eigen::Matrix<float, 15, 15>;
    using G = Eigen::Matrix<float, 15, 12>;
    using Q = Eigen::Matrix<float, 12, 12>;
    Eigen::Map<A> result(p);
    result = sym::SymforceDpc<float>(Eigen::Map<const A>(a), Eigen::Map<const G>(g),
                                     Eigen::Map<const Q>(q), dt);
}
