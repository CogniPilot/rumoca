#include "joint.h"

static_assert(EIGEN_WORLD_VERSION == 3 && EIGEN_MAJOR_VERSION == 4 && EIGEN_MINOR_VERSION == 1,
              "the comparison pins Eigen 3.4.1");

extern "C" int step(const float *a, float *z) {
    Eigen::Map<Eigen::Matrix<float, 13, 1>> result(z);
    result = sym::Joint<float>(Eigen::Map<const Eigen::Vector3f>(a),
                               Eigen::Map<const Eigen::Vector3f>(a + 3),
                               Eigen::Map<const Eigen::Vector2f>(a + 6));
    return 0;
}
