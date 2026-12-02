#include <btBulletCollisionCommon.h>
#include <BulletCollision/CollisionDispatch/btCollisionObjectWrapper.h>
#include <BulletCollision/CollisionDispatch/btSphereBoxCollisionAlgorithm.h>

#include <chrono>
#include <cmath>
#include <iomanip>
#include <iostream>
#include <memory>
#include <sstream>
#include <stdexcept>
#include <string>
#include <vector>

struct Query {
  btSphereShape sphere{0};
  std::unique_ptr<btCollisionShape> target;
  btCollisionObject a, b;
  btScalar threshold;
  bool box;

  explicit Query(const std::string& row) {
    std::istringstream input(row);
    std::string kind, extra;
    double ax, ay, az, radius, bx, by, bz, sx, sy = 0, sz = 0;
    if (!(input >> kind >> ax >> ay >> az >> radius >> bx >> by >> bz >> sx) ||
        (kind != "sphere_sphere" && kind != "sphere_box") ||
        (kind == "sphere_box" && !(input >> sy >> sz)) || input >> extra ||
        !(radius > 0 && sx > 0 && (kind == "sphere_sphere" || (sy > 0 && sz > 0)))) {
      throw std::runtime_error("Invalid collision query");
    }
    sphere.setUnscaledRadius(radius);
    box = kind == "sphere_box";
    if (box) {
      target = std::make_unique<btBoxShape>(btVector3(sx, sy, sz));
      target->setMargin(0);
    } else {
      target = std::make_unique<btSphereShape>(sx);
    }
    a.setCollisionShape(&sphere);
    b.setCollisionShape(target.get());
    a.setWorldTransform(btTransform(btQuaternion::getIdentity(), btVector3(ax, ay, az)));
    b.setWorldTransform(btTransform(btQuaternion::getIdentity(), btVector3(bx, by, bz)));
    threshold = 1 + (a.getWorldTransform().getOrigin() - b.getWorldTransform().getOrigin()).length();
  }
};

struct Closest : btCollisionWorld::ContactResultCallback {
  btScalar gap = BT_LARGE_FLOAT;
  btScalar addSingleResult(btManifoldPoint& point, const btCollisionObjectWrapper*, int, int,
                          const btCollisionObjectWrapper*, int, int) override {
    gap = btMin(gap, point.getDistance());
    return 0;
  }
};

int main(int argc, char** argv) try {
  size_t consumed = 0;
  const auto repeats = argc == 2 ? std::stoull(argv[1], &consumed) : 1;
  if (argc > 2 || repeats == 0 ||
      (argc == 2 && (argv[1][0] < '0' || argv[1][0] > '9' || argv[1][consumed]))) {
    throw std::runtime_error("Expected a positive repetition count");
  }
  btDefaultCollisionConfiguration config;
  btCollisionDispatcher dispatcher(&config);
  btDbvtBroadphase broadphase;
  btCollisionWorld world(&dispatcher, &broadphase, &config);
  btPersistentManifold boxManifold;
  btSphereBoxCollisionAlgorithm sphereBox(&boxManifold,
    btCollisionAlgorithmConstructionInfo(&dispatcher, 0), nullptr, nullptr, false);
  std::vector<std::unique_ptr<Query>> cases;
  std::string row;
  while (std::getline(std::cin, row)) {
    if (!row.empty()) cases.push_back(std::make_unique<Query>(row));
  }
  if (cases.empty()) throw std::runtime_error("No collision queries");
  std::vector<btScalar> gaps(cases.size());
  const auto start = std::chrono::steady_clock::now();
  for (unsigned long long r = 0; r < repeats; ++r) {
    for (size_t i = 0; i < cases.size(); ++i) {
      Query& query = *cases[i];
      if (query.box) {
        btCollisionObjectWrapper wrapped(nullptr, query.target.get(), &query.b,
                                         query.b.getWorldTransform(), -1, -1);
        btVector3 witness, normal;
        btScalar gap;
        const bool found = sphereBox.getSphereDistance(&wrapped, witness, normal, gap,
          query.a.getWorldTransform().getOrigin(), query.sphere.getRadius(), query.threshold);
        gaps[i] = found ? gap : BT_LARGE_FLOAT;
      } else {
        Closest result;
        result.m_closestDistanceThreshold = query.threshold;
        world.contactPairTest(&query.a, &query.b, result);
        gaps[i] = result.gap;
      }
    }
  }
  const double elapsed = std::chrono::duration<double, std::nano>(
    std::chrono::steady_clock::now() - start).count();
  std::cerr << "ns_per_query=" << elapsed/repeats/cases.size() << '\n';
  std::cout << std::setprecision(17);
  for (const auto gap : gaps) std::cout << gap << '\n';
} catch (const std::exception& error) {
  std::cerr << error.what() << '\n';
  return 1;
}
