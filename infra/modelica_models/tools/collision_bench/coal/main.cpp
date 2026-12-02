#include <coal/distance.h>
#include <coal/shape/geometric_shapes.h>

#include <charconv>
#include <chrono>
#include <cmath>
#include <iomanip>
#include <iostream>
#include <limits>
#include <memory>
#include <sstream>
#include <stdexcept>
#include <string>
#include <string_view>
#include <vector>

struct Case {
  coal::Sphere sphere;
  coal::Transform3s pose_a, pose_b;
  std::unique_ptr<coal::CollisionGeometry> target;
};

Case parse(const std::string& kind, std::istream& row) {
  if (kind != "sphere_sphere" && kind != "sphere_box")
    throw std::runtime_error("unknown shape pair " + kind);
  double v[10]{};
  const int n = kind == "sphere_sphere" ? 8 : 10;
  for (int i = 0; i < n; ++i) {
    if (!(row >> v[i]) || !std::isfinite(v[i]))
      throw std::runtime_error("expected finite coordinates and sizes");
    if ((i == 3 || i >= 7) && v[i] < 0)
      throw std::runtime_error("negative radius or half extent");
  }
  std::string extra;
  if (row >> extra) throw std::runtime_error("unexpected trailing input");
  Case c{coal::Sphere(v[3]), coal::Transform3s(coal::Vec3s(v[0], v[1], v[2])),
         coal::Transform3s(coal::Vec3s(v[4], v[5], v[6])), nullptr};
  if (kind == "sphere_sphere")
    c.target = std::make_unique<coal::Sphere>(v[7]);
  else
    c.target = std::make_unique<coal::Box>(2 * v[7], 2 * v[8], 2 * v[9]);
  return c;
}

double gap(const Case& c, const coal::DistanceRequest& request) {
  coal::DistanceResult result;
  coal::distance(&c.sphere, c.pose_a, c.target.get(), c.pose_b, request, result);
  return result.min_distance;
}

int main(int argc, char** argv) try {
  static_assert(std::numeric_limits<coal::CoalScalar>::digits == 53);
  std::size_t repeats = 1;
  if (argc == 2) {
    std::string_view arg(argv[1]);
    auto [end, error] = std::from_chars(arg.data(), arg.data() + arg.size(), repeats);
    if (error != std::errc{} || end != arg.data() + arg.size() || repeats == 0)
      throw std::runtime_error("expected a positive repetition count");
  } else if (argc > 2) {
    throw std::runtime_error("usage: coal-collision-bench [positive-repetitions]");
  }

  std::vector<Case> cases;
  std::string line;
  for (std::size_t index = 1; std::getline(std::cin, line); ++index) {
    std::istringstream row(line);
    std::string kind;
    if (!(row >> kind)) continue;
    try {
      cases.push_back(parse(kind, row));
    } catch (const std::exception& e) {
      throw std::runtime_error("line " + std::to_string(index) + ": " + e.what());
    }
  }
  if (cases.empty()) throw std::runtime_error("empty fixture");
  if (repeats > std::numeric_limits<std::size_t>::max() / cases.size())
    throw std::runtime_error("query count overflow");
  const auto queries = repeats * cases.size();
  coal::DistanceRequest request;
  request.enable_signed_distance = true;
  std::vector<double> answers;
  for (const auto& c : cases) {
    const auto answer = gap(c, request);
    if (!std::isfinite(answer)) throw std::runtime_error("non-finite Coal gap");
    answers.push_back(answer);
  }

  double sum = 0;
  const auto start = std::chrono::steady_clock::now();
  for (std::size_t i = 0; i < repeats; ++i)
    for (const auto& c : cases) sum += gap(c, request);
  const auto elapsed = std::chrono::steady_clock::now() - start;
  const auto ns = std::chrono::duration<double, std::nano>(elapsed).count();
  std::cout << std::setprecision(std::numeric_limits<double>::max_digits10);
  for (auto answer : answers) std::cout << answer << '\n';
  std::cerr << "queries=" << queries << " ns_per_query=" << std::fixed
            << std::setprecision(3) << ns / queries << " checksum=" << std::scientific
            << std::setprecision(17) << sum << '\n';
} catch (const std::exception& e) {
  std::cerr << e.what() << '\n';
  return 1;
}
