within Robotics.Tests.LieGroupTests;
model RnAndDirectProduct "Reproduces test_group_rn and test_direct_product"
  constant Real tolerance = 1.0e-10;
  constant Real x[3] = {1.0, 2.0, 3.0};
  constant Real y[3] = {4.0, 5.0, 6.0};
  constant Real directElement[9] = {0.1, 0.2, 0.3, 4, 5, 6, 7, 8, 9};
  Real product[3];
  Real identityProduct[3];
  Real inverseProduct[3];
  Real homogeneous[4, 4];
  Real algebraMatrix[4, 4];
  Real vee[3];
  Real Ad[3, 3];
  Real ad[3, 3];
  Real expLog[3];
  Real directProduct[9];
  Real directIdentity[9];
  Real directInverse[9];
  Real directExpLog[9];
  Real directAdjoint[9, 9];
equation
  product = Robotics.LieGroups.Rn.product(x, y);
  identityProduct = Robotics.LieGroups.Rn.product(x, zeros(3));
  inverseProduct = Robotics.LieGroups.Rn.product(x, Robotics.LieGroups.Rn.inverse(x));
  homogeneous = Robotics.LieGroups.Rn.to_Matrix(x);
  algebraMatrix = Robotics.LieGroups.Rn.wedge(x);
  vee = Robotics.LieGroups.Rn.vee(algebraMatrix);
  Ad = Robotics.LieGroups.Rn.adjoint(x);
  ad = Robotics.LieGroups.Rn.small_adjoint(x);
  expLog = Robotics.LieGroups.Rn.exp_map(Robotics.LieGroups.Rn.log_map(x));

  directProduct = Robotics.LieGroups.DirectProduct.SE2R3R3.product(
    directElement, zeros(9));
  directIdentity = Robotics.LieGroups.DirectProduct.SE2R3R3.product(
    directElement,
    Robotics.LieGroups.DirectProduct.SE2R3R3.inverse(directElement));
  directInverse = Robotics.LieGroups.DirectProduct.SE2R3R3.inverse(directElement);
  directExpLog = Robotics.LieGroups.DirectProduct.SE2R3R3.exp_map(
    Robotics.LieGroups.DirectProduct.SE2R3R3.log_map(directElement));
  directAdjoint = Robotics.LieGroups.DirectProduct.SE2R3R3.adjoint(directElement);

  assert(Robotics.Tests.Assertions.maxAbsVector(product - (x + y)) < tolerance,
    "R3 product test failed");
  assert(Robotics.Tests.Assertions.maxAbsVector(identityProduct - x) < tolerance,
    "R3 identity test failed");
  assert(Robotics.Tests.Assertions.maxAbsVector(inverseProduct) < tolerance,
    "R3 inverse test failed");
  assert(Robotics.Tests.Assertions.maxAbsVector(vee - x) < tolerance,
    "r3 wedge/vee test failed");
  assert(Robotics.Tests.Assertions.maxAbsMatrix(Ad - identity(3)) < tolerance and
         Robotics.Tests.Assertions.maxAbsMatrix(ad) < tolerance,
    "R3 adjoint tests failed");
  assert(Robotics.Tests.Assertions.maxAbsVector(expLog - x) < tolerance,
    "R3 exp/log test failed");
  assert(Robotics.Tests.Assertions.maxAbsVector(directProduct - directElement) < tolerance,
    "direct-product product test failed");
  assert(Robotics.Tests.Assertions.maxAbsVector(directIdentity) < tolerance,
    "direct-product inverse test failed");
  assert(Robotics.Tests.Assertions.maxAbsVector(directExpLog - directElement) < tolerance,
    "direct-product exp/log test failed");
  assert(Robotics.Tests.Assertions.isFiniteMatrix(homogeneous) and
         Robotics.Tests.Assertions.isFiniteMatrix(directAdjoint),
    "R3/direct-product matrix construction failed");
end RnAndDirectProduct;
