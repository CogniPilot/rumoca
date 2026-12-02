within Robotics.Tests.LieGroupTests;
model Suite "Complete Lie-group test suite"
  Robotics.Tests.LieGroupTests.RnAndDirectProduct rnAndDirectProduct;
  Robotics.Tests.LieGroupTests.SO2 so2;
  Robotics.Tests.LieGroupTests.SE2 se2;
  Robotics.Tests.LieGroupTests.SO3 so3;
  Robotics.Tests.LieGroupTests.SE3 se3;
  Robotics.Tests.LieGroupTests.SE23 se23;
  Robotics.Tests.LieGroupTests.NumericalEdgeCases numericalEdgeCases;
  Robotics.Tests.LieGroupTests.ModularRepresentations modularRepresentations;
  Robotics.Tests.LieGroupTests.Charts charts;
end Suite;
