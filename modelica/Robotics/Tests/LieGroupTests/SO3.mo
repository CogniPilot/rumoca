within Robotics.Tests.LieGroupTests;
model SO3 "SO(3) algebra, representations, Jacobians, and conversions"
  constant Real tolerance = 2.0e-8;
  constant Real tangent[3] = {0.1, 0.2, 0.3};
  constant Real euler[3] = {0.3, -0.2, 0.4};
  Real wedge[3, 3];
  Real quaternion[4];
  Real quaternionIdentity[4];
  Real quaternionRoundTrip[4];
  Real logRecovered[3];
  Real mrp[3];
  Real mrpIdentity[3];
  Real mrpRoundTrip[3];
  Real R[3, 3];
  Real dcmIdentity[3, 3];
  Real dcmRoundTrip[3, 3];
  Real eulerIdentity[3];
  Real eulerRoundTrip[3];
  Real Jl[3, 3];
  Real Jr[3, 3];
  Real JlInv[3, 3];
  Real JrInv[3, 3];
  Real AdExp[3, 3];
  Real eulerJr[3, 3];
  Real eulerJl[3, 3];
  Real negativeQuaternionR[3, 3];
  Real dcmFromQuat[3, 3];
  Real quatFromDcm[4];
  Real eulerFromQuat[3];
  Real quatFromEuler[4];
  Robotics.LieGroups.SO3.EulerSequences.B232.Orientation B232Element;
  Robotics.LieGroups.SO3.EulerSequences.S123.Orientation S123Element;
  Real B232R[3, 3];
  Real S123R[3, 3];
equation
  wedge = Robotics.LieGroups.SO3.Quat.wedge(tangent);
  quaternion = Robotics.LieGroups.SO3.Quat.exp_map(tangent);
  quaternionIdentity = Robotics.LieGroups.SO3.Quat.product(
    quaternion, Robotics.LieGroups.SO3.Quat.inverse(quaternion));
  quaternionRoundTrip = Robotics.LieGroups.SO3.Quat.exp_map(
    Robotics.LieGroups.SO3.Quat.log_map(quaternion));
  logRecovered = Robotics.LieGroups.SO3.Quat.log_map(quaternion);
  mrp = Robotics.LieGroups.SO3.Mrp.exp_map(tangent);
  mrpIdentity = Robotics.LieGroups.SO3.Mrp.product(mrp, Robotics.LieGroups.SO3.Mrp.inverse(mrp));
  mrpRoundTrip = Robotics.LieGroups.SO3.Mrp.exp_map(Robotics.LieGroups.SO3.Mrp.log_map(mrp));
  R = Robotics.LieGroups.SO3.Dcm.exp_map(tangent);
  dcmIdentity = Robotics.LieGroups.SO3.Dcm.product(R, Robotics.LieGroups.SO3.Dcm.inverse(R));
  dcmRoundTrip = Robotics.LieGroups.SO3.Dcm.exp_map(Robotics.LieGroups.SO3.Dcm.log_map(R));
  eulerIdentity = Robotics.LieGroups.SO3.EulerB321.product(
    euler, Robotics.LieGroups.SO3.EulerB321.inverse(euler));
  eulerRoundTrip = Robotics.LieGroups.SO3.EulerB321.exp_map(
    Robotics.LieGroups.SO3.EulerB321.log_map(euler));
  Jl = Robotics.LieGroups.SO3.Quat.left_jacobian(tangent);
  Jr = Robotics.LieGroups.SO3.Quat.right_jacobian(tangent);
  JlInv = Robotics.LieGroups.SO3.Quat.left_jacobian_inv(tangent);
  JrInv = Robotics.LieGroups.SO3.Quat.right_jacobian_inv(tangent);
  AdExp = Robotics.LieGroups.SO3.Quat.adjoint(quaternion);
  eulerJr = Robotics.LieGroups.SO3.EulerB321.right_jacobian(euler);
  eulerJl = Robotics.LieGroups.SO3.EulerB321.left_jacobian(euler);
  negativeQuaternionR = Robotics.LieGroups.SO3.Quat.to_DCM(-quaternion);
  dcmFromQuat = Robotics.LieGroups.SO3.Quat.to_DCM(quaternion);
  quatFromDcm = Robotics.LieGroups.SO3.Quat.from_DCM(dcmFromQuat);
  eulerFromQuat = Robotics.LieGroups.SO3.EulerB321.from_Quat(quaternion);
  quatFromEuler = Robotics.LieGroups.SO3.EulerB321.to_Quat(eulerFromQuat);
  B232Element = Robotics.LieGroups.SO3.EulerSequences.B232.from_Matrix(R);
  S123Element = Robotics.LieGroups.SO3.EulerSequences.S123.from_Matrix(R);
  B232R = Robotics.LieGroups.SO3.EulerSequences.B232.to_Matrix(B232Element);
  S123R = Robotics.LieGroups.SO3.EulerSequences.S123.to_Matrix(S123Element);

  assert(Robotics.Tests.Assertions.maxAbsVector(Robotics.LieGroups.SO3.Quat.vee(wedge) - tangent) < tolerance,
    "so3 wedge/vee failed");
  assert(Robotics.Tests.Assertions.maxAbsMatrix(
      Robotics.LieGroups.SO3.Quat.small_adjoint(tangent) - wedge) < tolerance,
    "so3 adjoint failed");
  assert(abs(quaternionIdentity[1] - 1.0) < tolerance and
         Robotics.Tests.Assertions.maxAbsVector(quaternionIdentity[2:4]) < tolerance,
    "SO3 quaternion inverse failed");
  assert(abs(abs(quaternionRoundTrip * quaternion) - 1.0) < tolerance,
    "SO3 quaternion exp/log failed");
  assert(Robotics.Tests.Assertions.maxAbsVector(logRecovered - tangent) < tolerance,
    "SO3 quaternion log_map must recover all three rotation-vector components");
  assert(Robotics.Tests.Assertions.maxAbsVector(mrpIdentity) < tolerance and
         Robotics.Tests.Assertions.maxAbsVector(mrpRoundTrip - mrp) < tolerance,
    "SO3 MRP identity or exp/log failed");
  assert(Robotics.Tests.Assertions.maxAbsMatrix(dcmIdentity - identity(3)) < tolerance and
         Robotics.Tests.Assertions.maxAbsMatrix(dcmRoundTrip - R) < tolerance,
    "SO3 DCM identity or exp/log failed");
  assert(Robotics.Tests.Assertions.maxAbsVector(eulerIdentity) < tolerance and
         Robotics.Tests.Assertions.maxAbsMatrix(
           Robotics.LieGroups.SO3.EulerB321.to_DCM(eulerRoundTrip)
             - Robotics.LieGroups.SO3.EulerB321.to_DCM(euler)) < tolerance,
    "SO3 Euler identity or exp/log failed");
  assert(Robotics.Tests.Assertions.maxAbsMatrix(Jl * JlInv - identity(3)) < tolerance and
         Robotics.Tests.Assertions.maxAbsMatrix(Jr * JrInv - identity(3)) < tolerance,
    "SO3 Jacobian inverse tests failed");
  assert(Robotics.Tests.Assertions.maxAbsMatrix(Jl - AdExp * Jr) < tolerance and
         Robotics.Tests.Assertions.maxAbsMatrix(JrInv - AdExp * JlInv) < tolerance,
    "SO3 adjoint/Jacobian identities failed");
  assert(Robotics.Tests.Assertions.maxAbsMatrix(
      eulerJl - eulerJr * Robotics.LieGroups.SO3.EulerB321.to_DCM(euler)) < tolerance,
    "Euler left/right Jacobian consistency failed");
  assert(Robotics.Tests.Assertions.maxAbsMatrix(
      Robotics.LieGroups.SO3.EulerB321.right_jacobian(zeros(3))
        - [0, 0, 1; 0, 1, 0; 1, 0, 0]) < tolerance,
    "Euler Jacobian-at-zero test failed");
  assert(Robotics.Tests.Assertions.maxAbsMatrix(negativeQuaternionR - R) < tolerance,
    "Negative-quaternion DCM test failed");
  assert(abs(abs(quatFromDcm * quaternion) - 1.0) < tolerance,
    "SO3 quaternion from_DCM must recover all four quaternion components");
  assert(abs(abs(quatFromEuler * quaternion) - 1.0) < tolerance,
    "SO3 EulerB321 from_Quat must recover all three Euler components");
  assert(Robotics.Tests.Assertions.maxAbsMatrix(B232R - R) < tolerance and
         Robotics.Tests.Assertions.maxAbsMatrix(S123R - R) < tolerance,
    "Named B232 or S123 Euler representation failed");
  assert(Robotics.Tests.LieGroupTests.allEulerSequencesPass(),
    "One or more of the 24 Euler sequence/convention forms failed");
  assert(Robotics.Tests.Assertions.maxAbsMatrix(transpose(R) * R - identity(3)) < tolerance and
         abs(Robotics.Tests.Assertions.determinant3(R) - 1.0) < tolerance,
    "DCM orthogonality/determinant tests failed");
end SO3;
