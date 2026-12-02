within Robotics.Tests;
model VerificationTests
  "Proof-facing vector-field, storage, chart-domain, and contraction identities"
  function run
    output Boolean passed;
  protected
    constant Real pi = 2.0 * asin(1.0);
    Robotics.RigidBody.State state;
    Robotics.RigidBody.StateDerivative stateRate;
    Robotics.RigidBody.Wrench wrench;
    Robotics.RigidBody.Parameters parameters;
    Real R[3, 3];
    Real negativeQuaternionR[3, 3];
    Real cutRotation[3, 3];
    Real contraction[2, 2];
    Real tangent[6];
    Robotics.LieGroups.SE3.WithQuaternion.Element reference;
    Robotics.LieGroups.SE3.WithQuaternion.Element actual;
  algorithm
    state := Robotics.RigidBody.State(
      worldPosition={1.0, -2.0, 3.0},
      bodyVelocity={0.4, -0.1, 0.2},
      attitude=Robotics.LieGroups.SO3.Quat.exp_map({0.2, -0.1, 0.3}),
      bodyAngularVelocity={0.5, -0.2, 0.1});
    wrench := Robotics.RigidBody.Wrench(
      bodyForce={2.0, -1.0, 0.5},
      bodyTorque={0.1, 0.3, -0.2});
    parameters := Robotics.RigidBody.Parameters(
      mass=2.5,
      gravity=9.81,
      inertia=[0.4, 0.02, 0.0; 0.02, 0.6, -0.01; 0.0, -0.01, 0.8],
      quaternionNormGain=0.0);
    stateRate := Robotics.RigidBody.stateDerivative(state, wrench, parameters);
    assert(Robotics.RigidBody.validParameters(parameters),
      "Valid rigid-body parameters were rejected");
    assert(abs(Robotics.RigidBody.powerBalanceResidual(
        state, stateRate, wrench, parameters)) < 1.0e-10,
      "Rigid-body vector field violated the mechanical power balance");
    assert(abs(Robotics.RigidBody.portPower(wrench, Robotics.RigidBody.bodyTwist(state))
        - Robotics.RigidBody.wrenchPower(state, wrench)) < 1.0e-12,
      "Rigid-body wrench/twist power port was inconsistent");
    assert(Robotics.RigidBody.mechanicalEnergy(state, parameters) ==
        Robotics.RigidBody.kineticEnergy(state, parameters)
          + Robotics.RigidBody.potentialEnergy(state, parameters),
      "Mechanical storage decomposition was inconsistent");

    R := Robotics.LieGroups.SO3.Quat.to_DCM(state.attitude);
    negativeQuaternionR := Robotics.LieGroups.SO3.Quat.to_DCM(-state.attitude);
    cutRotation := Robotics.LieGroups.SO3.Dcm.exp_map({pi, 0.0, 0.0});
    assert(abs(Robotics.LieGroups.Analysis.attitudePotential(R)
        - Robotics.LieGroups.Analysis.attitudePotential(negativeQuaternionR)) < 1.0e-12,
      "SO(3) potential depended on quaternion sign");
    assert(Robotics.LieGroups.Analysis.inPrincipalLogDomain(R, 0.1) and
        not Robotics.LieGroups.Analysis.inPrincipalLogDomain(cutRotation, 1.0e-4),
      "Principal-log chart-domain guard failed");
    assert(Robotics.LieGroups.SO3.Euler.inNonsingularChart(
          {0.2, 0.7, -0.1},
          {Robotics.LieGroups.SO3.Euler.Axis.y, Robotics.LieGroups.SO3.Euler.Axis.z,
            Robotics.LieGroups.SO3.Euler.Axis.y}, 0.1) and
        Robotics.LieGroups.SO3.Euler.inNonsingularChart(
          {0.2, 0.3, -0.1},
          {Robotics.LieGroups.SO3.Euler.Axis.x, Robotics.LieGroups.SO3.Euler.Axis.y,
            Robotics.LieGroups.SO3.Euler.Axis.z}, 0.1) and
        not Robotics.LieGroups.SO3.Euler.inNonsingularChart(
          {0.2, pi / 2.0, -0.1},
          {Robotics.LieGroups.SO3.Euler.Axis.x, Robotics.LieGroups.SO3.Euler.Axis.y,
            Robotics.LieGroups.SO3.Euler.Axis.z}, 0.1),
      "Euler chart-domain guards failed for proper and Tait-Bryan sequences");
    assert(Robotics.LieGroups.SO3.Mrp.inPrincipalChart({0.1, -0.2, 0.3}, 0.1) and
        not Robotics.LieGroups.SO3.Mrp.inPrincipalChart({1.0, 0.0, 0.0}, 0.1),
      "MRP shadow-switch chart guard failed");
    assert(Robotics.LieGroups.Analysis.logQuadraticPotential(R) > 0.0,
      "Log-coordinate Lyapunov candidate was not positive away from identity");

    contraction := Numerics.LinearAlgebra.contractionResidual(
      [-2.0, 0.0; 0.0, -3.0], identity(2), zeros(2, 2), 1.0);
    assert(Robotics.Tests.Assertions.maxAbsMatrix(
        contraction - [-2.0, 0.0; 0.0, -4.0]) < 1.0e-12,
      "Dimension-generic contraction residual was incorrect");
    assert(abs(Numerics.LinearAlgebra.quadraticFormDerivative(
        {1.0, 2.0}, {-1.0, -2.0}, identity(2)) + 10.0) < 1.0e-12,
      "Quadratic-form derivative was incorrect");

    tangent := {0.3, -0.2, 0.1, 0.05, -0.03, 0.02};
    reference := Robotics.LieGroups.SE3.WithQuaternion.identity();
    actual := Robotics.LieGroups.SE3.WithQuaternion.exp_map(tangent);
    assert(Robotics.Tests.Assertions.maxAbsVector(
        Robotics.LieGroups.SE3.WithQuaternion.leftInvariantError(reference, actual)
          - tangent) < 1.0e-9,
      "Left-invariant SE(3) error coordinate was inconsistent with exp/log");
    passed := true;
  end run;

  parameter Boolean passed = run();
equation
  assert(passed, "Verification primitive assertions did not complete");
end VerificationTests;
