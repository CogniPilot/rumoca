within Robotics.RigidBody;
function powerBalanceResidual
  "Mechanical-energy rate minus wrench supply; zero certifies lossless passivity"
  input Robotics.RigidBody.State state;
  input Robotics.RigidBody.StateDerivative derivative;
  input Robotics.RigidBody.Wrench wrench;
  input Robotics.RigidBody.Parameters parameters;
  output Real residual;
algorithm
  residual := parameters.mass * state.bodyVelocity * derivative.bodyVelocity
    + state.bodyAngularVelocity
      * (parameters.inertia * derivative.bodyAngularVelocity)
    + parameters.mass * parameters.gravity * derivative.worldPosition[3]
    - Robotics.RigidBody.wrenchPower(state, wrench);
end powerBalanceResidual;
