within Robotics.RigidBody;
function stateDerivativeComponents
  "Array outputs of the pure rigid-body vector field for equation-based models"
  input Robotics.RigidBody.State state;
  input Robotics.RigidBody.Wrench wrench;
  input Robotics.RigidBody.Parameters parameters;
  output Real worldPositionRate[3];
  output Real bodyVelocityRate[3];
  output Real attitudeRate[4];
  output Real bodyAngularVelocityRate[3];
algorithm
  assert(Robotics.RigidBody.validParameters(parameters),
    "Rigid-body vector field requires positive mass and symmetric positive-definite inertia");
  worldPositionRate := Robotics.RigidBody.worldPositionRate(state);
  bodyVelocityRate := Robotics.RigidBody.bodyVelocityRate(state, wrench, parameters);
  attitudeRate := Robotics.RigidBody.attitudeRate(state, parameters);
  bodyAngularVelocityRate := Robotics.RigidBody.bodyAngularVelocityRate(
    state, wrench, parameters);
end stateDerivativeComponents;
