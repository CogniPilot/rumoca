within Robotics.RigidBody;
function worldPositionRate "World-position component of the rigid-body vector field"
  input Robotics.RigidBody.State state;
  output Real rate[3];
algorithm
  rate := Robotics.LieGroups.SO3.Quat.to_DCM(state.attitude) * state.bodyVelocity;
end worldPositionRate;
