within Robotics.RigidBody;
function attitudeRate "Quaternion component of the rigid-body vector field"
  input Robotics.RigidBody.State state;
  input Robotics.RigidBody.Parameters parameters;
  output Real rate[4];
algorithm
  rate := Robotics.LieGroups.SO3.Quat.kinematics(
    state.attitude, state.bodyAngularVelocity)
    - parameters.quaternionNormGain
      * (state.attitude[1] * state.attitude[1]
        + state.attitude[2] * state.attitude[2]
        + state.attitude[3] * state.attitude[3]
        + state.attitude[4] * state.attitude[4] - 1.0)
      * state.attitude;
end attitudeRate;
