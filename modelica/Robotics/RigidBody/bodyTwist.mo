within Robotics.RigidBody;
function bodyTwist "Extract the power-port flow variable from a rigid-body state"
  input Robotics.RigidBody.State state;
  output Robotics.RigidBody.Twist twist;
algorithm
  twist.bodyLinearVelocity := state.bodyVelocity;
  twist.bodyAngularVelocity := state.bodyAngularVelocity;
end bodyTwist;
