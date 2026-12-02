within Robotics.RigidBody;
function portPower "Bilinear wrench/twist supply rate"
  input Robotics.RigidBody.Wrench wrench;
  input Robotics.RigidBody.Twist twist;
  output Real power;
algorithm
  power := wrench.bodyForce * twist.bodyLinearVelocity
    + wrench.bodyTorque * twist.bodyAngularVelocity;
end portPower;
