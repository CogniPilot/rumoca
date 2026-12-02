within Robotics.RigidBody;
function wrenchPower "Supply rate for a body-frame wrench"
  input Robotics.RigidBody.State state;
  input Robotics.RigidBody.Wrench wrench;
  output Real power;
algorithm
  power := Robotics.RigidBody.portPower(wrench, Robotics.RigidBody.bodyTwist(state));
end wrenchPower;
