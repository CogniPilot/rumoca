within Robotics.RigidBody;
function potentialEnergy "Uniform-gravity potential energy with world z upward"
  input Robotics.RigidBody.State state;
  input Robotics.RigidBody.Parameters parameters;
  output Real energy;
algorithm
  energy := parameters.mass * parameters.gravity * state.worldPosition[3];
end potentialEnergy;
