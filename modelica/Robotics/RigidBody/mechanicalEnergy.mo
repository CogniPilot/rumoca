within Robotics.RigidBody;
function mechanicalEnergy "Rigid-body mechanical storage function"
  input Robotics.RigidBody.State state;
  input Robotics.RigidBody.Parameters parameters;
  output Real energy;
algorithm
  energy := Robotics.RigidBody.kineticEnergy(state, parameters)
    + Robotics.RigidBody.potentialEnergy(state, parameters);
end mechanicalEnergy;
