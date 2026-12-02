within Robotics.RigidBody;
function kineticEnergy "Translational plus rotational kinetic storage"
  input Robotics.RigidBody.State state;
  input Robotics.RigidBody.Parameters parameters;
  output Real energy;
algorithm
  energy := 0.5 * parameters.mass * (state.bodyVelocity * state.bodyVelocity)
    + 0.5 * state.bodyAngularVelocity
      * (parameters.inertia * state.bodyAngularVelocity);
end kineticEnergy;
