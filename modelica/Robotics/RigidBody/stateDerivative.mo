within Robotics.RigidBody;
function stateDerivative
  "Pure rigid-body vector field shared by simulation and formal analysis"
  input Robotics.RigidBody.State state;
  input Robotics.RigidBody.Wrench wrench;
  input Robotics.RigidBody.Parameters parameters;
  output Robotics.RigidBody.StateDerivative derivative;
algorithm
  (derivative.worldPosition,
   derivative.bodyVelocity,
   derivative.attitude,
   derivative.bodyAngularVelocity) := Robotics.RigidBody.stateDerivativeComponents(
    Robotics.RigidBody.State(
      worldPosition=state.worldPosition,
      bodyVelocity=state.bodyVelocity,
      attitude=state.attitude,
      bodyAngularVelocity=state.bodyAngularVelocity),
    Robotics.RigidBody.Wrench(
      bodyForce=wrench.bodyForce,
      bodyTorque=wrench.bodyTorque),
    Robotics.RigidBody.Parameters(
      mass=parameters.mass,
      gravity=parameters.gravity,
      inertia=parameters.inertia,
      quaternionNormGain=parameters.quaternionNormGain));
end stateDerivative;
