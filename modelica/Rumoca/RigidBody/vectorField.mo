within Rumoca.RigidBody;
function vectorField
  "Pure rigid-body vector field shared by simulation and formal analysis"
  input RigidBody.State state;
  input RigidBody.Wrench wrench;
  input RigidBody.Parameters parameters;
  output RigidBody.StateDerivative derivative;
algorithm
  (derivative.worldPosition,
   derivative.bodyVelocity,
   derivative.attitude,
   derivative.bodyAngularVelocity) := RigidBody.stateDerivativeComponents(
    RigidBody.State(
      worldPosition=state.worldPosition,
      bodyVelocity=state.bodyVelocity,
      attitude=state.attitude,
      bodyAngularVelocity=state.bodyAngularVelocity),
    RigidBody.Wrench(
      bodyForce=wrench.bodyForce,
      bodyTorque=wrench.bodyTorque),
    RigidBody.Parameters(
      mass=parameters.mass,
      gravity=parameters.gravity,
      inertia=parameters.inertia,
      quaternionNormGain=parameters.quaternionNormGain));
  annotation(Documentation(info="<html>
<p>Combine a <a href=\"modelica://Rumoca.RigidBody.State\">State</a>, a body-frame
<a href=\"modelica://Rumoca.RigidBody.Wrench\">Wrench</a> and
<a href=\"modelica://Rumoca.RigidBody.Parameters\">Parameters</a> to evaluate one
instantaneous derivative. To check the frame and gravity conventions at that state,
pass the result to
<a href=\"modelica://Rumoca.RigidBody.powerBalanceResidual\">powerBalanceResidual</a>
with the same inputs.</p>
</html>"));
end vectorField;
