within Rumoca.RigidBody;
function powerBalanceResidual
  "Mechanical-energy rate minus wrench supply; zero certifies lossless passivity"
  input RigidBody.State state;
  input RigidBody.StateDerivative derivative;
  input RigidBody.Wrench wrench;
  input RigidBody.Parameters parameters;
  output Real residual;
algorithm
  residual := parameters.mass * state.bodyVelocity * derivative.bodyVelocity
    + state.bodyAngularVelocity
      * (parameters.inertia * derivative.bodyAngularVelocity)
    + parameters.mass * parameters.gravity * derivative.worldPosition[3]
    - RigidBody.wrenchPower(state, wrench);
  annotation(Documentation(info="<html>
<p>The residual in watts compares the mechanical energy rate, including gravitational
potential energy, with power supplied by the wrench. Use the derivative from
<a href=\"modelica://Rumoca.RigidBody.vectorField\">vectorField</a> at the same state. A
small residual at one instant checks that sample only.</p>
</html>"));
end powerBalanceResidual;
