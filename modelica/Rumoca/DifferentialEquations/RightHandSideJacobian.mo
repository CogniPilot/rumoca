// SPDX-License-Identifier: Apache-2.0
within Rumoca.DifferentialEquations;
partial function RightHandSideJacobian "State Jacobian of a derivative function"
  input Real t(unit="s");
  input Real x[:];
  output Real jacobian[size(x,1),size(x,1)];
  annotation (Documentation(info="<html>
<p>Return the partial derivatives of the
<a href='modelica://Rumoca.DifferentialEquations.RightHandSide'>right-hand side</a>
with respect to the state at fixed time. Entry <code>jacobian[i,j]</code>
is the derivative of rate <code>i</code> with respect to state <code>j</code>.
For a split method, supply the Jacobian of the implicit contribution.</p>
</html>"));
end RightHandSideJacobian;
