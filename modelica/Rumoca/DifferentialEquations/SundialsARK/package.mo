// SPDX-License-Identifier: Apache-2.0
within Rumoca.DifferentialEquations;
package SundialsARK "Additive Runge–Kutta methods catalogued by SUNDIALS"
  annotation (Documentation(info="<html>
<p>This package contains the paired explicit and diagonally implicit
tableaux from SUNDIALS 7.9.0. The methods use Rumoca's
<a href='modelica://Rumoca.DifferentialEquations.AdditiveRungeKutta'>additive
Runge&ndash;Kutta implementation</a>. A caller supplies both contributions
to the derivative and the Jacobian of the implicit contribution.</p>
<p>Each method's <code>step</code> follows
<a href='modelica://Rumoca.DifferentialEquations.AdditiveRungeKutta.SplitStep'>the split step interface</a>
and returns a cubic Hermite interpolant on acceptance. The published table
defines the stages and embedded estimate. Rumoca supplies its own step-size
controller and nonlinear iteration.</p>
<h4>References</h4>
<p><a href='https://sundials.readthedocs.io/en/v7.9.0/arkode/Butcher_link.html'>SUNDIALS 7.9.0 Butcher tables</a>.</p>
</html>"));
end SundialsARK;
