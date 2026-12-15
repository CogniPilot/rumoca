// SPDX-License-Identifier: Apache-2.0
within Rumoca;
package DifferentialEquations "Numerical integration of ordinary differential equations"
  annotation (Documentation(info="<html>
<p>These functions advance an ordinary differential equation from a supplied
<a href='modelica://Rumoca.DifferentialEquations.RightHandSide'>right-hand side</a>.
Each advance starts from the state supplied by the caller. The caller decides
when to publish the candidate, handle model events, or change the method.</p>
<p>Use <a href='modelica://Rumoca.DifferentialEquations.AcceptedStep'>AcceptedStep</a>
to select a method with a common interface. The fixed-step RK4 method and the
adaptive Dormand–Prince and Bogacki–Shampine methods provide a continuous
extension evaluated by <a href='modelica://Rumoca.DifferentialEquations.interpolateStep'>interpolateStep</a>.</p>
</html>"));
end DifferentialEquations;
