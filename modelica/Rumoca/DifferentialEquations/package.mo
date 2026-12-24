// SPDX-License-Identifier: Apache-2.0
within Rumoca;
package DifferentialEquations "Numerical integration of ordinary differential equations"
  annotation (Documentation(info="<html>
<p>This package advances an ordinary differential equation from a supplied
<a href='modelica://Rumoca.DifferentialEquations.RightHandSide'>right-hand side</a>.
Its functions cover fixed and adaptive explicit methods, stiff one-step and
multistep methods, and additive explicit&ndash;implicit integration.</p>
<p>See the <a href='modelica://Rumoca.DifferentialEquations.UsersGuide'>User's Guide</a>
for the method index, tolerance conventions, handling rejected steps, and
interpolating accepted steps. The caller publishes the candidate state and
owns model events.</p>
</html>"));
end DifferentialEquations;
