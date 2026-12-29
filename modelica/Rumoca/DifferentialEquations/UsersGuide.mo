// SPDX-License-Identifier: Apache-2.0
within Rumoca.DifferentialEquations;
package UsersGuide "User guide for the differential equation solvers"
  annotation (Documentation(info="<html>
<h4>Supplying the problem</h4>
<p>Provide a pure <a href='modelica://Rumoca.DifferentialEquations.RightHandSide'>right-hand side</a>
with a fixed state order. A stiff method also accepts the
<a href='modelica://Rumoca.DifferentialEquations.RightHandSideJacobian'>state Jacobian</a>.
For an additive method, pass the explicit and implicit tendencies separately.
A tendency returns an entire state derivative vector; sum the two vectors
to obtain the model derivative. Its Jacobian argument describes only the
implicit tendency.</p>
<p>These interfaces accept an ordinary differential equation in derivative
form. For a Modelica model with algebraic equations, the host prepares the
equations, initializes the model and solves any required algebraic coordinates
when evaluating the derivative.</p>

<h4>Choosing a method</h4>
<table border='1' cellspacing='0' cellpadding='3'>
<tr><th>Problem</th><th>Methods</th></tr>
<tr><td>Fixed-step integration</td><td><a href='modelica://Rumoca.DifferentialEquations.RK4'>Classical RK4</a></td></tr>
<tr><td>Adaptive explicit integration</td><td>
<a href='modelica://Rumoca.DifferentialEquations.BogackiShampine'>Bogacki&ndash;Shampine</a>,
<a href='modelica://Rumoca.DifferentialEquations.DormandPrince'>Dormand&ndash;Prince</a>,
<a href='modelica://Rumoca.DifferentialEquations.Tsitouras'>Tsitouras</a></td></tr>
<tr><td>Stiff ordinary differential equations</td><td>
<a href='modelica://Rumoca.DifferentialEquations.TRBDF2'>TR-BDF2</a>,
<a href='modelica://Rumoca.DifferentialEquations.ESDIRK34'>ESDIRK34</a>,
<a href='modelica://Rumoca.DifferentialEquations.Rosenbrock2'>Rosenbrock2</a></td></tr>
<tr><td>Stiff ordinary differential equations with retained history</td><td>
<a href='modelica://Rumoca.DifferentialEquations.NumericalDifferentiation'>BDF and NDF</a></td></tr>
<tr><td>Additively split stiff and nonstiff terms</td><td>
<a href='modelica://Rumoca.DifferentialEquations.SundialsARK'>Named additive Runge&ndash;Kutta methods</a>,
<a href='modelica://Rumoca.DifferentialEquations.AdditiveRungeKutta'>custom tableaux</a></td></tr>
</table>

<h4>Advancing and observing the state</h4>
<ol>
<li>Pass the last accepted time and state. Limit the trial duration to the
time remaining before the next scheduled stop. Supply a positive absolute
tolerance in each state's units and a dimensionless nonnegative relative tolerance.</li>
<li>The solver returns the actual accepted duration. If it returns zero,
keep the original time and state. On success,
advance by <code>acceptedStep</code> and use <code>suggestedStep</code> as the
next trial size, clipped to the following stop.</li>
<li>Use <a href='modelica://Rumoca.DifferentialEquations.interpolateStep'>interpolateStep</a>
only within the accepted step. The interpolant has a method-specific order.
A valid endpoint derivative may seed another step at the same time and state
with the same model parameters and relations.</li>
<li>The caller handles events and publishes their effects. Invalidate cached
derivatives and multistep history after any discontinuity that changes the
derivative or model coordinate. Inspect the solver's method-specific documentation
before choosing event localization and output sampling tolerances. For
explicit guard searches and sensitivity updates at isolated events, see
<a href='modelica://Rumoca.DifferentialEquations.EventSensitivity'>EventSensitivity</a>.</li>
</ol>
<p>Adaptive methods scale each component of the estimated local error by
its absolute tolerance plus the relative tolerance times the larger magnitude
of that component at the start and endpoint. Acceptance requires every scaled
component to be within one. Fixed-step RK4 uses the requested duration and
leaves accuracy control to the caller.</p>
</html>"));
end UsersGuide;
