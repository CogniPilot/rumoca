within Rumoca;
package Optimization "Constrained quadratic programs and gradient-based design search"
  annotation(Documentation(info = "<html>
<p>Small convex quadratic programs solved by pure Modelica algorithms, with no
external C and no Modelica Standard Library dependency.</p>
<ul>
<li><a href=\"modelica://Rumoca.Optimization.boxQP\">boxQP</a>: minimize
1/2 x'Hx + g'x subject to lower &lt;= x &lt;= upper.</li>
<li><a href=\"modelica://Rumoca.Optimization.frictionConeQP\">frictionConeQP</a>: minimize
1/2 f'Af + b'f with one elliptic friction cone per contact.</li>
</ul>
<p><a href='modelica://Rumoca.Optimization.boxMinimize'>boxMinimize</a> minimizes a differentiable objective over a box. Redeclare its <code>evaluate</code> function to supply the value and gradient in the chosen coordinates. The outputs include the projected-gradient residual, accepted iteration count and optional sampled designs. <a href='modelica://Rumoca.Optimization.haltonPoint'>haltonPoint</a> supplies deterministic starts in the unit box.</p>
<p>Each quadratic-program solver returns a solution together with its active set (bound state per
coordinate; geometric zero, interior or boundary class per contact), a
method-independent optimality residual, the iteration count and a converged flag.
At a nondegenerate active set, a sensitivity of the solution can be obtained by
differentiating the optimality conditions at that active set instead of through
the iterations; no global differentiability is claimed. Solver settings are a record
with a method field, so further methods can be added without changing the
function signatures.</p>
<p>The residual is measured in the units of the decision variable (for example
impulse or force for contact), and <code>SolverSettings.tolerance</code> uses the
same units. Callers choose the tolerance for their own scaling; the default is
only a numerical default and is not tied to any integrator state tolerance.</p>
<p>The warm start is an optional input with a cold-start default. The functions
keep no memory between calls, so a result depends only on the inputs.</p>
</html>"));
end Optimization;
