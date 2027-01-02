within Rumoca;
package Polynomials "Dimension-generic polynomial construction, analysis and cubic spline interpolation"
  annotation(Documentation(info = "<html>
    <h4>Endpoint-constrained trajectories</h4>
<p><a href=\"modelica://Rumoca.Polynomials.hermiteCoefficients\">hermiteCoefficients</a>
builds the minimum-degree polynomial matching endpoint values and derivatives.
Arrays are ordered by increasing derivative or power: {value, first derivative,
...} at an endpoint and {constant, linear, quadratic, ...} for coefficients.</p>
<h4>Example</h4>
<p>Load Rumoca and simulate <code>PolyGuard</code> at time zero. The equation section
solves for a cubic with values 0 and 1 and zero slopes at the two endpoints.</p>
<pre>model PolyGuard
Real coefficient[4]; Boolean accepted; Real midpoint;
equation
(coefficient, accepted) = Rumoca.Polynomials.hermiteCoefficients({0,0}, {1,0}, 2);
assert(accepted, &quot;Hermite solve failed&quot;);
midpoint = if accepted then Rumoca.Polynomials.evaluateDerivative(coefficient, 1, 0) else 0;
end PolyGuard;
</pre>
<p>Expect <code>accepted=true</code>, coefficients <code>{0,0,0.75,-0.25}</code>
and <code>midpoint=0.5</code>. The interval length must be positive. Here it is 2,
so the midpoint is at 1.</p>
<p><a href=\"modelica://Rumoca.Polynomials.evaluateDerivative\">evaluateDerivative</a>
uses the physical abscissa, not a normalized phase.
<a href=\"modelica://Rumoca.Polynomials.derivativeCostMatrix\">derivativeCostMatrix</a>
returns Q such that c' Q c is the integrated squared derivative. Preserve the
physical interval and units when combining segment costs.</p>
<p>For tabulated measurements, compute natural cubic curvatures with
<a href=\"modelica://Rumoca.Polynomials.splineSecondDerivatives\">splineSecondDerivatives</a>
and query one series at a time with
<a href=\"modelica://Rumoca.Polynomials.splineEvaluate\">splineEvaluate</a>.</p>
    </html>"));
end Polynomials;
