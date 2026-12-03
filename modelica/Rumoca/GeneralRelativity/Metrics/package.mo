within Rumoca.GeneralRelativity;
package Metrics "Named metrics, finite-difference metric derivatives and curvature at a point"
  annotation(Documentation(info="<html>
<h4>Charts and parameter vectors</h4>
<table>
<tr><th>Metric</th><th>Coordinates</th><th><code>p</code></th></tr>
<tr><td><a href=\"modelica://Rumoca.GeneralRelativity.Metrics.minkowski\">minkowski</a></td><td>{ct, x, y, z}</td><td>any</td></tr>
<tr><td><a href=\"modelica://Rumoca.GeneralRelativity.Metrics.schwarzschild\">schwarzschild</a></td><td>{ct, r, &theta;, &phi;}</td><td>{r<sub>s</sub>}</td></tr>
<tr><td><a href=\"modelica://Rumoca.GeneralRelativity.Metrics.kerr\">kerr</a></td><td>{ct, r, &theta;, &phi;} Boyer-Lindquist</td><td>{r<sub>s</sub>, a}</td></tr>
<tr><td><a href=\"modelica://Rumoca.GeneralRelativity.Metrics.weakFieldPointMass\">weakFieldPointMass</a></td><td>{ct, x, y, z}</td><td>{GM, c}</td></tr>
<tr><td><a href=\"modelica://Rumoca.GeneralRelativity.Metrics.earth\">earth</a></td><td>{ct, x, y, z}, z along the spin axis</td><td>{GM, R, J2, c, J}</td></tr>
<tr><td><a href=\"modelica://Rumoca.GeneralRelativity.Metrics.cislunar\">cislunar</a></td><td>{ct, x, y, z} Earth-centred inertial</td><td>{GM<sub>E</sub>, GM<sub>M</sub>, d, &Omega;, c, &phi;<sub>0</sub>}</td></tr>
<tr><td><a href=\"modelica://Rumoca.GeneralRelativity.Metrics.reissnerNordstrom\">reissnerNordstrom</a></td><td>{ct, r, &theta;, &phi;}</td><td>{r<sub>s</sub>, r<sub>Q</sub>}</td></tr>
<tr><td><a href=\"modelica://Rumoca.GeneralRelativity.Metrics.kerrNewman\">kerrNewman</a></td><td>{ct, r, &theta;, &phi;} Boyer-Lindquist</td><td>{r<sub>s</sub>, a, r<sub>Q</sub>}</td></tr>
<tr><td><a href=\"modelica://Rumoca.GeneralRelativity.Metrics.schwarzschildDeSitter\">schwarzschildDeSitter</a></td><td>{ct, r, &theta;, &phi;}</td><td>{r<sub>s</sub>, &Lambda;}</td></tr>
<tr><td><a href=\"modelica://Rumoca.GeneralRelativity.Metrics.flrw\">flrw</a></td><td>{ct, x, y, z} comoving, spatially flat</td><td>{ct<sub>0</sub>, n} or {ct<sub>0</sub>, n, H}</td></tr>
<tr><td><a href=\"modelica://Rumoca.GeneralRelativity.Metrics.flrwCurved\">flrwCurved</a></td><td>{ct, r, &theta;, &phi;} comoving</td><td>{ct<sub>0</sub>, n, k}</td></tr>
<tr><td><a href=\"modelica://Rumoca.GeneralRelativity.Metrics.kerrSchild\">kerrSchild</a></td><td>{ct, x, y, z} Kerr-Schild, regular at the horizon</td><td>{r<sub>s</sub>}, {r<sub>s</sub>, a} or {r<sub>s</sub>, a, r<sub>Q</sub>}</td></tr>
<tr><td><a href=\"modelica://Rumoca.GeneralRelativity.Metrics.binaryKerrSchild\">binaryKerrSchild</a></td><td>{ct, x, y, z} two superposed Schwarzschild holes in Kerr-Schild form (approximate binary)</td><td>{m<sub>1</sub>, m<sub>2</sub>, x<sub>1</sub>, y<sub>1</sub>, z<sub>1</sub>, x<sub>2</sub>, y<sub>2</sub>, z<sub>2</sub>}</td></tr>
<tr><td><a href=\"modelica://Rumoca.GeneralRelativity.Metrics.isotropicSchwarzschild\">isotropicSchwarzschild</a></td><td>{ct, x, y, z} isotropic</td><td>{r<sub>s</sub>}</td></tr>
<tr><td><a href=\"modelica://Rumoca.GeneralRelativity.Metrics.ppn\">ppn</a></td><td>{ct, x, y, z} isotropic PPN gauge</td><td>{r<sub>s</sub>, &gamma;, &beta;}</td></tr>
</table>
<h4>Finite differences</h4>
<p><a href=\"modelica://Rumoca.GeneralRelativity.Metrics.derivative\">derivative</a> and
<a href=\"modelica://Rumoca.GeneralRelativity.Metrics.secondDerivative\">secondDerivative</a>
use central differences with a step per coordinate. Truncation error is
<code>O(h&sup2;)</code> and round-off is <code>O(&epsilon;/h&sup2;)</code> for the second
derivative, so a step near <code>10<sup>-3</sup></code> to <code>10<sup>-4</sup></code>
of the coordinate scale gives six to eight significant figures for
<code>O(1)</code> metrics. For a metric within <code>10<sup>-9</sup></code> of
Minkowski the curvature signal is below that floor; use the linearized tools in
<a href=\"modelica://Rumoca.GeneralRelativity.Perturbation\">Perturbation</a> with
analytic potentials instead.</p>
<p>Angular coordinates need radian-sized steps, and the step must stay away from
chart singularities: the horizon <code>r = r<sub>s</sub></code> and the axis
<code>&theta; = 0, &pi;</code>.</p>
</html>"));
end Metrics;
