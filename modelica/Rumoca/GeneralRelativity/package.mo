within Rumoca;
package GeneralRelativity "Metric curvature, stress-energy, weak-field perturbation theory, geodesics and field solvers in the (-+++) convention"
  annotation(
    Documentation(info="<html>
<h4>Conventions</h4>
<p>Spacetime indices run <code>1..4</code> in Modelica arrays and correspond to
<code>&mu; = 0..3</code>: index 1 is time and 2..4 are space. The time
coordinate is <code>x[1] = c*t</code>, so every coordinate has the dimension of
the spatial chart (metres in Cartesian charts, metres and radians in
spherical charts). The signature is <b>(&minus;,+,+,+)</b>:
the Minkowski metric is <code>diag(-1, 1, 1, 1)</code> and a timelike
four-velocity satisfies <code>g(u,u) = -c&sup2;</code>.</p>
<p>Curvature follows Misner, Thorne and Wheeler and Carroll:</p>
<ul>
<li><code>&Gamma;<sup>i</sup><sub>jk</sub> = &frac12; g<sup>il</sup>(&part;<sub>j</sub>g<sub>lk</sub> + &part;<sub>k</sub>g<sub>lj</sub> &minus; &part;<sub>l</sub>g<sub>jk</sub>)</code>,
stored as <code>Gamma[i, j, k]</code>;</li>
<li><code>R<sup>&rho;</sup><sub>&sigma;&mu;&nu;</sub> = &part;<sub>&mu;</sub>&Gamma;<sup>&rho;</sup><sub>&nu;&sigma;</sub> &minus; &part;<sub>&nu;</sub>&Gamma;<sup>&rho;</sup><sub>&mu;&sigma;</sub> + &Gamma;<sup>&rho;</sup><sub>&mu;&lambda;</sub>&Gamma;<sup>&lambda;</sup><sub>&nu;&sigma;</sub> &minus; &Gamma;<sup>&rho;</sup><sub>&nu;&lambda;</sub>&Gamma;<sup>&lambda;</sup><sub>&mu;&sigma;</sub></code>,
so a sphere has positive curvature;</li>
<li><code>R<sub>&mu;&nu;</sub> = R<sup>&lambda;</sup><sub>&mu;&lambda;&nu;</sub></code>,
<code>R = g<sup>&mu;&nu;</sup>R<sub>&mu;&nu;</sub></code>,
<code>G<sub>&mu;&nu;</sub> = R<sub>&mu;&nu;</sub> &minus; &frac12; g<sub>&mu;&nu;</sub> R</code>;</li>
<li>field equations <code>G<sub>&mu;&nu;</sub> + &Lambda; g<sub>&mu;&nu;</sub> = (8&pi;G/c<sup>4</sup>) T<sub>&mu;&nu;</sub></code>.</li>
</ul>
<p>Partial derivatives are stored with the derivative index first:
<code>dg[k, i, j] = &part;<sub>k</sub> g<sub>ij</sub></code> and
<code>ddg[k, l, i, j] = &part;<sub>k</sub>&part;<sub>l</sub> g<sub>ij</sub></code>.
All tensors returned by this library carry lower indices unless the name says
otherwise (<code>riemannMixed</code> raises the first index).</p>

<h4>Metric functions</h4>
<p>A metric is a function with the signature of
<a href=\"modelica://Rumoca.GeneralRelativity.Interfaces.MetricFunction\">Interfaces.MetricFunction</a>:
coordinates and a parameter vector in, the covariant metric out. Curvature,
geodesic and visualization functions take the metric as a functional input, so
the same code evaluates
<a href=\"modelica://Rumoca.GeneralRelativity.Metrics.schwarzschild\">Schwarzschild</a>,
<a href=\"modelica://Rumoca.GeneralRelativity.Metrics.kerr\">Kerr</a>, the weak-field
<a href=\"modelica://Rumoca.GeneralRelativity.Metrics.earth\">Earth</a> and
<a href=\"modelica://Rumoca.GeneralRelativity.Metrics.cislunar\">cislunar</a> metrics or a
user function. Metric derivatives are central finite differences with a
caller-chosen step per coordinate
(<a href=\"modelica://Rumoca.GeneralRelativity.Metrics.curvatureAt\">Metrics.curvatureAt</a>).</p>

<h4>Choose a package</h4>
<table>
<tr><th>Task</th><th>Package</th></tr>
<tr><td>Christoffel, Riemann, Ricci, Einstein, Weyl, Schouten and stress-energy tensors in any dimension; quadratic and cubic curvature invariants</td>
<td><a href=\"modelica://Rumoca.GeneralRelativity.Tensors\">Tensors</a></td></tr>
<tr><td>Curvature, torsion, non-metricity and contortion of any affine connection</td>
<td><a href=\"modelica://Rumoca.GeneralRelativity.Connections\">Connections</a></td></tr>
<tr><td>Named metrics (Schwarzschild, Kerr, Reissner-Nordstr&ouml;m, Kerr-Newman, de Sitter, FLRW, PPN, weak-field Earth and cislunar), numerical curvature and the Cotton tensor at a point</td>
<td><a href=\"modelica://Rumoca.GeneralRelativity.Metrics\">Metrics</a></td></tr>
<tr><td>Orthonormal and null tetrads, Newman-Penrose Weyl scalars, Petrov classification, energy conditions</td>
<td><a href=\"modelica://Rumoca.GeneralRelativity.Frames\">Frames</a></td></tr>
<tr><td>Vacuum, dust, perfect fluid, radiation, electromagnetic, polytrope and cosmological-constant sources</td>
<td><a href=\"modelica://Rumoca.GeneralRelativity.StressEnergy\">StressEnergy</a></td></tr>
<tr><td>Linearized gravity and gauge transformations, Newtonian limit, J2 and two-body potentials, post-Newtonian motion, PPN parameters and solar-system tests</td>
<td><a href=\"modelica://Rumoca.GeneralRelativity.Perturbation\">Perturbation</a></td></tr>
<tr><td>Gravitational lensing: cosmological distances, Einstein radii, point-mass and galaxy deflections; lens inversion from a lensed image to the mass behind it</td>
<td><a href=\"modelica://Rumoca.GeneralRelativity.Lensing\">Lensing</a></td></tr>
<tr><td>Compact binaries: post-Newtonian inspiral with radiation reaction, quadrupole waveform, merger remnant and ringdown</td>
<td><a href=\"modelica://Rumoca.GeneralRelativity.CompactBinaries\">CompactBinaries</a></td></tr>
<tr><td>FLRW cosmology: Friedmann expansion, horizons, recombination, acoustic waves and the CMB power spectrum compared with Planck 2018</td>
<td><a href=\"modelica://Rumoca.GeneralRelativity.Cosmology\">Cosmology</a></td></tr>
<tr><td>Newtonian gravity as an affine connection (Newton-Cartan): clock form, spatial cometric, field equation</td>
<td><a href=\"modelica://Rumoca.GeneralRelativity.NewtonCartan\">NewtonCartan</a></td></tr>
<tr><td>Geodesic equation, replaceable-metric and replaceable-connection geodesic models</td>
<td><a href=\"modelica://Rumoca.GeneralRelativity.Geodesics\">Geodesics</a></td></tr>
<tr><td>Lie derivatives of the metric, Killing and conformal Killing vectors</td>
<td><a href=\"modelica://Rumoca.GeneralRelativity.Symmetry\">Symmetry</a></td></tr>
<tr><td>3+1 (ADM) split: lapse, shift, extrinsic curvature, Hamiltonian and momentum constraints</td>
<td><a href=\"modelica://Rumoca.GeneralRelativity.Foliation\">Foliation</a></td></tr>
<tr><td>Differential forms: wedge, Hodge dual, interior product, exterior derivative, codifferential, Cartan structure equations</td>
<td><a href=\"modelica://Rumoca.GeneralRelativity.ExteriorCalculus\">ExteriorCalculus</a></td></tr>
<tr><td>Inline tensor expressions in index notation, such as <code>g_{&mu;&nu;} g<sup>&mu;&nu;</sup></code> or <code>R_{abcd} R<sup>abcd</sup></code>, evaluated numerically against the curvature at an event</td>
<td><a href=\"modelica://Rumoca.GeneralRelativity.IndexNotation\">IndexNotation</a></td></tr>
<tr><td>Finite-difference Poisson, spherical finite elements, method-of-lines wave propagation</td>
<td><a href=\"modelica://Rumoca.GeneralRelativity.Numerical\">Numerical</a></td></tr>
<tr><td>Spherical harmonics, Clebsch-Gordan and Wigner 3j coefficients, Gaunt integrals</td>
<td><a href=\"modelica://Rumoca.GeneralRelativity.Harmonics\">Harmonics</a></td></tr>
<tr><td>Scene stream for the Three.js viewer and its styles: embedding surface, river model, clock grid, 2+1 spacetime diagram, ray tracer; a reusable SceneRecorder</td>
<td><a href=\"modelica://Rumoca.GeneralRelativity.Visualization\">Visualization</a></td></tr>
<tr><td>Schwarzschild orbit against Newton-Cartan, curvature, Earth J2, cislunar, Poisson, constant-density and polytropic stars, wave pulse</td>
<td><a href=\"modelica://Rumoca.GeneralRelativity.Examples\">Examples</a></td></tr>
</table>

<h4>Relation to TensorGR.jl</h4>
<p>The package covers the <i>component</i> side of the Julia package
<a href=\"https://github.com/tobiasosborne/TensorGR.jl\">TensorGR.jl</a>
(Apache-2.0): everything that evaluates tensors numerically at events of a
given metric or connection. The implementation is written independently from
the standard literature; no TensorGR source is used.</p>
<table>
<tr><th>TensorGR.jl module</th><th>Here</th></tr>
<tr><td>Component calculations (<code>CTensor</code>: Christoffel, Riemann, Ricci, Einstein, Weyl, Kretschmann)</td>
<td><a href=\"modelica://Rumoca.GeneralRelativity.Tensors\">Tensors</a>, <a href=\"modelica://Rumoca.GeneralRelativity.Metrics.curvatureAt\">Metrics.curvatureAt</a>; any dimension</td></tr>
<tr><td>Curvature algebra (Weyl, Schouten, trace-free Ricci, Cotton) and invariants through cubic order, Gauss-Bonnet</td>
<td><a href=\"modelica://Rumoca.GeneralRelativity.Tensors\">Tensors</a>, <a href=\"modelica://Rumoca.GeneralRelativity.Metrics.cottonAt\">Metrics.cottonAt</a></td></tr>
<tr><td>Frame bundle and tetrads, Newman-Penrose Weyl scalars, Petrov classification, energy conditions</td>
<td><a href=\"modelica://Rumoca.GeneralRelativity.Frames\">Frames</a></td></tr>
<tr><td>Metric-affine gravity: torsion, contortion, non-metricity</td>
<td><a href=\"modelica://Rumoca.GeneralRelativity.Connections\">Connections</a> (plus Newton-Cartan in <a href=\"modelica://Rumoca.GeneralRelativity.NewtonCartan\">NewtonCartan</a>)</td></tr>
<tr><td>Exterior calculus and Cartan structure equations</td>
<td><a href=\"modelica://Rumoca.GeneralRelativity.ExteriorCalculus\">ExteriorCalculus</a></td></tr>
<tr><td>3+1 foliation, ADM constraints, Gauss-Codazzi</td>
<td><a href=\"modelica://Rumoca.GeneralRelativity.Foliation\">Foliation</a></td></tr>
<tr><td>Killing vectors</td><td><a href=\"modelica://Rumoca.GeneralRelativity.Symmetry\">Symmetry</a></td></tr>
<tr><td>Symmetry ans&auml;tze (spherical, axial, static, FLRW) as metrics</td><td><a href=\"modelica://Rumoca.GeneralRelativity.Metrics\">Metrics</a></td></tr>
<tr><td>Perturbation theory (linear order), gauge transformations</td><td><a href=\"modelica://Rumoca.GeneralRelativity.Perturbation\">Perturbation</a></td></tr>
<tr><td>PPN formalism</td><td><a href=\"modelica://Rumoca.GeneralRelativity.Metrics.ppn\">Metrics.ppn</a>, <a href=\"modelica://Rumoca.GeneralRelativity.Perturbation\">Perturbation</a></td></tr>
<tr><td>Matter and equations of state, TOV solver</td>
<td><a href=\"modelica://Rumoca.GeneralRelativity.StressEnergy\">StressEnergy</a>, <a href=\"modelica://Rumoca.GeneralRelativity.Examples.StarInterior\">Examples.StarInterior</a>, <a href=\"modelica://Rumoca.GeneralRelativity.Examples.PolytropeStar\">Examples.PolytropeStar</a></td></tr>
<tr><td>Geodesics</td><td><a href=\"modelica://Rumoca.GeneralRelativity.Geodesics\">Geodesics</a></td></tr>
<tr><td>Spherical harmonics, Clebsch-Gordan, Gaunt integrals</td><td><a href=\"modelica://Rumoca.GeneralRelativity.Harmonics\">Harmonics</a> (scalar harmonics only)</td></tr>
</table>
<p>Not reproduced, because they manipulate symbolic expressions rather than
numbers and Modelica has no term-rewriting runtime: the abstract tensor AST,
Butler-Portugal index canonicalization, rewrite rules and
<code>solve_tensors</code>, symbolic perturbation to arbitrary order and Isaacson
averaging, quadratic actions, spin projectors and particle spectra, Feynman
rules, Horndeski/DHOST/bimetric actions, covariant phase space, Clifford and
Dirac-trace algebra, and LaTeX output. LaTeX-style index expressions are
accepted as <i>numeric</i> input by
<a href=\"modelica://Rumoca.GeneralRelativity.IndexNotation\">IndexNotation</a>. Vector and tensor
harmonics are also not included.</p>

<h4>Units</h4>
<p>Every function takes <code>c</code> and <code>G</code> explicitly where they
enter. Pass SI values from
<a href=\"modelica://Rumoca.GeneralRelativity.Constants\">Constants</a> for Earth and
cislunar work, or <code>c = 1</code>, <code>G = 1</code> for geometric units,
where mass is a length (<code>GM/c&sup2;</code>) and the Schwarzschild radius is
<code>2M</code>. The weak-field examples use post-Newtonian equations of motion
rather than finite differences of a metric that differs from Minkowski by one
part in 10<sup>9</sup>; see
<a href=\"modelica://Rumoca.GeneralRelativity.Perturbation\">Perturbation</a> for why.</p>

<h4>Example</h4>
<pre>GeneralRelativity.Tensors.Curvature k =
  GeneralRelativity.Metrics.curvatureAt(
    GeneralRelativity.Metrics.schwarzschild, {0, 10, Modelica.Constants.pi/2, 0},
    {2.0}, {1e-3, 1e-3, 1e-3, 1e-3});
// k.ricci is zero, k.kretschmann is 12*rs^2/r^6 = 48e-6</pre>
<pre>GeneralRelativity.IndexNotation.TensorSystem sys =
  GeneralRelativity.IndexNotation.systemAt(
    GeneralRelativity.Metrics.schwarzschild, {0, 10, Modelica.Constants.pi/2, 0},
    {2.0}, {1e-3, 1e-3, 1e-3, 1e-3});
GeneralRelativity.IndexNotation.scalar(sys, \"R_{abcd} R^{abcd}\")  // the same 48e-6, typed as text
GeneralRelativity.IndexNotation.scalar(sys, \"g_{mu nu} g^{mu nu}\")  // 4</pre>
<p><a href=\"modelica://Rumoca.GeneralRelativity.Examples.SchwarzschildOrbit\">Examples.SchwarzschildOrbit</a>
integrates a precessing orbit and checks the conserved energy and angular momentum;
<a href=\"modelica://Rumoca.GeneralRelativity.Examples.SchwarzschildOrbitScene\">SchwarzschildOrbitScene</a>
adds the Newton-Cartan body integrated from the same initial data and the scene
stream for <code>examples/general_relativity/threejs/index.html</code>, which animates both.</p>
</html>"));
end GeneralRelativity;
