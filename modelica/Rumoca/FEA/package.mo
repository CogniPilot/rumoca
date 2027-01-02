// SPDX-License-Identifier: Apache-2.0
within Rumoca;
package FEA "Structural finite elements"
  annotation(Documentation(info="<html>
<p>A one-element check needs no mesh file. Call
<code>Rumoca.FEA.cantilever({1},{1000},{0},3)</code> for a 1 m beam with bending
stiffness 1000 N·m² and a 3 N tip load. The clamped node stays fixed. The second node
should move 0.001 m and rotate 0.0015 rad.</p>
<p>Structural finite-element models and functions in SI units.</p>

<h4>Static bending</h4>
<p>Use <a href=\"modelica://Rumoca.FEA.cantilever\">cantilever</a> for
small-deflection bending of a straight, slender beam with a clamped root.
Provide the element lengths, bending stiffness and transverse loading in
root-to-tip order. The function returns the nodal displacement and slope
and the inboard bending moment of each element.</p>

<h4>Verification</h4>
<p>The ACA01 example checks four meshes against the published OpenJFEM SOL 101
cantilever decks. The benchmark compares signed tip displacement, rotation
and clamp reaction at a prescribed load.</p>

<h4>References</h4>
<ul>
<li>M. J. Turner, R. W. Clough, H. C. Martin and L. J. Topp,
<a href=\"https://doi.org/10.2514/8.3664\">Stiffness and Deflection Analysis
of Complex Structures</a>, 1956. Direct stiffness assembly.</li>
<li>TU Delft, <a href=\"https://teachbooks.tudelft.nl/computational-modelling/structural_linear/euler_bernouilli.html\">Euler–Bernoulli beam elements</a>.
Weak form, cubic Hermite interpolation and element stiffness.</li>
</ul>
</html>"));
end FEA;
