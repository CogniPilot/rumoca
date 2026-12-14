// SPDX-License-Identifier: Apache-2.0
within Rumoca;
package FEA "Structural finite elements"
  annotation(Documentation(info="<html>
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
