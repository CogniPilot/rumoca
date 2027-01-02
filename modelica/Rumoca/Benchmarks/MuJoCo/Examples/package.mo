// SPDX-License-Identifier: Apache-2.0
within Rumoca.Benchmarks.MuJoCo;
package Examples "Solver replays and arithmetic checks"
  extends Modelica.Icons.ExamplesPackage;
  annotation(Documentation(info="<html>
<p>Begin with
<a href=\"modelica://Rumoca.Benchmarks.MuJoCo.Examples.ArithmeticChecks\">ArithmeticChecks</a>
to inspect small numerical checks in isolation. Its packed matrix example expects
{29,47,0}, including an empty last row. These assertions compare arithmetic results.
They do not measure execution time or establish agreement on a full simulation.</p>
</html>"));
end Examples;
