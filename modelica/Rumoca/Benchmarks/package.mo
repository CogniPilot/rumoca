// SPDX-License-Identifier: Apache-2.0
within Rumoca;
package Benchmarks "Reference implementations for performance benchmarks"
  annotation(Documentation(info = "<html>
<p>Start with <a href=\"modelica://Rumoca.Benchmarks.MuJoCo.Examples.ArithmeticChecks\">ArithmeticChecks</a>
for small numerical comparisons. The
<a href=\"modelica://Rumoca.Benchmarks.MuJoCo.Examples\">replay examples</a>
isolate parts of a physics step. Check that inputs, arithmetic precision and
the portion of the step being measured agree before comparing timings.</p>
</html>"));
end Benchmarks;
