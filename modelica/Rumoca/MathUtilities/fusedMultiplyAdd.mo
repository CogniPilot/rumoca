// SPDX-License-Identifier: Apache-2.0
within Rumoca.MathUtilities;
pure function fusedMultiplyAdd "Multiply and add with one rounding"
  input Real a "First product operand";
  input Real b "Second product operand";
  input Real c "Addend";
  output Real result "The fused result of a*b+c";
  external "C" result = fma(a, b, c)
    annotation(Include = "#include <math.h>");
  annotation(Documentation(info = "<html>
<p>Computes the product plus the addend with one rounding. This is the
C99 <code>fma</code> operation. The function is useful for numerical methods
that specify fusion explicitly. An ordinary Modelica multiply followed by
an add has a separate rounding at each operation in Rumoca.</p>
</html>"));
end fusedMultiplyAdd;
