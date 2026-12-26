within RumPakStd.Entities;
// SPDX-License-Identifier: Apache-2.0
package F16 "Stevens and Lewis nonlinear F-16 flight dynamics"
  extends Modelica.Icons.Package;

  // ANCHOR: physicalConstants
  constant Real metresPerFoot=0.3048;
  constant Real newtonsPerPoundForce=0.45359237*9.80665;
  constant Real radiansPerDegree=3.141592653589793/180;
  // ANCHOR_END: physicalConstants

  annotation(Documentation(info="<html>
<p>English and SI flight plants adapted from James Goppert's
<a href=\"https://github.com/jgoppert/casadi_f16/tree/898f6fd2b032dbbb8a0cfeb52906c2587b557605\">CasADi model</a>,
including his transcription of the Stevens and Lewis coefficient tables.
See the package README for units, state order, provenance, and validation.</p>
</html>"));
end F16;
