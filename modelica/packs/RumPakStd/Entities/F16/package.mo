within RumPakStd.Entities;
// SPDX-License-Identifier: Apache-2.0
package F16 "F-16 · Game-quality, low-fidelity model for game purposes only. Unsuitable for flight training, operational planning, weapons evaluation, or real-world use."

  // ANCHOR: physicalConstants
  constant Real metresPerFoot=0.3048;
  constant Real newtonsPerPoundForce=0.45359237*9.80665;
  constant Real radiansPerDegree=3.141592653589793/180;
  // ANCHOR_END: physicalConstants

  annotation(Documentation(info="<html>
<p><strong>Intended use.</strong> These control algorithms are simplified models for simulation, research, and teaching. They do not represent the operational flight control systems of an F-16. Do not use them to operate an aircraft or for flight training.</p>
<p>English and SI flight plants adapted from James Goppert's
<a href=\"https://github.com/jgoppert/casadi_f16/tree/898f6fd2b032dbbb8a0cfeb52906c2587b557605\">CasADi model</a>,
including his transcription of the Stevens and Lewis coefficient tables.
See the package README for units, state order, provenance, and validation.</p>
</html>"));
end F16;
