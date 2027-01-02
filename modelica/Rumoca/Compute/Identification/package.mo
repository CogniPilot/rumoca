// SPDX-License-Identifier: Apache-2.0
within Rumoca.Compute;
package Identification "Measurement workloads, calibration and prediction"
  annotation(Documentation(info="<html>
<p>Use measured workloads to fit timing models. Keep training and evaluation workloads
separate when checking prediction error. Compare costs at the same execution boundary,
including transfers only when the measured interval includes them.</p>
</html>"));
end Identification;
