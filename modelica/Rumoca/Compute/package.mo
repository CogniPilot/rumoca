// SPDX-License-Identifier: Apache-2.0
within Rumoca;
package Compute "Device specifications and execution time models"
  annotation(Documentation(info="<html>
<p>Compare modeled execution and transfer costs with
<a href=\"modelica://Rumoca.Compute.Execution.RoundTrip\">RoundTrip</a>. Start with a device
profile from <a href=\"modelica://Rumoca.Compute.Hardware\">Hardware</a> and supply times in
nanoseconds. These estimates depend on the workload and calibration. They do not select a
compiler target or measure your computer.</p>
</html>"));
end Compute;
