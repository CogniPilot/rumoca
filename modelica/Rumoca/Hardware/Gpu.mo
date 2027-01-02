// SPDX-License-Identifier: Apache-2.0
within Rumoca.Hardware;
model Gpu "Compatibility name for Rumoca.Compute.Execution.Grid"
  extends Rumoca.Compute.Execution.Grid;
  annotation(Documentation(info="<html>
<p>This model inherits <a href=\"modelica://Rumoca.Compute.Execution.Grid\">Grid</a>. Supply
grid size, occupancy limits, work per lane and device rates. The output
<code>estimatedNs</code> excludes host enqueue and synchronization.</p>
</html>"));
end Gpu;
