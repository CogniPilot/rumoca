// SPDX-License-Identifier: Apache-2.0
within;
model ProbeGrid "Resource tests for an RTX 3090"
  extends Rumoca.Compute.Execution.WarpGrid(
    redeclare model Device = Rumoca.Compute.Hardware.Rtx3090);
end ProbeGrid;
