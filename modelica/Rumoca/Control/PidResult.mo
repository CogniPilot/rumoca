within Rumoca.Control;

// SPDX-License-Identifier: Apache-2.0

record PidResult "Algebraic outputs of one sampled PID transition"
  Real unconstrainedCommand;
  Real command;
  Real preview "Integral-free command";
  annotation(Documentation(info="<html>
<p>Compare the unclipped and clipped commands to detect saturation. The preview omits the
previous integral contribution but still applies the command bounds. It can differ from the
command even when neither is at a limit.</p>
</html>"));
end PidResult;
