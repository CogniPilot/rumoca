within Rumoca.Control;

// SPDX-License-Identifier: Apache-2.0

record PidState "Numeric state of one sampled PID transition"
  Real integralContribution "Integral contribution in command units";
  Real error "Previous sampled tracking error";
  Real derivative "Filtered error derivative";
  annotation(Documentation(info="<html>
<p>Carry all three values between calls to
<a href=\"modelica://Rumoca.Control.pidTransition\">pidTransition</a>. The integral
contribution already has command units. The previous error and derivative determine the next
filtered derivative, so their initialization affects the first sample.</p>
</html>"));
end PidState;
