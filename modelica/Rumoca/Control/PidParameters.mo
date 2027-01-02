within Rumoca.Control;

// SPDX-License-Identifier: Apache-2.0

record PidParameters "Tuning for the shared sampled PID controller"
  Real samplePeriod(unit="s", min=1.0e-9) = 0.02;
  Real kp = 0.0;
  Real ki = 0.0;
  Real kd = 0.0;
  Real integralLimit(min=0.0) = 1.0;
  Real commandMin = -1.0;
  Real commandMax = 1.0;
  Real trackingTime(unit="s", min=1.0e-9) = 0.1
    "Applied-command anti-windup tracking time constant";
  Real derivativeCutoffHz(unit="Hz", min=0.0) = 0.0
    "Positive cutoff enables first-order filtering; zero uses the raw derivative";
  annotation(Documentation(info="<html>
<p>All gains start at zero. For a proportional-only example, set <code>kp=0.5</code> and start
with zero state. The default sample period is 0.02 s and the command bounds are −1 and 1. Set
a positive cutoff in hertz to filter the error derivative.</p>
</html>"));
end PidParameters;
