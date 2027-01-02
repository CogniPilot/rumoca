within Rumoca.MathUtilities;
function rateLimit "Limit the change from a current value to a target"
  input Real target;
  input Real current;
  input Real maxStep;
  output Real result;
algorithm
  result := current + MathUtilities.clip(target - current, -maxStep, maxStep);
  annotation(Inline = true,
    Documentation(info="<html>
<p>Pass a nonnegative change per update in the units of the signal. For a limit of 2 m/s
sampled every 0.1 s, use a maximum position step of 0.2 m. With a target of 3 m and a
current value of 1 m the next value is 1.2 m.</p>
</html>"));
end rateLimit;
