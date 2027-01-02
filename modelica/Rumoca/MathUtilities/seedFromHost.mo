within Rumoca.MathUtilities;
function seedFromHost "Signed 32-bit seed from the initialization instant and process"
  input Integer milliseconds "Milliseconds since midnight";
  input Integer processId;
  output Integer seed;
protected
  // Real keeps the full product exact even with a 32-bit Integer host.
  Real value;
algorithm
  value := 1.0 + milliseconds + 6007.0*processId;
  seed := integer(mod(value + 2147483648.0, 4294967296.0) - 2147483648.0);
  annotation(Documentation(info="<html>
<p>The host supplies both the time within the day and the process identifier. Record the
resulting signed seed to replay a run. Reusing the same pair reproduces the same seed,
and different pairs can coincide.</p>
</html>"));
end seedFromHost;
