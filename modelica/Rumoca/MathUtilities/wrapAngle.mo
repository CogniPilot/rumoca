within Rumoca.MathUtilities;
function wrapAngle "Wrap an angle to the principal interval"
  input Real angle(unit = "rad");
  output Real result(unit = "rad");
algorithm
  result := atan2(sin(angle), cos(angle));
  annotation(Inline = true,
    Documentation(info="<html>
<p>The result is the principal angle in radians computed by <code>atan2(sin(angle),
cos(angle))</code>. Values near a half-turn can jump between positive and negative
&pi;. Wrap a difference of headings before comparing small changes near that boundary.</p>
</html>"));
end wrapAngle;
