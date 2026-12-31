within Rumoca.Planning.Bezier;
function continuousHeadings
  "Add whole turns so that each heading is at most half a turn from the last"
  input Real yaw[:](each unit = "rad") "Heading at each waypoint";
  output Real heading[size(yaw, 1)](each unit = "rad")
    "The same directions without a jump across the end of the angle range";
protected
  constant Real pi = 2.0 * asin(1.0);
  constant Real rounding(unit = "rad") = 1.0e-9
    "Margin that keeps a rounded half turn a half turn";
  Real turn(unit = "rad") "Step between two headings as given";
  Real added(unit = "rad") "Whole turns added so far";
algorithm
  heading := yaw;
  added := 0.0;
  for i in 2:size(yaw, 1) loop
    turn := yaw[i] - yaw[i - 1];
    if abs(turn) > pi + rounding then
      added := added + MathUtilities.wrapAngle(turn) - turn;
    end if;
    heading[i] := yaw[i] + added;
  end for;
  annotation(Documentation(info = "<html>
    <p>A heading names a direction, so 181 and -179 degrees are the same
    waypoint heading. Interpolating the numbers themselves would turn the long
    way round. A step of at most half a turn is kept as given, so a half turn
    keeps the direction its sign asks for.</p>
  </html>"));
end continuousHeadings;
