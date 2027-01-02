// SPDX-License-Identifier: Apache-2.0
within Rumoca.Actuators;
function sampleDelay "Advance a shared integer-sample command delay"
  input Real history[:,:] "Previous commands, most recent first";
  input Real command[size(history,2)];
  input Integer steps "Lag in calls, from zero to the history length";
  input Boolean reset "Use the first command until enough samples arrive";
  output Real nextHistory[size(history,1),size(history,2)];
  output Real applied[size(history,2)];
algorithm
  assert(steps >= 0 and steps <= size(history,1), "Command delay exceeds its history");
  applied := if reset or steps == 0 then command else history[steps,:];
  for i in 1:size(history,1) loop
    nextHistory[i,:] := if reset or i == 1 then command else history[i-1,:];
  end for;
  annotation(Documentation(info="<html>
<p>Store one command per row with the newest first and one column per channel. Feed
<code>nextHistory</code> back on the next call. A lag of one returns the previous command,
zero passes the current one through, and reset fills all rows with the current command. The
lag cannot exceed the row count.</p>
</html>"));
end sampleDelay;
