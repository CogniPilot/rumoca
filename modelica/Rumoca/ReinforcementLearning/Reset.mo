// SPDX-License-Identifier: Apache-2.0
within Rumoca.ReinforcementLearning;
partial function Reset "Start an episode and return its initial observation"
  input Integer stateCount "Number of scalars in the environment state";
  input Integer observationCount "Number of scalars given to the policy";
  input Integer seed "Episode seed maintained separately from the action sampling state";
  output Real state[stateCount] "State to pass to the first Step call";
  output Real observation[observationCount] "Input to the first policy decision";
  annotation(Documentation(info="<html>
<p>Start an episode and return its state and initial observation.
The state holds all evolving environment data, including any episode clock,
actuator memory or environment random state. The observation contains the
features available to the agent.</p>
<p>A randomized environment can use <code>seed</code> to select its initial conditions.
Return the same state and observation for the same inputs.</p>
</html>"));
end Reset;
