// SPDX-License-Identifier: Apache-2.0
within Rumoca.ReinforcementLearning;
partial function Step "Apply one policy action"
  input Real state[:] "State returned by Reset or the preceding step";
  input Real action[:] "Policy action in the environment's declared order";
  input Integer observationCount "Number of scalars given to the policy";
  output Real nextState[size(state,1)] "State after one control interval";
  output Real observation[observationCount] "Observation associated with nextState";
  output Real reward "Reward earned over this control interval";
  output Boolean terminal "True when the next action requires a new episode";
  output Boolean succeeded "True when the environment step succeeded";
  annotation(Documentation(info="<html>
<p>Advance the environment by one control interval. Apply the task's action
scaling and limits inside this function. For example, a task can convert a
normalized action to a joint position target before integrating the plant.</p>
<p>Set <code>terminal</code> when the episode ends. The trainer then starts
a new episode with <a href='modelica://Rumoca.ReinforcementLearning.Reset'>Reset</a>
before selecting its next action. Return finite arrays and reward even when
reporting <code>succeeded=false</code>. The trainer counts failed steps.
Use <code>terminal=true</code> as well when recovery requires a new episode.</p>
</html>"));
end Step;
