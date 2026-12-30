// SPDX-License-Identifier: Apache-2.0
within Rumoca;
package ReinforcementLearning "Environment interfaces and policy training methods"
  annotation(Documentation(info="<html>
<p>This package trains policies that select actions for a simulated environment.
The environment defines the observations, physical action limits and reward.
The learning method adjusts policy parameters using the rewards it receives.</p>
<h4>Methods</h4>
<table>
<tr><th>Method</th><th>Use</th><th>Data from the environment</th></tr>
<tr><td><a href='modelica://Rumoca.ReinforcementLearning.PPO'>PPO</a></td>
<td>Train a continuous-action neural policy</td><td>Observation, reward and episode boundary for each action</td></tr>
<tr><td><a href='modelica://Rumoca.ReinforcementLearning.HostedPPO'>HostedPPO</a></td>
<td>Train a continuous-action policy in independently stepped simulation instances</td>
<td>Finite rollouts containing observations, sampled action noise, and rewards</td></tr>
<tr><td><a href='modelica://Rumoca.ReinforcementLearning.FirstOrderPolicyOptimization'>FirstOrderPolicyOptimization</a></td>
<td>Differentiate the return through a finite rollout or fit fixed action targets</td>
<td>State transitions, observations, rewards and their transpose derivatives</td></tr>
<tr><td><a href='modelica://Rumoca.ReinforcementLearning.CrossEntropy'>CrossEntropy</a></td>
<td>Search a vector of policy parameters</td><td>Score for each completed episode</td></tr>
</table>
<h4>Getting started</h4>
<p>In <a href='modelica://Rumoca.ReinforcementLearning.Examples.PointControl'>PointControl</a>,
the policy moves a point along one axis. The example supplies
<a href='modelica://Rumoca.ReinforcementLearning.Reset'>Reset</a> to start an episode
and <a href='modelica://Rumoca.ReinforcementLearning.Step'>Step</a> to advance it
by one action. The same interface can describe a robot controller.</p>
<p>To offer a task in Rumoca Lab, add a
<a href='modelica://Rumoca.ReinforcementLearning.TrainingTask'>TrainingTask</a>
record to the <code>TrainingTasks</code> model in your pack. Lab reads the
entity, training method and rollout timing from this record.</p>
</html>"));
end ReinforcementLearning;
