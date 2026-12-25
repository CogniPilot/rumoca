// SPDX-License-Identifier: Apache-2.0
within;
model HostedPolicyAction "Expose the checked policy action for each resident CUDA worker"
  import Policy = Rumoca.ReinforcementLearning.HostedPPO;
  input Real weights[Policy.features] = zeros(Policy.features);
  input Real observation[Policy.features] = zeros(Policy.features);
  input Real perturbation = 0;
  input Boolean linear = false;
  output Real action;
protected
  Clock decision = Clock(1, 50);
equation
  when decision then
    action = Policy.actionFromObservation(sample(weights), sample(observation), sample(perturbation), sample(linear));
  end when;
end HostedPolicyAction;
