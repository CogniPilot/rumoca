// SPDX-License-Identifier: Apache-2.0
within RumPakStd.Tests;
package ReinforcementLearningTests "Tests for native policy training"
  import RL = Rumoca.ReinforcementLearning;
  import PPO = Rumoca.ReinforcementLearning.PPO;

  model PollenVelocityChannels "Pollen flat-velocity policy networks receive every channel in the reference order"
    import Walk = RumPakStd.Entities.Humanoid.Microduck.FlatWalking;
    Real observation[Walk.pollenActorObservations];
    Real critic[Walk.pollenCriticObservations];
    Real score;
    Real atTarget;
    Real held(start=0,fixed=true);
  equation
    der(held) = 1;
    observation = Walk.pollenActorObservation({1,2,3},{4,5,6},{i+6.0 for i in 1:15},
      {i+21.0 for i in 1:15},{i+36.0 for i in 1:15},
      Walk.Commands({52,53,54},{55,56,57,58},{59,60,61,62,63,64},65));
    critic = Walk.pollenCriticObservation(observation,{66,67,68},{69,70},{71,72},{73,74},
      {75,76,77,78,79,80});
    score = Walk.headPoseTracking(cat(1,fill(5,5),{0,0.5,-0.5,1},fill(5,6)),zeros(15),zeros(4));
    atTarget = Walk.headPoseTracking(cat(1,fill(5,5),{0.75,0.25,0.875,0.5},fill(5,6)),
      fill(0.5,15),{0.25,-0.25,0.375,0});
    assert(max(abs(observation-{i+0.0 for i in 1:65})) < 1e-12,"Unexpected Pollen actor channel order");
    assert(max(abs(critic-cat(1,{66.0,67,68},{i+0.0 for i in 1:54},
      {i+0.0 for i in 69:80},{i+0.0 for i in 55:65}))) < 1e-12,"Unexpected Pollen critic channel order");
    assert(abs(score-(1+2*exp(-1)+exp(-4))/4) < 1e-12,"Expected per-joint Pollen head-pose tracking");
    assert(abs(atTarget-1) < 1e-12,"Head pose commands are relative to the reference angles");
  end PollenVelocityChannels;

  model Smoke "Native checks for episode boundaries, clipped loss and the first Adam update"
    output Real advantage[3];
    output Real valueTarget[3];
    output Real loss;
    output Real weights[2], firstMoment[2], secondMoment[2];
    Real clockState(start=0,fixed=true);
  equation
    der(clockState) = 1;
    (advantage,valueTarget) = PPO.advantages({1,2,3},{0.3,0.2,0.4},
      {false,true,false},0.5,0.9,0.8);
    loss = PPO.sampleLoss(log(1.5),0,2,0.4,0,0.5,0.1,0.2,1,0.01);
    (weights,firstMoment,secondMoment) = PPO.adam({1,-1},{2,-2},zeros(2),zeros(2),1,0.01);
    assert(max(abs(advantage-{2.176,1.8,3.05})) < 1e-10,"An advantage crossed an episode boundary");
    assert(max(abs(valueTarget-{2.476,2,3.45})) < 1e-10,"Incorrect value targets");
    assert(abs(loss+2.311) < 1e-10,"Incorrect clipped PPO loss");
    assert(max(abs(weights-{0.99,-0.99})) < 1e-9,"Incorrect first Adam update");
    assert(max(abs(firstMoment-{0.2,-0.2})) < 1e-10,"Incorrect first moment");
    assert(max(abs(secondMoment-fill(0.004,2))) < 1e-10,"Incorrect second moment");
  end Smoke;

  model LossSlope "PPO loss with one tunable log probability for derivative checks"
    parameter Real logProbability=log(1.1);
    Real integratedLoss(start=0,fixed=true);
  equation
    der(integratedLoss) = PPO.sampleLoss(logProbability,0,2,0,0,0,0,0.2,0,0);
  end LossSlope;

  model TrainPoint "Train a point position policy with the same trainer as MicroDuck"
    extends RL.Examples.PointControl;
  equation
    assert(abs(completedTransitions-16) < 0.5 and stepFailures < 0.5,"Expected 16 successful point transitions");
    assert(min(headWeightChange) > 0,"Expected both policy heads to update");
  end TrainPoint;

  model GradientSmoke "Compare the PPO reverse pass against a central directional derivative"
    Real error;
  protected
    function directionalError
      input Real offset;
      output Real error;
    protected
      constant Integer hiddenCount = 3;
      constant Integer actionCount = 2;
      constant Integer parameterCount = 18;
      constant Real delta = 1e-5;
      Real weights[parameterCount];
      Real direction[parameterCount];
      Real observation[1];
      Real mean[actionCount];
      Real action[actionCount];
      Real value;
      Real hidden[hiddenCount];
      Real logDensity;
      Real loss;
      Real hi;
      Real lo;
      Real gradient[parameterCount];
      Real scratch[parameterCount];
    algorithm
      weights := {0.03*sin(i) for i in 1:parameterCount};
      direction := {cos(2*i)/sqrt(parameterCount) for i in 1:parameterCount};
      observation := {0.2*cos(1+offset)};
      (mean,value,hidden) := PPO.policy(weights,observation,actionCount,hiddenCount);
      action := mean+{0.1*sin(i) for i in 1:actionCount};
      logDensity := PPO.logProbability(action,mean);
      (loss,gradient) := PPO.sampleGradient(weights,observation,action,hiddenCount,logDensity,0.8,value,value+0.5);
      (hi,scratch) := PPO.sampleGradient(
        weights+delta*direction,observation,action,hiddenCount,logDensity,0.8,value,value+0.5);
      (lo,scratch) := PPO.sampleGradient(
        weights-delta*direction,observation,action,hiddenCount,logDensity,0.8,value,value+0.5);
      error := abs(gradient*direction-(hi-lo)/(2*delta));
    end directionalError;
  equation
    error = directionalError(time);
    assert(error < 1e-8,"The PPO reverse pass must match the numerical derivative");
  end GradientSmoke;
end ReinforcementLearningTests;
