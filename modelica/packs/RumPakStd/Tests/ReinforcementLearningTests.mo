// SPDX-License-Identifier: Apache-2.0
within RumPakStd.Tests;
package ReinforcementLearningTests "Tests for native policy training"
  import RL = Rumoca.ReinforcementLearning;
  import PPO = Rumoca.ReinforcementLearning.PPO;

  model ValueRegression "The return cannot leak through a reset into the previous episode"
    Real continuing, timeout, terminal, averaged;
    Real loss[2], stats[2], residuals[2], quality[2];
  equation
    continuing = RL.ValueFit.lambdaReturn(2,4,10,false,false,0.5,0.75);
    timeout = RL.ValueFit.lambdaReturn(2,4,10,false,true,0.5,0.75);
    terminal = RL.ValueFit.lambdaReturn(2,4,10,true,true,0.5,0.75);
    loss = RL.ValueFit.objective(8,2,4);
    stats = RL.ValueFit.updateStatistics(0,4,8,20,4,0.25,1e-6);
    residuals = RL.ValueFit.qualityContribution(1,2,8,2) + RL.ValueFit.qualityContribution(8,6,8,2);
    quality = RL.ValueFit.quality(2,residuals);
    assert(abs(quality[1]-2.5)+abs(quality[2]-0.375)<1e-12,"Incorrect critic quality");
    averaged = RL.PolicyWindow.average(1,5,0.75);
    assert(abs(continuing-6.25)+abs(timeout-4)+abs(terminal-2)<1e-12,"Incorrect return");
    assert(max(abs(loss-{0.5,-0.5}))<1e-12,"Incorrect squared loss or derivative");
    assert(max(abs(stats-{0.5,3.25}))<1e-12,"Incorrect statistics");
    assert(abs(averaged-2)<1e-12,"Incorrect averaged parameter");
  end ValueRegression;

  model PollenVelocityChannels "Pollen flat-velocity policy networks receive every channel in the reference order"
    import Walk = RumPakStd.Entities.Microduck.FlatWalking;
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

  model FirstOrderPoint "Both paths should improve the same closed-loop return"
    extends RL.Examples.FirstOrderPoint;
  equation
    assert(objective[4] > objective[1]+0.01,"Direct policy update did not improve return");
  end FirstOrderPoint;

  model TargetPoint "The target is held fixed during the two regression passes"
    extends RL.Examples.FirstOrderPoint(regressionSteps=2);
  equation
    assert(objective[4] > objective[1]+0.01,"Target regression did not improve return");
  end TargetPoint;

  model FirstOrderGradient "Check both policy coefficients over a reset and a partial episode"
    import FO = Rumoca.ReinforcementLearning.FirstOrderPolicyOptimization;
    import Env = Rumoca.ReinforcementLearning.Examples;
    output Real gradientError[2];
    output Real returnError;
  protected
    function evaluate "Forward-only reference with a reset after step three"
      input Real weights[2];
      output Real score;
    protected
      Real x;
    algorithm
      score := 0;
      x := 0;
      for t in 1:5 loop
        x := x+0.2*(weights[1]*x+weights[2]);
        score := score-0.8^mod(t-1,3)*(1-x)^2/5;
        if t == 3 then
          x := 0;
        end if;
      end for;
    end evaluate;

    function check
      input Real weights[2];
      output Real errors[2];
      output Real mismatch;
    protected
      constant Real h = 1e-5;
      Real unused[2];
      Real values[1];
      Real gradient[2];
      Real delta[2];
    algorithm
      (unused,values,gradient) := FO.train(function Env.resetPoint(),function Env.stepPoint(),
        function Env.reversePoint(),function FO.affine(),function FO.affinePullback(),
        weights,2,1,{0.2},2,5,1,0.01,discount=0.8);
      mismatch := abs(values[1]-evaluate(weights));
      for i in 1:2 loop
        delta := {if i == j then h else 0.0 for j in 1:2};
        errors[i] := abs(gradient[i]-(evaluate(weights+delta)-evaluate(weights-delta))/(2*h));
      end for;
    end check;
  equation
    (gradientError,returnError) = check({0.4+time,-0.3});
    assert(returnError < 1e-12 and max(gradientError) < 1e-8,
      "Check discount, observation feedback and the terminal cut in the rollout derivative");
  end FirstOrderGradient;

  model RegressionCheck "Check the action gradient, reflection, masks and a two-step Adam update"
    constant Real h=1e-5;
    Real factors[2];
    Real loss[3];
    Real plus[3];
    Real minus[3];
    Real masked[3];
    Real hidden[2];
    Real clipped;
    Real moment[3];
    Real second[3];
  equation
    factors = RL.ActorFit.weights(1,1,{4,2},2,0.1);
    loss = RL.ActorFit.objective(2,1,-1,0.5,factors);
    plus = RL.ActorFit.objective(2+h,1,-1-2*h,0.5,factors);
    minus = RL.ActorFit.objective(2-h,1,-1+2*h,0.5,factors);
    masked = RL.ActorFit.objective(3,-1,0,2,RL.ActorFit.weights(0,1,{0,0},2,0.1));
    hidden = RL.ActorFit.activate(-log(2.0),0,1);
    clipped = RL.ActorFit.clip(3,25,1,0.1);
    moment = RL.Adam.advance(2,clipped,0,0,0,0.9,0.95,1e-8,RL.Adam.corrections(1,0.9,0.95));
    second = RL.Adam.advance(moment[1],clipped,moment[2],moment[3],0.01,0.9,0.95,1e-8,
      RL.Adam.corrections(2,0.9,0.95));
    assert(abs(loss[1]-0.0875) < 1e-10 and max(abs(masked)) < 1e-10,
      "The two losses have distinct live counts and both exclude masked rows");
    assert(abs((plus[1]-minus[1])/(2*h)-(loss[2]-2*loss[3])) < 1e-8,
      "The directional derivative must include the mirrored prediction");
    assert(max(abs(hidden-{-0.5,0.5})) < 1e-10 and abs(clipped-0.1) < 1e-10,
      "ELU slopes and global then element clipping must agree");
    assert(max(abs(moment-{2,0.01,0.0005})) < 1e-10 and
      max(abs(second-{2-0.001/(0.1+1e-8),0.019,0.000975})) < 1e-10,
      "A zero learning rate still advances the bias-corrected moments");
  end RegressionCheck;

  model ActionTargetCheck "Check live rows, physical units, and clipping one outlier"
    output Real target[5,2];
    output Real inactive[2,2];
    Integer live;
    Integer emptyCount;
    Real rms;
  equation
    (target,live) = RL.ActionTargets.build(zeros(5,2),[1,0;0,3;5,0;0,-999;0,0],{2,1},1,1);
    (inactive,emptyCount) = RL.ActionTargets.build(ones(2,2),zeros(2,2),{1,1},1,2);
    rms = sqrt((4*(target[:,1]*target[:,1])+target[:,2]*target[:,2])/8);
    assert(live == 4 and abs(rms-1) < 1e-10 and max(abs(target[5,:])) < 1e-12,
      "Inactive rows must stay fixed and be excluded from the physical RMS");
    assert(abs(target[3,1]-4*target[1,1]) < 1e-10 and abs(target[4,2]+target[3,1]) < 1e-10,
      "Expected clipping to the median of the four nonzero norms");
    assert(emptyCount == 0 and max(abs(inactive-ones(2,2))) < 1e-12,
      "An entirely masked batch must not move");
  end ActionTargetCheck;
  annotation(Documentation(info="<html>
<p>Use <code>ValueRegression</code> to check that a return stops at reset.
<code>GradientSmoke</code> compares the PPO reverse derivative with a central directional
difference. These checks address numerical behavior independently of policy performance.</p>
</html>"));
end ReinforcementLearningTests;
