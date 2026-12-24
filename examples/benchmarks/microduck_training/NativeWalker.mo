// SPDX-License-Identifier: Apache-2.0
package NativeWalker "Native PPO training for flat-ground MicroDuck velocity tracking"
  import RL = Rumoca.ReinforcementLearning;
  import PPO = Rumoca.ReinforcementLearning.PPO;
  import A = RumPakStd.Entities.Microduck.ArticulatedMechanics;
  import Task = RumPakStd.Entities.Microduck.FlatWalking;

  constant Integer positionEnd = A.positions;
  constant Integer velocityEnd = positionEnd+A.dofs;
  constant Integer accelerationEnd = velocityEnd+A.dofs;
  constant Integer actionEnd = accelerationEnd+A.hinges;
  constant Integer walkerStateCount = actionEnd+1;
  constant Real walkingCommand[3] = {0.25,0,0};

  function reset "Start upright with the servos at their home targets"
    extends RL.Reset;
    input Real command[3];
  algorithm
    state := cat(1,Task.spawn,zeros(2*A.dofs+A.hinges+1));
    observation := Task.observe(Task.spawn,zeros(A.dofs),command,zeros(A.hinges));
  end reset;

  function step "Advance the walker by one control tick with a one-tick actuator delay"
    extends RL.Step;
    input A.Geometry rig;
    input A.ReferenceInertia reference;
    input Real command[3];
  protected
    Real position[A.positions];
    Real velocity[A.dofs];
    Real acceleration[A.dofs];
    Real previousAction[A.hinges];
    Real age;
    Boolean fallen;
  algorithm
    previousAction := state[accelerationEnd+1:actionEnd];
    (position,velocity,acceleration,succeeded) := Task.advance(rig,reference,
      state[1:positionEnd],state[positionEnd+1:velocityEnd],
      state[velocityEnd+1:accelerationEnd],previousAction);
    (reward,fallen) := Task.reward(position,velocity,command,action,previousAction);
    assert(max(abs(velocity)) < 1e4 and max(abs(position)) < 1e4,
      "MicroDuck produced invalid state during training");
    age := state[walkerStateCount]+1;
    terminal := fallen or age >= 500;
    nextState := cat(1,position,velocity,acceleration,action,{age});
    observation := Task.observe(position,velocity,command,action);
  end step;

  model Train "Train forward walking on flat ground"
    parameter Integer seed = 42;
    parameter Integer worlds(min=1) = 2 annotation(Evaluate=true);
    parameter Integer rolloutSteps(min=2) = 8 annotation(Evaluate=true);
    parameter Integer updates(min=1) = 2 annotation(Evaluate=true);
    parameter Integer epochs(min=1) = 2 annotation(Evaluate=true);
    parameter Integer hiddenCount(min=1) = 16 annotation(Evaluate=true);
    parameter Real command[3] = walkingCommand;
    final parameter A.Geometry rig = A.geometry();
    final parameter A.ReferenceInertia reference = A.referenceInertia(rig);
    output Real weights[hiddenCount*(RumPakStd.Entities.Microduck.FlatWalking.observations+1)
      +(RumPakStd.Entities.Microduck.ArticulatedMechanics.hinges+1)*(hiddenCount+1)];
    output Real meanReward[updates];
    output Real meanLoss[updates];
    output Real weightChange;
    output Real headWeightChange[2];
    output Real completedTransitions;
    output Real contactSolveFailures;
    output Real policyShape[3] = {Task.observations,A.hinges,hiddenCount};
    output Real policyActionScale = PPO.policyScale;
    output Real policyControlPeriod = Task.controlStep;
  protected
    function run
      input A.Geometry rig;
      input A.ReferenceInertia reference;
      input Integer seed;
      input Integer worlds;
      input Integer rolloutSteps;
      input Integer updates;
      input Integer epochs;
      input Integer hiddenCount;
      input Real command[3];
      output Real weights[hiddenCount*(Task.observations+1)+(A.hinges+1)*(hiddenCount+1)];
      output Real meanReward[updates];
      output Real meanLoss[updates];
      output Real weightChange;
      output Real headWeightChange[2];
      output Real transitions;
      output Real failures;
    protected
      Integer count;
      Integer failed;
    algorithm
      (weights,meanReward,meanLoss,weightChange,headWeightChange,count,failed) :=
        PPO.train(
          reset=function NativeWalker.reset(command=command),
          step=function NativeWalker.step(rig=rig,reference=reference,command=command),
          stateCount=walkerStateCount,
          observationCount=Task.observations,
          actionCount=A.hinges,
          hiddenCount=hiddenCount,
          seed=seed,
          worlds=worlds,
          rolloutSteps=rolloutSteps,
          updates=updates,
          epochs=epochs);
      transitions := count;
      failures := failed;
    end run;
  equation
    (weights,meanReward,meanLoss,weightChange,headWeightChange,completedTransitions,contactSolveFailures) =
      run(rig,reference,seed,worlds,rolloutSteps,updates,epochs,hiddenCount,command);
  end Train;

  model DeviceRollout "Clocked native walking environment for a batched rollout host"
    constant A.Geometry rig = A.geometry();
    constant A.ReferenceInertia reference = A.referenceInertia(rig);
    input Real action[A.hinges] = zeros(A.hinges);
    input Real command[3] = {0.25,0,0};
    input Boolean reset = false;
    discrete output Real configuration[A.positions](start=Task.spawn,each fixed=true);
    discrete output Real velocity[A.dofs](each start=0,each fixed=true);
    discrete output Real acceleration[A.dofs](each start=0,each fixed=true);
    discrete output Real heldAction[A.hinges](each start=0,each fixed=true);
    discrete output Real observation[Task.observations](each start=0,each fixed=true);
    discrete output Real reward(start=0,fixed=true);
    discrete output Boolean fallen(start=false,fixed=true);
    discrete output Boolean contactConverged(start=true,fixed=true);
  protected
    function tick
      input A.Geometry rig;
      input A.ReferenceInertia reference;
      input Real configuration[A.positions];
      input Real velocity[A.dofs];
      input Real acceleration[A.dofs];
      input Real priorAction[A.hinges];
      input Real action[A.hinges];
      input Real command[3];
      input Boolean reset;
      output Real nextConfiguration[A.positions];
      output Real nextVelocity[A.dofs];
      output Real nextAcceleration[A.dofs];
      output Real nextObservation[Task.observations];
      output Real reward;
      output Boolean fallen;
      output Boolean contactConverged;
    algorithm
      (nextConfiguration,nextVelocity,nextAcceleration,contactConverged) := Task.advance(rig,reference,
        if reset then Task.spawn else configuration,
        if reset then zeros(A.dofs) else velocity,
        if reset then zeros(A.dofs) else acceleration,
        if reset then zeros(A.hinges) else priorAction);
      (reward,fallen) := Task.reward(nextConfiguration,nextVelocity,command,action,
        if reset then zeros(A.hinges) else priorAction);
      nextObservation := Task.observe(nextConfiguration,nextVelocity,command,action);
    end tick;
  equation
    when sample(Task.controlStep,Task.controlStep) then
      (configuration,velocity,acceleration,observation,reward,fallen,contactConverged) =
        tick(rig,reference,pre(configuration),pre(velocity),pre(acceleration),pre(heldAction),
          action,command,reset or pre(fallen));
      heldAction = action;
    end when;
  end DeviceRollout;

  model EnvironmentSmoke "The native flat-ground environment advances from its upright reset"
    final parameter A.Geometry rig = A.geometry();
    final parameter A.ReferenceInertia reference = A.referenceInertia(rig);
    Real configuration[A.positions];
    Real velocity[A.dofs];
    Real acceleration[A.dofs];
    Boolean converged;
  equation
    (configuration,velocity,acceleration,converged) = Task.advance(
      rig,reference,Task.spawn,zeros(A.dofs),zeros(A.dofs),A.closedAction);
    assert(converged,"The opening control step must have an accepted contact solve");
    assert(max(abs(velocity)) < 20,"A hold action must leave finite motion in the opening control step");
  end EnvironmentSmoke;
end NativeWalker;
