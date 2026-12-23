// SPDX-License-Identifier: Apache-2.0
// Adapted from AgiBot SONIC for A3 (Apache-2.0). Copyright (c) 2026 AgiBot Inc.
// https://github.com/AgibotTech/sonic_for_a3/tree/0311d712e3d6febbafd58dcb8b09417e4b2a3bb1
within RumPakStd.Entities.AgibotA3Ultra;
package SonicActuators "AgiBot SONIC 089 nominal actuator physics"
  import Transmission = Rumoca.Actuators.ParallelTransmission;
  import Tables = RumPakStd.Entities.AgibotA3Ultra.AnkleJacobianTables;

  constant Real physicsStep(unit="s") = 0.005;
  constant Integer policyDecimation = 4;
  constant Integer ankle[2,2] = {{22,23},{28,29}} "Pitch and roll for left and right ankles";
  constant Real stiffness[29] = {85,50,50,40,40,30,30,30,20,20,40,40,30,30,30,20,20,
    80,120,80,250,60,60,80,120,80,250,60,60};
  constant Real damping[29] = {3,2,2,3,3,2,2,2,2,2,3,3,2,2,2,2,2,
    3,4,3,8,1.2,1.2,3,4,3,8,1.2,1.2};
  constant Real effortLimit[29] = {200,42,105,60,60,24,24,24,6,6,60,60,24,24,24,6,6,
    220,220,220,300,118.2,54.75,220,220,220,300,118.2,54.75};
  constant Real rotorA(unit="kg.m2") = 0.0120833687062;
  constant Real rotorB(unit="kg.m2") = 138.5069e-6*21.906^2;
  constant Real rotorC(unit="kg.m2") = 1.359e-6*24.415^2;
  constant Real rotorD(unit="kg.m2") = 10.1374e-6*22.136^2;
  constant Real rotorE(unit="kg.m2") = 300.851e-6*20^2;
  constant Real serialArmature[29] = {rotorB,rotorA*1.21,rotorA*7.3,
    rotorA,rotorA,rotorD,rotorD,rotorD,rotorC,rotorC,
    rotorA,rotorA,rotorD,rotorD,rotorD,rotorC,rotorC,
    rotorB,rotorB,rotorB,rotorE,0,0,rotorB,rotorB,rotorB,rotorE,0,0};

  function nominalAnkle "Fixed diagonal armature and the released explicit coupling correction"
    input Real table[size(Tables.pitch,1),size(Tables.roll,1),2,2];
    input Real position[2];
    input Real velocity[2];
    input Real previousAcceleration[2] "Zero before the first completed physics step";
    input Real motorScale[2] = ones(2);
    output Real diagonal[2];
    output Real correction[2];
  protected
    Real motorInertia[2] = rotorA*motorScale;
    Real jacobian[2,2];
    Real rate[2,2];
    Real nominalInertia[3];
    Real bias[2];
  algorithm
    (jacobian,) := Transmission.sampleJacobian(Tables.pitch,Tables.roll,table,zeros(2),zeros(2));
    (nominalInertia,) := Transmission.rotorTerms(jacobian,zeros(2,2),motorInertia,zeros(2));
    (jacobian,rate) := Transmission.sampleJacobian(Tables.pitch,Tables.roll,table,position,velocity);
    (,bias) := Transmission.rotorTerms(jacobian,rate,motorInertia,velocity);
    diagonal := {nominalInertia[1],nominalInertia[3]};
    correction := -bias-nominalInertia[2]*{previousAcceleration[2],previousAcceleration[1]};
  end nominalAnkle;

  function evaluateStep "Compute the actuator inputs for one 5 ms physics step"
    input Real command[29];
    input Real commandHistory[2,29];
    input Real delaySteps(min=0,max=2) "Whole number of steps for this episode";
    input Real reset "Set to one on the first evaluation after reset";
    input Real position[29];
    input Real velocity[29];
    input Real previousAcceleration[29];
    input Real motorScale[2,2] "Episode scales for left and right ankle rotors";
    output Real nextHistory[2,29];
    output Real applied[29];
    output Real armature[29];
    output Real ankleCorrection[2,2] "Feedforward outside the position drive torque limit";
  protected
    Real diagonal[2,2];
  algorithm
    assert(delaySteps >= 0 and delaySteps <= 2 and delaySteps == integer(delaySteps),
      "The SONIC command delay must be a whole number from zero to two");
    (nextHistory,applied) := Rumoca.Actuators.sampleDelay(commandHistory,command,
      integer(delaySteps),reset >= 0.5);
    for side in 1:2 loop
      (diagonal[side,:],ankleCorrection[side,:]) := nominalAnkle(Tables.jacobian[side,:,:,:,:],
        position[ankle[side,:]],velocity[ankle[side,:]],
        if reset >= 0.5 then zeros(2) else previousAcceleration[ankle[side,:]],motorScale[side,:]);
    end for;
    armature := {if j == ankle[1,1] then diagonal[1,1] elseif j == ankle[1,2] then diagonal[1,2]
      elseif j == ankle[2,1] then diagonal[2,1] elseif j == ankle[2,2] then diagonal[2,2]
      else serialArmature[j] for j in 1:29};
  end evaluateStep;

  model Evaluate "Evaluate the actuator inputs for one 5 ms physics step"
    input Real command[29] = zeros(29);
    input Real commandHistory[2,29] = zeros(2,29);
    input Real delaySteps(min=0,max=2) = 0 "Whole number of steps for this episode";
    input Real reset = 0 "Set to one on the first evaluation after reset";
    input Real position[29] = zeros(29);
    input Real velocity[29] = zeros(29);
    input Real previousAcceleration[29] = zeros(29);
    input Real motorScale[2,2] = ones(2,2) "Episode scales for left and right ankle rotors";
    output Real nextHistory[2,29];
    output Real applied[29];
    output Real armature[29];
    output Real ankleCorrection[2,2] "Feedforward outside the position drive torque limit";
    output Real drive[3,29] = {stiffness,damping,effortLimit} "Position gain, velocity gain, and torque limit";
  equation
    (nextHistory,applied,armature,ankleCorrection) = evaluateStep(command,commandHistory,delaySteps,
      reset,position,velocity,previousAcceleration,motorScale);
  end Evaluate;

  annotation(Documentation(info="<html><p>This package follows the released
SONIC 089 training configuration. Run the actuator update once per 5 ms
physics step and update the policy every four steps. The training
environment selects a shared delay of zero, one, or two steps for each
episode. In nominal ankle mode, the plant uses diagonal inertia evaluated at
zero pose and adds configuration-dependent velocity bias and off-diagonal
inertia from the preceding acceleration as feedforward torque.</p>
<p>Source: <a href='https://github.com/AgibotTech/sonic_for_a3/tree/0311d712e3d6febbafd58dcb8b09417e4b2a3bb1/checkpoints/089_step136000'>AgiBot SONIC 089</a>.</p></html>"));
end SonicActuators;
