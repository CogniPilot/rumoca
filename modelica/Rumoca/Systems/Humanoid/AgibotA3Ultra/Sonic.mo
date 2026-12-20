// SPDX-License-Identifier: Apache-2.0
// Observation and action contract adapted from AgiBot's Apache-2.0 SONIC for A3.
// Copyright (c) 2026, AgiBot Inc. All rights reserved.
// https://github.com/AgibotTech/sonic_for_a3/tree/0311d712e3d6febbafd58dcb8b09417e4b2a3bb1
within Rumoca.Systems.Humanoid.AgibotA3Ultra;
package Sonic "SONIC A3-fast observation and action interface"
  import Quat = Rumoca.LieGroups.SO3.Quat;

  function historyStep "Append one proprioceptive sample; seed all ten slots on reset"
    input Real previous[10,93];
    input Boolean reset;
    input Real gravityDirection[3];
    input Real angularVelocity[3];
    input Real jointPosition[29] "Joint positions in the 29-axis deployment order";
    input Real jointVelocity[29];
    input Real standingPosition[29];
    input Real lastAction[29] "Prior policy action in the training order";
    input Integer deploymentIndex[29] "One-based deployment slot of each training-order joint";
    output Real history[10,93];
  protected
    Real sample[93];
  algorithm
    sample:=cat(1,gravityDirection,angularVelocity,
      {jointPosition[deploymentIndex[i]]-standingPosition[deploymentIndex[i]] for i in 1:29},
      {jointVelocity[deploymentIndex[i]] for i in 1:29},
      {max(-20,min(20,lastAction[i])) for i in 1:29});
    for t in 1:9 loop
      history[t,:]:=if reset then sample else previous[t+1,:];
    end for;
    history[10,:]:=sample;
  end historyStep;

  function observation "Pack the motion reference and term-first proprioception for A3-fast"
    input Real reference[640];
    input Real history[10,93] "Oldest row first";
    output Real values[1570];
  algorithm
    values[1:640]:=reference;
    for t in 1:10 loop
      for i in 1:3 loop
        values[640+3*(t-1)+i]:=history[t,3+i];
        values[1540+3*(t-1)+i]:=history[t,i];
      end for;
      for i in 1:29 loop
        values[670+29*(t-1)+i]:=history[t,6+i];
        values[960+29*(t-1)+i]:=history[t,35+i];
        values[1250+29*(t-1)+i]:=history[t,64+i];
      end for;
    end for;
  end observation;

  function positionTarget "Clip training-order policy actions and convert to joint setpoints"
    input Real action[29];
    input Integer trainingIndex[29] "One-based training slot of each deployment-order joint";
    input Real standingPosition[29];
    input Real actionScale[29];
    output Real target[29];
  algorithm
    for i in 1:29 loop
      target[i]:=standingPosition[i]+actionScale[i]*max(-20,min(20,action[trainingIndex[i]]));
    end for;
  end positionTarget;

  model ObservationStep "Assemble the input to one policy evaluation"
    input Real history[10,93]=zeros(10,93);
    input Real reset=1 "One to seed the history, zero to advance";
    input Real rootQuat[4]={1,0,0,0};
    input Real angularVelocity[3]=zeros(3);
    input Real jointPosition[29]=zeros(29);
    input Real jointVelocity[29]=zeros(29);
    input Real lastAction[29]=zeros(29);
    input Real referencePosition[10,29]=zeros(10,29) "Future joint angles in training order";
    input Real referenceVelocity[10,29]=zeros(10,29) "Future joint speeds in training order";
    input Real referenceQuat[10,4]={{1,0,0,0} for i in 1:10};
    input Real yawOffset=0;
    output Real nextHistory[10,93];
    output Real observation[1570];
  protected
    constant Real standing[29]=
      {0,0,0,.3,.12,0,.8,0,0,0,.3,-.12,0,.8,0,0,0,
        -.1311,.0056,-.0348,.2468,-.1204,-.0078,-.1311,-.0056,.0348,.2468,-.1204,.0078};
    constant Integer toTraining[29]=
      {18,24,1,19,25,2,20,26,3,21,27,4,11,22,28,5,12,23,29,6,13,7,14,8,15,9,16,10,17};
    Real invRoot[4];
    Real referenceYaw[4];
    Real referenceRotation[10,3,3];
    Real reference[640];
  equation
    invRoot=Quat.inverse(rootQuat);
    referenceYaw={cos(yawOffset/2),0,0,sin(yawOffset/2)};
    nextHistory=historyStep(history,noEvent(reset>0.5),Quat.rotate(invRoot,{0,0,-1}),
      angularVelocity,jointPosition,jointVelocity,standing,lastAction,toTraining);
    for i in 1:10 loop
      referenceRotation[i,:,:]=Quat.to_DCM(Quat.product(invRoot,Quat.product(referenceYaw,referenceQuat[i,:])));
      for j in 1:29 loop
        reference[29*(i-1)+j]=referencePosition[i,j];
        reference[290+29*(i-1)+j]=referenceVelocity[i,j];
      end for;
      for j in 1:3 loop
        for k in 1:2 loop
          reference[580+6*(i-1)+2*(j-1)+k]=referenceRotation[i,j,k];
        end for;
      end for;
    end for;
    observation=Sonic.observation(reference,nextHistory);
  end ObservationStep;
end Sonic;
