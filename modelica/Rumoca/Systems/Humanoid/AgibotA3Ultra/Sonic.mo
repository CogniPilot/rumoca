// SPDX-License-Identifier: Apache-2.0
// Observation and action contract adapted from AgiBot's Apache-2.0 SONIC for A3.
// Copyright (c) 2026, AgiBot Inc. All rights reserved.
// https://github.com/AgibotTech/sonic_for_a3/tree/0311d712e3d6febbafd58dcb8b09417e4b2a3bb1
within Rumoca.Systems.Humanoid.AgibotA3Ultra;
package Sonic "SONIC A3-fast observation and action interface"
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
end Sonic;
