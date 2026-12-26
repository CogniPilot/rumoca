// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.
model MicroDuckWalkingServo "Pollen's 15-joint, shared-battery BAM m6 actuator"
  import Bam = Rumoca.Actuators.BamServos;

  function gearbox "Remove our own 15 friction rows from the previous generalized effort"
    input Real torque[15], applied[15], bias[15], constraint[15], dry[15];
    output Real state[45];
  algorithm
    for j in 1:15 loop
      state[j] := torque[j];
      state[j+15] := applied[j];
      state[j+30] := (-bias[j]+constraint[j])-dry[j];
    end for;
  end gearbox;

  function supplyLoad "Pair the two groups of eight, then combine adjacent pairs as in the training reduction"
    input Real torque[15];
    output Real total;
  protected
    Real pairs[8];
  algorithm
    for j in 1:7 loop
      pairs[j] := abs(torque[j])+abs(torque[j+8]);
    end for;
    pairs[8] := abs(torque[8]);
    total := ((pairs[1]+pairs[2])+(pairs[3]+pairs[4]))+((pairs[5]+pairs[6])+(pairs[7]+pairs[8]));
  end supplyLoad;

  function drive
    input Real motor[15,16], supply[7], target[15], position[15], velocity[15];
    input Real history[45] "Previous motor torque, applied torque and external load";
    output Real result[46] "Motor torques, friction limits, damping and total current proxy";
  protected
    Real voltage, budget;
  algorithm
    result[46] := supplyLoad(history[1:15]);
    voltage := max(supply[2],supply[1]-supply[3]*result[46]);
    for j in 1:15 loop
      // The mixed-gearbox variant adds per-joint Coulomb friction after
      // the load-dependent terms, before applying the common friction scale.
      (result[j],budget) := Bam.evaluateMotor(
        Bam.Motor(motor[j,1],motor[j,2],motor[j,3],motor[j,4],motor[j,5],0,
          motor[j,7],motor[j,8],motor[j,9],motor[j,10],motor[j,11],motor[j,12],
          motor[j,13],motor[j,14],motor[j,15],motor[j,16]),
        Bam.Supply(supply[1],supply[2],supply[3],supply[4],supply[5],supply[6],1),
        voltage,target[j]-position[j],velocity[j],history[j+15],history[j+30]);
      result[j+15] := (budget+motor[j,6])*supply[7];
      result[j+30] := motor[j,10];
    end for;
  end drive;

  input Real motor[15,16] = ones(15,16), supply[7] = ones(7), target[15] = zeros(15);
  input Real position[15] = zeros(15), velocity[15] = zeros(15);
  input Real torque[15] = zeros(15), applied[15] = zeros(15), bias[15] = zeros(15);
  input Real constraint[15] = zeros(15), dry[15] = zeros(15);
  output Real history[45] = gearbox(torque,applied,bias,constraint,dry);
  output Real result[46] = drive(motor,supply,target,position,velocity,history);
end MicroDuckWalkingServo;
