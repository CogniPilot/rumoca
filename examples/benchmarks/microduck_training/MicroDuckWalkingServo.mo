// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.
model MicroDuckWalkingServo "Pollen's 15-joint, shared-battery BAM m6 actuator"
  import Bam = Rumoca.Actuators.BamServos;

  import Rumoca.MathUtilities.fusedMultiplyAdd;

  // Pollen 5cb94acc, friction_dr_bam.py and tasks/mdp.py, BAM mjlab.py,
  // and Mjlab's JointPositionAction, DelayBuffer and CircularBuffer.
  function uniform "CUDA uniform_ evaluates the binary32 interval with one rounded multiply-add"
    input Real unitDraw, lower, upper;
    output Real sampleValue;
  protected
    Real value;
  algorithm
    value := fusedMultiplyAdd(unitDraw,upper-lower,lower);
    sampleValue := if value == upper then lower else value;
  end uniform;

  function initialSupply "The two battery constants survive episode resets"
    input Real draws[2];
    output Real initialValues[7] "Voltage, minimum, drop gain, firmware gain, kp, kd and friction multipliers";
  algorithm
    initialValues := {uniform(draws[1],6.5,8.2),6.0,uniform(draws[2],0.0,0.2),200.0,1.0,1.0,1.0};
  end initialSupply;

  function resetLoad "Reset raw torque and resample the absolute friction multiplier only in reset lanes"
    input Real lastTorque[15], lastScale, unitDraw;
    input Boolean isReset;
    output Real values[16];
  algorithm
    for j in 1:15 loop
      values[j] := if isReset then 0.0 else lastTorque[j];
    end for;
    // Unlike uniform_, the task uses two separately rounded tensor operations.
    values[16] := if isReset then unitDraw*0.2+0.9 else lastScale;
  end resetLoad;

  function advanceDelay "Append one undelayed joint target and return the lagged command"
    input Real frames[6] "Newest first, before appending";
    input Real action, home, encoderBias;
    input Integer lag "Shared by all joints of this world at this write, from 3 to 6";
    input Boolean isReset, refresh;
    output Real updated[7] "Six saved frames followed by this write's delayed command";
  algorithm
    // A reset clears the target and backfills the buffer with its first value.
    // All other worlds reappend their current target on this additional write.
    updated[1] := if isReset then 0.0 else if refresh then frames[1] else (action+home)-encoderBias;
    for j in 2:6 loop
      updated[j] := if isReset then 0.0 else frames[j-1];
    end for;
    updated[7] := if isReset then 0.0 else frames[lag];
  end advanceDelay;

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
  input Real supplyDraws[2] = zeros(2), frictionDraw = 0, frames[6] = zeros(6);
  input Real action = 0, home = 0, encoderBias = 0;
  input Integer lag = 3;
  input Boolean isReset = false, refresh = false;
  output Real initialValues[7] = initialSupply(supplyDraws);
  output Real values[16] = resetLoad(torque,supply[7],frictionDraw,isReset);
  output Real updated[7] = advanceDelay(frames,action,home,encoderBias,lag,isReset,refresh);
  output Real history[45] = gearbox(torque,applied,bias,constraint,dry);
  output Real result[46] = drive(motor,supply,target,position,velocity,history);
end MicroDuckWalkingServo;
