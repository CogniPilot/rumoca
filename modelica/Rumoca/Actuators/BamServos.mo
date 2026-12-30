// SPDX-License-Identifier: Apache-2.0
within Rumoca.Actuators;
package BamServos "BAM m6 position servos with supply current limits"
  record Motor
    Real torqueConstant(unit="N.m/A");
    Real resistance(unit="Ohm");
    Real supplyCurrentLimit(unit="A");
    Real errorGain;
    Real maximumDuty;
    Real coulomb(unit="N.m");
    Real stribeckFriction(unit="N.m");
    Real stribeckSpeed(unit="rad/s");
    Real stribeckExponent;
    Real viscous;
    Real loadExternal;
    Real loadMotor;
    Real stribeckLoadExternal;
    Real stribeckLoadMotor;
    Real quadraticExternal;
    Real quadraticMotor;
  end Motor;

  record Supply
    Real voltage(unit="V");
    Real minimumVoltage(unit="V");
    Real voltageDropGain;
    Real firmwareKp;
    Real kpScale;
    Real kdScale;
    Real frictionScale;
  end Supply;

  function loadMagnitude "Magnitude with a symmetric zero subgradient for an unloaded transmission"
    input Real load;
    input Boolean symmetric;
    output Real magnitude;
  algorithm
    magnitude := if symmetric and load <= 0 and load >= 0 then 0.0 else abs(load);
  end loadMagnitude;

  function frictionBudget "M6 dry friction limit from the previous motor and external torques"
    input Motor motor;
    input Real velocity(unit="rad/s");
    input Real previousAppliedTorque(unit="N.m");
    input Real externalTorque(unit="N.m");
    input Boolean symmetricAtRest = false "Select the zero subgradient at a load reversal";
    output Real limit(unit="N.m");
  protected
    Real stribeck;
    Real externalMagnitude;
    Real appliedMagnitude;
    Real quadraticLoad;
  algorithm
    stribeck := exp(-((abs(velocity) / motor.stribeckSpeed)^motor.stribeckExponent));
    externalMagnitude := abs(externalTorque);
    appliedMagnitude := abs(previousAppliedTorque);
    quadraticLoad := if appliedMagnitude > externalMagnitude then
      motor.quadraticExternal * externalMagnitude^2 else motor.quadraticMotor * appliedMagnitude^2;
    limit := motor.coulomb + stribeck * motor.stribeckFriction
      + loadMagnitude(externalTorque * motor.loadExternal - previousAppliedTorque * motor.loadMotor,symmetricAtRest)
      + stribeck * loadMagnitude(externalTorque * motor.stribeckLoadExternal
        - previousAppliedTorque * motor.stribeckLoadMotor,symmetricAtRest)
      + stribeck * quadraticLoad;
  end frictionBudget;

  function evaluateMotor
    input Motor motor;
    input Supply supply;
    input Real voltage(unit="V");
    input Real positionError(unit="rad") "Position target after command latency minus joint angle";
    input Real velocity(unit="rad/s");
    input Real previousAppliedTorque(unit="N.m");
    input Real externalTorque(unit="N.m") "Previous bias and constraints with dry friction removed";
    output Real torque(unit="N.m");
    output Real dryFrictionLimit(unit="N.m");
  protected
    Real scaledVelocity;
    Real backEmf;
    Real currentWindow;
    Real duty;
  algorithm
    scaledVelocity := velocity * supply.kdScale;
    backEmf := motor.torqueConstant * scaledVelocity;
    currentWindow := sqrt(backEmf^2 + 4 * voltage * motor.resistance * motor.supplyCurrentLimit);
    duty := positionError * (supply.firmwareKp * supply.kpScale) * motor.errorGain;
    duty := max((backEmf - currentWindow) / (2 * voltage),
      min((backEmf + currentWindow) / (2 * voltage), duty));
    duty := max(-motor.maximumDuty, min(motor.maximumDuty, duty));
    torque := motor.torqueConstant * (voltage * duty) / motor.resistance
      - motor.torqueConstant^2 * scaledVelocity / motor.resistance;

    dryFrictionLimit := supply.frictionScale * frictionBudget(
      motor,velocity,previousAppliedTorque,externalTorque);
  end evaluateMotor;

  function evaluate
    input Motor motors[:];
    input Supply supply;
    input Real positionError[size(motors,1)](each unit="rad");
    input Real velocity[size(motors,1)](each unit="rad/s");
    input Real previousMotorTorque[size(motors,1)](each unit="N.m") "Unclipped motor torque from the previous call";
    input Real previousAppliedTorque[size(motors,1)](each unit="N.m") "Previous applied actuator effort after limits";
    input Real externalTorque[size(motors,1)](each unit="N.m");
    output Real torque[size(motors,1)](each unit="N.m");
    output Real dryFrictionLimit[size(motors,1)](each unit="N.m");
    output Real viscousDamping[size(motors,1)];
  protected
    Real voltage(unit="V");
  algorithm
    voltage := max(supply.minimumVoltage,
      supply.voltage - supply.voltageDropGain * sum(abs(previousMotorTorque)));
    for joint in 1:size(motors,1) loop
      (torque[joint], dryFrictionLimit[joint]) := evaluateMotor(
        motors[joint], supply, voltage, positionError[joint], velocity[joint],
        previousAppliedTorque[joint], externalTorque[joint]);
      viscousDamping[joint] := motors[joint].viscous;
    end for;
  end evaluate;
  annotation(Documentation(info="<html><p>The actuator law combines a
position command, motor back EMF, duty and supply current limits, and a
shared voltage drop. The friction budget includes directional load and
Stribeck terms. Connect it to a dry-friction solve to model stiction.
Parameters come from the servo and supply being modeled.</p>
<p>See <a href='https://bam.readthedocs.io/en/latest/theory/models.html'>Better Actuator Models</a>.</p></html>"));
end BamServos;
