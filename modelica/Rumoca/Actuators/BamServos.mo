// SPDX-License-Identifier: Apache-2.0
within Rumoca.Actuators;
package BamServos "BAM m6 position servos with supply current limits"
  record Motor "Electrical and friction parameters for one servo"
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
    annotation(Documentation(info="<html>
<p>Describe one servo at its shaft. Use positive resistance in ohms and a positive Stribeck
speed in rad/s. The current limit is in amperes and the friction torques are in N·m. Set
shared voltage and gain factors in
<a href=\"modelica://Rumoca.Actuators.BamServos.Supply\">Supply</a>.</p>
</html>"));
  end Motor;

  record Supply "Voltage drop and gain settings shared by a group of servos"
    Real voltage(unit="V");
    Real minimumVoltage(unit="V");
    Real voltageDropGain;
    Real firmwareKp;
    Real kpScale;
    Real kdScale;
    Real frictionScale;
    annotation(Documentation(info="<html>
<p>Group motors that share the same voltage drop.
<a href=\"modelica://Rumoca.Actuators.BamServos.evaluate\">evaluate</a> subtracts
<code>voltageDropGain</code> times the sum of the previous absolute motor torques from the
supply voltage and applies the minimum voltage floor. Choose a positive floor because the duty
calculation divides by voltage.</p>
</html>"));
  end Supply;

  function loadMagnitude "Magnitude with a symmetric zero subgradient for an unloaded transmission"
    input Real load;
    input Boolean symmetric;
    output Real magnitude;
  algorithm
    magnitude := if symmetric and load <= 0 and load >= 0 then 0.0 else abs(load);
    annotation(Documentation(info="<html>
<p>The value is the absolute load in either mode. With <code>symmetric=true</code> an explicit
constant branch at zero selects a zero slope there for differentiation. The switch has no
effect away from zero.</p>
</html>"));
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
    annotation(Documentation(info="<html>
<p>Supply the preceding applied and external torques in N·m and current speed in rad/s. The
result bounds dry friction. It has no direction of its own. At zero load and rest with a
positive exponent, the limit is the sum of the Coulomb and Stribeck terms.</p>
</html>"));
  end frictionBudget;

  function evaluateMotor "Motor torque and dry friction limit for one joint"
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
    annotation(Documentation(info="<html>
<p>Use target minus joint angle in radians and shaft speed in rad/s. The current and duty
limits constrain the motor torque. The second output is a dry friction bound in N·m for a
separate friction calculation. Use positive voltage and resistance.</p>
</html>"));
  end evaluateMotor;

  function evaluate "Joint torques, friction limits and damping under a shared supply"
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
    annotation(Documentation(info="<html>
<p>Order all vectors by joint. Supply previous motor torques before clipping for the shared
voltage drop and previous applied torques after limits for friction. The outputs separate
motor effort, dry friction bounds and viscous damping so a joint model can apply each term
once.</p>
</html>"));
  end evaluate;
  annotation(Documentation(info="<html><p>The actuator law combines a
position command, motor back EMF, duty and supply current limits, and a
shared voltage drop. The friction budget includes directional load and
Stribeck terms. Connect it to a dry-friction solve to model stiction.
Parameters come from the servo and supply being modeled.</p>
<p>See <a href='https://bam.readthedocs.io/en/latest/theory/models.html'>Better Actuator Models</a>.</p></html>"));
end BamServos;
