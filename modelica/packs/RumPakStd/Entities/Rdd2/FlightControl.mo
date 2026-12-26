within RumPakStd.Entities.Rdd2;

// SPDX-License-Identifier: Apache-2.0

package FlightControl "RDD2 nominal tuning and rate command allocation"
  constant Real ratePeriod = 0.000625;
  constant Integer ratesPerGuidance = 8;
  constant Integer guidancePerPilot = 2;
  constant Real guidancePeriod = ratesPerGuidance * ratePeriod;
  constant Real gravity = 9.8;
  constant Real trim = Airframe.mass * gravity;
  constant Real attitudeGain[3] = {6, 6, 2};
  constant Real positionGain[3] = {3, 3, 4};
  constant Real velocityGain[3] = {3.5, 3.5, 4};
  constant Real feedforwardLimit = 3.5;
  constant Real rateGain[3] = {20, 20, 10};
  constant Real momentLimit[3] = {2.6, 2.6, 0.30};

  function allocate "Apply moment authority limits before inverting the rotor mixer"
    input Real setpoint[3];
    input Real measured[3];
    input Real thrust;
    input Real mix[4,4];
    input Real inertia[3] = Airframe.inertia;
    input Real gain[3] = rateGain;
    input Real limit[3] = momentLimit;
    input Real coefficient = Airframe.thrustCoefficient;
    input Real maximumSpeed = Airframe.maximumSpeed;
    output Real commands[4];
  protected
    Real request[3], bounded[3];
  algorithm
    request := Rumoca.Control.Multirotor.RateLoop.bodyMoment(setpoint, measured, inertia, gain);
    for i in 1:3 loop
      bounded[i] := Rumoca.MathUtilities.clip(request[i], -limit[i], limit[i]);
    end for;
    commands := Rumoca.Control.Multirotor.Allocation.rotorCommands(
      4, thrust, bounded, mix, fill(coefficient, 4), fill(maximumSpeed, 4));
  end allocate;
end FlightControl;
