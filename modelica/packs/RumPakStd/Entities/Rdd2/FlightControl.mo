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

  function authority "Largest moment scale allowing one feasible collective for all four motors"
    input Real thrust, capacity[4], base[4], delta[4];
    output Real scale;
  algorithm
    scale := 1;
    for i in 1:4 loop
      if delta[i] < 0 then
        scale := min(scale, (thrust + base[i])/(-delta[i]));
      elseif delta[i] > 0 then
        scale := min(scale, (capacity[i] - base[i])/delta[i]);
      end if;
      // Motor i's upper bound on collective must reach motor j's lower bound.
      for j in 1:4 loop
        if delta[i] > delta[j] then
          scale := min(scale, (capacity[i] - base[i] + base[j])/(delta[i] - delta[j]));
        end if;
      end for;
    end for;
    scale := max(0, scale);
  end authority;

  function mixCommands "Reduce collective only as far as needed to realize body moments"
    input Real thrust(unit="N"), moment[3](each unit="N.m"), mix[4,4];
    input Real rotorLimit(unit="N") "Maximum thrust of one motor";
    input Real idleFraction=0 "Minimum commanded shaft speed as a fraction of rated speed";
    output Real commands[4];
  protected
    Real idle, demand, capacity[4], tilt[4], yaw[4], offset[4], collective;
  algorithm
    assert(rotorLimit > 0, "Positive rotor thrust limit required");
    assert(idleFraction >= 0 and idleFraction < 1, "Idle speed must be below rated speed");
    // Reserve equal thrust on all four shafts before desaturating the mixer.
    // This preserves the requested collective at hover and the full upper limit.
    idle := rotorLimit*idleFraction^2;
    demand := max(0,thrust-4*idle);
    for i in 1:4 loop
      // Divide by each rotor's collective share. All four intervals are now
      // in newtons of total thrust, independent of command order.
      assert(mix[i,1] > 0, "Every RDD2 rotor must carry collective thrust");
      capacity[i] := (rotorLimit-idle)/mix[i,1];
      tilt[i] := (mix[i,2]*moment[1] + mix[i,3]*moment[2])/mix[i,1];
      yaw[i] := mix[i,4]*moment[3]/mix[i,1];
    end for;
    offset := tilt + yaw;
    collective := min(demand, min(capacity - offset));
    if collective + min(offset) < 0 then
      // Even after shifting collective the requested spread cannot fit.
      // Protect the thrust vector first and give yaw the remaining range.
      tilt := authority(demand, capacity, zeros(4), tilt)*tilt;
      offset := tilt + authority(demand, capacity, tilt, yaw)*yaw;
      collective := min(demand, min(capacity - offset));
    end if;
    for i in 1:4 loop
      commands[i] := sqrt(min(1,(idle + max(0,collective + offset[i])*mix[i,1])/rotorLimit));
    end for;
  end mixCommands;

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
    input Real minimumSpeed = 0;
    output Real commands[4];
  protected
    Real request[3], bounded[3];
  algorithm
    request := Rumoca.Control.Multirotor.RateLoop.bodyMoment(setpoint, measured, inertia, gain);
    for i in 1:3 loop
      bounded[i] := Rumoca.MathUtilities.clip(request[i], -limit[i], limit[i]);
    end for;
    commands := mixCommands(thrust, bounded, mix, coefficient*maximumSpeed^2, minimumSpeed/maximumSpeed);
  end allocate;

  function dragAcceleration "World acceleration from airframe drag"
    input Real velocity[3](each unit="m/s") "Vehicle velocity in ENU";
    input Real wind[3](each unit="m/s") "Air velocity at the vehicle in ENU";
    input Real attitude[4] "Body FLU to ENU";
    output Real acceleration[3](each unit="m/s2");
  protected
    Rumoca.RigidBody.Flight.Quadrotor.Response response;
    Real rotation[3,3];
  algorithm
    response := Rumoca.RigidBody.Flight.Quadrotor.Response();
    rotation := Rumoca.LieGroups.SO3.Quat.to_DCM(attitude);
    acceleration := rotation*Rumoca.RigidBody.Aerodynamics.drag(transpose(rotation)*(wind-velocity),
      response.dragArea, response.airDensity, response.linearDrag)/Airframe.mass;
    annotation(Inline=true);
  end dragAcceleration;
end FlightControl;
