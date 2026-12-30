within RumPakStd.Entities.Rdd2.Test;

// SPDX-License-Identifier: Apache-2.0

model ArmedIdleChecks "Spin up on the skids, coast down, rearm in acro and lift off"
  InteractiveFlight flight(redeclare model Environment = Rumoca.Simulation.Robotics.UniformWorld,
    positionENU=zeros(3), arm=if time<0.3199 or time>=0.6399 then 1 else 0,
    flightMode=if time<0.6399 then 0 else 2, climb=if time<0.9599 then 0 else 1);
  Real shaft[4]=flight.system.rotorSpeed;
  Real travel[4]=flight.system.bladeAngle-Airframe.parkedAngles;
equation
  when time>=0.04 then
    assert(max(shaft)<=Airframe.armedIdleSpeed+0.1, "Ground spawn must not pulse hover thrust");
  end when;
  when time>=0.28 then
    assert(max(abs(shaft-fill(Airframe.armedIdleSpeed,4)))<0.1 and flight.speed<0.01,
      "Arming in position hold must spin every propeller without lifting off");
    assert(min({travel[1],-travel[2],travel[3],-travel[4]})>1,
      "Idle phase must animate opposing propeller links");
  end when;
  when time>=0.60 then
    assert(max(abs(shaft))<0.05 and flight.thrust<0.001, "Disarming must let every shaft stop");
  end when;
  when time>=0.92 then
    assert(max(abs(shaft-fill(Airframe.armedIdleSpeed,4)))<0.1 and flight.speed<0.01,
      "Rearming on the skids in acro must keep the motors at idle");
  end when;
  when time>=1.56 then
    assert(flight.height>Airframe.skidDrop+0.1 and flight.thrust>FlightControl.trim,
      "Positive throttle must release the skids and allow liftoff");
  end when;
  annotation(experiment(StopTime=1.6, Interval=0.04));
end ArmedIdleChecks;
