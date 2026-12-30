within RumPakStd.Entities.Rdd2.Test;

// SPDX-License-Identifier: Apache-2.0

model InteractiveFlightChecks "Compare the interactive plant with the continuous RDD2 on the same pilot input"
  model ShelteredWorld "Calm local air despite a nonzero ambient wind"
    extends Rumoca.Simulation.Robotics.UniformWorld(
      floorHeight=-8, redeclare function air = shelteredAir);
    function shelteredAir
      extends Rumoca.Simulation.Core.Fields.VectorField;
    algorithm
      v := zeros(3);
    end shelteredAir;
  end ShelteredWorld;

  // Apply new commands just before the same pilot tick in both systems.
  Real arm = if time < 2.7999 then 1 else 0;
  Real climb = if time < 0.3999 then 0 elseif time < 1.1999 then 0.75 else 0;
  Real forward = if time >= 0.7999 and time < 1.9999 then 0.7 else 0;
  Real turn = if time >= 1.1999 and time < 1.9999 then 0.5 else 0;
  Flight reference(redeclare model Environment = ShelteredWorld,
    airborneStart=true, waterPresent=true, sceneWindEast=4, positionENU={0,0,3},
    arm=arm, climb=climb, forward=forward, yaw=turn);
  InteractiveFlight interactive(redeclare model Environment = ShelteredWorld,
    airborneStart=true, waterPresent=true, sceneWindEast=4, positionENU={0,0,3},
    arm=arm, climb=climb, forward=forward, yaw=turn);
  output Real offset[3] = interactive.system.sites[1,:] - reference.system.sites[1,:];
  output Real speedError = interactive.speed - reference.speed;
  output Real impactError = interactive.impactTime - reference.impactTime;
equation
  when sample(0.04,0.04) then
    assert(reference.system.windENU*reference.system.windENU < 1e-12,
      "Guidance must sample sheltered air at the vehicle");
    assert(offset*offset < 0.03^2, "Flight path diverged by over 3 cm");
    assert(abs(speedError) < 0.05, "Pilot speed differs by over 5 cm/s");
    assert(abs(reference.speed^2 - reference.system.velocity*reference.system.velocity) < 1e-9 and
      abs(interactive.speed^2 - interactive.system.velocity*interactive.system.velocity) < 1e-9,
      "Both pilots must report the full ENU velocity magnitude, including climb");
    assert(abs(reference.stateOfCharge-interactive.stateOfCharge) < 0.0001,
      "Interactive battery draw differs by over 0.01% of capacity");
    assert(abs(reference.batteryVoltage-interactive.batteryVoltage) < 0.05,
      "Terminal voltage differs by more than half a display increment");
    assert(abs(reference.baseStationRssi-interactive.baseStationRssi) < 0.3,
      "The link estimate differs by more than the 3 cm flight tolerance permits");
    assert(interactive.system.bladeAngle[1]>Airframe.parkedAngles[1] and
      interactive.system.bladeAngle[2]<Airframe.parkedAngles[2] and
      interactive.system.bladeAngle[3]>Airframe.parkedAngles[3] and
      interactive.system.bladeAngle[4]<Airframe.parkedAngles[4],
      "A propeller accumulated phase in the wrong direction");
  end when;
  when time >= 3.99 then
    assert(reference.impactTime>0 and interactive.impactTime>0 and abs(impactError) < 0.005,
      "Water impact after disarming must agree within 5 ms");
  end when;
  annotation(experiment(StopTime=4, Interval=0.04));
end InteractiveFlightChecks;
