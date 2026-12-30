within RumPakStd.Entities.Rdd2.Test;

// SPDX-License-Identifier: Apache-2.0

model CruiseChecks "Keyboard climb, descent, braking and landing at half stick"
  InteractiveFlight flight(redeclare model Environment = Rumoca.Simulation.Robotics.UniformWorld,
    airborneStart=true, positionENU={0,0,100}, arm=1,
    cruise=if time<2 or (time>=8 and time<11.9999) then 0 else 1,
    climb=if time<7.9999 then -0.5 elseif time<11.9999 then 0 elseif time<17.9999 then 0.5 else -0.5);
  Real vz(unit="m/s")=flight.system.velocity[3];
equation
  when time>=1.9 then
    assert(abs(vz+0.5)<0.05,"Ordinary keyboard descent must retain its fine control");
  end when;
  when time>=3 then
    assert(vz < -2 and vz > -4,"Vertical boost must ramp up gradually");
  end when;
  when time>=7.9 then
    assert(abs(vz+10)<0.1,"Half stick should reach the cruise descent speed");
  end when;
  when time>=11.9 then
    assert(abs(vz)<0.08 and flight.height>36,"Releasing the keys must brake to a hover");
  end when;
  when time>=17.9 then
    assert(abs(vz-10)<0.1,"The same hold should accelerate a keyboard climb");
  end when;
  when time>=39 then
    assert(flight.impactTime<0 and abs(vz)<0.01 and flight.height<Airframe.skidDrop+0.02,
      "Sustained descent should slow down and settle onto the skids");
  end when;
  annotation(experiment(StopTime=40, Interval=0.04));
end CruiseChecks;
