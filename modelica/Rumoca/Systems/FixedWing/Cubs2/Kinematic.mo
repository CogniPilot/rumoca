within Rumoca.Systems.FixedWing.Cubs2;
model Kinematic "Prescribed airspeed, climb and heading for route studies"
  extends Rumoca.Simulation.Robotics.PartialSystem(final nSites=1);
  Real air[nSites,3] "Air velocity at each site [m/s]";
  parameter Real initialPosition[3](each unit="m")={0,0,1};
  input Real trueAirspeed(unit="m/s",min=0)=6;
  input Real heading(unit="rad")=0 "Counterclockwise from east toward north";
  input Real climbAngle(unit="rad")=0;
  output Real position[3](each unit="m",start=initialPosition,each fixed=true);
equation
  for i in 1:nSites loop
    air[i,:]=world.air(sites[i,:],time,world.data);
  end for;
  der(position)=air[1,:]+trueAirspeed*{cos(climbAngle)*cos(heading),
    cos(climbAngle)*sin(heading),sin(climbAngle)};
  sites[1,:]=position;
  annotation(Documentation(info="<html><p>Use this point-mass trajectory for route and wind-drift studies. Airspeed and flight-path direction are prescribed. Choose System for aerodynamic loads, landing gear, actuators and six-degree-of-freedom dynamics.</p></html>"));
end Kinematic;
