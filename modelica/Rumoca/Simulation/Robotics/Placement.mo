within Rumoca.Simulation.Robotics;
partial record Placement "Initial location and compass heading of a catalog placement"
  parameter Real positionENU[3](each unit="m")=zeros(3) "East, north and up from the world origin";
  parameter Real heading(unit="rad")=Modelica.Constants.pi/2 "Clockwise from north";
end Placement;
