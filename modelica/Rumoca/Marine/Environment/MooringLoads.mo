within Rumoca.Marine.Environment;
model MooringLoads "Combine local air, rode and contact loads at one moving shell"
  parameter Real dragArea[2],center[3],lead[3];
  input Real wind[2],waterLevel,heading,contact[6],tension[3];
  Rumoca.Simulation.Robotics.ShellSlot shell;
  HullWindage air(dragArea=dragArea,center=center,wind=wind,heading=heading,
    attitude=shell.rotation,velocity=shell.velocity,omega=shell.spin,waterLevel=waterLevel-shell.position[3]);
  output Real fairlead[3],velocity[3];
protected
  Real arm[3];
equation
  arm=shell.rotation*lead;
  fairlead=shell.position+arm;
  velocity=shell.velocity+cross(shell.spin,arm);
  shell.wrench=contact+air.wrench+cat(1,tension,cross(arm,tension));
end MooringLoads;
