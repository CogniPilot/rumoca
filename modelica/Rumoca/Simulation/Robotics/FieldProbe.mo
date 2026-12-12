within Rumoca.Simulation.Robotics;
model FieldProbe "Fixed stations that read no field: the default system of a Scenario"
  extends PartialSystem;
  parameter Real positions[nSites,3](each unit="m")=zeros(nSites,3);
equation
  sites=positions;
end FieldProbe;
