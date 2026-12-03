within Rumoca.Simulation;
model FieldProbe "Inspect the world fields at fixed stations"
  extends PartialSystem;
  parameter Real positions[nSites,3](each unit="m")=zeros(nSites,3);
equation
  sites=positions;
end FieldProbe;
