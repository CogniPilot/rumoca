within Rumoca.Worlds.City;
model World "A downtown junction with two-way streets and marked crossings"
  extends Rumoca.Simulation.PartialEnvironment;
  parameter Real windENU[3](each unit="m/s")=zeros(3) "Uniform ambient wind";
  SignalController signals "Traffic signals for the central junction";
equation
  for i in 1:nSites loop
    terrain[i]=Layout.roadElevation;
    surface[i]=terrain[i];
    air[i,:]=windENU;
    water[i,:]=zeros(3);
  end for;
  annotation(Documentation(info="<html><p>The origin is the center of the junction. The world supplies flat, dry road elevations. The visualization includes buildings and raised curbs.</p></html>"));
end World;
